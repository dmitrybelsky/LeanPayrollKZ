"""Reconcile one pinned quarter directly from EPF, without a second payroll snapshot."""

import argparse
import json
import sqlite3
import sys
from decimal import InvalidOperation
from hashlib import sha256
from pathlib import Path
from subprocess import SubprocessError
from xml.etree.ElementTree import ParseError

import zup_resume
from chain200 import audit, require, rollover
from isna import encode
from lean_bridge import rule
from register import contract_rows
from report import unique
from zup import CORE, KEYS
from zup_adapter import convert, reconcile
from zup_epf import inspect_packet, snapshot
from zup_stream import decode, stream_report


class Export:
    def __init__(self, args):
        self.args = args

    def prepare(self, config):
        raw = self.args.catalog.read_bytes()
        self.catalog_hash = sha256(raw).hexdigest()
        self.catalog = json.loads(raw, object_pairs_hook=unique)
        report = inspect_packet(self.catalog)
        require(report["status"] == "catalog", "epfCatalog")
        if "sources" not in config:
            require(report["mapping"]["status"] == "ready", "epfMappingReview")
            config["sources"] = report["mapping"]["sources"]

    def consume(self, parts, scope, calculate):
        config = parts["config"]
        binding = {
            k: config[k]
            for k in ("organizationRef", "start", "stop", "release", "sources")
        }

        def bind(fmt, digest, **coverage):
            return rule(
                "epfChainBind",
                dict(
                    descriptor=parts["epf"],
                    quarter=scope["quarter"],
                    start=config["start"],
                    stop=config["stop"],
                    format=fmt,
                    sourceSHA256=digest,
                    catalogSHA256=self.catalog_hash,
                    **coverage,
                ),
            )

        def bound(data):
            require(
                not ("binding" in data or "baseline" in data), "epfEmbeddedBaseline"
            )
            return data | dict(binding=binding, baseline=self.catalog)

        def compare(config, digest, read_rows):
            nonlocal register
            comparison, register = reconcile(
                config, digest, read_rows, calculate=calculate
            )
            return comparison, register

        spec = parts["epf"]
        resumed = self.args.packet.is_dir()
        require(resumed == bool(self.args.reference), "epfReferenceRequired")
        if resumed:
            args = argparse.Namespace(
                folder=self.args.packet,
                run=spec["run"],
                page_size=spec["pageSize"],
                reference=self.args.reference,
                pin=spec["referenceSHA256"],
            )
            result = zup_resume.report(
                args, inputs=(self.catalog, config), compare=compare
            )
            require(result["status"] != "coverageMismatch", "epfCoverageMismatch")
            require(
                result["coverageMatched"] and "comparison" in result, "epfIncomplete"
            )
            trace = bind(
                "LeanPayrollKZ.EPF/3",
                result["sourceSHA256"],
                referenceSHA256=result["referenceSHA256"],
                coverageMatched=result["coverageMatched"],
            )
            trace.update(
                rowCount=result["rowCount"],
                referenceSHA256=result["referenceSHA256"],
                duplicateParts=result["duplicateParts"],
                run=args.run,
            )
            payroll = result["comparison"]
        elif self.args.packet.suffix.lower() == ".jsonl":
            with self.args.packet.open("rb") as stream:
                first = stream.readline()
                header = bound(decode(first))
                fmt = header["format"]
                result = stream_report(stream, header, first, config, compare=compare)
            require("comparison" in result, "epfNotExtracted")
            payroll = result["comparison"]
            trace = bind(fmt, result["sourceSHA256"])
            trace.update(rowCount=result["rowCount"], pages=result["pages"])
        else:
            raw = self.args.packet.read_bytes()
            data = bound(decode(raw))
            trace = bind(data["format"], sha256(raw).hexdigest())
            result = inspect_packet(data)
            require(result["status"] == "extracted", "epfNotExtracted")
            payroll, register = convert(config, snapshot(data), calculate=calculate)
            trace["rowCount"] = sum(s["count"] for s in result["sources"])
        if "controls" in spec:
            trace["controls"] = spec["controls"]
        return payroll, register, trace

    @staticmethod
    def carry(prior, parts, scope, evidence, payroll, trace):
        pay = parts["payments"]

        def history(date):
            def fingerprint(rows):
                normalized = sorted(zup_resume.canonical(row) for row in rows)
                return sha256(b"\n".join(normalized)).hexdigest()

            last = f"{date // 10000}-{date // 100 % 100:02}"
            return dict(
                payroll=fingerprint(
                    {k: row.get(k) for k in (*KEYS, *CORE)}
                    for row in contract_rows(payroll["rows"])
                    if row["period"] <= last
                ),
                opening=fingerprint(pay["opening"]),
                events=fingerprint(x for x in pay["events"] if x["date"] <= date),
                corrections=fingerprint(
                    x for x in pay["corrections"] if x["date"] <= date
                ),
            )

        trace["history"] = history(scope["asOf"])
        trace["organizationRefSHA256"] = sha256(
            parts["config"]["organizationRef"].encode()
        ).hexdigest()
        if prior is None:
            return dict(status="noEvidence")
        report, old, _ = prior
        prev = report["epf"]
        require(
            old["base"] == scope["base"]
            and old["organization"] == scope["organization"]
            and report["evidence"] == evidence
            and prev["organizationRefSHA256"] == trace["organizationRefSHA256"],
            "wrongPriorScope",
        )
        if trace["start"] != prev["start"]:
            return rollover(prior, scope, parts, evidence)
        return rule(
            "epfChainHistory",
            dict(previous=prev, current=trace, history=history(old["asOf"])),
        ) | dict(prior=report["manifestSHA256"], priorStatus=report["status"])


def series(args):
    raw = args.manifest.read_bytes()
    require(sha256(raw).hexdigest() == args.pin, "changedManifest")
    entries = decode(raw)["quarters"]
    require(isinstance(entries, list) and 1 <= len(entries) <= 8, "epfSeriesLength")
    root = args.manifest.parent.resolve()

    def local(name):
        path = (root / name).resolve()
        require(
            not Path(name).is_absolute() and path.is_relative_to(root), "unsafeArtifact"
        )
        return path

    prior = None
    reports = []
    for entry in entries:
        require(
            {"manifest", "pin", "catalog", "packet"}
            <= entry.keys()
            <= {"manifest", "pin", "catalog", "packet", "reference"},
            "epfSeriesEntry",
        )
        paths = argparse.Namespace(
            catalog=local(entry["catalog"]),
            packet=local(entry["packet"]),
            reference=local(entry["reference"]) if "reference" in entry else None,
        )
        require(
            isinstance(entry["pin"], str) and len(entry["pin"]) == 64, "changedManifest"
        )
        prior = audit(local(entry["manifest"]), entry["pin"], prior, epf=Export(paths))
        reports.append(prior[0])
    summary = rule(
        "epfChainSeries",
        dict(
            quarters=[
                {
                    k: q[k]
                    for k in ("epf", "months", "status", "numericMatch", "endToEnd")
                }
                for q in reports
            ]
        ),
    )
    return summary | dict(quarters=reports, seriesSHA256=args.pin)


def main():
    p = argparse.ArgumentParser(description=__doc__)
    p.add_argument("manifest", type=Path)
    p.add_argument("--pin", required=True)
    p.add_argument("--series", action="store_true")
    p.add_argument("--catalog", type=Path)
    p.add_argument("--packet", type=Path)
    p.add_argument("--reference", type=Path)
    args = p.parse_args()
    try:
        if args.series:
            require(
                not (args.catalog or args.packet or args.reference), "epfSeriesOptions"
            )
            report = series(args)
        else:
            require(args.catalog and args.packet, "epfInputs")
            report, _, _ = audit(args.manifest, args.pin, epf=Export(args))
        print(encode(report))
        return 0 if report["endToEnd"] else 1
    except (
        ValueError,
        TypeError,
        KeyError,
        AttributeError,
        IndexError,
        OSError,
        OverflowError,
        sqlite3.Error,
        ParseError,
        InvalidOperation,
        SubprocessError,
    ) as exc:
        code = str(exc)
        if not isinstance(exc, ValueError) or not code.isascii() or not code.isalnum():
            code = "invalidEpfBundle"
        print(json.dumps(dict(error=code, endToEnd=False, filingVerified=False)))
        return 2


if __name__ == "__main__":
    sys.exit(main())
