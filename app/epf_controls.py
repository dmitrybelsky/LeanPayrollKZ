"""Prepare an EPF/4 job or turn a pinned read-only export into P105 files."""

import argparse
import base64
import json
import sys
from hashlib import sha256
from decimal import InvalidOperation
from pathlib import Path
from subprocess import SubprocessError
from tempfile import TemporaryDirectory
from uuid import UUID
from xml.etree.ElementTree import ParseError

from chain200 import load, require, BundleError, SECTIONS
from isna import read, validate
from lean_bridge import rule
from replay import decode
from sono_wire import read_xml
from zup_resume import canonical


def digest(raw):
    return sha256(raw).hexdigest()


def task(profile, pin):
    c = profile["config"]
    return rule(
        "epfControlsTask",
        dict(
            profileSHA256=pin,
            organization=c["organizationRef"],
            release=c["release"],
            snapshot=c["snapshot"],
            start=c["start"],
            stop=c["stop"],
            asOf=profile["asOf"],
            liquidation=profile.get("liquidation", False),
            register=profile.get("register", ""),
            reportRef=profile.get("reportRef", ""),
        ),
    )


def unpack(path, pin, job):
    h = sha256()
    rows = []
    end = None
    with path.open("rb") as stream:
        for i, line in enumerate(stream):
            h.update(line)
            item = decode(line)
            require(isinstance(item, dict) and end is None, "epfControlFrame")
            if i == 0:
                header = item
                require(
                    header["format"] == "LeanPayrollKZ.EPF/4"
                    and header["mode"] == "begin"
                    and canonical(header["task"]) == canonical(job),
                    "epfControlScope",
                )
                for k in ("run", "reader"):
                    require(UUID(header[k]).int != 0, "epfControlReader")
            elif item.get("mode") == "end":
                end = item
            else:
                require("role" in item and "mode" not in item, "epfControlFrame")
                rows.append(item)
    require(h.hexdigest() == pin, "epfControlPin")
    require(
        end is not None and end["run"] == header["run"] and end["count"] == len(rows),
        "epfControlEnd",
    )
    sources = end["sources"]
    require(
        isinstance(sources, list) and all(isinstance(x, dict) for x in sources),
        "epfControlFrame",
    )
    return header, rows, sources


def fingerprint(rows, sources):
    return digest(
        b"\n".join(sorted(map(canonical, rows)))
        + b"\n"
        + canonical(sorted(sources, key=canonical))
    )


def declaration(rows, job, org):
    reports = [r for r in rows if r["role"] == "form"]
    require(len(reports) == 1, "epfReportSelection")
    selected = reports[0]
    require(
        UUID(selected["ref"]).int
        and (not job["reportRef"] or job["reportRef"] == selected["ref"]),
        "epfReportRef",
    )
    raw = base64.b64decode(selected["body"], validate=True)
    require(raw and len(raw) <= 128 * 1024 * 1024, "epfReportSize")
    if job["stop"] // 100 == 2025:
        doc = read_xml(raw)
        fields = doc["forms"]["00"][0]["fields"]
        require(
            fields["iin"] == org and doc["quarter"] == job["quarter"], "epfReportScope"
        )
        present = ["200." + key for key in doc["forms"]]
        ext = "xml"
    else:
        doc = read(raw)
        validate(doc)
        require(
            doc["taxpayerCode"] == org
            and doc["periodType"] == "QUARTER"
            and f"{doc['fnoYear']}-Q{doc['periodValue']}" == job["quarter"],
            "epfReportScope",
        )
        content = doc["fnoContent"]
        require(
            content["type"] == "fno200" and content["calculatedIndicators"],
            "epfReportType",
        )
        present = ["200.00"] + [
            f"200.{n:02}" for n in range(1, 7) if content.get(f"application_{n:02}")
        ]
        ext = "json"
    return raw, ext, sorted(present)


def save(folder, profile, job, parts, raw, ext):
    c = profile["config"]
    scope = dict(
        base=profile["base"],
        organization=c["organization"],
        snapshot=c["snapshot"],
        release=c["release"],
        quarter=job["quarter"],
        asOf=job["asOf"],
    )
    manifest = dict(product="ZUP-KZ-3.1", evidence=profile["evidence"], files={})
    if "gphStatus" in profile:
        manifest["gphStatus"] = profile["gphStatus"]
    require(not folder.exists() and not folder.is_symlink(), "epfOutputExists")
    with TemporaryDirectory(dir=folder.parent) as temp:
        stage = Path(temp) / "bundle"
        stage.mkdir(mode=0o700)
        for k, x in parts.items():
            content = raw if k == "declaration" else canonical(x)
            name = k + "." + (ext if k == "declaration" else "json")
            (stage / name).write_bytes(content)
            manifest["files"][k] = dict(scope=scope, file=name, sha256=digest(content))
        data = canonical(manifest)
        path = stage / "manifest.json"
        path.write_bytes(data)
        load(path, digest(data), epf=True)
        stage.rename(folder)
    return digest(data)


def collect(args, profile, job):
    header, rows, sources = unpack(args.packet, args.pin, job)
    args.blocked = [
        dict(role=s["role"], status=s["status"])
        for s in sources
        if s.get("role") in ("form", "opening", "closing", "ledger", "bank")
        and s.get("status")
        in (
            "unsupported",
            "denied",
            "missing",
            "ambiguous",
            "queryOrAccess",
            "invalidRow",
            "reportRefRequired",
            "unsupportedStorage",
        )
    ]
    require(bool(args.control) == bool(args.control_pin), "epfReferencePin")
    if args.control:
        peer, other, proof = unpack(args.control, args.control_pin, job)
        require(
            all(UUID(header[k]) != UUID(peer[k]) for k in ("run", "reader")),
            "epfSelfControl",
        )
        require(
            fingerprint(rows, sources) == fingerprint(other, proof),
            "epfCoverageMismatch",
        )
    config = profile["config"]
    result = rule(
        "epfControls",
        dict(
            task=job,
            sources=sources,
            rows=[{k: v for k, v in row.items() if k != "body"} for row in rows],
            employees=[
                dict(person=e["person"], refs=e["refs"]) for e in config["employees"]
            ],
            corrections=profile.get("corrections", []),
        ),
    )
    raw, ext, sections = declaration(rows, job, config["organization"])
    missing = [k for k in SECTIONS if k not in sections]
    provenance = dict(
        format=header["format"],
        sha256=args.pin,
        run=header["run"],
        referenceSHA256=args.control_pin,
        sections=sections,
        issues=result["issues"],
        sources=sources,
    )
    parts = dict(
        config=config,
        epf=profile["epf"] | dict(controls=provenance),
        payments=result["payments"],
        balances=result["balances"],
        declaration=None,
    )
    for k in ("allocations", "applicability", "singleRegister"):
        if k in profile:
            parts[k] = profile[k]
    pin = save(args.out, profile, job, parts, raw, ext)
    return dict(
        status="exported",
        manifestSHA256=pin,
        sections=sections,
        missingSections=missing,
        movements=len(parts["balances"]["movements"]),
        events=len(parts["payments"]["events"]),
        issues=result["issues"],
        coverageMatched=bool(args.control),
        filingVerified=False,
    )


def main():
    p = argparse.ArgumentParser(description=__doc__)
    p.add_argument("profile", type=Path)
    p.add_argument("--task", action="store_true")
    for k in ("packet", "control", "out"):
        p.add_argument("--" + k, type=Path)
    p.add_argument("--pin")
    p.add_argument("--control-pin")
    args = p.parse_args()
    try:
        raw = args.profile.read_bytes()
        profile = decode(raw)
        job = task(profile, digest(raw))
        if args.task:
            print(json.dumps(job, ensure_ascii=False))
            return 0
        require(args.packet and args.pin and args.out, "epfControlInputs")
        print(json.dumps(collect(args, profile, job), ensure_ascii=False))
        return 0
    except (
        InvalidOperation,
        SubprocessError,
        RecursionError,
        ValueError,
        KeyError,
        IndexError,
        TypeError,
        AttributeError,
        OverflowError,
        OSError,
        ParseError,
    ) as exc:
        msg = str(exc)
        code = (
            msg
            if (isinstance(exc, BundleError) or msg.startswith("epf"))
            and msg.isascii()
            and msg.isalnum()
            else "invalidControlExport"
        )
        failure = dict(error=code, filingVerified=False)
        if code == "epfControlAccess" and getattr(args, "blocked", None):
            failure["blocked"] = args.blocked
        print(json.dumps(failure))
        return 2


if __name__ == "__main__":
    sys.exit(main())
