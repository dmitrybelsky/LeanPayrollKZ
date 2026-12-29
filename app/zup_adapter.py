"""Read-only 1C ZUP KZ bridge. Documents feed Lean. Registers only control it."""

import argparse
import hashlib
import json
import subprocess
import re
import sys
from collections import defaultdict
from datetime import datetime
from pathlib import Path

from odata import ImportFault, Publication, envelope
from register import contract_rows, payroll, summary
from report import unique
from zup import MONEY, compare_rows, identifier, number


def flag(row, key):
    if type(row[key]) is not bool:
        raise ImportFault("invalidFlag")
    return row[key]


def source_key(value):
    if type(value) is int and value >= 0:
        return str(value)
    return identifier(value)


def lines(source, headers, audit):
    seen = set()
    doc = source["entity"].startswith("Document_")
    audit.update(records=len(headers), sourceLines=0, accepted=0, inactive=0, outside=0)

    for header in headers:
        keys = ["Ref_Key"] if doc else source["order"]
        key = tuple(source_key(header[k]) for k in keys)
        if not key or key in seen:
            raise ImportFault("duplicateSourceKey")
        seen.add(key)
        parts = header[source["table"]] if "table" in source else [{}]
        if not isinstance(parts, list):
            raise ImportFault("invalidTable")
        audit["sourceLines"] += len(parts)
        if doc and (not flag(header, "Posted") or flag(header, "DeletionMark")):
            audit["inactive"] += 1
            continue
        numbers = set()
        for part in parts:
            if "table" in source:
                num = source_key(part["LineNumber"])
                if num in numbers:
                    raise ImportFault("duplicateSourceKey")
                numbers.add(num)
                if any(part[k] != header[k] for k in header.keys() & part.keys()):
                    raise ImportFault("ambiguousLine")
            row = {**header, **part}
            if not doc and not flag(row, "Active"):
                audit["inactive"] += 1
                continue
            fields = source["fields"]
            date = datetime.fromisoformat(row[fields["month"]])
            yield row, date.year * 100 + date.month


def validate(config):
    start, stop = config["start"], config["stop"]
    if (
        not all(
            type(m) is int and 202301 <= m <= 202712 and 1 <= m % 100 <= 12
            for m in (start, stop)
        )
        or start > stop
    ):
        raise ImportFault("invalidRange")
    identifier(config["organizationRef"])
    names, metrics = set(), set()
    for spec in config["sources"]:
        entity = spec["entity"]
        if (
            not re.fullmatch(
                r"(Document|AccumulationRegister|CalculationRegister|InformationRegister)_\w+",
                entity,
            )
            or entity in names
            or not isinstance(spec["order"], list)
            or not spec["order"]
            or not all(re.fullmatch(r"\w+", k) for k in spec["order"])
        ):
            raise ImportFault("invalidSource")
        names.add(entity)
        if spec.get("scope", "header") not in {"header", "lines"}:
            raise ImportFault("invalidScope")
        for count in ("expectedRows", "expectedLines"):
            if count in spec and (type(spec[count]) is not int or spec[count] < 0):
                raise ImportFault("invalidCount")
        if entity.startswith("Document_"):
            if (
                "metrics" in spec
                or "amount" not in spec["fields"]
                or "Ref_Key" not in spec["order"]
            ):
                raise ImportFault("invalidDocument")
        else:
            mapped = spec["metrics"]
            if not mapped or set(mapped) - MONEY.keys() or metrics.intersection(mapped):
                raise ImportFault("invalidMetrics")
            metrics.update(mapped)
    if not metrics or not any(n.startswith("Document_") for n in names):
        raise ImportFault("missingSource")


def attach(employees, gross, organization):
    by_month = defaultdict(list)
    for key in gross:
        by_month[key[2], key[4]].append(key)
    for emp in employees:
        if "source" in emp["ledger"]:
            raise ImportFault("mixedInput")
        for month in emp["ledger"]["months"]:
            if month.keys() & {
                "gross",
                "contracts",
                "services",
                "expenses",
                "earnings",
                "targetNet",
                "familyClaim",
            }:
                raise ImportFault("mixedInput")
            ym = month["month"]
            assignment = month.get("assignment", emp)
            primary = (
                organization,
                assignment["department"],
                emp["person"],
                assignment["contract"],
                f"{ym // 100}-{ym % 100:02}",
            )
            if primary not in gross:
                raise ImportFault("missingAccrual")
            keys = sorted(by_month[primary[2], primary[4]])
            if any(gross[k] < 0 for k in keys):
                raise ImportFault("negativeAccrual")
            if "transfers" in month:
                # Intervals come from HR evidence. Amounts always come from posted documents.
                intervals = month.pop("transfers")
                if not isinstance(intervals, list) or len(intervals) != len(keys):
                    raise ImportFault("transferCoverage")
                keyed = {}
                for part in intervals:
                    if set(part) != {"contract", "department", "start", "stop"}:
                        raise ImportFault("transferFields")
                    k = (
                        organization,
                        part["department"],
                        emp["person"],
                        part["contract"],
                        primary[4],
                    )
                    if k not in keys or k in keyed:
                        raise ImportFault("transferCoverage")
                    keyed[k] = part
                month["contracts"] = [dict(keyed[k], gross=gross.pop(k)) for k in keys]
            elif len(keys) == 1:
                month["gross"] = gross.pop(primary)
            else:
                month["contracts"] = [
                    dict(contract=k[3], department=k[1], gross=gross.pop(k))
                    for k in keys
                ]
    if gross:
        raise ImportFault("unmappedAccrual")


def fingerprint(config, data):
    digest = hashlib.sha256()
    for chunk in json.JSONEncoder(
        sort_keys=True, separators=(",", ":"), allow_nan=False
    ).iterencode(data):
        digest.update(chunk.encode())
    fingerprint = digest.hexdigest()
    if "expectedSHA256" in config and config["expectedSHA256"] != fingerprint:
        raise ImportFault("snapshotChanged")
    return fingerprint


def convert(config, snapshot, *, calculate=payroll, observe=None):
    def read_rows(source, audit):
        entity = source["entity"]
        data = snapshot[entity]
        headers, nxt, counts = envelope(data)
        if nxt:
            raise ImportFault("incompleteSnapshot")
        if any(c != len(headers) for c in counts) or len(headers) != source.get(
            "expectedRows", len(headers)
        ):
            raise ImportFault("sourceCountMismatch")
        return lines(source, headers, audit)

    return reconcile(config, fingerprint(config, snapshot), read_rows, calculate=calculate, observe=observe)


def reconcile(config, digest, read_rows, *, calculate=payroll, observe=None):
    """Use the same payroll comparison for OData snapshots and verified EPF streams."""
    organization = identifier(config["organization"])
    employees = config["employees"]
    refs = {}
    assignments = set()
    for emp in employees:
        for ref, assignment in emp.pop("refs").items():
            key = (
                organization,
                identifier(assignment["department"]),
                identifier(emp["person"]),
                identifier(assignment["contract"]),
            )
            if identifier(ref) in refs or key in assignments:
                raise ImportFault("duplicateAssignment")
            refs[ref] = key
            assignments.add(key)
    gross = defaultdict(int)
    control = defaultdict(dict)
    fields = set()
    audit = {}
    for source in config["sources"]:
        entity = source["entity"]
        mapping = source["fields"]
        audit[entity] = {}
        fields.update(source.get("metrics", {}))
        for row, ym in read_rows(source, audit[entity]):
            if (
                row[mapping["org"]] != config["organizationRef"]
                or not config["start"] <= ym <= config["stop"]
            ):
                audit[entity]["outside"] += 1
                continue
            audit[entity]["accepted"] += 1
            if row[mapping["employee"]] not in refs:
                raise ImportFault("unmappedEmployee")
            key = refs[row[mapping["employee"]]] + (f"{ym // 100}-{ym % 100:02}",)
            sign = 1
            if "RecordType" in row or "signs" in source:
                sign = source.get("signs", {}).get(row.get("RecordType"))
                if type(sign) is not int or sign not in (-1, 1):
                    raise ImportFault("invalidDirection")
            if entity.startswith("Document_"):
                gross[key] += sign * number(str(row[mapping["amount"]]), False)
            else:
                for metric, field in source["metrics"].items():
                    value = sign * number(str(row[field]), False)
                    if observe is not None:
                        observe(key, row, metric, value)
                    control[key][metric] = control[key].get(metric, 0) + value
        if audit[entity]["sourceLines"] != source.get(
            "expectedLines", audit[entity]["sourceLines"]
        ):
            raise ImportFault("sourceLineMismatch")
    attach(employees, gross, organization)
    org = dict(organization=organization, employees=employees)
    rows = calculate(org)
    result = summary(rows)
    result.update(sourceSHA256=digest, sourcePinned="expectedSHA256" in config)
    result.update(
        compare_rows(
            list(contract_rows(rows)), control, [k for k in MONEY if k in fields]
        )
    )
    result.update(
        audit=audit,
        snapshot=identifier(config["snapshot"]),
        release=identifier(config["release"]),
    )
    required = config.get("requiredMetrics", [])
    if not isinstance(required, list) or set(required) - MONEY.keys():
        raise ImportFault("invalidMetrics")
    if set(required) - fields and result["status"] == "matched":
        result["status"] = "partial"
    if result["status"] != "different" and any(r["warnings"] for r in rows):
        result["status"] = "review"
    return result, org


def main():
    parser = argparse.ArgumentParser()
    mode = parser.add_mutually_exclusive_group(required=True)
    mode.add_argument("--snapshot", type=Path)
    mode.add_argument("--live", action="store_true")
    parser.add_argument("--discover", action="store_true")
    parser.add_argument("--register", action="store_true")
    args = parser.parse_args()
    try:
        if args.discover:
            if not args.live or args.register:
                raise ImportFault("invalidMode")
            print(
                json.dumps({"entities": Publication().discover()}, ensure_ascii=False)
            )
            return 0
        config = json.load(sys.stdin, object_pairs_hook=unique)
        validate(config)
        data = (
            Publication().snapshot(config)
            if args.live
            else json.loads(
                args.snapshot.read_text(encoding="utf-8-sig"),
                parse_float=str,
                object_pairs_hook=unique,
            )
        )
        result, org = convert(config, data)
        if args.live and not result["sourcePinned"]:
            result["snapshotReview"] = True
            if result["status"] == "matched":
                result["status"] = "review"
    except subprocess.SubprocessError:
        print(json.dumps({"error": "engineFailure"}))
        return 2
    except ImportFault as exc:
        print(json.dumps({"error": str(exc)}))
        return 2
    except (KeyError, TypeError, ValueError, OSError, AttributeError, OverflowError):
        print(json.dumps({"error": "invalidImport"}))
        return 2
    print(json.dumps(org if args.register else result, ensure_ascii=False))
    return int(result["status"] != "matched")


if __name__ == "__main__":
    sys.exit(main())
