"""Check visible ZUP/ISNA notice rows. An acceptance notice is not a payroll ledger."""

import argparse
from datetime import date
import json
from pathlib import Path
import re
import sys

from cash import require
from replay import decode


def visible(doc, *, receipt=True):
    require(
        doc["form"] == "200.00" and type(doc["version"]) is int and doc["version"] > 0, "wrongForm"
    )
    require(re.fullmatch(r"202[3-7]-Q[1-4]", doc["quarter"]), "quarter")
    require(doc["kind"] in ("ADDITIONAL", "ADDITIONAL_BY_NOTIFICATION"), "expectedDelta")
    require(re.fullmatch("[0-9]{4}", doc["ogd"]) and doc["rows"], "emptyScope")
    if receipt:
        require(doc["acceptance"] == "Принят" and doc["posting"], "noticeStatus")
    year, q = int(doc["quarter"][:4]), int(doc["quarter"][-1])
    codes = {}
    for row in doc["rows"]:
        code = row["kbc"]
        require(re.fullmatch("[0-9]{6}", code) and row["ogd"] == doc["ogd"], "wrongOgdOrCode")
        require(type(row["amount"]) is int, "amount")
        due = date.fromisoformat(row["due"])
        # Index the three due months following the three payroll months. Do not
        # infer a payment date, statutory deadline or taxpayer from the notice.
        index = (due.year - year) * 12 + due.month - (3 * q - 1)
        require(0 <= index < 3 and row["due"] == due.isoformat(), "outsideDueWindow")
        group = codes.setdefault(code, dict(amounts=[None] * 3, dueDates=[None] * 3, sumVisible=0))
        require(group["amounts"][index] is None, "ambiguousDueMonth")
        group["dueDates"][index] = row["due"]
        group["amounts"][index] = row["amount"]
        group["sumVisible"] += row["amount"]
    return codes


def compare(doc, other):
    require(
        isinstance(other, dict)
        and other.get("basis") == "delta"
        and isinstance(doc.get("adjustment"), str)
        and doc["adjustment"].strip()
        and isinstance(doc.get("subject"), str)
        and doc["subject"].strip()
        and all(
            doc[k] == other.get(k)
            for k in ("subject", "adjustment", "form", "version", "quarter", "kind", "ogd")
        ),
        "wrongDeltaScope",
    )
    visible(other, receipt=False)

    def amounts(data):
        return {(r["kbc"], r["due"]): r["amount"] for r in data["rows"]}

    seen, expected = amounts(doc), amounts(other)
    common = seen.keys() & expected.keys()
    gaps = seen.keys() ^ expected.keys()
    diffs = [
        dict(kbc=k[0], due=k[1], delta=seen[k] - expected[k])
        for k in sorted(common)
        if seen[k] != expected[k]
    ]
    return dict(
        comparison="different" if diffs else "incomplete" if gaps else "matchedVisibleOnly",
        matched=len(common) - len(diffs),
        different=len(diffs),
        unverified=len(gaps),
        differences=diffs,
        missing=[
            dict(kbc=k[0], due=k[1], side="receipt" if k not in seen else "deltas")
            for k in sorted(gaps)
        ],
    )


def main():
    parser = argparse.ArgumentParser()
    parser.add_argument("--deltas", type=Path)
    args = parser.parse_args()
    try:
        doc = decode(sys.stdin.buffer.read())
        codes = visible(doc)
        report = dict(
            status="partialEvidence",
            payrollVerified=False,
            codes=codes,
            quarter=doc["quarter"],
            kind=doc["kind"],
            version=doc["version"],
            posting=doc["posting"],
        )
        if args.deltas:
            report.update(compare(doc, decode(args.deltas.read_bytes())))
        print(json.dumps(report, ensure_ascii=False))
        return 3 if report.get("different") else 1
    except (ValueError, KeyError, TypeError, OSError) as exc:
        print(json.dumps(dict(error=str(exc), payrollVerified=False)))
        return 2


if __name__ == "__main__":
    sys.exit(main())
