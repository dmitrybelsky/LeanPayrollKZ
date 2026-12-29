"""Round-trip layout for selected cells of the submitted declarations."""

import csv
import io
import re
from hashlib import sha256
from decimal import Decimal
from collections import defaultdict

from cash import require
from zup import control_text, identifier

FIELDS = "quarter line person category slot".split()
HEADER = "organization quarter edition revision line person category slot kzt".split()


def cells(form):
    q = form["quarter"]
    out = {}
    for code, nums in form["lines"].items():
        if isinstance(nums, list):
            for slot, n in zip(("I", "II", "III", "IV"), nums, strict=True):
                out[q, code, "", "", slot] = n
        else:
            out[q, code, "", "", "IV"] = nums
    for r in form["persons"]:
        for slot, n in r["columns"].items():
            out[q, r["form"], r["person"], r["category"], slot] = n
    return out


def compare(expected, actual):
    return [
        dict(
            zip(FIELDS, key),
            calculated=expected.get(key),
            declared=actual.get(key),
            delta=expected[key] - actual[key]
            if key in expected and key in actual
            else None,
        )
        for key in sorted(expected.keys() | actual.keys())
        if expected.get(key) != actual.get(key)
    ]


def template(report):
    require(report["forms"], "missingQuarter")
    stream = io.StringIO(newline="")
    writer = csv.writer(stream, delimiter=";")
    writer.writerow(HEADER)
    for f in report["forms"]:
        for (q, *tail), n in sorted(cells(f).items()):
            writer.writerow([report["organization"], q, f["edition"], 0, *tail, n])
    return stream.getvalue()


def reconcile(report, path, pin=None):
    raw = path.read_bytes()
    digest = sha256(raw).hexdigest()
    require(pin is None or pin == digest, "changedFnoControl")
    report.update(controlSHA256=digest, controlPinned=pin is not None)
    require(report["forms"], "missingQuarter")
    expected = {k: v for f in report["forms"] for k, v in cells(f).items()}
    editions = {f["quarter"]: f["edition"] for f in report["forms"]}
    text = control_text(
        path,
        {"organization": "Организация", "quarter": "Месяц", "line": "Договор"},
        raw=raw,
    )
    reader = csv.reader(io.StringIO(text, newline=""), delimiter=";", strict=True)
    require(next(reader, []) == HEADER, "invalidControlHeader")
    actual = {}
    changes = []
    seen = set()
    revisions = defaultdict(set)
    for n, row in enumerate(reader, 2):
        require(len(row) == len(HEADER), f"invalidWidth row {n}")
        org, q, edition, rev, line, person, category, slot, value = row
        require(
            org == report["organization"] and editions.get(q) == edition,
            f"wrongScope row {n}",
        )
        exact = line == ("200.00.014" if q[:4] < "2026" else "200.00.015") or (
            line == "200.06" and slot in tuple("FGHIJKLM")
        )
        pattern = r"[+-]?[0-9]{1,18}" + (r"(?:[.][0-9]{1,2})?" if exact else "")
        require(
            re.fullmatch(r"0|[1-9][0-9]{0,4}", rev) and re.fullmatch(pattern, value),
            f"invalidControl row {n}",
        )
        categories = {
            "200.02": ("1", "2", "1050"),
            "200.05": ("1", "2"),
            "200.06": ("EP",),
        }
        if line in categories:
            require(person and category in categories[line], f"invalidCategory row {n}")
        else:
            require(not person and not category, f"invalidCategory row {n}")
        if person:
            identifier(person)
            identifier(category)
        key = q, identifier(line), person, category, identifier(slot)
        require((key, rev) not in seen, f"duplicateCell row {n}")
        seen.add((key, rev))
        revisions[q].add(int(rev))
        amount = Decimal(value) if exact else int(value)
        if rev == "0":
            actual[key] = amount
        else:
            changes.append((int(rev), key, amount))
    require(
        all(min(s) == 0 and len(s) == max(s) + 1 for s in revisions.values()),
        "revisionGap",
    )
    negative = {key[0] for key, value in actual.items() if value < 0}
    audit = []
    for rev, key, amount in sorted(changes, key=lambda x: (x[1][0], x[0], x[1])):
        require(key in actual, "missingOriginal")
        before = actual[key]
        actual[key] += amount
        if actual[key] < 0:
            negative.add(key[0])
        audit.append(
            dict(
                zip(FIELDS, key),
                revision=rev,
                before=before,
                delta=amount,
                after=actual[key],
            )
        )
    differences = compare(expected, actual)
    blocked = {x["quarter"] for x in differences if x["delta"] is None}
    restricted = report.get("advancePlan", {}).get("restrictedQuarters", [])
    blocked.update(x["quarter"] for x in differences if x["quarter"] in restricted)
    if negative:
        report["warnings"].append("negativeRevisionReview")
        report["status"] = "review"
        blocked.update(negative)
    if {"missingAllocation", "incompleteCorrectionHistory"} & set(report["warnings"]):
        blocked.update(editions)
    for f in report["forms"]:
        if set(f["warnings"]) & {"splitPaymentReview", "openingIncomeReview", "cashAllocationReview"}:
            blocked.add(f["quarter"])
    report.update(
        blockedQuarters=sorted(blocked),
        differences=differences,
        filingVerified=False,
        revisionAudit=audit,
        additionalDraft=[
            dict(
                x,
                revision=max(revisions[x["quarter"]]) + 1,
                edition=editions[x["quarter"]],
            )
            for x in differences
            if x["quarter"] not in blocked
        ],
        controls=len(actual),
        revisions={q: max(s) for q, s in revisions.items()},
    )
    if differences:
        report["status"] = "different"
    elif not report["warnings"]:
        report["status"] = "matched"


def additional(report):
    """Draft additive differences against the effective return, never a filing."""
    require(not report["blockedQuarters"], "incompleteControl")
    stream = io.StringIO(newline="")
    writer = csv.writer(stream, delimiter=";")
    writer.writerow(HEADER)
    for x in report["additionalDraft"]:
        writer.writerow(
            [
                report["organization"],
                x["quarter"],
                x["edition"],
                x["revision"],
                x["line"],
                x["person"],
                x["category"],
                x["slot"],
                x["delta"],
            ]
        )
    return stream.getvalue()
