"""Round-trip layout for selected cells of the submitted declarations."""

import csv
import io
import re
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
            delta=expected[key] - actual[key] if key in expected and key in actual else None,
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


def reconcile(report, path):
    require(report["forms"], "missingQuarter")
    expected = {k: v for f in report["forms"] for k, v in cells(f).items()}
    editions = {f["quarter"]: f["edition"] for f in report["forms"]}
    text = control_text(
        path, {"organization": "Организация", "quarter": "Месяц", "line": "Договор"}
    )
    reader = csv.reader(io.StringIO(text, newline=""), delimiter=";", strict=True)
    require(next(reader, []) == HEADER, "invalidControlHeader")
    actual = {}
    changes = defaultdict(int)
    seen = set()
    revisions = defaultdict(set)
    for n, row in enumerate(reader, 2):
        require(len(row) == len(HEADER), f"invalidWidth row {n}")
        org, q, edition, rev, line, person, category, slot, value = row
        require(org == report["organization"] and editions.get(q) == edition, f"wrongScope row {n}")
        require(
            re.fullmatch(r"0|[1-9][0-9]{0,4}", rev) and re.fullmatch(r"[+-]?[0-9]{1,18}", value),
            f"invalidControl row {n}",
        )
        require(bool(person) == bool(category), f"invalidCategory row {n}")
        if person:
            identifier(person)
            identifier(category)
        key = q, identifier(line), person, category, identifier(slot)
        require((key, rev) not in seen, f"duplicateCell row {n}")
        seen.add((key, rev))
        revisions[q].add(int(rev))
        if rev == "0":
            actual[key] = int(value)
        else:
            changes[key] += int(value)
    require(all(min(s) == 0 and len(s) == max(s) + 1 for s in revisions.values()), "revisionGap")
    for key, amount in changes.items():
        require(key in actual, "missingOriginal")
        actual[key] += amount
    differences = compare(expected, actual)
    report.update(
        differences=differences,
        controls=len(actual),
        revisions={q: max(s) for q, s in revisions.items()},
    )
    if differences:
        report["status"] = "different"
    elif not report["warnings"]:
        report["status"] = "matched"
