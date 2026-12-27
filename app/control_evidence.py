"""Document-based checks. Never infer a legal basis from a payroll total."""

import json
import subprocess
from lean_bridge import rule as evaluate
from datetime import date

from report import BINARY
from zup import MINUTES, identifier


def number(n):
    if type(n) is not int or n < 0:
        raise ValueError("number")
    return n


def day(n):
    if type(n) is not int or not 20230101 <= n <= 20271231:
        raise ValueError("date")
    return date(n // 10000, n // 100 % 100, n % 100)


def labour(entry, fact, row, flag, compare, shift_ends):
    ym = entry["month"]
    if "work" in entry:
        q = entry["work"]
        norms = json.loads(
            subprocess.check_output(
                [BINARY],
                input=json.dumps(dict(q, month=ym, mode="controlNorms")).encode(),
            )
        )
        if "error" in norms:
            flag("invalidNorms", "V001")
        else:
            work = fact.get("work", {})
            for field, key, rule in [
                ("base", "minimum", "KZ12"),
                ("overtimePay", "overtimePay", "KZ13"),
                ("nightPay", "nightPay", "KZ14"),
                ("specialPay", "specialPay", "KZ14"),
            ]:
                expected = norms[key]
                if expected and (
                    work.get(field) is None or number(work[field]) < expected
                ):
                    compare(flag, field, expected, work.get(field), rule)
            if norms["due"]:
                compare(
                    flag,
                    "compensation",
                    number(entry["compensation"]),
                    work.get("compensation"),
                    "KZ17",
                )
                paid = work.get("paidOn")
                if not paid or day(paid) > day(norms["due"]):
                    flag(
                        "lateExit",
                        "KZ17",
                        field="paidOn",
                        expected=norms["due"],
                        actual=paid,
                    )
    elif "work" in fact:
        flag("missingNorms", "V001")
    if "intervals" in entry or "intervals" in fact:
        if "intervals" not in entry or "intervals" not in fact:
            flag("missingIntervals", "KZ23")
        else:
            spans = []
            for side, source in (("plan", entry), ("actual", fact)):
                key = (entry["organization"], entry["person"], entry["contract"], side)
                result = evaluate(
                    "controlSpans",
                    dict(
                        month=ym,
                        intervals=source["intervals"],
                        prior=shift_ends.get(key, 0),
                    ),
                )
                spans.append(result)
                if result["outside"]:
                    flag("outsidePeriod", "KZ23", field=side)
                elif result["merged"]:
                    if result["overlap"]:
                        flag(
                            "crossMonthDuplicate",
                            "KZ23",
                            field=side,
                            actual=result["overlap"],
                        )
                    shift_ends[key] = result["through"]
            planned, actual = spans
            if planned["duplicate"]:
                flag("invalidRoster", "KZ23")
            if actual["duplicate"]:
                compare(flag, "duplicateMinutes", 0, actual["duplicate"], "KZ23")
            compare(flag, "intervals", planned["merged"], actual["merged"], "KZ23")
    for field in [*MINUTES, "overtimePremium", "tripMinutes", "tripBasePay"]:
        if field in row:
            rule = (
                "KZ14"
                if field in ("night", "overlap", "special", "holiday")
                else "KZ13"
                if "overtime" in field
                else "KZ23"
            )
            compare(flag, field, row[field], fact.get("time", {}).get(field), rule)
    if "average" in entry:
        avg = entry["average"]
        if not 1 <= number(avg["months"]) <= 12 or not number(avg["rate"]):
            flag("averageReview", "KZ15")
        for field, value in avg.items():
            compare(
                flag,
                "average." + field,
                value,
                fact.get("average", {}).get(field),
                "KZ15",
            )
    elif "average" in fact:
        flag("missingAverage", "KZ15")
    if "collection" in entry:
        c = entry["collection"]
        values = [
            (identifier(i), number(n)) for i, n in fact.get("deductions", [])
        ]
        totals = evaluate(
            "writCap",
            dict(
                base=number(c["base"]),
                capBP=number(c["capBP"]),
                documents=c["documents"],
                deductions=values,
            ),
        )
        if not totals["matched"]:
            flag("writEvidence", "KZ18")
        if totals["total"] > totals["maximum"]:
            compare(flag, "deductions", totals["maximum"], totals["total"], "KZ18")
    elif fact.get("deductions") or row.get("collection"):
        flag("missingWritBasis", "KZ18")


def evidence(entry, fact, row, flag, compare, seen):
    for p in entry.get("proofs", []):
        for key in ("document", "kind", "payment"):
            identifier(p[key])
    effects = []
    for e in fact.get("effects", []):
        identifier(e["id"])
        reason = e.get("reason")
        text = reason if isinstance(reason, str) else ""
        effects.append(
            dict(
                e,
                reason="".join(c for c in text if c.isprintable() and not c.isspace()),
            )
        )
    changes = []
    for change in entry.get("changes", []):
        identifier(change["id"])
        if "deferUntil" in change:
            change = dict(
                change, deferUntil=date.fromisoformat(change["deferUntil"]).isoformat()
            )
        changes.append(change)
    for src in (entry, fact):
        for x in src.get("accumulators", []):
            identifier(x["payment"])
    scope = entry["organization"], entry["person"], entry["contract"]
    prior = [k[-1] for k in seen if k[:3] == scope]
    report = evaluate(
        "evidenceCheck",
        dict(
            entry=dict(entry, changes=changes),
            fact=dict(fact, effects=effects),
            row=row,
            seen=prior,
        ),
    )
    for issue in report:
        for key in ("reason", "basis"):
            if key in issue:
                identifier(issue[key])
        flag(**issue)
    seen.update((*scope, v["date"]) for v in fact.get("leave", []))
