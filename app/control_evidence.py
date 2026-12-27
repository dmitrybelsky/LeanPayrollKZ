"""Document-based checks. Never infer a legal basis from a payroll total."""

import json
import subprocess
from calendar import monthrange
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


def spans(lines, ym):
    # Normalize across midnight. Intervals are half open, net of breaks.
    first = day(ym * 100 + 1)
    boundary = (first.toordinal() + monthrange(first.year, first.month)[1]) * 1440
    following = date.fromordinal(boundary // 1440)
    next_day = following.year * 10000 + following.month * 100 + 1
    points = []
    for d, start, stop in lines:
        # The midnight tail may be on the first day beyond the engine horizon.
        origin = (
            boundary if type(d) is int and d == next_day else day(d).toordinal() * 1440
        )
        if not number(start) < 1440 or not start < number(stop) <= start + 1440:
            raise ValueError("shift")
        points.append((origin + start, origin + stop))
    merged = []
    duplicated = 0
    outside = False
    tail_limit = boundary
    for a, b in sorted(points):
        if a < first.toordinal() * 1440:
            outside = True
        elif a >= boundary:
            if a != boundary or b > tail_limit:
                outside = True
        elif b == boundary:
            # Only a second piece starting at midnight can complete this shift.
            tail_limit = a + 1440
        if not merged or a > merged[-1][1]:
            merged.append([a, b])
        else:
            duplicated += min(b, merged[-1][1]) - a
            merged[-1][1] = max(b, merged[-1][1])
    return merged, duplicated, outside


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
            planned, repeat, wrong_plan = spans(entry["intervals"], ym)
            actual, extra, wrong_actual = spans(fact["intervals"], ym)
            if wrong_plan:
                flag("outsidePeriod", "KZ23", field="plan")
            if wrong_actual:
                flag("outsidePeriod", "KZ23", field="actual")
            for side, spans_in_month, outside in (
                ("plan", planned, wrong_plan),
                ("actual", actual, wrong_actual),
            ):
                if outside or not spans_in_month:
                    continue
                key = (entry["organization"], entry["person"], entry["contract"], side)
                end = shift_ends.get(key, 0)
                overlap = sum(max(0, min(b, end) - a) for a, b in spans_in_month)
                if overlap:
                    flag("crossMonthDuplicate", "KZ23", field=side, actual=overlap)
                shift_ends[key] = max(end, spans_in_month[-1][1])
            if repeat:
                flag("invalidRoster", "KZ23")
            if extra:
                compare(flag, "duplicateMinutes", 0, extra, "KZ23")
            compare(flag, "intervals", planned, actual, "KZ23")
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
        limit = number(c["capBP"])
        if limit > 10000:
            raise ValueError("cap")
        maximum = number(c["base"]) * limit // 10000
        deductions = fact.get("deductions", [])
        ids = [identifier(i) for i, n in deductions]
        if sorted(ids) != sorted(c["documents"]) or len(set(ids)) != len(ids):
            flag("writEvidence", "KZ18")
        total = sum(number(n) for i, n in deductions)
        if total > maximum:
            compare(flag, "deductions", maximum, total, "KZ18")
    elif fact.get("deductions") or row.get("collection"):
        flag("missingWritBasis", "KZ18")


def months(start, end):
    for ym in (start, end):
        day(ym * 100 + 1)
    if start > end:
        raise ValueError("range")
    while start <= end:
        yield start
        start += 89 if start % 100 == 12 else 1


def evidence(entry, fact, row, flag, compare, seen):
    ym = entry["month"]
    src = row["controlSource"]
    granted = set()
    ids = []
    for p in entry.get("proofs", []):
        doc = identifier(p["document"])
        ids.append(doc)
        kind = identifier(p["kind"])
        rule = {"basic": "KZ03", "hazard": "KZ07"}.get(kind, "KZ04")
        payment = identifier(p["payment"])
        if (
            p["date"] // 100 != ym
            or not day(p["start"]) <= day(p["date"]) <= day(p["end"])
            or doc not in fact.get("proofs", [])
        ):
            flag("expiredOrMissingProof", rule, field=payment, basis=doc)
        else:
            granted.add((kind, payment))
    if sorted(ids) != sorted(fact.get("proofs", [])):
        flag("documentMismatch", "KZ04")
    if src["basic"] and ("basic", "ipn") not in granted:
        flag("deductionEvidence", "KZ03")
    if src["basic"] and entry.get("soleAgentConfirmed") is not True:
        flag("otherAgentsUnknown", "KZ03")
    if row["oppv"] and ("hazard", "oppv") not in granted:
        flag("occupationEvidence", "KZ07")
    if (src["status"] != "ordinary" or src.get("segments")) and not any(
        k == "relief" for k, p in granted
    ):
        flag("statusEvidence", "KZ04")
    effects = {identifier(e["id"]): e for e in fact.get("effects", [])}
    if len(effects) != len(fact.get("effects", [])):
        flag("duplicateEffect", "KZ24")
    for change in entry.get("changes", []):
        cid = identifier(change["id"])
        effect = effects.pop(cid, None)
        if not effect:
            if "deferUntil" in change:
                flag(
                    "deferredChange",
                    "V007",
                    field=cid,
                    until=date.fromisoformat(change["deferUntil"]).isoformat(),
                    before=change["old"],
                    after=change["new"],
                    reason=identifier(change["reason"]),
                )
            else:
                flag("lostChange", "V009", field=cid)
            continue
        required = list(months(change["first"], ym))
        if required != effect["months"]:
            flag(
                "dependentMonths",
                "V008",
                field=cid,
                missing=sorted(set(required) - set(effect["months"])),
                expected=required,
                actual=effect["months"],
            )
        if type(effect["delta"]) is not int:
            raise ValueError("delta")
        reason = effect.get("reason")
        if not effect["delta"] and (
            not isinstance(reason, str)
            or not any(c.isprintable() and not c.isspace() for c in reason)
        ):
            flag("zeroWithoutReason", "V009", field=cid)
        if "expectedDelta" in change:
            compare(flag, cid, change["expectedDelta"], effect["delta"], "KZ24")
    for cid in effects:
        flag("unlinkedEffect", "V009", field=cid)
    # Match each paid date once per contract, including dates of a future month.
    expected = {}
    for v in entry.get("leave", []):
        d = v["date"]
        day(d)
        if d in expected:
            flag("duplicateEntitlement", "KZ16", field=str(d))
        expected[d] = v
    for v in fact.get("leave", []):
        d = v["date"]
        day(d)
        uid = (entry["organization"], entry["person"], entry["contract"], d)
        if uid in seen:
            compare(flag, "duplicateLeave." + str(d), 0, number(v["amount"]), "KZ16")
            continue
        seen.add(uid)
        paid = expected.pop(d, None)
        if paid is None or paid["id"] != v["id"]:
            flag("leaveDocument", "KZ16", field=str(d))
        else:
            compare(
                flag,
                "leave." + str(d),
                number(paid["amount"]),
                number(v["amount"]),
                "KZ16",
            )
    for d in expected:
        flag("missingLeave", "KZ16", field=str(d))
    accum = {identifier(v["payment"]): v for v in fact.get("accumulators", [])}
    if len(accum) != len(fact.get("accumulators", [])):
        flag("duplicateAccumulator", "V013")
    for expected in entry.get("accumulators", []):
        field = identifier(expected["payment"])
        a = accum.pop(field, None)
        if not a:
            flag("missingAccumulator", "V013", field=field)
        elif ym != expected.get("month", ym) or ym != a["month"]:
            flag("incompatiblePeriod", "V013", field=field)
        else:
            if (
                type(expected["sign"]) is not int
                or expected["sign"] not in (-1, 1)
                or type(a["amount"]) is not int
            ):
                raise ValueError("sign")
            value = a["amount"] * expected["sign"]
            if value < 0:
                flag(
                    "negativeAccumulator",
                    "V042",
                    field=field,
                    actual=value,
                    basis=identifier(a["document"]),
                )
            compare(flag, field, number(expected["amount"]), value, "V013")
    for field in accum:
        flag("unlinkedAccumulator", "V013", field=field)
