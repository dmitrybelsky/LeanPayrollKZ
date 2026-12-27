"""Monthly time and earnings report. Input and output use civil dates and integer tiyn."""

import json
import sys
import argparse
import sqlite3
from card_history import persist, validate
from card_payroll import payroll
from pay_terms import averages, tariff, earnings, rounded
from roster import build_plan, marks, special_day
from collections import defaultdict
from datetime import date
from fractions import Fraction
from subprocess import SubprocessError
from hr_common import day, key, num, require, index
from report import unique, BINARY
import subprocess
from zup import identifier


def intervals(item):
    start, end = num(item["start"]), num(item["end"])
    require(start < 1440 and start < end <= start + 1440)
    points = set(range(start, end))
    for a, b in item.get("breaks", []):
        require(start <= num(a) < num(b) <= end and set(range(a, b)) <= points)
        points.difference_update(range(a, b))
    require(points)
    origin = day(item["date"]).toordinal() * 1440
    return {origin + x for x in points}


def by_day(points):
    days = defaultdict(set)
    for minute in points:
        n, t = divmod(minute, 1440)
        days[key(date.fromordinal(n))].add(t)
    return sorted(days.items())


def lean(request):
    return json.loads(
        subprocess.check_output(
            [BINARY], input=json.dumps(request).encode(), timeout=40
        )
    )


def as_shift(points):
    times = sorted(points)
    n = times[0] // 1440
    base = n * 1440
    return dict(
        date=key(date.fromordinal(n)),
        start=times[0] - base,
        stop=times[-1] + 1 - base,
        breaks=[
            [a + 1 - base, b - base] for a, b in zip(times, times[1:]) if b > a + 1
        ],
    )


def close_period(row, ym, shifts, lines, flag):
    if "period" not in row:
        return None
    p = row["period"]
    require(
        p["mode"] == "period"
        and "shifts" not in p
        and row["from"] <= p["first"] <= p["last"] <= row["to"]
    )
    result = lean(dict(p, shifts=sorted(shifts, key=lambda v: (v["date"], v["start"]))))
    if "error" in result:
        flag("F087", "periodRejected", error=result["error"])
        return result
    month = next((m for m in result["months"] if m["month"] == ym), None)
    require(month and month["actual"] == sum(line["minutes"] for line in lines))
    if (
        month["special"] != sum(line["special"] for line in lines)
        or month["night"] != sum(line["night"] for line in lines)
        or row.get("schedule", p["schedule"]) != p["schedule"]
    ):
        flag("F087", "differentSchedule")
    terms = next(t for t in p["months"] if t["month"] == ym)
    reference = month["slip"]["gross"] - month["overtimePremium"] - terms["adjustment"]
    priced = sum(line["base"] + line["premium"] for line in lines)
    if reference != priced:
        flag("V052", "periodTariff", expected=reference, amount=priced - reference)
    for warning in result["warnings"]:
        flag("F087", "periodReview", reason=warning)
    closing = sum(
        w["overtime"] or 0
        for w in result.get("windows", [])
        if w["through"] // 100 == ym
    )
    if not result.get("windows") and p["last"] // 100 == ym:
        closing = result["overtime"] or 0
    if "month" in row.get("limits", {}) and closing > num(row["limits"]["month"]):
        flag("F161", "monthLimit", minutes=closing - row["limits"]["month"])
    return result


def payments(row, lines, flag):
    advance = row.get("advance", {})
    if "fixed" in advance:
        require("minutes" not in advance)
        fixed = num(advance["fixed"])
        if advance.get("posted", fixed) != fixed:
            flag("V043", "fixedAdvance", amount=num(advance["posted"]) - fixed)
    elif advance:
        delta = num(advance["minutes"]) - sum(line["minutes"] for line in lines)
        if "correction" in advance:
            identifier(advance["document"])
            require(type(advance["correction"]) is int)
            delta += advance["correction"]
        if delta:
            flag(
                "V043",
                "hourlyAdvance",
                minutes=delta,
                amount=rounded(Fraction(delta * num(advance["hour"]), 60)),
            )
    if "paid" not in row:
        return
    covered = set()
    for paid in row["paid"]:
        kind = identifier(paid["kind"])
        sid = identifier(paid["shift"])
        amount = num(paid["amount"])
        matched = [
            line
            for line in lines
            if line["shift"] == sid and paid.get("date", line["date"]) == line["date"]
        ]
        if not matched:
            if paid.get("priorMonth") and paid.get("document") and kind == "bonus":
                continue
            flag("V046", "unknownShift", shift=sid)
            continue
        if kind != "base" and "codes" in row:
            for line in matched:
                if not any(
                    c["kind"] == kind
                    and day(c["from"]) <= day(line["date"]) <= day(c["to"])
                    for c in row["codes"]
                ):
                    flag(
                        "V005",
                        "inactiveCode",
                        kind=kind,
                        date=line["date"],
                        minutes=line["night"] if kind == "night" else line["minutes"],
                    )
        keys = {(sid, line["date"], kind) for line in matched}
        if keys & covered:
            flag("V050", "duplicatePayment", shift=sid, amount=amount)
            continue
        if kind == "base" and amount == 0 and any(line["base"] for line in matched):
            flag("C038", "zeroPayment", shift=sid)
        covered.update(keys)
        if kind == "base":
            expected = sum(line["base"] for line in matched)
            if amount != expected:
                flag(
                    "V051" if any(line.get("monthly") for line in matched) else "V052",
                    "tariff",
                    amount=amount - expected,
                    expected=expected,
                    shift=sid,
                )
    for line in lines:
        if (line["shift"], line["date"], "base") not in covered:
            flag(
                "C038",
                "missingPay",
                shift=line["shift"],
                date=line["date"],
                minutes=line["minutes"],
            )


def calculate(row, ym, flag, submitting):
    rates = sorted(row["rates"], key=lambda x: day(x["from"]))
    require(len({r["from"] for r in rates}) == len(rates))
    lines = []
    recalc = set()
    require(day(row["from"]) <= day(row["to"]))
    if row.get("transfer", "complete") != "complete":
        flag("C006", "transfer")
    for err in row.get("errors", []):
        flag(
            "C007",
            "evaluation",
            date=key(day(err["date"])),
            reason=identifier(err["code"]),
        )
    if row.get("evaluationRequired") and not row.get("evaluation"):
        flag("C012", "disabled")
    mode = row.get("mode", "full")
    require(mode in ("full", "deviations"))
    if "period" in row:
        period = row["period"]
        row = {"schedule": period["schedule"], "offDays": period["offDays"], **row}
    plan = build_plan(row, ym, flag)
    absent = set()
    approved = defaultdict(set)
    for absence in index(row.get("absences", [])).values():
        if not absence.get("order") or absence.get("status", "approved") != "approved":
            flag("C029", "unapproved", absence=absence["id"])
            continue
        identifier(absence["kind"])
        times = intervals(absence)
        if times & absent:
            flag("C029", "duplicateAbsence", minutes=len(times & absent))
        absent.update(times)
        approved[identifier(absence["order"]), absence["kind"]].update(times)
    notices = []
    if "marks" in row:
        require("actual" not in row)
        row = dict(row, actual=marks(row, plan, notices, flag))
    inferred = mode == "deviations" and "actual" not in row
    if not inferred and "actual" not in row:
        flag("C048T", "missingTimesheet")
    actual = plan if inferred else index(row.get("actual", []))
    shifts = []
    seen = set()
    for sid, item in actual.items():
        clock = intervals(item)
        if (
            not inferred
            and "period" not in row
            and not any(d // 100 == ym for d, _ in by_day(clock))
        ):
            flag("C015", "outsideMonth", shift=sid)
        if inferred:
            clock -= absent
        if clock & seen:
            flag("C007", "duplicateMinutes", minutes=len(clock & seen))
        clock -= seen
        seen.update(clock)
        if clock:
            shifts.append(as_shift(clock))
        if clock & absent:
            flag("V048", "absenceOverlap", minutes=len(clock & absent), shift=sid)
        for d, points in by_day(clock):
            if d // 100 != ym:
                continue
            if not row["from"] <= d <= row["to"]:
                flag("V006", "outsideContract", date=d, minutes=len(points))
                continue
            if day(item.get("received", d)) > day(row["to"]):
                recalc.add(sid)
            if "terms" in row:
                terms = [
                    v for v in row["terms"] if day(v["from"]) <= day(d) <= day(v["to"])
                ]
                if len(terms) != 1:
                    flag("V046", "termsGap", date=d, minutes=len(points))
                    continue
                if item.get("codePay", "base") not in terms[0]["codes"]:
                    flag("V005", "payCode", date=d, minutes=len(points))
            rate = next((r for r in reversed(rates) if r["from"] <= d), None)
            if not rate or day(rate.get("to", 20271231)) < day(d):
                flag("V052", "missingRate", date=d, minutes=len(points))
                continue
            minutes = len(points)
            night = sum(t < 360 or t >= 1320 for t in points)
            amount = tariff(rate, item, d, minutes)
            special = special_day(row, d)
            extra = (3 * night if special else night) + (minutes if special else 0)
            if extra and "piece" in rate and "premiumHour" not in rate:
                flag("F094", "premiumRate", date=d)
            premium = Fraction(extra, 2) * (
                Fraction(num(rate["premiumHour"]), 60)
                if "premiumHour" in rate
                else amount / minutes
            )
            periods = as_shift({p + day(d).toordinal() * 1440 for p in points})
            cuts = [
                periods["start"],
                *(t for b in periods["breaks"] for t in b),
                periods["stop"],
            ]
            spans = list(zip(cuts[::2], cuts[1::2]))
            lines.append(
                dict(
                    special=minutes if special else 0,
                    premium=premium,
                    monthly="monthly" in rate,
                    shift=sid,
                    intervals=spans,
                    date=d,
                    minutes=minutes,
                    night=night,
                    order=identifier(rate["order"]),
                    exact=amount,
                )
            )
    planned = set().union(*(intervals(x) for x in plan.values()))
    if submitting and plan and not row.get("deviationOrder"):
        difference = sum(
            len(p) for d, p in by_day((planned - absent) ^ seen) if d // 100 == ym
        )
        if difference:
            flag("F160", "unresolvedDeviation", minutes=difference)
    if "paidAbsences" in row:
        checked = set()
        for paid in row["paidAbsences"]:
            ref = identifier(paid["order"]), identifier(paid["kind"])
            if ref not in approved or ref in checked:
                flag("C029", "paymentSource", order=ref[0])
                continue
            checked.add(ref)
            unit = paid["unit"]
            if unit not in ("hours", "minutes", "days") or (
                unit != paid.get("sourceUnit", unit) and not paid.get("conversion")
            ):
                flag("V055", "unitMismatch", order=ref[0])
                continue
            dates = [
                pts for d, pts in by_day(approved[ref] & planned) if d // 100 == ym
            ]
            field = "days" if unit == "days" else "minutes"
            target = len(dates) if unit == "days" else sum(map(len, dates))
            delta = num(paid["value"]) * (60 if unit == "hours" else 1) - target
            if delta:
                flag("V033", "paidAbsence", order=ref[0], **{field: delta})
        for ref in approved.keys() - checked:
            if ref[1] in ("annual", "sick", "additional"):
                flag("C029", "missingPayment", order=ref[0])
    expected = sum(
        len(p)
        for d, p in by_day(planned - absent)
        if d // 100 == ym and row["from"] <= d <= row["to"]
    )
    if "expectedMinutes" in row:
        declared = num(row["expectedMinutes"])
        if plan and declared != expected:
            flag("C015", "normMismatch", minutes=declared - expected)
        elif not plan:
            expected = declared
    if not lines and expected and "actual" in row:
        flag("C015", "noHours", minutes=expected)
    # Allocate rounded cumulative differences to preserve the monthly total.
    cumulative = Fraction()
    total = Fraction()
    for line in sorted(lines, key=lambda line: (line["date"], line["shift"])):
        previous = rounded(cumulative)
        exact = line.pop("exact")
        cumulative += exact
        line["base"] = rounded(cumulative) - previous
        paid_before = rounded(total)
        total += exact + line.pop("premium")
        line["premium"] = rounded(total) - paid_before - line["base"]
    norms = {
        d: len(p)
        for d, p in by_day(planned - absent)
        if d // 100 == ym and row["from"] <= d <= row["to"]
    }
    worked = defaultdict(int)
    for line in lines:
        worked[line["date"]] += line["minutes"]
    shortfall = sum(max(0, n - worked[d]) for d, n in norms.items())
    limits = row.get("limits", {})
    if "day" in limits:
        for d, m in worked.items():
            diff = m - norms.get(d, 0) - num(limits["day"])
            if diff > 0:
                flag("F161", "dayLimit", date=d, minutes=diff)
    if not plan:
        shortfall = max(0, expected - sum(worked.values()))
    if "month" in limits and "period" not in row:
        extra = (
            sum(max(0, m - norms.get(d, 0)) for d, m in worked.items())
            if plan
            else max(0, sum(worked.values()) - expected)
        )
        if extra > num(limits["month"]):
            flag("F161", "monthLimit", minutes=extra - limits["month"])
    payments(row, lines, flag)
    period = close_period(row, ym, shifts, lines, flag)
    pay = earnings(row, ym, lines, period, lean, flag)
    return dict(
        **pay,
        notices=notices,
        shortfall=shortfall,
        period=period,
        lines=lines,
        recalculate=sorted(recalc),
        norm=expected,
        **{
            name: sum(line[name] for line in lines)
            for name in ("minutes", "night", "base", "special")
        },
    )


def with_personnel(row, hr, ym, flag):
    if not hr.get("ready"):
        flag("C029", "personnelReview")
    additions = []
    for item in hr["export"]:
        if (row["person"], row["contract"]) != (item["person"], item["contract"]):
            continue
        for d in item["dates"]:
            if d // 100 != ym:
                continue
            additions.append(
                dict(
                    id=f"HR-{item['request']}-{d}",
                    date=d,
                    start=0,
                    end=1440,
                    kind=item["kind"],
                    order=item["order"],
                )
            )
    return dict(row, absences=row.get("absences", []) + additions)


def report(data):
    org = identifier(data["organization"])
    ym = num(data["year"]) * 100 + num(data["month"])
    require(202301 <= ym <= 202712 and 1 <= data["month"] <= 12)
    issues = []
    rows = []
    seen = set()
    for row in data["rows"]:
        person, contract = identifier(row["person"]), identifier(row["contract"])
        require((person, contract) not in seen)
        seen.add((person, contract))

        def flag(rule, code, **kwargs):
            issues.append(
                dict(rule=rule, code=code, person=person, contract=contract, **kwargs)
            )

        if "personnel" in data:
            hr = data["personnel"]
            require(hr["organization"] == org and key(day(hr["asOf"])) // 100 == ym)
            row = with_personnel(row, hr, ym, flag)
        result = calculate(
            dict(row, catalog=data.get("catalog", [])), ym, flag, "workflow" in data
        )
        rows.append(dict(person=person, contract=contract, **result))
    if "expected" in data:
        wanted = {(identifier(p), identifier(c)) for p, c in data["expected"]}
        require(len(wanted) == len(data["expected"]))
        for p, c in sorted(wanted ^ seen):
            issues.append(
                dict(
                    rule="C048T",
                    code="unexpected" if (p, c) in seen else "missingWorker",
                    person=p,
                    contract=c,
                )
            )
    require(issues or rows or data.get("taxpayers"))
    if "workflow" in data:
        validate(data["workflow"], issues)
    accounts = payroll(data, ym, rows, issues, lean) if "taxpayers" in data else []
    return dict(
        **averages(data, rows, issues),
        payroll=accounts,
        organization=org,
        month=ym,
        ready=not issues,
        issues=issues,
        rows=rows,
    )


if __name__ == "__main__":
    try:
        parser = argparse.ArgumentParser()
        parser.add_argument("--person")
        parser.add_argument("--date", type=int)
        parser.add_argument("--db")
        cmd = parser.add_mutually_exclusive_group()
        cmd.add_argument("--read", type=int)
        cmd.add_argument("--submit", action="store_true")
        args = parser.parse_args()
        data = json.load(sys.stdin, object_pairs_hook=unique)
        result = None if args.read is not None else report(data)
        if args.submit or args.read is not None:
            result = persist(data, result, args)
        if args.person or args.date:
            require(not args.date or key(day(args.date)) // 100 == result["month"])
            result["view"] = [
                dict(line, person=r["person"], contract=r["contract"])
                for r in result["rows"]
                if not args.person or r["person"] == args.person
                for line in r["lines"]
                if not args.date or line["date"] == args.date
            ]
    except (
        sqlite3.Error,
        TypeError,
        KeyError,
        IndexError,
        AttributeError,
        ValueError,
        ArithmeticError,
        OSError,
        SubprocessError,
    ):
        result = dict(error="invalidTimecard")
    print(json.dumps(result, ensure_ascii=False))
    sys.exit(2 if "error" in result else int(not result["ready"]))
