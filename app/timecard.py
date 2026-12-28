"""Monthly time and earnings report. Input and output use civil dates and integer tiyn."""

import json
import sys
import argparse
import sqlite3
from card_history import persist, validate
from card_payroll import payroll
from pay_terms import averages, earnings
from roster import build_plan, marks
from collections import defaultdict
from subprocess import SubprocessError
from hr_common import day, key, num, require, index
from report import unique
from lean_bridge import rule, run as lean
from zup import identifier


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
    for issue in rule(
        "periodCheck",
        dict(
            result=result,
            period=p,
            month=ym,
            lines=lines,
            schedule=row.get("schedule", p["schedule"]),
            limits=row.get("limits", {}),
        ),
    ):
        flag(**issue)
    return result


def payments(row, lines, flag):
    if "correction" in row.get("advance", {}):
        identifier(row["advance"]["document"])
    for paid in row.get("paid", []):
        identifier(paid["kind"])
        identifier(paid["shift"])
    src = {k: row[k] for k in ("advance", "paid", "codes") if k in row}
    for issue in rule("paymentControls", dict(src, lines=lines)):
        flag(**issue)


def calculate(row, ym, flag, submitting):
    rates = sorted(row["rates"], key=lambda x: day(x["from"]))
    require(len({r["from"] for r in rates}) == len(rates))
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
    absent = []
    approved = defaultdict(list)
    for absence in index(row.get("absences", [])).values():
        if not absence.get("order") or absence.get("status", "approved") != "approved":
            flag("C029", "unapproved", absence=absence["id"])
            continue
        identifier(absence["kind"])
        approved[identifier(absence["order"]), absence["kind"]].append(len(absent))
        absent.append(absence)
    notices = []
    if "marks" in row:
        require("actual" not in row)
        row = dict(row, actual=marks(row, plan, notices, flag))
    inferred = mode == "deviations" and "actual" not in row
    if not inferred and "actual" not in row:
        flag("C048T", "missingTimesheet")
    actual = plan if inferred else index(row.get("actual", []))
    clock = rule(
        "attendance",
        dict(
            month=ym,
            first=row["from"],
            last=row["to"],
            plan=list(plan.values()),
            absent=absent,
            groups=list(approved.values()),
            actual=list(actual.values()),
            inferred=inferred,
        ),
    )
    shifts = clock["shifts"]
    for overlap in clock["conflicts"]:
        if overlap:
            flag("C029", "duplicateAbsence", minutes=overlap)
    for i, sid in enumerate(actual):
        if not inferred and "period" not in row and clock["outside"][i]:
            flag("C015", "outsideMonth", shift=sid)
        if clock["duplicates"][i]:
            flag("C007", "duplicateMinutes", minutes=clock["duplicates"][i])
        if clock["absenceOverlap"][i]:
            flag(
                "V048", "absenceOverlap", minutes=clock["absenceOverlap"][i], shift=sid
            )
    c = row.get("calendar", row.get("period", {}))
    calendar = dict(
        schedule=row.get("schedule", "standard" if c else "roster"),
        offDays=row.get("offDays", []),
        week=c.get("week", 5),
        hours=c.get("hours", 40),
    )
    pricing = dict(
        first=row["from"],
        last=row["to"],
        rates=rates,
        actual=actual,
        calendar=calendar,
        lines=clock["lines"],
    )
    if "terms" in row:
        pricing["terms"] = row["terms"]
    priced = rule("priceLines", pricing)
    lines, recalc = priced["lines"], priced["recalc"]
    for line in lines:
        identifier(line["order"])
    for issue in priced["issues"]:
        flag(**issue)
    if submitting and plan and not row.get("deviationOrder"):
        difference = clock["deviation"]
        if difference:
            flag("F160", "unresolvedDeviation", minutes=difference)
    for paid in row.get("paidAbsences", []):
        identifier(paid["order"])
        identifier(paid["kind"])
    config = {
        k: row[k] for k in ("limits", "paidAbsences", "expectedMinutes") if k in row
    }
    totals = rule(
        "timeTotals",
        dict(
            config,
            clock=clock,
            planned=bool(plan),
            lines=lines,
            period="period" in row,
            actual="actual" in row,
            orders=list(approved),
        ),
    )
    for issue in totals.pop("issues"):
        flag(**issue)
    payments(row, lines, flag)
    period = close_period(row, ym, shifts, lines, flag)
    pay = earnings(row, ym, lines, period, lean, flag)
    return dict(
        **pay,
        notices=notices,
        period=period,
        lines=lines,
        recalculate=sorted(recalc),
        **totals,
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
    basis_issues = []
    bases = averages(data, rows, basis_issues)
    totals = bases.pop("totals")
    accounts = payroll(data, ym, totals, issues, lean) if "taxpayers" in data else []
    issues.extend(basis_issues)
    return dict(
        **bases,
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
    ) as exc:
        clock_errors = ("clockChangeRequired", "invalidRollback", "rollbackReview")
        code = str(exc) if isinstance(exc, ValueError) else ""
        result = dict(error=code if code in clock_errors else "invalidTimecard")
    print(json.dumps(result, ensure_ascii=False))
    sys.exit(2 if "error" in result else int(not result["ready"]))
