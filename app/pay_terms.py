"""Earnings terms. Currency is integer tiyn, percentage inputs use basis points."""

from fractions import Fraction
from hr_common import require, num, day, index
from zup import identifier


def tariff(rate, item, d, minutes):
    require(len(set(rate) & {"hour", "monthly", "daily", "piece"}) == 1)
    if "monthly" in rate:
        load = num(rate.get("loadBP", 10000))
        require(0 < load <= 10000)
        return Fraction(
            num(rate["monthly"]) * load * minutes, 10000 * num(rate["norm"])
        )
    if "daily" in rate:
        return Fraction(num(rate["daily"]) * minutes, num(rate["standard"]))
    if "piece" in rate:
        if "byDate" in item:
            return Fraction(num(rate["piece"]) * num(item["byDate"][str(d)]))
        require(item["end"] <= 1440 and d == item["date"])
        return Fraction(num(rate["piece"]) * num(item["units"]))
    return Fraction(num(rate["hour"]) * minutes, 60)


def rounded(value):
    return (2 * value.numerator + value.denominator) // (2 * value.denominator)


RULES = {
    "substitution": "F092",
    "combination": "F091",
    "mentoring": "F174",
    "service": "F093",
    "qualification": "F093",
    "hazard": "F093",
    "indexation": "F096",
    "performance": "F173",
    "bonus": "F015",
    "aid": "F095",
    "reserve": "F169",
    "vacationReserve": "F169",
    "trainee": "F170",
    "recourse": "F170",
    "compensation": "F014",
    "indirect": "F168",
    "incentive": "F014",
    "interim": "F169",
}


def award(a, base, ym, lean):
    require(len(set(a) & {"fixed", "bp", "tiers", "mrp"}) == 1)
    if "fixed" in a:
        return num(a["fixed"])
    if "mrp" in a:
        basis = lean(dict(mode="payBasis", month=ym, priorTaxable=0, taxableDividend=0))
        return num(a["mrp"]) * basis["mrp"]
    if "bp" in a:
        return rounded(Fraction(num(a.get("bdo", base)) * num(a["bp"]), 10000))
    above = max(0, num(a["units"]) - num(a["plan"]))
    tiers = a["tiers"]
    require(tiers and tiers[0]["after"] == 0)
    total = 0
    for i, t in enumerate(tiers):
        lo = num(t["after"])
        hi = num(tiers[i + 1]["after"]) if i + 1 < len(tiers) else max(above, lo + 1)
        require(hi > lo)
        total += max(0, min(above, hi) - lo) * num(t["price"])
    return total


def benefits(row, ym, lean, flag):
    detail = {}
    amount = 0
    exit_event = None
    if "benefits" in row:
        req = row["benefits"]
        require(req["mode"] == "benefits" and req.get("account") is None)
        detail = lean(req)
        if "error" in detail:
            flag("F019", "benefitsReview", reason=detail["error"])
        for event in detail.get("events", []):
            if event["kind"] == "termination":
                exit_event = event
            amount += sum(x["amount"] for x in event["lines"] if x["month"] == ym)
    if exit_event or "final" in row:
        f = row.get("final", {})
        if (
            not exit_event
            or exit_event["start"] != row["to"]
            or f.get("unusedPay") != exit_event["unusedPay"]
            or not f.get("paid")
            or day(f["paid"]) > day(exit_event["due"])
        ):
            flag("C017", "finalReview")
    if exit_event or "final" in row or row.get("absences"):
        for doc in index(row.get("pendingOrders", [])).values():
            if num(doc["balance"]) and not doc.get("review"):
                flag("C023", "collectionReview", order=doc["id"])
    for item in index(row.get("later", [])).values():
        if day(item["date"]) > day(row["to"]) and num(item["amount"]):
            if not (
                item.get("document")
                and item.get("kind") in ("bonus", "debt", "final", "leave")
                and item.get("origin")
                and day(item["origin"] * 100 + 1) <= day(row["to"])
            ):
                flag("C036", "latePayment", payment=item["id"])
    return detail, amount


def versions(row, ym, lines, flag):
    catalog = index(row.get("catalog", []))
    for k, a in index(row.get("awards", [])).items():
        if "rule" not in a:
            yield k, a
            continue
        rule = identifier(a["rule"])
        require(
            set(a) <= {"id", "rule", "from", "to", "order"}
            and day(a["from"]) <= day(a["to"])
        )
        start = max(a["from"], ym * 100 + 1)
        end = min(a["to"], ym * 100 + 31)
        if start > end:
            continue
        versions = [
            r
            for r in catalog.values()
            if r["rule"] == rule and r["from"] <= end and r["to"] >= start
        ]
        for r in versions:
            require(day(r["from"]) <= day(r["to"]))
        applicable = {line["date"] for line in lines if start <= line["date"] <= end}
        if not versions or any(
            sum(r["from"] <= d <= r["to"] for r in versions) != 1 for d in applicable
        ):
            flag("F171", "versionCoverage", award=k)
            continue
        if len(versions) > 1 and any("bp" not in r or "bdo" in r for r in versions):
            flag("F171", "fixedSplit", award=k)
            continue
        for r in sorted(versions, key=lambda x: x["from"]):
            yield (
                k,
                {
                    **r,
                    "order": a.get("order"),
                    "version": r["id"],
                    "from": max(a["from"], r["from"]),
                    "to": min(a["to"], r["to"]),
                },
            )


def earnings(row, ym, lines, period, lean, flag):
    salary = sum(line["base"] + line["premium"] for line in lines)
    if period and "months" in period:
        salary = next(m["slip"]["gross"] for m in period["months"] if m["month"] == ym)
    gross = average = salary
    reserve = 0
    awards = []
    for k, a in versions(row, ym, lines, flag):
        kind = a["kind"]
        rule = RULES[kind]
        start = day(a.get("from", ym * 100 + 1))
        end = day(a.get("to", 20271231))
        require(start <= end and type(a["average"]) is bool)
        if start.year * 100 + start.month > ym or end.year * 100 + end.month < ym:
            continue
        if not a.get("order"):
            flag(rule, "missingOrder", award=k)
            continue
        base = sum(line["base"] for line in lines if start <= day(line["date"]) <= end)
        value = award(a, base, ym, lean)
        if "reduction" in a:
            identifier(a["reason"])
            value -= num(a["reduction"])
            require(value >= 0)
        if kind in ("reserve", "vacationReserve"):
            require(not a["average"])
            reserve += value
        else:
            gross += value
            if a["average"]:
                average += value
        awards.append(
            dict(
                id=k,
                version=a.get("version"),
                kind=kind,
                order=identifier(a["order"]),
                basis=base,
                amount=value,
                average=a["average"],
            )
        )
    detail, benefit = benefits(row, ym, lean, flag)
    return dict(
        benefits=detail,
        gross=gross + benefit,
        averageBase=average,
        reserve=reserve,
        awards=awards,
    )


def averages(data, rows, issues):
    def amounts(value, minutes):
        return dict(
            amount=value,
            minutes=minutes,
            hourly=rounded(Fraction(value * 60, minutes)) if minutes else None,
        )

    bases = {}
    combined = []
    for row, source in zip(rows, data["rows"], strict=True):
        person, contract = row["person"], row["contract"]
        amount, minutes = row["averageBase"], row["minutes"]
        override = source.get("manualAverage")
        order = None
        if override:
            if not override.get("order"):
                issues.append(
                    dict(
                        rule="F100",
                        code="manualBasis",
                        person=person,
                        contract=contract,
                    )
                )
            else:
                order = identifier(override["order"])
                amount, minutes = num(override["amount"]), num(override["minutes"])
                require(minutes)
        bases[person, contract] = dict(
            person=person,
            contract=contract,
            manualOrder=order,
            **amounts(amount, minutes),
        )
    for group in index(data.get("pools", [])).values():
        person = identifier(group["person"])
        keys = {(person, c) for c in group["contracts"]}
        require(len(keys) == len(group["contracts"]) and len(keys) > 1)
        if (
            not group.get("basis")
            or group["mode"] != "parallel"
            or not keys <= bases.keys()
        ):
            issues.append(dict(rule="F101", code="poolReview", person=person))
            continue
        combined.append(
            dict(
                id=group["id"],
                basis=identifier(group["basis"]),
                **amounts(
                    sum(bases[k]["amount"] for k in keys),
                    sum(bases[k]["minutes"] for k in keys),
                ),
            )
        )
    return dict(averageSources=list(bases.values()), pooled=combined)
