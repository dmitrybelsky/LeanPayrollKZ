"""Earnings terms. Currency is integer tiyn, percentage inputs use basis points."""

from lean_bridge import rule as evaluate
from hr_common import require, num, day, index
from zup import identifier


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


def benefits(row, lean, flag):
    detail = {}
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
    return detail


def earnings(row, ym, lines, period, lean, flag):
    catalog = list(index(row.get("catalog", [])).values())
    awards = list(index(row.get("awards", [])).values())
    for a in awards + catalog:
        if "rule" in a:
            identifier(a["rule"])
            require(day(a["from"]) <= day(a["to"]))
        if "reduction" in a:
            identifier(a["reason"])
        if "from" in a:
            day(a["from"])
        if "to" in a:
            day(a["to"])
    for a in awards:
        if "rule" in a:
            require(set(a) <= {"id", "rule", "from", "to", "order"})
    findings = []
    detail = benefits(row, lean, lambda *args, **kw: findings.append((args, kw)))
    query = dict(
        month=ym,
        lines=lines,
        awards=awards,
        catalog=catalog,
        benefits=detail.get("events", []),
    )
    if period and "months" in period:
        query["salary"] = next(
            m["slip"]["gross"] for m in period["months"] if m["month"] == ym
        )
    result = evaluate("awards", query)
    for k, (code, kind) in result.pop("issues"):
        flag(RULES[kind] if kind else "F171", code, award=k)
    for a in result["awards"]:
        identifier(a["order"])
        require(a["kind"] in RULES)
    for args, kw in findings:
        flag(*args, **kw)
    result["benefits"] = detail
    return result


def averages(data, rows, issues):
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
            **evaluate("averagePool", [dict(amount=amount, minutes=minutes)]),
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
                **evaluate("averagePool", [bases[k] for k in keys]),
            )
        )
    return dict(averageSources=list(bases.values()), pooled=combined)
