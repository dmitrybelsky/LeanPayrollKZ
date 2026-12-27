"""Keep the dated bank evidence separate from management decisions about FNO."""

from collections import defaultdict
from cash import PARTS, day, require
from zup import identifier

VECTOR = ("amount", *PARTS)


def normalize_events(documents, seen):
    events, evidence = [], {}
    for document in documents:
        e = document.copy()
        if "orderDate" in e:
            order = e.pop("orderDate")
            day(order)
            require(order <= e["date"], "orderAfterExecution")
            evidence[e["id"]] = dict(orderDate=order)
        if e["kind"] == "return":
            if "treatment" in e:
                treatment = e.pop("treatment")
                require(
                    treatment in ("original", "current", "cashOnly")
                    and all(k in e for k in PARTS)
                    and (treatment == "cashOnly") == (not any(e[k] for k in PARTS)),
                    "invalidReturnTreatment",
                )
                evidence.setdefault(e["id"], {}).update(
                    treatment=treatment, basis=identifier(e.pop("basis"))
                )
            source = evidence.get(e["reference"], {})
            if "incomeType" in source:
                evidence.setdefault(e["id"], {})["incomeType"] = source["incomeType"]
        if "parts" not in e:
            events.append(e)
            continue
        parts = e.pop("parts")
        basis = identifier(e.pop("basis"))
        require(
            e["kind"] == "payment" and isinstance(parts, list) and parts, "invalidSplit"
        )
        require(set(e) == {"id", "kind", "date", "person", *VECTOR}, "invalidSplit")
        for k in VECTOR:
            require(
                type(e[k]) is int and sum(part[k] for part in parts) == e[k],
                "splitTotal",
            )
        for part in parts:
            key = identifier(part["id"])
            require(key not in seen, "duplicateSplit")
            seen[key] = None
            require(
                set(part) == {"period", "incomeType", "id", *VECTOR}, "invalidSplit"
            )
            require(
                all(type(part[k]) is int and part[k] >= 0 for k in VECTOR)
                and (
                    not any(part[k] for k in PARTS)
                    or part["amount"] + part["ipn"] + part["opv"] <= part["paidIncome"]
                ),
                "invalidSplitAmounts",
            )
            evidence[key] = dict(
                evidence.get(e["id"], {}),
                bankId=e["id"],
                basis=basis,
                incomeType=part["incomeType"],
            )
            events.append(
                dict(
                    id=key,
                    kind=e["kind"],
                    date=e["date"],
                    person=e["person"],
                    period=part["period"],
                    **{k: part[k] for k in VECTOR},
                )
            )
    return events, evidence


def projection(report, evidence):
    """Only the FNO projection can change a documented recognition month."""
    journal = report["journal"]
    dates = {e["id"]: e["date"] for e in journal if e["kind"] == "payment"}
    timeline, recognized, projected, prior = [], {}, [], []
    for record in journal:
        record.update(evidence.get(record["id"], {}))
        e = record.copy()
        executed = day(e["date"])
        if e.get("treatment") == "original":
            e["date"] = dates[e["reference"]]
        else:
            prior.append(e)
        projected.append(e)
        tax = e.get("month", day(e["date"]))
        if e["kind"] == "collection" or all(e.get(k) == 0 for k in PARTS):
            tax = None
        if tax and e["kind"] in ("payment", "return"):
            values = recognized.setdefault(tax, dict(ipn=0, opv=0, paidIncome=0))
            for name in PARTS:
                if name not in e:
                    values[name] = None
                elif values[name] is not None:
                    values[name] += (1 if e["kind"] == "payment" else -1) * e[name]
        timeline.append(
            dict(
                id=e["id"],
                kind=e["kind"],
                executionDate=record["date"],
                orderDate=e.get("orderDate"),
                accrual=e.get("period"),
                executed=executed,
                taxPeriod=tax,
            )
        )
    report.update(recognition=timeline, recognized=recognized)
    return sorted(projected, key=lambda e: (e["date"], e["kind"] == "return")), prior


def ceilings(row, regime):
    total = dict(
        amount=row["net"], ipn=row["ipn"], opv=row["opv"], paidIncome=row["gross"]
    )
    service = row.get("services")
    if not service:
        require(regime != "single", "singleSplitReview")
        return {"contract" if regime == "contract" else "wage": total}
    fee = dict(
        amount=service["fee"] - sum(service[k] for k in ("opv", "ipn", "so", "vosms")),
        paidIncome=service["fee"],
        opv=service["opv"],
        ipn=service["ipn"],
    )
    return {"wage": {k: total[k] - fee[k] for k in VECTOR}, "contract": fee}


def allocated(rows, events, opening, reg, versions=()):
    # Certificate corrections can reduce a withholding after its bank posting.
    # Keep the historical limit per income type and never borrow from wages.
    revisions = defaultdict(list)
    for v in versions:
        if "routes" in v:
            for c in v["changes"]:
                if c["before"]["gross"] == c["after"]["gross"]:
                    revisions[v["person"], c["period"]].append((v["date"], c))
    keys = {(e["person"], e["period"]) for e in events if "incomeType" in e}
    lots = {}
    for row in opening:
        if "components" not in row:
            continue
        split = row["components"]
        require(
            row.get("incomeType") == "mixed"
            and isinstance(split, dict)
            and set(split) == {"wage", "contract"}
            and all(
                isinstance(part, dict)
                and set(part) == set(VECTOR)
                and all(type(x) is int and x >= 0 for x in part.values())
                for part in split.values()
            ),
            "openingComponents",
        )
        for k, field in (("amount", "net"), ("ipn", "ipn"), ("opv", "opv")):
            require(
                sum(v[k] for v in split.values()) == row[field], "openingComponents"
            )
        key = row["person"], row["period"]
        keys.add(key)
        lots[key] = {name: part.copy() for name, part in split.items()}
    regimes = (
        {
            (emp["person"], day(m["month"] * 100 + 1)): m["regime"]
            for emp in reg["employees"]
            for m in emp["ledger"]["months"]
        }
        if keys
        else {}
    )
    for row in rows:
        key = row["person"], row["period"]
        if key in keys:
            lots[key] = ceilings(row, regimes[key])
    initial = {
        k: {kind: part.copy() for kind, part in group.items()}
        for k, group in lots.items()
        if k in revisions
    }
    for e in events:
        key = e.get("person"), e.get("period")
        if key not in keys or e["kind"] not in ("payment", "return"):
            continue
        require("incomeType" in e and all(k in e for k in VECTOR), "incompleteSplit")
        require(key in lots and e["incomeType"] in lots[key], "invalidIncomeType")
        part = lots[key][e["incomeType"]]
        sign = 1 if e["kind"] == "payment" else -1
        for k in VECTOR:
            part[k] -= sign * e[k]
            if key in initial and k in ("amount", "ipn"):
                history = revisions[key]
                source = next(
                    (c["before"] for d, c in history if d > e["date"]),
                    history[-1][1]["after"],
                )
                kind = e["incomeType"]
                original = ceilings(source, regimes[key]).get(kind, {})
                paid = initial[key][kind][k] - part[k]
                # A return can partially unwind excess already held.
                if sign > 0 and e[k]:
                    require(paid <= original.get(k, 0), "splitExceedsAccrual")
            else:
                require(part[k] >= 0, "splitExceedsAccrual")
    return lots


def income_balances(lots):
    return [
        dict(
            person=name,
            period=period,
            incomeType=kind,
            balance=b["amount"],
            ipnPending=b["ipn"],
            opvPending=b["opv"],
            grossPending=b["paidIncome"],
        )
        for (name, period), group in sorted(lots.items())
        for kind, b in group.items()
    ]


def reconcile_remittances(report):
    """Treasury transfers settle a recognition month, while the bank keeps its dates."""
    recognized = report["recognized"]
    for month, bucket in report["cash"].items():
        if bucket["remitted"]:
            recognized.setdefault(month, dict(ipn=0, opv=0, paidIncome=0))
    if any(e.get("treatment") == "original" for e in report["journal"]):
        report["warnings"] = [w for w in report["warnings"] if w != "remittanceReview"]
    for month, row in recognized.items():
        remitted = report["cash"][month]["remitted"]
        row["remitted"] = remitted
        if row["ipn"] is None:
            row.update(excess=None, outstanding=None)
            continue
        gap = row["ipn"] - remitted
        row.update(excess=max(-gap, 0), outstanding=max(gap, 0))
        if gap < 0 and "remittanceReview" not in report["warnings"]:
            report["warnings"].append("remittanceReview")
