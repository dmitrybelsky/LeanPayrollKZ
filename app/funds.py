"""Tie each obligation to the actual payroll month and statutory trigger."""

from collections import defaultdict
from cash import day, period, require
from replay import invoke
from zup import identifier
from lean_bridge import rule


def number(label):
    return int(period(label).replace("-", ""))


def restate_single_payments(events, versions):
    result = rule("fundProjection", dict(events=events, versions=versions))
    return result["events"], result["log"]


def commitments(reg, rows, events, config):
    obligations = defaultdict(int)
    pending = []
    splits = {}
    for entry in config["allocations"]:
        require(
            isinstance(entry, dict)
            and set(entry) == {"payment", "amounts"}
            and isinstance(entry["amounts"], dict),
            "invalidFundAllocation",
        )
        doc = identifier(entry["payment"])
        require(doc not in splits, "duplicateFundAllocation")
        require("so" not in entry["amounts"], "serviceSOByAct")
        splits[doc] = entry["amounts"]
    lots = defaultdict(list)
    for e in events:
        if e["kind"] in ("payment", "return"):
            lots[e["person"], e["period"]].append(e)
    for row in rows:
        person, label = row["person"], row["period"]
        key = person, label
        month = number(label)
        stream = []
        for e in lots.pop(key, []):
            item = {
                k: e[k]
                for k in ("id", "kind", "date", "reference", "paidIncome", "ipn", "opv")
                if k in e
            }
            if e["id"] in splits:
                item["allocation"] = splits.pop(e["id"])
            stream.append(item)
        result = rule("fundLots", dict(row=row, month=month, events=stream))
        for entry in result["entries"]:
            obligations[person, month, entry["month"], entry["fund"]] += entry["amount"]
        if result["pending"]:
            pending.append(dict(person=person, period=month, amounts=result["pending"]))
    require(not lots, "openingPaymentReview")
    require(not splits, "orphanFundAllocation")
    return obligations, pending


def fund_report(config, reg, rows, events, as_of, seen, versions):
    require(
        isinstance(config, dict)
        and set(config) - {"extension", "monitoring"}
        == {"opening", "allocations", "transfers"},
        "invalidFunds",
    )
    require(
        all(
            isinstance(config[k], list) for k in ("opening", "allocations", "transfers")
        ),
        "invalidFunds",
    )
    projected, log = restate_single_payments(events, versions)
    obligations, pending = commitments(reg, rows, projected, config)
    lots = [
        dict(person=p, period=t, month=m, fund=f, amount=n)
        for (p, t, m, f), n in obligations.items()
    ]
    for doc in config["transfers"]:
        identifier(doc["id"])
        day(doc["date"])
    items = rule(
        "distributeFunds",
        dict(
            obligations=lots,
            opening=config["opening"],
            transfers=config["transfers"],
            asOf=as_of,
            seen=list(seen),
            first=min(number(r["period"]) for r in rows),
            remits=[
                dict(e, month=number(e["month"]))
                for e in events
                if e["kind"] == "remit"
            ],
        ),
    )
    for item in items:
        identifier(item["person"])
        identifier(item["fund"])
    items.sort(key=lambda r: (r["person"], r["period"], r["month"], r["fund"]))
    params = {k: config[k] for k in ("extension", "monitoring") if k in config}
    result = invoke(dict(mode="funds", items=items, asOf=as_of, **params))
    if "error" in result:
        raise ValueError(result["error"])
    return dict(
        restatements=log,
        pending=pending,
        documents=config["transfers"],
        **summary(result["items"]),
        **params,
    )


def summary(items):
    return rule("fundSummary", items)
