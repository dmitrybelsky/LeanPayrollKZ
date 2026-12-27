"""Tie each obligation to the actual payroll month and statutory trigger."""

from collections import defaultdict
from cash import day, period, require
from replay import invoke
from zup import identifier
from lean_bridge import rule


def number(label):
    return int(period(label).replace("-", ""))


def restate_single_payments(events, versions):
    """For a revised, fully paid month retain the bank facts and project corrected obligations."""
    revisions = {}
    for v in versions:
        for change in v["changes"]:
            key = v["person"], change["period"]
            revisions.setdefault(key, []).append((v["date"], v["id"], change))
    counts = defaultdict(int)
    for e in events:
        if e["kind"] in ("payment", "return"):
            counts[e["person"], e["period"]] += 1
    by_type = defaultdict(int)
    for e in events:
        if e["kind"] in ("payment", "return"):
            by_type[e["person"], e["period"], e.get("incomeType")] += 1
    projected, log = [], []
    for e in events:
        key = e.get("person"), e.get("period")
        kind = e.get("incomeType")
        separate = kind in ("wage", "contract") and by_type[key + (kind,)] == 1
        if (
            e["kind"] == "payment"
            and (counts[key] == 1 or separate)
            and key in revisions
        ):
            updates = [
                (date, doc, c) for date, doc, c in revisions[key] if date > e["date"]
            ]
            if updates:
                before, after = updates[0][2]["before"], updates[-1][2]["after"]
                projection = rule(
                    "restatePayment",
                    dict(
                        event=e,
                        before=before,
                        after=after,
                        separate=separate,
                        only=counts[key] == 1,
                    ),
                )
                if "log" in projection:
                    log.append(
                        dict(
                            projection["log"],
                            payment=e["id"],
                            corrections=[doc for _, doc, _ in updates],
                        )
                    )
                e = projection["event"]
        projected.append(e)
    return projected, log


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
    postings = distribute(
        config, obligations, as_of, seen, min(number(r["period"]) for r in rows)
    )
    for e in events:
        if e["kind"] != "remit":
            continue
        refs = [k for k in obligations if k[2:] == (number(e["month"]), "ipn")]
        require(len(refs) == 1, "remitAllocationRequired")
        postings[refs[0]].append(
            dict(id="remit/" + e["id"], date=e["date"], amount=e["amount"], kind="pay")
        )
    items = [
        dict(person=p, period=t, month=m, fund=f, amount=n, events=postings[p, t, m, f])
        for (p, t, m, f), n in sorted(obligations.items())
    ]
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


def distribute(config, obligations, as_of, seen, first):
    """Conserve the document total; only an explicit, paired offset moves a credit."""

    def key(line, fund):
        require(
            isinstance(line, dict) and set(line) == {"person", "period", "month"},
            "invalidFundKey",
        )
        require(
            type(line["month"]) is int and type(line["period"]) is int, "invalidFundKey"
        )
        return (
            identifier(line["person"]),
            line["period"],
            line["month"],
            identifier(fund),
        )

    for opening in config["opening"]:
        require(
            isinstance(opening, dict) and {"amount", "fund"} <= set(opening),
            "invalidFundOpening",
        )
        ref = key(
            {k: v for k, v in opening.items() if k not in ("amount", "fund")},
            opening["fund"],
        )
        require(
            ref not in obligations
            and ref[1] < first
            and type(opening["amount"]) is int
            and opening["amount"] >= 0,
            "invalidFundOpening",
        )
        obligations[ref] = opening["amount"]
    entries = defaultdict(list)
    ids = set(seen)
    for doc in config["transfers"]:
        require(isinstance(doc, dict), "invalidFundDocument")
        name = identifier(doc["id"])
        require(name not in ids, "duplicateFundDocument")
        ids.add(name)
        day(doc["date"])
        kind = doc["kind"]
        n = doc["amount"]
        fields = {"id", "date", "kind", "amount", "fund"}
        require(
            doc["date"] <= as_of and type(n) is int and n > 0, "invalidFundDocument"
        )

        def post(ref, action, value, code):
            require(ref in obligations, "unknownFundItem")
            entries[ref].append(
                dict(kind=action, amount=value, id=code, date=doc["date"])
            )

        if kind == "offset":
            require(
                set(doc) == fields | {"source", "target"}
                and doc["source"] != doc["target"],
                "invalidOffset",
            )
            for field, action in [("source", "offsetOut"), ("target", "offsetIn")]:
                post(key(doc[field], doc["fund"]), action, n, "offset/" + name)
            continue
        require(
            kind in ("pay", "refund", "penaltyPay", "penaltyRefund")
            and set(doc) == fields | {"parts"}
            and isinstance(doc["parts"], list)
            and doc["parts"],
            "invalidFundDocument",
        )
        total = 0
        unique = set()
        for i, part in enumerate(doc["parts"]):
            require(
                isinstance(part, dict)
                and type(part["amount"]) is int
                and part["amount"] > 0,
                "invalidFundPart",
            )
            ref = key({k: v for k, v in part.items() if k != "amount"}, doc["fund"])
            require(ref not in unique, "duplicateFundPart")
            unique.add(ref)
            post(ref, kind, part["amount"], f"{i + 1}/{name}")
            total += part["amount"]
        require(total == n, "unbalancedFundDocument")
    return entries


def sync_ipn(report):
    """Project new treasury documents once into the legacy monthly cash view."""
    for item in report["funds"]["items"]:
        if item["fund"] != "ipn":
            continue
        ym = item["month"]
        label = f"{ym // 100}-{ym % 100:02}"
        for entry in item["events"]:
            if entry["id"].startswith("remit/") or entry["kind"].startswith("penalty"):
                continue
            n = entry["amount"] * (
                -1 if entry["kind"] in ("refund", "offsetOut") else 1
            )
            if entry["kind"] == "pay":
                cash_date = day(entry["date"])
                by_date = report["remittedByDate"]
                by_date[cash_date] = by_date.get(cash_date, 0) + n
            if label in report["cash"]:
                c = report["cash"][label]
                c["remitted"] += n
                delta = c["ipn"] - c["remitted"]
                c.update(outstanding=max(0, delta), excess=max(0, -delta))
