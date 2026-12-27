"""Apply dated bank facts to explicit person/accrual keys. Amounts in tiyn."""

import json
import re
from datetime import datetime
from itertools import groupby

from lean_bridge import rule
from collections import defaultdict
from zup import identifier

PARTS = ("ipn", "opv", "paidIncome")


def require(condition, message):
    if not condition:
        raise ValueError(message)


def period(value):
    require(
        isinstance(value, str) and re.fullmatch(r"20[0-9]{2}-(0[1-9]|1[0-2])", value),
        "invalidPeriod",
    )
    return value


def day(value):
    require(type(value) is int and 20230101 <= value <= 20271231, "invalidDate")
    return datetime.strptime(str(value), "%Y%m%d").strftime("%Y-%m")


def nominal(label):
    year, month = map(int, label.split("-"))
    return (year + (month == 12)) * 10000 + (month % 12 + 1) * 100 + 25


def documents(items, as_of, seen, duplicates):
    require(isinstance(items, list), "invalidDocuments")
    result = []
    for e in items:
        require(isinstance(e, dict), "invalidDocument")
        key = identifier(e["id"])
        day(e["date"])
        require(e["date"] <= as_of, "futureDocument")
        fingerprint = json.dumps(e, sort_keys=True)
        if key in seen:
            require(seen[key] == fingerprint, "conflictingDocument")
            duplicates.append(key)
        else:
            seen[key] = fingerprint
            result.append(e)
    return sorted(result, key=lambda e: (e["date"], e.get("kind") == "return"))


def opening_rows(opening, first):
    require(isinstance(opening, list), "missingOpening")
    for x in opening:
        require(
            isinstance(x, dict)
            and set(x) - {"incomeType", "components", "originStatus"}
            == {"person", "period", "net", "ipn", "opv"}
            and x.get("incomeType", "wage")
            in ("wage", "contract", "mixed", "single", "nonresident"),
            "invalidOpening",
        )
        identifier(x["person"])
        require(
            period(x["period"]) < first
            and type(x["net"]) is int
            and all(type(x[k]) is int and x[k] >= 0 for k in ("ipn", "opv")),
            "invalidOpening",
        )
        if "originStatus" in x:
            origin = x["originStatus"]
            require(
                set(origin) == {"citizenship", "tax", "basis"}
                and isinstance(origin["citizenship"], str)
                and re.fullmatch("[A-Z]{2}", origin["citizenship"])
                and origin["tax"] in ("resident", "nonresident")
                and x.get("incomeType")
                == ("nonresident" if origin["tax"] == "nonresident" else "wage"),
                "invalidOriginStatus",
            )
            identifier(origin["basis"])
        yield dict(x, opening=True, paid=0, warnings=[])


def embedded(register):
    for emp in register["employees"]:
        src = emp["ledger"].get("source", {})
        payments = src.get("advances", [])
        if src.get("mode") == "benefits":
            payments = [(m["month"], m["advances"]) for m in src["account"]["months"]]
        for ym, pairs in payments:
            for doc, amount in pairs:
                yield doc, (emp["person"], f"{ym // 100}-{ym % 100:02}", amount)


def summarize(rows):
    return rule(
        "sumFields",
        dict(
            rows=rows, fields=["net", "paid", "returned", "due", "overpaid", "balance"]
        ),
    )


def apply_cash(rows, register, opening, events, as_of):
    cutoff = day(as_of)
    first = min(r["period"] for r in rows)
    accounts = {}
    warnings = set()
    for row in [*opening_rows(opening, first), *rows]:
        key = row["person"], row["period"]
        require(key not in accounts and key[1] <= cutoff, "invalidAccrual")
        # The embedded advance must be proved by a dated payment, never counted twice.
        accounts[key] = dict(
            row, paid=0, returned=0, paidIncome=0, ipnPaid=0, opvPaid=0
        )
        warnings.update(row["warnings"])
    monthly = defaultdict(list)
    by_account = defaultdict(list)
    claims = defaultdict(list)

    # Third-party transfers must never enter the employee bank account.
    expected_transfers = {}
    for row in rows:
        for order in row.get("collection", {}).get("orders", []):
            if order["transferred"]:
                ref = identifier(order["transferRef"])
                require(ref not in expected_transfers, "duplicateTransfer")
                expected_transfers[ref] = (
                    row["person"],
                    row["period"],
                    order["id"],
                    order["transferred"],
                )
    transfer_dates = {}
    pay_dates = {}
    lots = {}
    journal = []
    remitted = {}
    for e in events:
        amount = e["amount"]
        require(type(amount) is int and amount > 0, "invalidAmount")
        label = day(e["date"])
        kind = e["kind"]
        if kind == "collection":
            require(
                set(e) == {"id", "date", "kind", "amount", "period", "person", "order"}
                and period(e["period"]) <= label
                and expected_transfers.pop(e["id"], None)
                == (e["person"], e["period"], e["order"], amount),
                "transferEvidence",
            )
            transfer_dates[e["id"]] = e["date"]
            journal.append(e)
            continue
        if kind == "remit":
            require(
                set(e) == {"id", "date", "kind", "amount", "month"}
                and "2023-01" <= period(e["month"]) <= label,
                "invalidRemittance",
            )
            monthly[e["month"]].append(e)
            remitted[label] = remitted.get(label, 0) + amount
            journal.append(e)
            continue
        require(kind in ("payment", "return"), "invalidKind")
        keys = {"id", "kind", "date", "amount", "person", "period"}
        if kind == "return":
            keys.add("reference")
        known = set(e) == keys.union(PARTS)
        require(known or set(e) == keys, "invalidAllocation")
        key = identifier(e["person"]), period(e["period"])
        require(key in accounts and key[1] <= label, "unallocatedPayment")
        row = accounts[key]
        if not known:
            warnings.add("missingAllocation")
        vector = {k: e.get(k, 0) for k in PARTS}
        require(
            all(type(v) is int and v >= 0 for v in vector.values()), "invalidAllocation"
        )
        if kind == "payment":
            pay_dates.setdefault(key, []).append(e["date"])
            lots[e["id"]] = (key, amount)
        else:
            identifier(e["reference"])
        by_account[key].append(e)
        monthly[label].append(e)
        journal.append(e)
    for (person, _), closing in accounts.items():
        for debt in closing.get("leaveDebts", []):
            c = debt["claim"]
            if c["paidNet"]:
                ref = c["payment"]
                require(
                    ref in lots and lots[ref][0][0] == person, "leavePaymentEvidence"
                )
                claims[lots[ref][0]].append(debt)
    trace = {}
    for key, account in accounts.items():
        stream = by_account[key]
        flow = rule(
            "cashflow",
            dict(
                account,
                events=stream,
                claims=claims[key],
                orders=account.get("collection", {}).get("orders", []),
            ),
        )
        warnings.update(flow["warnings"])
        account.update(flow["account"])
        trace.update(
            (e["id"], b) for e, b in zip(stream, flow["balances"], strict=True)
        )
    journal = [
        dict(e, balance=trace[e["id"]]) if e["id"] in trace else e for e in journal
    ]
    require(not expected_transfers, "transferEvidence")
    for doc, (person, month, amount) in embedded(register):
        require(
            doc in lots and lots[doc][0] == (person, month) and lots[doc][1] == amount,
            "advanceEvidence",
        )
    # A single observed payday is unambiguous. Multiple tranches and
    # transfers covering earlier periods require documentary review.
    for key, row in accounts.items():
        for order in row.get("collection", {}).get("orders", []):
            if order["kind"] != "alimony" or not order["taken"]:
                continue
            dates = pay_dates.get(key, [])
            if len(dates) != 1 or order["priorUnremitted"] or row["returned"]:
                warnings.add("alimonyDateReview")
                continue
            start = datetime.strptime(str(dates[0]), "%Y%m%d")
            stop = datetime.strptime(
                str(transfer_dates.get(order.get("transferRef"), as_of)), "%Y%m%d"
            )
            if (stop - start).days > 3 or (
                order["unremitted"]
                and (datetime.strptime(str(as_of), "%Y%m%d") - start).days > 3
            ):
                warnings.add("lateAlimonyReview")
    ordered = [accounts[k] for k in sorted(accounts)]
    cash = {}
    for label, stream in monthly.items():
        item = rule("cashMonth", stream)
        if item["excess"]:
            warnings.add("remittanceReview")
        cash[label] = dict(item, nominalDeadline=nominal(label))

    by_person = {
        person: summarize(list(group))
        for person, group in groupby(ordered, key=lambda row: row["person"])
    }
    totals = summarize(ordered)
    return dict(
        remittedByDate=remitted,
        accounts=ordered,
        byPerson=by_person,
        totals=totals,
        cash=dict(sorted(cash.items())),
        journal=journal,
        warnings=sorted(warnings),
    )
