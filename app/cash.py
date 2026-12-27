"""Apply dated bank facts to explicit person/accrual keys. Amounts in tiyn."""

import json
import re
from datetime import datetime
from itertools import groupby

from replay import invoke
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


def apply_recoveries(accounts, lots, events):
    # A deduction credits the original overpayment, never a bank return.
    used = set()
    for (person,_), closing in accounts.items():
        for debt in closing.get("leaveDebts", []):
            claim = debt["claim"]
            if not claim["paidNet"]:
                continue
            ref = claim["payment"]
            payment = next((e for e in events if e["id"] == ref), None)
            # A later return requires a new reconciliation. It cannot justify
            # retroactively reducing the confirmed balance at the order date.
            require(not any(e["kind"] == "return" and e["reference"] == ref
                            and e["date"] > claim["date"] for e in events),
                    "leaveReturnTimingReview")
            require(ref in lots and ref not in used and payment["date"] <= claim["date"] and
                    lots[ref][0][0] == person and lots[ref][2] == claim["paidNet"] and
                    lots[ref][1]["amount"] == claim["paidNet"] - claim["returned"],
                    "leavePaymentEvidence")
            used.add(ref)
            row = accounts[lots[ref][0]]
            require(not row.get("opening"), "leavePaymentEvidence")
            # Later salary tranches cannot establish a debt on an earlier date.
            paid_at_act = sum(e["amount"] if e["kind"]=="payment" else -e["amount"]
                              for e in events if e["kind"] in ("payment","return")
                              and (e["person"],e["period"]) == lots[ref][0] and e["date"] <= claim["date"])
            row["paidAtRecovery"] = min(row.get("paidAtRecovery", paid_at_act), paid_at_act)
            row["recovered"] = row.get("recovered",0) + debt["taken"]
            row["claimed"] = row.get("claimed",0) + debt["principal"]
    for row in accounts.values():
        if "claimed" in row:
            same_month = sum(o["taken"] for o in row.get("collection",{}).get("orders",[])
                             if o["kind"] == "recalledLeave")
            available = min(row["paidAtRecovery"],row["paid"]-row["returned"])
            require(row["claimed"] <= max(0, available-row["net"]-same_month),
                    "leaveOverpaymentReview")


def apply_cash(rows, register, opening, events, as_of):
    cutoff = day(as_of)
    first = min(r["period"] for r in rows)
    accounts = {}
    warnings = set()
    for row in [*opening_rows(opening, first), *rows]:
        key = row["person"], row["period"]
        require(key not in accounts and key[1] <= cutoff, "invalidAccrual")
        # The embedded advance must be proved by a dated payment, never counted twice.
        accounts[key] = dict(row, paid=0, returned=0, paidIncome=0, ipnPaid=0, opvPaid=0)
        warnings.update(row["warnings"])
    cash = {}

    def bucket(label):
        return cash.setdefault(
            label,
            dict(
                paid=0,
                returned=0,
                ipn=0,
                opv=0,
                paidIncome=0,
                remitted=0,
                nominalDeadline=nominal(label),
            ),
        )

    # Third-party transfers must never enter the employee bank account.
    expected_transfers = {}
    for row in rows:
        for order in row.get("collection", {}).get("orders", []):
            if order["transferred"]:
                ref = identifier(order["transferRef"])
                require(ref not in expected_transfers, "duplicateTransfer")
                expected_transfers[ref] = (
                    row["person"], row["period"], order["id"], order["transferred"]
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
            require(set(e) == {"id", "date", "kind", "amount", "period", "person", "order"}
                    and period(e["period"]) <= label
                    and expected_transfers.pop(e["id"], None)
                    == (e["person"], e["period"], e["order"], amount), "transferEvidence")
            transfer_dates[e["id"]] = e["date"]
            journal.append(e)
            continue
        if kind == "remit":
            require(
                set(e) == {"id", "date", "kind", "amount", "month"}
                and "2023-01" <= period(e["month"]) <= label,
                "invalidRemittance",
            )
            bucket(e["month"])["remitted"] += amount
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
        require(all(type(v) is int and v >= 0 for v in vector.values()), "invalidAllocation")
        if kind == "payment":
            pay_dates.setdefault(key, []).append(e["date"])
            lots[e["id"]] = (key, dict(vector, amount=amount), amount)
        else:
            ref = identifier(e["reference"])
            require(ref in lots and lots[ref][0] == key, "invalidReturn")
            remaining = lots[ref][1]
            for k, v in dict(vector, amount=amount).items():
                require(v <= remaining[k], "returnExceedsPayment")
                remaining[k] -= v
            if any(vector.values()):
                warnings.add("returnTaxReview")
        sign = 1 if kind == "payment" else -1
        field = "paid" if sign == 1 else "returned"
        row[field] += amount
        b = bucket(label)
        b[field] += amount
        for k, v in vector.items():
            b[k] += sign * v
        row["paidIncome"] += sign * vector["paidIncome"]
        if vector["ipn"] + vector["opv"] > vector["paidIncome"] or (
            "gross" in row and row["paidIncome"] > row["gross"]
        ):
            warnings.add("incomeAllocationReview")
        row["ipnPaid"] += sign * vector["ipn"]
        row["opvPaid"] += sign * vector["opv"]
        journal.append(dict(e, balance=row["net"] - row["paid"] + row["returned"]))
    require(not expected_transfers, "transferEvidence")
    for doc, (person, month, amount) in embedded(register):
        require(
            doc in lots and lots[doc][0] == (person, month) and lots[doc][2] == amount,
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
            stop = datetime.strptime(str(transfer_dates.get(order.get("transferRef"), as_of)), "%Y%m%d")
            if (stop - start).days > 3 or (
                order["unremitted"] and (datetime.strptime(str(as_of), "%Y%m%d") - start).days > 3
            ):
                warnings.add("lateAlimonyReview")
    apply_recoveries(accounts, lots, events)
    ordered = [accounts[k] for k in sorted(accounts)]
    result = invoke(
        dict(
            mode="balances", items=[dict(net=r["net"] + r.get("recovered",0),
                                         paid=r["paid"], returned=r["returned"]) for r in ordered]
        )
    )
    require("error" not in result, "balanceFailure")
    for r, pair in zip(ordered, result["items"], strict=True):
        r.update(pair)
        r["balance"] = r["due"] - r["overpaid"]
        for name in ("ipn", "opv"):
            gap = r[name] - r[name + "Paid"]
            r[name + "Pending"] = gap
            if gap < 0 or (gap and not r["due"]):
                warnings.add("withholdingReview")
        if r["overpaid"]:
            warnings.add("overpaymentReview")
    for item in cash.values():
        diff = item["ipn"] - item["remitted"]
        item.update(outstanding=max(diff, 0), excess=max(-diff, 0))
        if diff < 0:
            warnings.add("remittanceReview")

    def summarize(rows):
        return {
            k: sum(r[k] for r in rows)
            for k in ("net", "paid", "returned", "due", "overpaid", "balance")
        }

    by_person = {
        person: summarize(list(group))
        for person, group in groupby(ordered, key=lambda row: row["person"])
    }
    totals = summarize(ordered)
    require(all(totals[k] == result[k] for k in ("due", "overpaid")), "inconsistentTotals")
    return dict(
        remittedByDate=remitted,
        accounts=ordered,
        byPerson=by_person,
        totals=totals,
        cash=dict(sorted(cash.items())),
        journal=journal,
        warnings=sorted(warnings),
    )
