"""Local accrual journal. Integer tiyn. Never sends entries to an accounting system."""

import argparse
import calendar
import json
import subprocess
import sys
from collections import defaultdict

from accounting_report import export, page
from cash import day, require
from register import payroll
from report import BINARY, unique
from zup import identifier


def chart(ym):
    return dict(
        gross="3350",
        opv="3220",
        ipn="3120",
        vosms="3230",
        so="3210",
        sn="3150",
        oppv="3220",
        oosms="3230",
        opvr="3250" if ym >= 202501 else "3220",
        collected="3380",
    )


def costs(ym):
    return dict(
        admin="7030" if ym >= 202701 else "7210",
        sales="7020" if ym >= 202701 else "7110",
        production="8110",
        auxiliary="8310",
        overhead="8410",
    )


EMPLOYER = ("opvr", "oppv", "oosms", "so", "sn")
HELD = ("opv", "vosms", "ipn", "collected")


def post(entries, dimensions, kind, debit, credit, amount):
    if not amount:
        return
    if amount < 0:
        debit, credit = credit, debit
    entries.append(
        dict(dimensions, kind=kind, debit=debit, credit=credit, amount=abs(amount))
    )


def trial(entries, opening=0):
    accounts = defaultdict(lambda: dict(debit=0, credit=0))
    for j in entries:
        for side in ("debit", "credit"):
            accounts[j[side]][side] += j["amount"]
    if opening:
        accounts["3430"]["openingCredit"] = opening
    for a in accounts.values():
        a["creditMovement"] = a["credit"] - a["debit"]
        a["creditBalance"] = a["creditMovement"] + a.get("openingCredit", 0)
    require(sum(a["creditMovement"] for a in accounts.values()) == 0, "unbalanced")
    return dict(accounts)


def key(row):
    return tuple(identifier(row[k]) for k in ("person", "contract", "department"))


def directions(rules, ym):
    result = {}
    for r in rules:
        k = key(r)
        require(
            k not in result
            and set(r) - {"reserveBP"}
            == {"person", "contract", "department", "targets"},
            "invalidDistribution",
        )
        parts = {}
        for t in r["targets"]:
            require(
                set(t) == {"cost", "bp", "project"}
                and t["cost"] in costs(ym)
                and type(t["bp"]) is int
                and 0 < t["bp"] <= 10000,
                "invalidDistribution",
            )
            dest = (identifier(t["project"]), costs(ym)[t["cost"]])
            require(dest not in parts, "invalidDistribution")
            parts[dest] = t["bp"]
        require(sum(parts.values()) == 10000, "invalidDistribution")
        result[k] = dict(sorted(parts.items()))
    return result


def split(amount, weights):
    # Allocate residual tiyn by largest remainder, resolving ties by analytic key.
    total = sum(weights.values())
    require(total > 0 or amount == 0, "allocationBase")
    if not total:
        return {k: 0 for k in weights}
    shares = {k: abs(amount) * w // total for k, w in weights.items()}
    order = sorted(weights, key=lambda k: (-(abs(amount) * weights[k] % total), k))
    for k in order[: abs(amount) - sum(shares.values())]:
        shares[k] += 1
    return {k: v if amount >= 0 else -v for k, v in shares.items()}


def amounts(rows):
    result = defaultdict(lambda: defaultdict(int))
    for row in rows:
        row = dict(row, collected=row.get("collection", {}).get("total", 0))
        require(
            sum(row[f] for f in HELD) == row["withheld"] == row["gross"] - row["net"],
            "withholdingMismatch",
        )
        fields = ("gross", *EMPLOYER, *HELD)
        parts = row.get("allocations", [row])
        for part in parts:
            k = key(dict(part, person=row["person"]))
            for field in fields:
                result[k][field] += part.get(field, 0)
        for f in fields:
            require(
                sum(p.get(f, 0) for p in parts) == row.get(f, 0), "allocationMismatch"
            )
    return result


def checked_inventory(request):
    result = json.loads(
        subprocess.check_output(
            [BINARY], input=json.dumps(request).encode(), timeout=30
        )
    )
    if "error" in result:
        raise ValueError(result["error"])
    return result


def check_opening(q, positions):
    if "priorInventories" not in q:
        return
    require(positions, "reserveOpeningMismatch")
    ym = q["month"]
    previous = ym - (89 if ym % 100 == 1 else 1)
    cutoff = previous * 100 + calendar.monthrange(*divmod(previous, 100))[1]
    expected = {}
    employees = {
        e["person"]: e["ledger"]["birthYear"] for e in q["register"]["employees"]
    }
    for inv in q["priorInventories"]:
        person = identifier(inv["person"])
        require(
            inv["mode"] == "inventory"
            and inv["asOf"] == cutoff
            and employees.pop(person, None) == inv["birthYear"],
            "reserveOpeningMismatch",
        )
        before = checked_inventory(inv)
        require(before["status"] == "ready", "reserveOpeningMismatch")
        for row in before["items"]:
            expected[person, row["contract"]] = row["value"], row["burden"]
    for pair, (_, item) in positions.items():
        new = item["book"]["start"] // 100 == ym and not item["book"].get("opening")
        require(
            expected.pop(pair, (0, 0) if new else None)
            == (item["opening"], item["openingCharges"]),
            "reserveOpeningMismatch",
        )
    require(not any(a or b for a, b in expected.values()), "reserveOpeningMismatch")


def inventory_rows(q, balances):
    if "inventories" not in q:
        return [], {}
    employees = {
        e["person"]: e["ledger"]["birthYear"] for e in q["register"]["employees"]
    }
    reports = []
    positions = {}
    for request in q["inventories"]:
        person = identifier(request["person"])
        require(
            request["mode"] == "inventory"
            and employees.pop(person, None) == request["birthYear"]
            and request["asOf"]
            == q["month"] * 100 + calendar.monthrange(*divmod(q["month"], 100))[1],
            "inventoryScope",
        )
        result = checked_inventory(request)
        reports.append(result)
        inputs = {x["contract"]: x for x in request["items"]}
        for row in result["items"]:
            contract = identifier(row["contract"])
            identifier(row["document"])
            if any(
                k[:2] == (person, contract) and r["oppv"] for k, r in balances.items()
            ):
                require(
                    "professional" in inputs[contract]
                    and request["forecast"].get("evidence", "").strip(),
                    "professionalReserveReview",
                )
            positions[person, contract] = row, inputs[contract]
    require(
        not employees and set(positions) == {k[:2] for k in balances}, "inventoryScope"
    )
    return reports, positions


def leave_facts(q, balances, positions):
    totals = defaultdict(lambda: defaultdict(int))
    documents = set()
    for fact in q.get("leaveAccruals", []):
        k = key(fact)
        doc = identifier(fact["document"])
        require(
            set(fact)
            == {
                "person",
                "contract",
                "department",
                "document",
                "date",
                "gross",
                *EMPLOYER,
            }
            and k in balances
            and k[:2] in positions
            and (k, doc) not in documents
            and day(fact["date"]) == day(q["month"] * 100 + 1),
            "leaveAccrualMismatch",
        )
        documents.add((k, doc))
        for f in ("gross", *EMPLOYER):
            require(type(fact[f]) is int and fact[f] >= 0, "leaveAccrualMismatch")
            totals[k][f] += fact[f]
            require(totals[k][f] <= balances[k][f], "reserveUseExceedsPayroll")
    return totals


def reserve_shares(balances, positions, facts, basis):
    # Use salary and contributions separately. Spread consumed amounts only
    # over payroll credits that really exist for this contract.
    used = defaultdict(int)
    adjustments = defaultdict(list)
    for pair, (row, source) in positions.items():
        amounts = {k: r for k, r in balances.items() if k[:2] == pair}
        for fields, actual, applied in [
            (("gross",), "used", "applied"),
            (EMPLOYER, "usedCharges", "appliedCharges"),
        ]:
            weights = {(k, f): facts[k][f] for k in amounts for f in fields}
            require(source[actual] == sum(weights.values()), "leaveAccrualMismatch")
            used.update(split(row[applied], weights))
        weights = {k: r["gross"] for k, r in amounts.items()}
        if weights.keys() & basis.keys():
            require(
                weights.keys() <= basis.keys()
                and all(type(basis[k]) is int and basis[k] >= 0 for k in weights)
                and sum(basis[k] for k in weights) == 10000,
                "invalidReserveDistribution",
            )
            weights = {k: basis[k] for k in weights}
        if len(weights) == 1:
            weights = {next(iter(weights)): 1}
        for name, value in (
            ("reservePay", row["value"] - source["opening"] + row["applied"]),
            (
                "reserveCharges",
                row["burden"] - source["openingCharges"] + row["appliedCharges"],
            ),
        ):
            for k, v in split(value, weights).items():
                adjustments[k].append((name, v))
    return used, adjustments


def post_payments(entries, payments, rows, label, accounts):
    due = {}
    seen = set()
    for row in rows:
        person = row["person"]
        due[person, "salary"] = row["net"]
        for kind in (*EMPLOYER, "ipn", "opv", "vosms"):
            due[person, kind] = row[kind]
    for event in payments:
        require(
            set(event) == {"person", "kind", "amount", "date", "document", "account"}
            and day(event["date"]) == label
            and event["account"] in ("1010", "1030")
            and type(event["amount"]) is int
            and event["amount"] > 0,
            "invalidPayment",
        )
        doc = identifier(event["document"])
        require(doc not in seen, "duplicatePayment")
        seen.add(doc)
        person, kind = event["person"], event["kind"]
        key = person, kind
        require(
            key in due and (kind == "salary" or event["account"] == "1030"),
            "invalidPayment",
        )
        due[key] -= event["amount"]
        require(due[key] >= 0, "paymentExceedsDue")
        post(
            entries,
            dict(person=person, date=event["date"], document=doc),
            "payment:" + kind,
            "3350" if kind == "salary" else accounts[kind],
            event["account"],
            event["amount"],
        )
    for r in rows:
        require(r["net"] - due[r["person"], "salary"] >= r["paid"], "advanceEvidence")
    return sum(due[r["person"], "salary"] for r in rows)


def journal(q):
    require(
        isinstance(q, dict)
        and {"register", "month", "document", "rules"} <= set(q)
        and set(q)
        <= {
            "register",
            "month",
            "document",
            "rules",
            "inventories",
            "priorInventories",
            "leaveAccruals",
            "payments",
        }
        and type(q["month"]) is int
        and all(
            isinstance(q.get(k, []), list)
            for k in (
                "rules",
                "inventories",
                "priorInventories",
                "leaveAccruals",
                "payments",
            )
        ),
        "accountingInput",
    )
    ym = q["month"]
    label = day(ym * 100 + 1)
    accounts = chart(ym)
    document = identifier(q["document"])
    rows = [x for x in payroll(q["register"]) if x["period"] == label]
    require(len(rows) == len(q["register"]["employees"]), "accountingScope")
    for emp in q["register"]["employees"]:
        ledger = emp["ledger"]
        month = next(m for m in ledger["months"] if m["month"] == ym)
        require(
            month["regime"] == "company"
            and "services" not in month
            and "leaveRecovery" not in ledger
            and "expenses" not in month
            and "familyClaim" not in month,
            "accountingProfile",
        )
    rules = directions(q["rules"], ym)
    balances = amounts(rows)
    require(balances and set(rules) == set(balances), "costScope")
    reserves, positions = inventory_rows(q, balances)
    check_opening(q, positions)
    basis = {key(r): r["reserveBP"] for r in q["rules"] if "reserveBP" in r}
    require(not basis or positions, "invalidReserveDistribution")
    used, adjustments = reserve_shares(
        balances, positions, leave_facts(q, balances, positions), basis
    )
    entries = []
    subtotals = defaultdict(int)
    for k, r in sorted(balances.items()):
        person, contract, department = k
        dimensions = dict(
            person=person, contract=contract, department=department, document=document
        )

        def expense_lines(field, value, credit, dims):
            for (project, expense), part in split(value, rules[k]).items():
                post(entries, dict(dims, project=project), field, expense, credit, part)
                subtotals[department, project, expense] += part

        basis = dict(dimensions)
        if k[:2] in positions:
            basis["document"] = positions[k[:2]][0]["document"]
        for field in ("gross", *EMPLOYER):
            portion = used[k, field]
            post(
                entries,
                basis,
                "leaveUse" if field == "gross" else "chargeUse:" + field,
                "3430",
                accounts[field],
                portion,
            )
            expense_lines(field, r[field] - portion, accounts[field], dimensions)
        for name, change in adjustments[k]:
            expense_lines(name, change, "3430", basis)
        for field in HELD:
            post(entries, dimensions, field, "3350", accounts[field], r[field])
    costs_report = [
        dict(department=d, project=p, account=a, amount=v)
        for (d, p, a), v in sorted(subtotals.items())
    ]
    opening = sum(x["opening"] for x, _ in positions.values())
    target = sum(x["total"] for x in reserves)
    require(
        sum(subtotals.values())
        == sum(r["gross_plus_employer"] for r in rows) + target - opening,
        "expenseMismatch",
    )
    payable = post_payments(entries, q.get("payments", []), rows, label, accounts)
    totals = trial(entries, opening)
    require(totals.get("3350", {}).get("creditBalance", 0) == payable, "wageMismatch")
    require(totals.get("3430", {}).get("creditBalance", 0) == target, "reserveMismatch")
    ready = all(r["status"] == "ready" for r in reserves)
    return dict(
        organization=q["register"]["organization"],
        period=label,
        leaveAccruals=q.get("leaveAccruals", []),
        status="ready" if ready else "review",
        reserves=reserves,
        warnings=sorted({w for r in rows for w in r["warnings"]}),
        entries=entries if ready else [],
        accounts=totals if ready else {},
        costs=costs_report if ready else [],
    )


def main():
    parser = argparse.ArgumentParser(description=__doc__)
    group = parser.add_mutually_exclusive_group()
    group.add_argument("--csv", action="store_true")
    group.add_argument("--html", action="store_true")
    args = parser.parse_args()
    try:
        r = journal(json.load(sys.stdin, object_pairs_hook=unique))
        if args.csv:
            sys.stdout.write(export(r))
        else:
            print(page(r) if args.html else json.dumps(r, ensure_ascii=False))
        return int(r["status"] == "review")
    except (
        AttributeError,
        TypeError,
        KeyError,
        ValueError,
        IndexError,
        subprocess.SubprocessError,
    ) as e:
        print(
            json.dumps(dict(error=str(e)), ensure_ascii=False),
            file=sys.stderr if args.html or args.csv else sys.stdout,
        )
        return 2


if __name__ == "__main__":
    sys.exit(main())
