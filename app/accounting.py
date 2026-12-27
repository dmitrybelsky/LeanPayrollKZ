"""Local accrual journal. Integer tiyn. Never sends entries to an accounting system."""

import argparse
import calendar
import json
import subprocess
import sys
from collections import defaultdict

from accounting_report import export, page
from cash import day, require
from lean_bridge import rule
from register import payroll
from report import BINARY, unique
from zup import identifier


EMPLOYER = ("opvr", "oppv", "oosms", "so", "sn")


def key(row):
    return tuple(identifier(row[k]) for k in ("person", "contract", "department"))


def directions(rules, costs):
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
                and t["cost"] in costs
                and type(t["bp"]) is int
                and 0 < t["bp"] <= 10000,
                "invalidDistribution",
            )
            dest = (identifier(t["project"]), costs[t["cost"]])
            require(dest not in parts, "invalidDistribution")
            parts[dest] = t["bp"]
        require(sum(parts.values()) == 10000, "invalidDistribution")
        result[k] = dict(sorted(parts.items()))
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
    used = defaultdict(int)
    adjustments = defaultdict(list)
    for pair, (row, source) in positions.items():
        keys = sorted(k for k in balances if k[:2] == pair)
        q = dict(row=row, source=source, weights=[balances[k]["gross"] for k in keys])
        if set(keys) & basis.keys():
            require(set(keys) <= basis.keys(), "invalidReserveDistribution")
            q["basis"] = [basis[k] for k in keys]
        parts = {
            "used": [(k, "gross") for k in keys],
            "usedCharges": sorted((k, f) for k in keys for f in EMPLOYER),
        }
        for name, fields in parts.items():
            q[name] = [facts[k][f] for k, f in fields]
        values = rule("journalReserve", q)
        for name, fields in parts.items():
            used.update(zip(fields, values[name], strict=True))
        for name in ("reservePay", "reserveCharges"):
            for k, v in zip(keys, values[name], strict=True):
                adjustments[k].append((name, v))
    return used, adjustments


def post_payments(entries, payments, rows, label, accounts):
    for event in payments:
        require(
            set(event) == {"person", "kind", "amount", "date", "document", "account"}
            and day(event["date"]) == label,
            "invalidPayment",
        )
        identifier(event["document"])
    result = rule(
        "journalPayments", dict(payments=payments, people=rows, accounts=accounts)
    )
    entries.extend(result["entries"])
    return result["payable"]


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
    inputs = rule("journalBasis", dict(month=ym, people=rows))
    accounts = inputs["chart"]
    rules = directions(q["rules"], inputs["costs"])
    balances = {key(row): row for row in inputs["balances"]}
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

        basis = dict(dimensions)
        if k[:2] in positions:
            basis["document"] = positions[k[:2]][0]["document"]
        targets = [dict(project=p, expense=e, bp=w) for (p, e), w in rules[k].items()]
        result = rule(
            "journalLines",
            dict(
                accounts=accounts,
                dimensions=dimensions,
                basis=basis,
                amounts=r,
                used={f: used[k, f] for f in ("gross", *EMPLOYER)},
                adjustments=adjustments[k],
                targets=targets,
            ),
        )
        entries.extend(result["entries"])
        for (project, expense), part in zip(rules[k], result["costs"], strict=True):
            subtotals[department, project, expense] += part
    costs_report = [
        dict(department=d, project=p, account=a, amount=v)
        for (d, p, a), v in sorted(subtotals.items())
    ]
    payable = post_payments(entries, q.get("payments", []), rows, label, accounts)
    totals = rule(
        "journalCheck",
        dict(
            entries=entries,
            payable=payable,
            costs=list(subtotals.values()),
            expenses=[r["gross_plus_employer"] for r in rows],
            targets=[x["total"] for x in reserves],
            openings=[x["opening"] for x, _ in positions.values()],
        ),
    )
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
