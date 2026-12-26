"""Local organisation payroll. Source facts and control sums never share a stream."""

import argparse
import csv
import json
import subprocess
import sys
from pathlib import Path

from report import BINARY, unique
from zup import KEYS, MONEY, MINUTES, identifier, reconcile, control_text
from statement import csv_statement, page


def prepare(employee):
    if set(employee) != {"person", "department", "contract", "ledger"}:
        raise ValueError("invalidEmployee")
    ledger = employee["ledger"]
    if not isinstance(ledger, dict) or ledger.get("mode") != "taxes":
        raise ValueError("invalidLedger")
    source = ledger.get("source", {})
    if not isinstance(source, dict):
        raise ValueError("invalidSource")
    origin = source.get("period", source.get("account", source))
    if isinstance(origin, dict) and "opening" in origin and origin["opening"] != ledger["opening"]:
        raise ValueError("sourceOpeningConflict")
    months = []
    for m in ledger["months"]:
        if not isinstance(m, dict):
            raise ValueError("invalidMonth")
        assignment = employee
        if "assignment" in m:
            m = m.copy()
            assignment = m.pop("assignment")
            if not isinstance(assignment, dict) or set(assignment) != {"department", "contract"}:
                raise ValueError("invalidAssignment")
            for v in assignment.values():
                identifier(v)
        if "contracts" in m:
            m = m.copy()
            parts = m.pop("contracts")
            if (
                not isinstance(parts, list)
                or not parts
                or "source" in ledger
                or m.get("regime") != "company"
                or "gross" in m
                or "services" in m
            ):
                raise ValueError("contractScope")
            ids = set()
            for part in parts:
                if (
                    set(part) != {"contract", "gross"}
                    or type(part["gross"]) is not int
                    or part["gross"] < 0
                    or identifier(part["contract"]) in ids
                ):
                    raise ValueError("invalidContract")
                ids.add(part["contract"])
            if assignment["contract"] not in ids:
                raise ValueError("missingPrimaryContract")
            m["gross"] = sum(part["gross"] for part in parts)
        months.append(m)
    return dict(ledger, months=months)


def payroll(org):
    if not isinstance(org, dict) or set(org) != {"organization", "employees"}:
        raise ValueError("invalidOrganization")
    employees = org["employees"]
    if not isinstance(employees, list) or not employees:
        raise ValueError("emptyOrganization")
    keys, ledgers, people = [], [], set()
    for employee in employees:
        if not isinstance(employee, dict):
            raise ValueError("invalidEmployee")
        key = {
            "organization": identifier(org["organization"]),
            **{k: identifier(employee[k]) for k in KEYS[1:4]},
        }
        if key["person"] in people:
            raise ValueError("duplicatePerson")
        people.add(key["person"])
        keys.append(key)
        ledgers.append(prepare(employee))
    payload = dict(mode="batch", ledgers=ledgers)
    answer = json.loads(subprocess.check_output([BINARY], input=json.dumps(payload).encode()))
    if "error" in answer:
        raise ValueError(answer["error"])
    rows = []
    for key, emp, result in zip(keys, employees, answer["results"], strict=True):
        if "error" in result:
            raise ValueError(f"{key['person']} {result['error']}")
        for month, item in zip(emp["ledger"]["months"], result["months"], strict=True):
            slip = item["slip"]
            row = {
                **key,
                **month.get("assignment", {}),
                "period": slip["period"],
                "warnings": item["warnings"],
            }
            row.update({k: slip[k] if k in slip else item[k] for k in MONEY})
            for field in ("contracts", "services", "single", "scale", "expenses", "qualification",
                          "earnings", "collection", "topUp", "payMix"):
                if field in item or field in month:
                    row[field] = item.get(field, month.get(field))
            if "time" in item:
                row.update({k: item["time"][k] for k in MINUTES})
                row["overtimePremium"] = item["time"]["overtimePremium"]
            rows.append(row)
    return rows


def summary(rows):
    totals, departments, periods = {}, {}, {}
    for row in rows:
        for sums in (
            totals,
            departments.setdefault(row["department"], {}),
            periods.setdefault(row["period"], {}),
        ):
            for field in MONEY:
                sums[field] = sums.get(field, 0) + row[field]
    return dict(
        status="calculated", rows=rows, totals=totals, byDepartment=departments, byPeriod=periods
    )


def main():
    parser = argparse.ArgumentParser()
    parser.add_argument("--zup", type=Path)
    parser.add_argument("--layout", type=Path)
    formats = parser.add_mutually_exclusive_group()
    formats.add_argument("--html", action="store_true")
    formats.add_argument("--csv", action="store_true")
    args = parser.parse_args()
    try:
        rows = payroll(json.load(sys.stdin, object_pairs_hook=unique))
        result = summary(rows)
        if args.layout and not args.zup:
            raise ValueError("layoutWithoutZup")
        if args.zup:
            layout = None
            if args.layout:
                layout = json.loads(
                    args.layout.read_text(encoding="utf-8-sig"), object_pairs_hook=unique
                )
                if not isinstance(layout, dict) or not isinstance(layout.get("columns"), dict):
                    raise ValueError("invalidLayout")
            text = control_text(args.zup, layout["columns"] if layout else None)
            result.update(reconcile(rows, text, layout))
        result["reviewRows"] = sum(bool(r["warnings"]) for r in rows)
        if result["reviewRows"] and result["status"] != "different":
            result["status"] = "review"
    except (csv.Error, ValueError, OSError, KeyError, TypeError, subprocess.SubprocessError) as exc:
        print(
            json.dumps({"error": str(exc)}, ensure_ascii=False),
            file=sys.stderr if args.html or args.csv else sys.stdout,
        )
        return 2
    print(
        page(result)
        if args.html
        else csv_statement(result)
        if args.csv
        else json.dumps(result, ensure_ascii=False),
        end="",
    )
    return int(result["status"] not in ("calculated", "matched"))


if __name__ == "__main__":
    sys.exit(main())
