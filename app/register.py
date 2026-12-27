"""Local organisation payroll. Source facts and control sums never share a stream."""

import argparse
import csv
import json
import subprocess
import sys
from pathlib import Path

from report import BINARY, unique
from zup import KEYS, MONEY, MINUTES, identifier, reconcile, control_text, total_so
from statement import csv_statement, page
from employers import coordinated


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
            parts = m["contracts"]
            if (
                not isinstance(parts, list)
                or not parts
                or m.get("regime") != "company"
                or "gross" in m
                or "services" in m
            ):
                raise ValueError("contractScope")
            ids = set()
            for part in parts:
                if (
                    not {"contract", "gross"} <= set(part)
                    or type(part["gross"]) is not int
                    or part["gross"] < 0
                    or not identifier(part["contract"])
                ):
                    raise ValueError("invalidContract")
                if "department" in part:
                    identifier(part["department"])
                ids.add(part["contract"])
            if assignment["contract"] not in ids:
                raise ValueError("missingPrimaryContract")
        months.append(m)
    return dict(ledger, months=months)


def check_leave_openings(rows, previous):
    """Compare projected carry-in with a separately supplied, closed register."""
    people = {(r["organization"], r["person"]) for r in rows}
    expected = {}
    if previous is not None:
        if not isinstance(previous, dict) or not isinstance(previous.get("rows"), list):
            raise ValueError("invalidPriorRegister")
        for row in previous["rows"]:
            person = row["organization"], row["person"]
            if person not in people:
                continue
            for debt in row.get("leaveDebts", []):
                key = (*person, debt["claim"]["payment"])
                opening = debt["nextClaim"]
                if key in expected or (opening is None) != (debt["outstanding"] == 0):
                    raise ValueError("invalidPriorRegister")
                if opening is not None and (
                    opening["prior"]["through"] != int(row["period"].replace("-", ""))
                    or opening["prior"]["outstanding"] != debt["outstanding"]
                ):
                    raise ValueError("invalidPriorRegister")
                expected[key] = opening
    for row in rows:
        for debt in row.get("leaveDebts", []):
            claim = debt["claim"]
            key = row["organization"], row["person"], claim["payment"]
            if "prior" in claim and previous is None:
                raise ValueError("leavePriorRegisterRequired")
            if "prior" in claim or key in expected:
                if expected.pop(key, None) != claim:
                    raise ValueError("leavePriorMismatch")
    if any(value is not None for value in expected.values()):
        raise ValueError("leavePriorMismatch")


def payroll(org, previous=None, *, control=False):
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
        ledger = prepare(employee)
        recovery = ledger.get("leaveRecovery")
        if isinstance(recovery, dict) and recovery.get("employer") != key["organization"]:
            raise ValueError("leaveEmployerMismatch")
        ledgers.append(ledger)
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
            for field in ("sector", "sectorAudit", "agroRule", "treaty", "contracts", "services", "serviceTiming", "windowAudit", "foreignAudit", "single", "scale", "expenses", "qualification",
                          "earnings", "collection", "topUp", "payMix", "leaveBook", "matrix", "staff"):
                if field in item or field in month:
                    row[field] = item.get(field, month.get(field))
            if "staff" in item and not any(part["contract"] == row["contract"]
                                               for part in item["allocations"]):
                raise ValueError("missingPrimaryContract")
            if "allocations" in item:
                row["allocations"] = [
                    dict(part, department=part["department"] or row["department"])
                    for part in item["allocations"]
                ]
            if "familyClaim" in item:
                row["familyClaim"] = item["familyClaim"]
            if "healthCertificate" in month:
                row["healthCertificate"] = month["healthCertificate"]
            if "time" in item:
                row.update({k: item["time"][k] for k in MINUTES})
                row["overtimePremium"] = item["time"]["overtimePremium"]
                if trip := item["time"].get("trip"):
                    row.update(tripMinutes=trip["minutes"], tripBasePay=trip["basePay"])
            if control:
                row["assessment"] = item
                row["controlSource"] = month
            rows.append(row)
        if "leaveDebts" in result:
            rows[-1]["leaveDebts"] = result["leaveDebts"]
    check_leave_openings(rows, previous)
    return rows


def summary(rows):
    totals, departments, contracts, periods = {}, {}, {}, {}
    mixed = any("services" in row for row in rows)
    for row in rows:
        parts = row.get("allocations", [row])
        for field in MONEY:
            if sum(part[field] for part in parts) != row[field]:
                raise ValueError("allocationMismatch")
        for part in parts:
            for sums in (
                totals,
                departments.setdefault(part["department"], {}),
                contracts.setdefault(part["contract"], {}),
                periods.setdefault(row["period"], {}),
            ):
                if mixed:
                    sums["totalSO"] = sums.get("totalSO", 0) + total_so(part)
                for field in MONEY:
                    sums[field] = sums.get(field, 0) + part[field]
    return dict(status="calculated", rows=rows, totals=totals, byDepartment=departments,
                byContract=contracts, byPeriod=periods)


def contract_rows(rows):
    """Roll transfer intervals up to the five fields available in a ZUP export."""
    for row in rows:
        if "allocations" not in row:
            yield row
            continue
        groups = {}
        for part in row["allocations"]:
            key = part["contract"], part["department"]
            if key not in groups:
                groups[key] = dict(
                    organization=row["organization"], person=row["person"],
                    contract=key[0], department=key[1], period=row["period"],
                    warnings=row["warnings"], **dict.fromkeys(MONEY, 0)
                )
            for field in MONEY:
                groups[key][field] += part[field]
        yield from groups.values()


def main():
    parser = argparse.ArgumentParser()
    parser.add_argument("--prior-register", type=Path, help="closed JSON register for leave carry-in")
    parser.add_argument("--zup", type=Path)
    parser.add_argument("--layout", type=Path)
    parser.add_argument("--by-contract", action="store_true",
                        help="compare or export amounts by contract and department")
    formats = parser.add_mutually_exclusive_group()
    formats.add_argument("--html", action="store_true")
    formats.add_argument("--csv", action="store_true")
    args = parser.parse_args()
    try:
        data = json.load(sys.stdin, object_pairs_hook=unique)
        previous = None
        if args.prior_register:
            previous = json.loads(args.prior_register.read_text(encoding="utf-8-sig"), object_pairs_hook=unique)
            if previous is None:
                raise ValueError("invalidPriorRegister")
        if isinstance(data, dict) and "organizations" in data:
            groups = {org["organization"]: summary(payroll(org, previous)) for org in coordinated(data)}
            rows = [row for report in groups.values() for row in report["rows"]]
            result = summary(rows)
            result["byOrganization"] = {name:g["totals"] for name,g in groups.items()}
            for dimension in ("byDepartment","byContract"):
                result[dimension] = {name:g[dimension] for name,g in groups.items()}
        else:
            rows = payroll(data, previous)
            result = summary(rows)
        if args.by_contract:
            rows = list(contract_rows(rows))
            result["contractRows"] = rows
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
        else csv_statement(dict(result, rows=rows))
        if args.csv
        else json.dumps(result, ensure_ascii=False),
        end="",
    )
    return int(result["status"] not in ("calculated", "matched"))


if __name__ == "__main__":
    sys.exit(main())
