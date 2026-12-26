"""Local settlement against an independent Lean organisation ledger."""

import argparse
import csv
import json
import subprocess
import sys
from copy import deepcopy
from pathlib import Path

from cash import apply_cash, day, documents, require
from cash_report import page
from fno import build_form
from form_control import cells, compare, reconcile, template
from register import payroll, summary
from funds import fund_report, sync_ipn
from replay import decode
from zup import MONEY, identifier


def quarter(label):
    return f"{label[:4]}-Q{(int(label[-2:]) - 1) // 3 + 1}"


def revised(reg, corrections):
    rows = payroll(reg)
    versions = []
    original = rows
    for event in corrections:
        base = {"id", "date", "person", "reason"}
        identifier(event["reason"])
        name = identifier(event["person"])
        emp = next((x for x in reg["employees"] if x["person"] == name), None)
        require(emp is not None, "unknownEmployee")
        if set(event) == base | {"ledger"}:
            # Replacement supports timesheets, benefits and reclassification.
            previous = emp["ledger"]
            emp["ledger"] = deepcopy(event["ledger"])
        else:
            require(
                set(event) == base | {"month", "amount"}
                and type(event["month"]) is int
                and type(event["amount"]) is int
                and event["amount"] != 0,
                "invalidCorrection",
            )
            month = next((m for m in emp["ledger"]["months"] if m["month"] == event["month"]), None)
            require(
                month is not None and "gross" in month and "segments" not in month,
                "replaceLedgerRequired",
            )
            require(event["month"] <= event["date"] // 100, "futureCorrection")
            month["gross"] += event["amount"]
        changed = payroll(dict(organization=reg["organization"], employees=[emp]))
        old = [x for x in rows if x["person"] == name]
        require([x["period"] for x in old] == [x["period"] for x in changed], "changedPeriodSet")
        if "ledger" in event:
            for a, b in zip(previous["months"], emp["ledger"]["months"], strict=True):
                require(a == b or b["month"] <= event["date"] // 100, "futureCorrection")
        changes = []
        for before, after in zip(old, changed):
            if before == after:
                continue
            delta = {k: after[k] - before[k] for k in MONEY}
            change = dict(period=after["period"], before=before, after=after, delta=delta)
            if ("allocations" in before or "allocations" in after or
                    any(before[k] != after[k] for k in ("contract", "department"))):
                old_sums, new_sums = summary([before]), summary([after])
                for dimension in ("byDepartment", "byContract"):
                    a, b = old_sums[dimension], new_sums[dimension]
                    change[dimension] = {
                        unit: {k: b.get(unit, {}).get(k, 0) - a.get(unit, {}).get(k, 0)
                               for k in MONEY}
                        for unit in sorted(a.keys() | b.keys()) if a.get(unit) != b.get(unit)
                    }
            changes.append(change)
        require(changes, "emptyCorrection")
        require(changes[0]["period"] <= day(event["date"]), "futureCorrection")
        versions.append(
            dict(
                id=event["id"],
                date=event["date"],
                person=name,
                reason=event["reason"],
                changes=changes,
                quarters=sorted({quarter(x["period"]) for x in changes}),
            )
        )
        updated = iter(changed)
        rows = [next(updated) if r["person"] == name else r for r in rows]
    return original, rows, versions


def settle(data, *, exact_ep=False):
    require(
        isinstance(data, dict)
        and set(data) - {"forms","funds"} == {"register", "asOf", "opening", "events", "corrections"},
        "invalidRequest",
    )
    day(data["asOf"])
    seen, duplicates = {}, []
    events = documents(data["events"], data["asOf"], seen, duplicates)
    corrections = documents(data["corrections"], data["asOf"], seen, duplicates)
    reg = deepcopy(data["register"])
    original, rows, versions = revised(reg, corrections)
    r = apply_cash(rows, reg, data["opening"], events, data["asOf"])
    r.update(
        versions=versions,
        duplicates=duplicates,
        asOf=data["asOf"],
        organization=reg["organization"],
    )
    require(isinstance(data.get("forms", []), list), "invalidForms")
    if "funds" in data:
        f = fund_report(data["funds"], reg, rows, events, data["asOf"], seen, versions)
        r["funds"] = f
        sync_ipn(r)
        if f["restatements"]:
            r["warnings"].append("fundRevisionReview")
        if any(i["fund"] == "ep" and i["penalty"] for i in f["items"]):
            r["warnings"].append("singlePenaltyReview")
        if any(i["overpaid"] or i["penaltyCredit"] for i in f["items"]):
            r["warnings"].append("fundCredit")
        if "extension" in f:
            r["warnings"].append("externalRatesReview")
        if any(i["overdue"] or i["penaltyDebt"] for i in f["items"]):
            r["warnings"].append("fundArrears")
    r["forms"] = [
        build_form(f, data["asOf"], reg, rows, data["opening"], events, exact_ep=exact_ep)
        for f in data.get("forms", [])
    ]
    require(len(set(f["quarter"] for f in r["forms"])) == len(r["forms"]), "duplicateQuarter")
    r["adjustments"] = []
    for request, f in zip(data.get("forms", []), r["forms"], strict=True):
        if versions:
            prior = build_form(
                request,
                data["asOf"],
                data["register"],
                original,
                data["opening"],
                events,
                exact_ep=exact_ep,
            )
            r["adjustments"].extend(compare(cells(f), cells(prior)))
        r["warnings"] = sorted(set(r["warnings"] + f["warnings"]))
    r["status"] = "review" if r["warnings"] else "calculated"
    return r


def main():
    parser = argparse.ArgumentParser()
    parser.add_argument("--fno", type=Path)
    group = parser.add_mutually_exclusive_group()
    group.add_argument("--template", action="store_true")
    group.add_argument("--html", action="store_true")
    args = parser.parse_args()
    try:
        r = settle(decode(sys.stdin.read()))
        if args.fno:
            require(not args.template, "conflictingOptions")
            reconcile(r, args.fno)
        output = (
            template(r)
            if args.template
            else page(r)
            if args.html
            else json.dumps(r, ensure_ascii=False)
        )
    except (
        ValueError,
        TypeError,
        KeyError,
        OSError,
        csv.Error,
        subprocess.SubprocessError,
    ) as error:
        print(
            json.dumps({"error": str(error)}, ensure_ascii=False),
            file=sys.stderr if args.html or args.template else sys.stdout,
        )
        return 2
    print(output, end="" if args.template else "\n")
    return int(r["status"] in ("different", "review"))


if __name__ == "__main__":
    sys.exit(main())
