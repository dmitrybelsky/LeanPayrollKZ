"""Local settlement against an independent Lean organisation ledger."""

import argparse
import csv
import json
import subprocess
import sys
import sqlite3
from payroll_journal import journal, future_careers
from copy import deepcopy
from pathlib import Path

from cash import apply_cash, day, documents, require
from cash_report import page
from money_json import encode
from fno import build_form
from residence import (
    check_month,
    profile,
    treaty_payments,
    affected_returns,
    route_deltas,
    check_dates,
    reclassify,
    revise_presence,
    change_treaty,
    changes as route_changes,
)
from form_control import additional, cells, compare, reconcile, template
from register import payroll, summary
from recognition import (
    allocated,
    income_balances,
    normalize_events,
    projection,
    reconcile_remittances,
)
from funds import fund_report, sync_ipn
from replay import decode, invoke
from zup import MONEY, identifier


def quarter(label):
    return f"{label[:4]}-Q{(int(label[-2:]) - 1) // 3 + 1}"


def leave_identity(leave):
    def root(job):
        if "benefits" in job:
            events = [e["leave"] for e in job["benefits"]["events"] if "leave" in e]
            require(len(events) == 1, "leaveIdentity")
            ident = identifier(events[0]["id"])
        else:
            ident = identifier(job["order"]["document"])
        return job["employer"], job["contract"], ident

    if leave["mode"] == "singleLeave":
        return (root(leave["job"]),)
    return root(leave["main"]), root(leave["secondary"])


def leave_amounts(leave, organization):
    require(leave["mode"] in ("singleLeave", "concurrentLeave"), "invalidLeaveSource")
    job = leave["job"] if leave["mode"] == "singleLeave" else leave["secondary"]
    require(job["employer"] == organization, "leaveEmployerMismatch")
    priced = invoke(leave)
    if "error" in priced:
        raise ValueError(priced["error"])
    require("previews" not in priced, "leaveReview")
    movements = {
        (x["month"], job["contract"], x["event"]): x
        for job in priced["jobs"] for x in job["orderBalance"]["parts"]
    }
    return movements, {
        (m["month"], c["contract"]): c["gross"] for m in priced["months"] for c in m["contracts"]
    }


def leave_changes(previous, current, date):
    """Preserve the changed dates even if leave and sickness cancel in money."""
    for key in sorted(previous.keys() | current.keys()):
        before, after = previous.get(key, {}), current.get(key, {})
        if before == after:
            continue
        ym, contract, event = key
        require(ym <= date // 100, "futureCorrection")
        yield dict(period=day(ym * 100 + 1), contract=contract, event=event,
                   before=before.get("dates", []), after=after.get("dates", []),
                   releasedDays=len(after.get("released", [])) - len(before.get("released", [])),
                   **{k: after.get(k, 0) - before.get(k, 0)
                      for k in ("leave", "sickness", "compensation")})


def accrue(emp, before, after, contracts):
    ledger = emp["ledger"]
    months = {m["month"]: m for m in ledger["months"]}
    for key in sorted(before.keys() | after.keys()):
        ym, contract = key
        month = months.get(ym)
        require(month is not None, "missingLeaveMonth")
        require(month["regime"] != "contract" and "segments" not in month, "leaveGrossRequired")
        target = month
        if "contracts" not in month:
            require(month.get("assignment", emp)["contract"] in contracts, "leaveContractRequired")
        if "contracts" in month:
            targets = [v for v in month["contracts"] if v["contract"] == contract]
            require(len(targets) == 1, "leaveContractRequired")
            target = targets[0]
        require(
            type(target.get("gross")) is int and target["gross"] >= before.get(key, 0),
            "leaveGrossRequired",
        )
        target["gross"] += after.get(key, 0) - before.get(key, 0)


def leave_net_limits(organization, emp, rows, movements, contracts):
    """Reprice one reversal at a time while keeping all other contracts corrected."""
    def before_orders(row):
        return row["net"] + row.get("collection", {}).get("total", 0)

    corrected = {r["period"]: before_orders(r) for r in rows}
    for item in movements:
        amount = -item["leave"] - item["sickness"] - item["compensation"]
        item["netLimit"] = 0
        if amount <= 0 or item["leave"] >= 0:
            continue
        copy = deepcopy(emp)
        pair = int(item["period"].replace("-", "")), item["contract"]
        accrue(copy, {}, {pair: amount}, contracts)
        priced = payroll(dict(organization=organization, employees=[copy]))
        restored = next(r for r in priced if r["period"] == item["period"])
        delta = before_orders(restored) - corrected[item["period"]]
        item["netLimit"] = min(amount, max(0, delta))


def revised(reg, corrections, leaves):
    require(isinstance(leaves, list), "invalidLeaveSource")
    orders, last, roots, sources = {}, {}, {}, {}
    movements = {}
    used = set()
    for item in leaves:
        require(set(item) == {"id", "person", "leave"}, "invalidLeaveSource")
        key = identifier(item["person"]), identifier(item["id"])
        require(key not in orders, "duplicateLeaveSource")
        emp = next((e for e in reg["employees"] if e["person"] == key[0]), None)
        require(emp is not None, "unknownEmployee")
        movements[key], amounts = leave_amounts(item["leave"], reg["organization"])
        sources[key] = item["leave"]
        roots[key] = leave_identity(item["leave"])
        local = {(key[0], root) for root in roots[key] if root[0] == reg["organization"]}
        require(not used.intersection(local), "duplicateLeaveSource")
        used.update(local)
        accrue(emp, {}, amounts, {root[1] for _, root in local})
        orders[key] = amounts
    initial = deepcopy(reg)
    rows = payroll(reg)
    versions = []
    original = rows
    for event in corrections:
        base = {"id", "date", "person", "reason"}
        identifier(event["reason"])
        name = identifier(event["person"])
        emp = next((x for x in reg["employees"] if x["person"] == name), None)
        require(emp is not None, "unknownEmployee")
        routes = []
        leave_delta = []
        presence = None
        if any(set(event) == base | {k} for k in ("presence","treatyChange","residence")):
            months = emp["ledger"]["months"]
            old_months = deepcopy(months)
            if "presence" in event:
                presence = revise_presence(months, event)
            elif "treatyChange" in event:
                change_treaty(months, event)
            else:
                reclassify(months, event)
            routes = route_changes(old_months, months)
            require(routes, "emptyCorrection")
        elif set(event) - {"supersedes"} == base | {"leaveId", "leave"}:
            key = name, identifier(event["leaveId"])
            require(key in orders, "unknownLeaveSource")
            require(event.get("supersedes") == last.get(key), "staleLeaveSource")
            require("leaveRecovery" not in emp["ledger"], "leaveRecoveryReview")
            last[key] = event["id"]
            current, amounts = leave_amounts(event["leave"], reg["organization"])
            require(leave_identity(event["leave"]) == roots[key], "leaveIdentity")
            leave_delta = list(leave_changes(movements[key], current, event["date"]))
            movements[key] = current
            contracts = {c for org, c, _ in roots[key] if org == reg["organization"]}
            accrue(emp, orders[key], amounts, contracts)
            orders[key] = amounts
            sources[key] = event["leave"]
        elif set(event) == base | {"leaveId", "supersedes", "recover"}:
            key = name, identifier(event["leaveId"])
            require(last.get(key) == identifier(event["supersedes"]), "staleLeaveSource")
            ledger = emp["ledger"]
            require("leaveRecovery" not in ledger, "duplicateLeaveDebt")
            require(all(c["date"] == event["date"] for c in event["recover"]), "leaveDebtEvidence")
            ledger["leaveRecovery"] = dict(
                employer=reg["organization"], leave=sources[key], claims=event["recover"]
            )
        elif set(event) == base | {"ledger"}:
            require(not any(person == name for person, _ in orders), "leaveBaseConflict")
            # Replacement supports timesheets, benefits and reclassification.
            previous = emp["ledger"]
            require(
                future_careers(previous, event["date"])
                == future_careers(event["ledger"], event["date"]),
                "futureCorrection",
            )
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
        if leave_delta:
            leave_net_limits(reg["organization"], emp, changed, leave_delta, contracts)
        old = [x for x in rows if x["person"] == name]
        require([x["period"] for x in old] == [x["period"] for x in changed], "changedPeriodSet")
        if "ledger" in event:
            routes = route_changes(previous["months"], emp["ledger"]["months"])
            for a, b in zip(previous["months"], emp["ledger"]["months"], strict=True):
                require(a == b or b["month"] <= event["date"] // 100, "futureCorrection")
                if a != b:
                    check_month(b, event["date"])
        routed = {x["period"] for x in routes}
        changes = []
        for before, after in zip(old, changed):
            if before["period"] not in routed and (
                before == after
                # The alternative status-only threshold cannot reopen a filed quarter.
                or (routes and dict(before, warnings=[], foreignAudit=None)
                    == dict(after, warnings=[], foreignAudit=None))
            ):
                continue
            delta = {k: after[k] - before[k] for k in MONEY}
            change = dict(period=after["period"], before=before, after=after, delta=delta)
            if (
                "allocations" in before
                or "allocations" in after
                or any(before[k] != after[k] for k in ("contract", "department"))
            ):
                old_sums, new_sums = summary([before]), summary([after])
                for dimension in ("byDepartment", "byContract"):
                    a, b = old_sums[dimension], new_sums[dimension]
                    change[dimension] = {
                        unit: {
                            k: b.get(unit, {}).get(k, 0) - a.get(unit, {}).get(k, 0) for k in MONEY
                        }
                        for unit in sorted(a.keys() | b.keys())
                        if a.get(unit) != b.get(unit)
                    }
            changes.append(change)
        require(changes or leave_delta, "emptyCorrection")
        require(not changes or changes[0]["period"] <= day(event["date"]), "futureCorrection")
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
        if presence:
            versions[-1]["presence"] = presence
        if routes:
            versions[-1]["routes"] = routes
        if leave_delta:
            versions[-1]["leaveChanges"] = leave_delta
        if "leaveId" in event:
            versions[-1]["leaveId"] = event["leaveId"]
        updated = iter(changed)
        rows = [next(updated) if r["person"] == name else r for r in rows]
    return initial, original, rows, versions


def tax_replay(versions):
    """Accruals, including dependent months. These deltas are not bank entries."""
    for version in versions:
        # Display a zero delta without feeding fictitious corrections to funds or forms.
        periods = {item["period"] for item in version.get("leaveChanges", [])}
        neutral = periods - {c["period"] for c in version["changes"]}
        zero = [dict(period=p, before={}, after={}, delta=dict.fromkeys(MONEY, 0))
                for p in sorted(neutral)]
        for change in sorted(version["changes"] + zero, key=lambda c: c["period"]):
            before, after = change["before"], change["after"]
            delta = change["delta"]

            def diff(group, key):
                return after.get(group, {}).get(key, 0) - before.get(group, {}).get(key, 0)

            year = int(change["period"][:4])
            yield dict(
                document=version["id"],
                person=version["person"],
                accrualYear=year,
                priorYearReview=year < version["date"] // 10000,
                recorded=day(version["date"]),
                period=change["period"],
                **{
                    k: delta[k]
                    for k in (
                        "gross",
                        "taxable",
                        "ipn",
                        "opv",
                        "vosms",
                        "opvr",
                        "oppv",
                        "so",
                        "sn",
                        "oosms",
                        "net",
                    )
                },
                serviceSO=diff("services", "so"),
                single=diff("single", "due"),
                netBeforeOrders=delta["net"] + diff("collection", "total"),
            )


def check_recovery_limits(corrections, events, replay, versions):
    """Never fund an order from an unrelated credit on the same employee."""
    payments = {e["id"]: e for e in events if e["kind"] == "payment"}
    reductions = {
        (v["id"], v["person"], c["period"], c["contract"], c["event"]): c["netLimit"]
        for v in versions for c in v.get("leaveChanges", []) if c["leave"] < 0
    }
    limits = {
        (x["document"], x["person"], x["period"]): max(0, -x["netBeforeOrders"]) for x in replay
    }
    for change in corrections:
        for claim in change.get("recover", []):
            if not claim["paidNet"]:
                continue
            payment = payments.get(claim["payment"])
            require(
                payment is not None
                and payment["amount"] == claim["paidNet"]
                and payment["person"] == change["person"],
                "leavePaymentEvidence",
            )
            key = change["supersedes"], change["person"], payment["period"]
            amount = max(0, claim["paidNet"] - claim["revisedNet"])
            require(key in limits and limits[key] >= amount, "leaveTaxDeltaReview")
            # The employee-level tax delta is only an outer bound. No other
            # contract or earlier recall may supply this event's principal.
            source = key + (claim["contract"], claim["event"])
            require(not amount or source in reductions, "leaveDebtSource")
            require(reductions.get(source, 0) >= amount, "leaveNetSourceReview")
            limits[key] -= amount


def settle(data):
    require(
        isinstance(data, dict)
        and set(data) - {"forms", "funds", "leaves"}
        == {"register", "asOf", "opening", "events", "corrections"},
        "invalidRequest",
    )
    day(data["asOf"])
    seen, duplicates = {}, []
    events = documents(data["events"], data["asOf"], seen, duplicates)
    corrections = documents(data["corrections"], data["asOf"], seen, duplicates)
    events, evidence = normalize_events(events, seen)
    reg = deepcopy(data["register"])
    initial, original, rows, versions = revised(reg, corrections, data.get("leaves", []))
    check_dates(reg, data["asOf"])
    replay = list(tax_replay(versions))
    check_recovery_limits(corrections, events, replay, versions)
    r = apply_cash(rows, reg, data["opening"], events, data["asOf"])
    statuses = {
        (e["person"], day(m["month"] * 100 + 1)): profile(m)
        for e in reg["employees"]
        for m in e["ledger"]["months"]
        if "crossBorder" in m
    }
    for account in r["accounts"]:
        key = account["person"], account["period"]
        if key in statuses:
            account["originStatus"] = statuses[key]
    r.update(
        versions=versions,
        taxReplay=replay,
        duplicates=duplicates,
        asOf=data["asOf"],
        organization=reg["organization"],
    )
    if any("presence" in v for v in versions):
        r["warnings"].append("residenceDaysReview")
    projected, prior_events = projection(r, evidence)
    treaty_payments(reg, r["journal"], r["warnings"])
    r["incomeBalances"] = income_balances(
        allocated(rows, r["journal"], data["opening"], reg, versions)
    )
    require(isinstance(data.get("forms", []), list), "invalidForms")
    if any("leaveId" in c for c in corrections):
        r["warnings"].append("taxPeriodReview")
    if "funds" in data:
        dated = [dict(e, **evidence.get(e["id"], {})) for e in events]
        f = fund_report(data["funds"], reg, rows, dated, data["asOf"], seen, versions)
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
    reconcile_remittances(r)
    r["forms"] = [
        build_form(f, data["asOf"], reg, rows, data["opening"], projected, versions)
        for f in data.get("forms", [])
    ]
    require(len(set(f["quarter"] for f in r["forms"])) == len(r["forms"]), "duplicateQuarter")
    affected = {q for v in versions for q in v["quarters"]}
    affected.update(
        quarter(day(e["date"])) for e in projected if e.get("treatment") == "original"
    )
    affected.update(
        affected_returns(versions, projected, data["asOf"], data.get("forms", []))
    )
    r["missingCorrectionQuarters"] = sorted(
        affected - {f["quarter"] for f in r["forms"]}
    )
    if r["forms"] and r["missingCorrectionQuarters"]:
        r["warnings"].append("incompleteCorrectionHistory")
    r["adjustments"] = []
    for request, f in zip(data.get("forms", []), r["forms"], strict=True):
        if versions or len(projected) != len(prior_events):
            prior = build_form(
                request,
                data["asOf"],
                initial,
                original,
                data["opening"],
                prior_events,
                versions,
            )
            r["adjustments"].extend(
                compare(*route_deltas(cells(f), cells(prior), versions))
            )
        r["warnings"] = sorted(set(r["warnings"] + f["warnings"]))
    r["status"] = "review" if r["warnings"] else "calculated"
    return r


def main():
    parser = argparse.ArgumentParser()
    parser.add_argument("--journal", type=Path)
    parser.add_argument("--fno", type=Path)
    parser.add_argument("--fno-pin")
    group = parser.add_mutually_exclusive_group()
    group.add_argument("--additional", action="store_true")
    group.add_argument("--template", action="store_true")
    group.add_argument("--html", action="store_true")
    args = parser.parse_args()
    try:
        require(
            (not args.additional and args.fno_pin is None) or args.fno, "requiresFno"
        )
        data = decode(sys.stdin.read())
        if args.journal:
            require(
                not args.fno and (not (args.template or args.html) or data["action"] == "read"),
                "conflictingOptions",
            )
            r = journal(args.journal, data, settle)
        else:
            r = settle(data)
        if args.fno:
            require(not args.template, "conflictingOptions")
            reconcile(r, args.fno, args.fno_pin)
        output = (
            additional(r)
            if args.additional
            else template(r)
            if args.template
            else page(r)
            if args.html
            else encode(r)
        )
    except (
        sqlite3.Error,
        ValueError,
        TypeError,
        KeyError,
        OSError,
        csv.Error,
        subprocess.SubprocessError,
    ) as error:
        print(
            json.dumps({"error": str(error)}, ensure_ascii=False),
            file=sys.stderr
            if args.html or args.template or args.additional
            else sys.stdout,
        )
        return 2
    print(output, end="" if args.template or args.additional else "\n")
    return int(r["status"] in ("different", "review"))


if __name__ == "__main__":
    sys.exit(main())
