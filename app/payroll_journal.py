"""Local append-only payroll revisions. Never initiates payments."""

from copy import deepcopy
from decimal import Decimal
from money_json import encode
import calendar
import json
import sqlite3
from contextlib import closing

from cash import require, day, period
from zup import MONEY, identifier


def canonical(data):
    return json.dumps(
        data, ensure_ascii=False, sort_keys=True, separators=(",", ":"), allow_nan=False
    )


def state(db, org, revision=None):
    if revision is None:
        row = db.execute(
            "SELECT rev,facts,report FROM payroll WHERE org=? ORDER BY rev DESC LIMIT 1", (org,)
        ).fetchone()
    else:
        row = db.execute(
            "SELECT rev,facts,report FROM payroll WHERE org=? AND rev=?", (org, revision)
        ).fetchone()
    return (
        (row[0], json.loads(row[1]), json.loads(row[2], parse_float=Decimal))
        if row
        else (0, None, None)
    )


def prefix(old, new):
    require(
        isinstance(new, list) and canonical(new[: len(old)]) == canonical(old), "journalHistory"
    )
    return new[len(old) :]


CAREER_DATES = {"changes": "date", "awards": "accrued", "absences": None}


def later_facts(plan, cutoff):
    return {
        field: [i for i in plan[field] if (i[key] if key else i) > cutoff]
        for field, key in CAREER_DATES.items()
    }


def future_careers(ledger, cutoff):
    result = {}
    for plan in ledger.get("careers", []):
        facts = later_facts(plan, cutoff)
        if any(facts.values()):
            result[plan["contract"]] = facts
    return result


def career_growth(old, new, closed):
    """Only extend the confirmed horizon. Earlier changes require a correction."""
    before, after = old.get("careers", []), new.get("careers", [])
    require(isinstance(after, list) and len(after) >= len(before), "journalHistory")
    for a, b in zip(before, after):

        def identity(c):
            return {
                k: v for k, v in c.items() if k not in CAREER_DATES and k != "through"
            }

        require(
            canonical(identity(a)) == canonical(identity(b))
            and b["through"] >= a["through"],
            "journalHistory",
        )
        for field, key in CAREER_DATES.items():
            for item in prefix(a[field], b[field]):
                date = item[key] if key else item
                require(
                    date // 100 > a["through"] and day(date) > closed, "journalHistory"
                )
    for c in after[len(before) :]:
        require(c["changes"] and old["months"], "journalHistory")
        date = c["changes"][0]["date"]
        require(
            date // 100 > old["months"][-1]["month"] and day(date) > closed,
            "journalHistory",
        )


def extend_correction(original, replacement, last):
    # Carry later facts onto the corrected baseline, never overwrite the order.
    plans = replacement.get("careers", [])
    if not plans and "careers" not in original:
        return
    source = {c["contract"]: c for c in original.get("careers", [])}
    for c in plans:
        previous = source.pop(c["contract"], None)
        require(
            previous is not None and c["through"] <= previous["through"],
            "changedPeriodSet",
        )
        tail = later_facts(previous, c["through"] * 100 + 31)
        for field, items in tail.items():
            c[field].extend(deepcopy(items))
        require(
            later_facts(c, last * 100 + 31) == later_facts(previous, last * 100 + 31),
            "futureCorrection",
        )
        c["through"] = previous["through"]
    for c in source.values():
        require(c["changes"] and "careers" in replacement, "changedPeriodSet")
        require(c["changes"][0]["date"] // 100 > last, "changedPeriodSet")
        plans.append(deepcopy(c))


def check_growth(old, data, closed):
    require(canonical(data) != canonical(old), "unchangedJournal")
    require(data["asOf"] >= old["asOf"], "journalHistory")
    require(canonical(data["opening"]) == canonical(old["opening"]), "journalHistory")
    prior = {emp["person"]: emp for emp in old["register"]["employees"]}
    for emp in data["register"]["employees"]:
        prev = prior.pop(emp["person"], None)
        months = emp["ledger"]["months"]
        if prev:
            career_growth(prev["ledger"], emp["ledger"], closed)

            def stable(e):
                return dict(e, ledger=dict(e["ledger"], months=[], careers=[]))

            require(canonical(stable(prev)) == canonical(stable(emp)), "journalHistory")
            months = prefix(prev["ledger"]["months"], months)
        require(all(day(m["month"] * 100 + 1) > closed for m in months), "closedAccrual")
    require(not prior, "journalHistory")
    for field in ("events", "corrections"):
        for item in prefix(old[field], data[field]):
            require(day(item["date"]) > closed, "closedDocument")
    added = prefix(old.get("leaves", []), data.get("leaves", []))
    for item in added:
        for job in ("job",) if item["leave"]["mode"] == "singleLeave" else ("main", "secondary"):
            events = item["leave"][job].get("benefits", {}).get("events", [])
            require(
                all(day(e["leave"]["start"]) > closed for e in events if "leave" in e),
                "closedAccrual",
            )
    if "funds" in old or "funds" in data:
        a, b = old["funds"], data["funds"]
        require(
            canonical(dict(a, transfers=[], allocations=[]))
            == canonical(dict(b, transfers=[], allocations=[])),
            "journalHistory",
        )
        prefix(a["allocations"], b["allocations"])
        for t in prefix(a["transfers"], b["transfers"]):
            require(day(t["date"]) > closed, "closedDocument")


def close_month(facts, report, label, closed):
    months = sorted({a["period"] for a in report["accounts"] if not a.get("opening")})
    if closed:
        year, m = map(int, closed.split("-"))
        expected = f"{year + (m == 12)}-{m % 12 + 1:02}"
    else:
        expected = months[0]
    require(period(label) == expected and label in months, "closeSequence")
    y, m = map(int, label.split("-"))
    require(facts["asOf"] >= y * 10000 + m * 100 + calendar.monthrange(y, m)[1], "monthNotComplete")
    return label


def reverse(facts, request, reversals, closed):
    target = identifier(request["target"])
    require(target not in {r["target"] for r in reversals}, "alreadyReversed")
    date = request["date"]
    require(day(date) > closed and date >= facts["asOf"], "closedDocument")
    identifier(request["reason"])
    active = [
        e
        for e in facts["corrections"] + facts["events"]
        if not any(r["target"] == e["id"] for r in reversals)
    ]
    item = next((e for e in active if e["id"] == target), None)
    require(item is not None, "unknownReversal")
    if "kind" not in item:
        require("mistakenImport" not in request, "journalRequest")
        require(
            not any(
                e["person"] == item["person"]
                and e["id"] != target
                and (e["date"], i) > (item["date"], active.index(item))
                for i, e in enumerate(active)
                if "kind" not in e
            ),
            "reverseLaterFirst",
        )
    else:
        require(
            not any(c["payment"] == target for e in active for c in e.get("recover", [])),
            "leaveRecoveryDependency",
        )
        require("mistakenImport" in request, "bankReversalEvidence")
        identifier(request["mistakenImport"])
        require(
            item["kind"] in ("payment", "return")
            and not any(e.get("reference") == target for e in active),
            "reverseDependency",
        )
    reversals.append({k: request[k] for k in ("id", "date", "reason", "target")})
    if "kind" in item:
        reversals[-1].update(original=item, mistakenImport=request["mistakenImport"])
    facts["asOf"] = date


def frozen_orders(report, through):
    # Actual transfers are also independently proven by dated bank evidence.
    return sorted(
        (r["person"], r["period"], canonical(order))
        for r in report["accounts"]
        if r["period"] <= through
        for order in r.get("collection", {}).get("orders", [])
        if any(order[k] for k in ("current", "opening", "taken", "transferred", "remaining"))
    )


def differences(last, report):
    old = {(r["person"], r["period"]): r for r in last["accounts"]} if last else {}
    for row in report["accounts"]:
        person, label = row["person"], row["period"]
        before = old.get((person, label), {})
        delta = {
            k: row.get(k, 0) - before.get(k, 0)
            for k in (
                *MONEY,
                "returned",
                "due",
                "overpaid",
                "ipnPaid",
                "opvPaid",
                "claimed",
                "recovered",
            )
        }
        if any(delta.values()):
            yield dict(person=person, period=label, delta=delta)


def calculate(facts, settle, reversals):
    data = deepcopy(facts)
    refs = {}
    seen = set()
    for item in data["events"] + data.get("funds", {}).get("transfers", []):
        evidence = identifier(item.pop("evidence", ""))
        require(evidence not in seen, "duplicateBankLine")
        seen.add(evidence)
        refs[identifier(item["id"])] = evidence
    excluded = {r["target"] for r in reversals}
    ids = [identifier(item["id"]) for field in ("corrections", "events") for item in data[field]]
    require(len(ids) == len(set(ids)), "duplicateDocument")
    for field in ("corrections", "events"):
        data[field] = [item for item in data[field] if item["id"] not in excluded]
    adjustments = set()
    for change in data["corrections"]:
        basis = change.pop("evidence", None)
        key = (
            ("ref", identifier(basis))
            if basis is not None
            else (
                "facts",
                canonical({k: v for k, v in change.items() if k not in ("id", "reason")}),
            )
        )
        require(key not in adjustments, "duplicateCorrection")
        adjustments.add(key)
    # A replacement was complete when recorded. Preserve later months on replay.
    ledgers = {e["person"]: e["ledger"] for e in data["register"]["employees"]}
    for change in data["corrections"]:
        if "ledger" not in change:
            continue
        original = ledgers[change["person"]]
        replacement = change["ledger"]
        suffix = original["months"][len(replacement["months"]) :]
        if suffix:
            require(
                replacement["months"]
                and (
                    suffix[0]["month"] > change["date"] // 100
                    or (
                        "careers" in replacement
                        and "careers" in original
                        and suffix[0]["month"] == change["date"] // 100
                    )
                )
                and "source" not in replacement
                and "source" not in original,
                "changedPeriodSet",
            )
            extend_correction(original, replacement, replacement["months"][-1]["month"])
            replacement["months"].extend(deepcopy(suffix))
    report = settle(data)
    if any("original" in item for item in reversals):
        report["warnings"].append("bankReversalReview")
        report["status"] = "review"
    for event in report["journal"]:
        event["evidence"] = refs[event.get("bankId", event["id"])]
    by_id, by_document = {}, {}
    for account in report["accounts"]:
        for order in account.get("collection", {}).get("orders", []):
            if order["kind"] != "recalledLeave" or not (order["current"] or order["opening"]):
                continue
            person = account["person"]
            key = person, identifier(order["id"])
            doc = person, identifier(order["document"])
            if key in by_id or doc in by_document:
                require(
                    by_id.get(key) == (doc, order["opening"])
                    and by_document.get(doc) == key
                    and order["current"] == 0,
                    "duplicateLeaveOrder",
                )
            require(not (order["current"] and order["opening"]), "duplicateLeaveOrder")
            by_id[key] = doc, order["remaining"]
            by_document[doc] = key
    return report


def journal(path, request, settle):
    org = identifier(request["organization"])
    action = request["action"]
    if action == "read":
        require(
            set(request) - {"action", "organization"} in (set(), {"revision"}, {"closedPeriod"}),
            "journalRequest",
        )
        require("revision" not in request or type(request["revision"]) is int, "journalRequest")
        require(path.is_file(), "journalNotFound")
        with closing(sqlite3.connect(path.resolve().as_uri() + "?mode=ro", uri=True)) as db:
            _, _, report = state(db, org, request.get("revision"))
            require(report is not None, "journalNotFound")
            if "closedPeriod" in request:
                revision = report["closedVersions"].get(period(request["closedPeriod"]))
                require(revision is not None, "monthNotClosed")
                _, _, report = state(db, org, revision)
            return report
    key = identifier(request["id"])
    require(type(request["expectedRevision"]) is int, "journalRequest")
    with closing(sqlite3.connect(path, timeout=10)) as db, db:
        db.execute("BEGIN IMMEDIATE")
        db.execute("""CREATE TABLE IF NOT EXISTS payroll(
            org TEXT NOT NULL, rev INTEGER NOT NULL, command TEXT NOT NULL,
            request TEXT NOT NULL, facts TEXT NOT NULL, report TEXT NOT NULL,
            created TEXT NOT NULL DEFAULT CURRENT_TIMESTAMP,
            PRIMARY KEY(org,rev), UNIQUE(org,command))""")
        for op in ("DELETE", "UPDATE"):
            db.execute(f"""CREATE TRIGGER IF NOT EXISTS payroll_no_{op} BEFORE {op} ON payroll
                       BEGIN SELECT RAISE(ABORT,'immutableJournal'); END""")
        prior = db.execute(
            "SELECT request,report FROM payroll WHERE org=? AND command=?", (org, key)
        ).fetchone()
        if prior:
            require(prior[0] == canonical(request), "journalIdConflict")
            return json.loads(prior[1], parse_float=Decimal)
        rev, old, last = state(db, org)
        require(request["expectedRevision"] == rev, "journalStale")
        base = {"organization", "action", "id", "expectedRevision"}
        reversals = deepcopy(last["reversals"]) if last else []
        closed = last["closedThrough"] if last else ""
        if action == "post" and set(request) == base | {"data"}:
            facts = request["data"]
            require(facts["register"]["organization"] == org, "journalOrganization")
            if old:
                check_growth(old, facts, closed)
            report = calculate(facts, settle, reversals)
        elif (
            action == "reverse"
            and old
            and set(request) - {"mistakenImport"} == base | {"target", "reason", "date"}
        ):
            facts = old
            reverse(facts, request, reversals, closed)
            report = calculate(facts, settle, reversals)
        elif action == "close" and old and set(request) == base | {"period"}:
            facts, report = old, last
            closed = close_month(facts, report, request["period"], closed)
        else:
            raise ValueError("journalRequest")
        if closed and last:
            require(
                frozen_orders(last, closed) == frozen_orders(report, closed),
                "closedWithholdingConflict",
            )
        snapshots = dict(last["closedVersions"]) if last else {}
        if action == "close":
            snapshots[closed] = rev + 1
        changes = list(differences(last, report))
        report.update(
            revision=rev + 1,
            command=key,
            closedThrough=closed,
            journalDelta=changes,
            reversals=reversals,
            closedVersions=snapshots,
        )
        db.execute(
            "INSERT INTO payroll(org,rev,command,request,facts,report) VALUES (?,?,?,?,?,?)",
            (org, rev + 1, key, canonical(request), canonical(facts), encode(report)),
        )
        return report
