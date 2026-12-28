"""Serialize snapshot changes and decisions in an operator-owned SQLite directory."""

import hashlib
import json
import os
import sqlite3
from lean_bridge import rule
from contextlib import closing
from datetime import date, datetime, timedelta, timezone

from report import BINARY, unique
from zup import identifier


def read(path):
    return json.loads(path.read_text(), object_pairs_hook=unique)


def canonical(obj):
    return json.dumps(
        obj, sort_keys=True, ensure_ascii=False, separators=(",", ":"), allow_nan=False
    )


def fingerprint(obj):
    return hashlib.sha256(canonical(obj).encode()).hexdigest()


def principal(access, credential):
    token = credential.read_text().strip()
    digest = hashlib.sha256(token.encode()).hexdigest()
    matches = [name for name, a in access.items() if a["digest"] == digest]
    if len(token) < 32 or len(matches) != 1:
        return None
    return identifier(matches[0])


def differences(old, current):
    fields = ("organization", "month", "person", "contract", "department", "group")

    def key(x):
        return tuple(x[f] for f in fields)

    before = {key(x): x for x in old["assignments"]}
    for row in current["assignments"]:
        prior = before.get(key(row))
        if not prior:
            continue
        for field, value in row["actual"].items():
            was = prior["actual"].get(field)
            if type(was) is type(value) is int and was != value:
                yield dict(
                    zip(fields, key(row)),
                    field=field,
                    before=was,
                    after=value,
                    delta=value - was,
                )


def policy_changes(old, current):
    def versions(snapshot):
        return {
            (t["organization"], t["month"], t["group"]): t["policyVersion"]
            for t in snapshot["totals"]
            if "policyVersion" in t
        }

    before, after = versions(old), versions(current)
    return [
        dict(
            organization=o,
            month=m,
            group=g,
            before=before[o, m, g],
            after=after[o, m, g],
        )
        for o, m, g in sorted(before.keys() & after.keys())
        if before[o, m, g] != after[o, m, g]
    ]


def decide(db, args, request, load):
    stamp = datetime.now(timezone.utc).isoformat()

    def record(user, ref, action, detail=None):
        db.execute(
            "INSERT INTO actions VALUES(?,?,?,?,?)",
            (stamp, user, ref, action, canonical(detail)),
        )

    access = read(args.root / "access.json")
    user = principal(access, args.credential)
    ref = None

    def error(reason):
        record(user, ref, "refused", reason)
        return dict(error=reason)

    if not user:
        return error("denied")
    role = access[user]["role"]
    scope = access[user]["scope"]
    action = request.get("action", "view")
    allowed = {
        "registerOrder": {"run", "document"},
        "reopen": {"snapshot", "reason"},
        "explain": {"snapshot", "reason", "document"},
        "exception": {"snapshot", "task", "reason", "until", "document"},
        "view": set(),
        "history": set(),
        "submit": {"snapshot"},
        "approve": {"snapshot"},
    }
    if (
        role not in ("hr", "payroll", "approver", "auditor")
        or action not in allowed
        or set(request) - {"action"} != allowed[action]
        or action in ("submit", "explain")
        and role != "payroll"
        or action == "registerOrder"
        and role != "hr"
        or action in ("approve", "exception", "reopen")
        and role != "approver"
    ):
        return error("denied")
    plan, actual = read(args.root / "plan.json"), read(args.root / "actual.json")
    areas = {
        (r["organization"], r["department"]) for r in plan["roster"] + actual["rows"]
    }
    for org in plan["organizations"]:
        for emp in org["employees"]:
            areas.add((org["organization"], emp["department"]))
            for m in emp["ledger"]["months"]:
                for part in [m.get("assignment", {})] + m.get("contracts", []):
                    areas.add(
                        (org["organization"], part.get("department", emp["department"]))
                    )
    if not any(org in scope for org, dep in areas):
        return error("denied")
    if any(
        org not in scope
        or not isinstance(scope[org], list)
        or not ("*" in scope[org] or dep in scope[org])
        for org, dep in areas
    ):
        record(user, None, "limited")
        return (
            dict(ready=False, coverage="unknown")
            if action == "view"
            else error("denied")
        )
    # Order versions are cumulative; only one unincorporated version per run.
    run = identifier(plan["run"])
    pending = db.execute("SELECT document FROM orders WHERE run=?", (run,)).fetchone()
    if pending and plan["orders"] == pending[0]:
        db.execute("DELETE FROM orders WHERE run=?", (run,))
        pending = None
    if action == "registerOrder":
        if request["run"] != run or pending:
            return error("stale")
        last = db.execute(
            "SELECT id,report,scope FROM snapshots ORDER BY id DESC LIMIT 1"
        ).fetchone()
        if (
            not last
            or json.loads(last[1])["run"] != run
            or last[2] != canonical(sorted(areas))
        ):
            return error("stale")
        ref = last[0]
        if db.execute(
            "SELECT 1 FROM actions WHERE snapshot=? AND action='submit'", (ref,)
        ).fetchone():
            return error("locked")
        doc = identifier(request["document"])
        if doc == plan["orders"]:
            return error("stale")
        db.execute("INSERT INTO orders VALUES(?,?)", (run, doc))
        record(user, ref, "registerOrder", doc)
        return dict(recorded=True)
    if role == "hr":
        if action != "view":
            return error("denied")
        record(user, None, "headcount")
        return dict(ready=False, coverage="headcount", assignments=len(plan["roster"]))
    # Recompute before every decision. A superseded snapshot never becomes current again.
    # A version can be retired, but its historical definition is immutable.
    conflicts = set()
    for g in plan["groups"]:
        for policy in g.get("thresholds", []):
            k = (g["organization"], g["group"], identifier(policy["version"]))
            db.execute(
                "INSERT OR IGNORE INTO policies VALUES(?,?,?,?)",
                (*k, canonical(policy)),
            )
            stored = db.execute(
                "SELECT definition FROM policies WHERE org=? AND name=? AND version=?",
                k,
            ).fetchone()[0]
            if stored != canonical(policy):
                conflicts.add(k[:2])
    report = load(plan, actual, conflicts, pending, access)
    generation = db.execute(
        "SELECT count(*) FROM actions WHERE action IN ('registerOrder','reopen')"
    ).fetchone()[0]
    engine = hashlib.sha256(BINARY.read_bytes()).hexdigest()
    epoch = db.execute("SELECT max(id) FROM inputs").fetchone()[0]
    digest = fingerprint([access, plan, actual, report, engine, generation, epoch])
    last = db.execute(
        "SELECT id,digest,scope,report FROM snapshots ORDER BY id DESC LIMIT 1"
    ).fetchone()
    changes = []
    report["run"] = plan["run"]
    report["policyChanges"] = []
    if not last or last[1] != digest:
        unresolved = set()
        resolved = []
        if last and last[2] == canonical(sorted(areas)):
            old = json.loads(last[3])
            if old["run"] == plan["run"]:
                changes = list(differences(old, report))
                report["policyChanges"] = policy_changes(old, report)
                resolved = sorted(
                    {t["id"] for t in old["tasks"]} - {t["id"] for t in report["tasks"]}
                )
                if not db.execute(
                    "SELECT 1 FROM actions WHERE snapshot=? AND action='explain'",
                    (last[0],),
                ).fetchone():
                    unresolved.update(old["unexplained"])
        report["unexplained"] = sorted(unresolved.union(resolved))
        ref = db.execute(
            "INSERT INTO snapshots(digest,scope,report) VALUES(?,?,?)",
            (digest, canonical(sorted(areas)), canonical(report)),
        ).lastrowid
        record(
            user,
            ref,
            "recheck",
            dict(
                resolved=resolved,
                changes=changes,
                policy=plan["policy"],
                policyChanges=report["policyChanges"],
                orders=plan["orders"],
                timesheet=plan["timesheet"],
            ),
        )
    else:
        ref = last[0]
        previous = json.loads(last[3])
        report["unexplained"] = previous["unexplained"]
        report["policyChanges"] = previous.get("policyChanges", [])
    report["changes"] = changes
    token = str(ref) + "-" + digest
    if action == "history":
        # Historical amounts are never inferred to be visible from current access.
        out = []
        for at, who, act, n, detail, old in db.execute(
            "SELECT at,actor,action,snapshot,detail,scope FROM actions JOIN snapshots ON snapshot=id ORDER BY actions.rowid"
        ):
            if all(
                d in scope.get(o, []) or "*" in scope.get(o, [])
                for o, d in json.loads(old)
            ):
                out.append(
                    dict(
                        at=at,
                        actor=who,
                        action=act,
                        revision=n,
                        detail=json.loads(detail),
                    )
                )
        return dict(history=out)
    if action != "view" and request["snapshot"] != token:
        return error("stale")
    signs = dict(
        db.execute(
            "SELECT action,actor FROM actions WHERE snapshot=? AND action IN ('submit','approve')",
            (ref,),
        )
    )
    today = datetime.now(timezone(timedelta(hours=5))).date()
    exceptions = {}
    for (item,) in db.execute(
        "SELECT detail FROM actions WHERE snapshot=? AND action='exception' ORDER BY rowid",
        (ref,),
    ):
        decision = json.loads(item)
        exceptions[decision["task"]] = decision
    if action == "reopen":
        if not signs:
            return error("sequence")
        record(user, ref, "reopen", identifier(request["reason"]))
        return decide(db, args, {}, load)
    if action == "explain":
        if signs or not report["unexplained"]:
            return error("sequence")
        record(
            user,
            ref,
            "explain",
            dict(
                tasks=report["unexplained"],
                reason=identifier(request["reason"]),
                document=identifier(request["document"]),
            ),
        )
    report["explained"] = not report["unexplained"] or bool(
        db.execute(
            "SELECT 1 FROM actions WHERE snapshot=? AND action='explain'", (ref,)
        ).fetchone()
    )
    if action == "exception":
        task = next((t for t in report["tasks"] if t["id"] == request["task"]), None)
        reason = rule(
            "waiverCheck",
            dict(
                priority=task["priority"] if task else "",
                locked=bool(signs),
                until=date.fromisoformat(request["until"]).toordinal(),
                today=today.toordinal(),
            ),
        )
        if reason:
            return error(reason)
        decision = dict(
            task=task["id"],
            reason=identifier(request["reason"]),
            document=identifier(request["document"]),
            until=request["until"],
            actor=user,
        )
        if decision != exceptions.get(task["id"]):
            record(user, ref, "exception", decision)
        exceptions[task["id"]] = decision
    deadlines = []
    for t in report["tasks"]:
        exc = exceptions.get(t["id"])
        limits = {}
        if exc:
            limits["until"] = date.fromisoformat(exc["until"]).toordinal()
        if t["due"]:
            limits["due"] = date.fromisoformat(t["due"]).toordinal()
        deadlines.append(limits)
    decision = rule(
        "decision",
        dict(
            action=action,
            signs=signs,
            user=user,
            explained=report["explained"],
            today=today.toordinal(),
            tasks=deadlines,
        ),
    )
    for t, state in zip(report["tasks"], decision["states"], strict=True):
        t.update(state, exception=exceptions.get(t["id"]))
    blocked = decision["blocked"]
    if decision["reason"]:
        return error(decision["reason"])
    if action in ("submit", "approve"):
        if action not in signs:
            record(user, ref, action)
            signs[action] = user
    elif action == "view":
        record(user, ref, "view")
    return dict(
        report,
        snapshot=token,
        ready="approve" in signs and not blocked,
        locked="submit" in signs,
        signatures=signs,
    )


def input_hash(root):
    hashes = []
    for name in ("access.json", "plan.json", "actual.json"):
        try:
            hashes.append(hashlib.sha256((root / name).read_bytes()).hexdigest())
        except FileNotFoundError:
            hashes.append(None)
    return fingerprint(hashes)


def run(args, request, load):
    os.umask(0o077)
    with closing(sqlite3.connect(args.root / "control.sqlite", timeout=20)) as db, db:
        db.execute("BEGIN IMMEDIATE")
        db.execute(
            "CREATE TABLE IF NOT EXISTS snapshots(id INTEGER PRIMARY KEY,digest TEXT,scope TEXT,report TEXT)"
        )
        db.execute(
            "CREATE TABLE IF NOT EXISTS actions(at TEXT,actor TEXT,snapshot INTEGER,action TEXT,detail TEXT)"
        )
        db.execute(
            "CREATE TABLE IF NOT EXISTS policies(org TEXT,name TEXT,version TEXT,definition TEXT,PRIMARY KEY(org,name,version))"
        )
        db.execute(
            "CREATE TABLE IF NOT EXISTS orders(run TEXT PRIMARY KEY,document TEXT)"
        )
        db.execute(
            "CREATE TABLE IF NOT EXISTS inputs(id INTEGER PRIMARY KEY,digest TEXT)"
        )
        before = input_hash(args.root)
        previous = db.execute(
            "SELECT digest FROM inputs ORDER BY id DESC LIMIT 1"
        ).fetchone()
        if previous != (before,):
            db.execute("INSERT INTO inputs(digest) VALUES(?)", (before,))
        # A malformed edit still invalidates the old signatures. Never commit
        # a decision over sources replaced while the Lean process was running.
        db.execute("SAVEPOINT decision")
        try:
            result = decide(db, args, request, load)
        except (
            ValueError,
            TypeError,
            KeyError,
            AttributeError,
            IndexError,
            OverflowError,
            OSError,
        ):
            db.execute("ROLLBACK TO decision")
            return dict(error="invalidControl")
        after = input_hash(args.root)
        if after != before:
            db.execute("ROLLBACK TO decision")
            db.execute("INSERT INTO inputs(digest) VALUES(?)", (after,))
            return dict(error="stale")
        return result
