"""Append-only local timecard snapshots. Approval evidence comes from the operator."""

from contextlib import closing
import json
import sqlite3
from pathlib import Path
from control_journal import canonical, fingerprint
from hr_common import require, day, num
from zup import identifier


def validate(wf, issues):
    actors = [identifier(x["actor"]) for x in wf["decisions"]]
    dates = [day(x["date"]) for x in wf["decisions"]]
    if (
        not actors
        or actors != wf["stages"]
        or len(set(actors)) != len(actors)
        or dates != sorted(dates)
        or wf.get("open")
        or dates[-1] > day(wf["deadline"])
    ):
        issues.append(dict(rule="F160", code="approvalReview"))


def differences(old, new):
    def amounts(r):
        return {(x["person"], x["contract"]): x for x in r["rows"]}

    before, after = amounts(old), amounts(new)
    for k in sorted(before.keys() | after.keys()):
        prior, current = before.get(k, {}), after.get(k, {})
        if prior != current:
            delta = {
                name: current.get(name, 0) - prior.get(name, 0)
                for name in (
                    "minutes",
                    "night",
                    "special",
                    "base",
                    "gross",
                    "averageBase",
                    "reserve",
                )
            }
            yield dict(person=k[0], contract=k[1], **delta)


def tax_differences(old, new):
    def amounts(r):
        return {x["person"]: x.get("slip", {}) for x in r["payroll"]}

    before, after = amounts(old), amounts(new)
    for person in sorted(before.keys() | after.keys()):
        a, b = before.get(person, {}), after.get(person, {})
        delta = {
            k: b.get(k, 0) - a.get(k, 0)
            for k in a.keys() | b.keys()
            if type(b.get(k, 0)) is int and b.get(k, 0) != a.get(k, 0)
        }
        if delta:
            yield dict(person=person, fields=delta)


def persist(data, result, args):
    stream = canonical(
        [identifier(data["organization"]), num(data["year"]), num(data["month"])]
    )
    require(args.db)
    reading = args.read is not None
    target = Path(args.db).resolve().as_uri() + "?mode=ro" if reading else args.db
    with closing(sqlite3.connect(target, uri=reading)) as db, db:
        if reading:
            hit = db.execute(
                "SELECT payload FROM timecards WHERE scope=? AND rev=?",
                (stream, args.read),
            ).fetchone()
            require(hit)
            obj = json.loads(hit[0])
            require(fingerprint(obj["source"]) == obj["report"]["checksum"])
            return obj["report"]
        wf = data["workflow"]
        rev = num(wf["version"])
        result.update(
            stored=False,
            replay=False,
            checksum=fingerprint(data),
            version=rev,
            changes=[],
            taxChanges=[],
        )
        if not result["ready"]:
            return result
        db.execute("BEGIN IMMEDIATE")
        db.execute(
            "CREATE TABLE IF NOT EXISTS timecards(scope TEXT,rev INTEGER,payload TEXT,PRIMARY KEY(scope,rev))"
        )
        hit = db.execute(
            "SELECT rev,payload FROM timecards WHERE scope=? ORDER BY rev DESC LIMIT 1",
            (stream,),
        ).fetchone()
        ok = rev == 1 and not wf.get("parent")
        if hit:
            prev = json.loads(hit[1])
            checksum = fingerprint(prev["source"])
            require(checksum == prev["report"]["checksum"])
            if result["checksum"] == checksum:
                return dict(prev["report"], stored=False, replay=True)
            change = wf.get("change", {})
            ok = (
                rev == hit[0] + 1
                and wf.get("parent") == checksum
                and change.get("approvedBy") in prev["source"]["workflow"]["stages"]
                and change.get("actor") != change.get("approvedBy")
                and all(
                    change.get(k) and identifier(change[k])
                    for k in ("id", "actor", "reason")
                )
            )
            result["taxChanges"] = list(tax_differences(prev["report"], result))
            result["changes"] = list(differences(prev["report"], result))
        if not ok:
            result["ready"] = False
            result["issues"].append(dict(rule="F159", code="locked"))
        else:
            result["stored"] = True
            db.execute(
                "INSERT INTO timecards VALUES (?,?,?)",
                (stream, rev, canonical(dict(source=data, report=result))),
            )
    return result
