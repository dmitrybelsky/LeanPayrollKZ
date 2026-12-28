"""Local P41–42 gateway. Only an operator can supply access rules and evidence."""

import hashlib
import hmac
import json
import os
import sqlite3
from contextlib import closing
from datetime import datetime, timezone, timedelta

from control_journal import canonical, fingerprint
from lean_bridge import rule
from journal_guard import checkpoint
from report import unique
from payslips import book, render


def latest(db, key):
    row = db.execute(
        "SELECT body,digest FROM events WHERE scope=? ORDER BY seq DESC LIMIT 1",
        (canonical(key),),
    ).fetchone()
    if not row:
        return None
    if fingerprint([key, row[0]]) != row[1]:
        raise ValueError("damagedArchive")
    return json.loads(row[0])


def append(db, key, value, actor, receipt=None):
    body = canonical(value)
    try:
        db.execute(
            "INSERT INTO events(scope,body,digest,actor,ts,receipt) VALUES(?,?,?,?,?,?)",
            (
                canonical(key),
                body,
                fingerprint([key, body]),
                actor,
                datetime.now(timezone.utc).isoformat(),
                canonical(receipt) if receipt else None,
            ),
        )
    except sqlite3.IntegrityError as e:
        raise ValueError("usedReceipt") from e


def scope(source):
    return {
        k: source[k] for k in ("organization", "month", "run", "version", "checksum")
    }


def slips(db, actor, q):
    op = q["op"]
    root = ["book", q["organization"], q["month"]]
    current = latest(db, root)
    target = scope(q)
    key = root + [q["version"]]
    if op == "archive":
        b = book(q["source"])
        ref = scope(dict(b, checksum=fingerprint(b)))
        rule("slipStep", dict(request=q, archive=current, candidate=ref))
        append(db, key, dict(data=b, reason=q["reason"], approvedBy=actor), actor)
        append(db, root, ref, actor)
        return ref
    access = dict(op=op, target=target, archive=current)
    if rule("bookAccess", access) == "auditMismatch":
        return rule("slipAudit", dict(target=target, archive=current))
    snapshot = latest(db, key)
    if not snapshot:
        raise ValueError("missingArchive")
    b = snapshot["data"]
    rule("bookAccess", dict(access, snapshot=scope(dict(b, checksum=fingerprint(b)))))
    people = {r["person"]: r for r in b["slips"]}
    if op in ("audit", "history"):
        issued = []
        for person in people:
            item = latest(db, key + [person])
            if item:
                issued.append({k: v for k, v in item.items() if k != "pages"})
        if op == "history":
            return dict(snapshot, issued=issued)
        return rule(
            "slipAudit",
            dict(target=target, archive=current, expected=list(people), issued=issued),
        )
    person = q["person"]
    if person not in people:
        raise ValueError("unknownEmployee")
    key += [person]
    prev = latest(db, key)
    status = rule("slipStep", dict(request=q, archive=current, previous=prev))
    if op == "read":
        return dict(
            html=prev["pages"][q["lang"]], digest=prev["digest"], version=q["version"]
        )
    receipt = None
    if op == "generate":
        pages = {lang: render(b, lang, people[person]) for lang in ("ru", "kk", "en")}
        prev = dict(
            target,
            person=person,
            channel=q["channel"],
            pages=pages,
            digest=fingerprint([target, person, q["channel"], pages]),
        )
    if op == "receive":
        prev.update(receipt=q["receipt"], receivedBy=actor)
        receipt = ["slip", q["organization"], q["channel"], q["receipt"]]
    append(db, key, dict(prev, status=status), actor, receipt)
    return dict(
        status=status, version=q["version"], channel=q["channel"], person=person
    )


class Gateway:
    def __init__(self, path, access, *, clock=None):
        self.clock = clock or (
            lambda: int(datetime.now(timezone(timedelta(hours=5))).strftime("%Y%m%d"))
        )
        self.path = path
        self.evidence = {}
        self.access = access
        fd = os.open(path, os.O_CREAT | os.O_RDWR | os.O_NOFOLLOW, 0o600)
        try:
            if os.fstat(fd).st_mode & 0o077:
                raise PermissionError("privateFileRequired")
        finally:
            os.close(fd)

    def __call__(self, env, start_response):
        def response(status, data):
            body = canonical(data).encode()
            start_response(
                status,
                [
                    ("Content-Type", "application/json; charset=utf-8"),
                    ("Cache-Control", "no-store"),
                    ("Content-Length", str(len(body))),
                ],
            )
            return [body]

        if env.get("REQUEST_METHOD") != "POST" or env.get("PATH_INFO") != "/v1/payroll":
            return response("404 Not Found", {"error": "endpoint"})
        auth = env.get("HTTP_AUTHORIZATION", "")
        if not auth.startswith("Bearer "):
            return response("401 Unauthorized", {"error": "authentication"})
        try:
            n = int(env.get("CONTENT_LENGTH") or 0)
            if (
                not 0 < n <= 4 * 1024 * 1024
                or env.get("CONTENT_TYPE", "").split(";")[0] != "application/json"
            ):
                raise ValueError("request")
            body = env["wsgi.input"].read(n)
            if len(body) != n:
                raise ValueError("truncated")
            data = json.loads(body.decode("utf-8"), object_pairs_hook=unique)
            result = self.request(auth[7:], data)
        except PermissionError:
            return response("403 Forbidden", {"error": "forbidden"})
        except (
            ValueError,
            KeyError,
            TypeError,
            AttributeError,
            OverflowError,
            RecursionError,
        ):
            return response("400 Bad Request", {"error": "invalidRequest"})
        except (sqlite3.Error, OSError):
            return response("503 Service Unavailable", {"error": "unavailable"})
        return response("200 OK", result)

    def request(self, token, q):
        digest = hashlib.sha256(token.encode()).hexdigest()
        actors = [
            a
            for a, g in self.access.items()
            if hmac.compare_digest(digest, g["digest"])
        ]
        if len(actors) != 1 or len(token) < 32:
            raise PermissionError("forbidden")
        actor = actors[0]
        grant = {k: v for k, v in self.access[actor].items() if k != "digest"}
        today = self.clock()
        try:
            rule("gatewayAccess", dict(request=q, grant=grant, today=today))
        except ValueError as e:
            raise PermissionError("forbidden") from e
        with closing(sqlite3.connect(self.path)) as db, db:
            db.execute("BEGIN IMMEDIATE")
            db.execute("""CREATE TABLE IF NOT EXISTS events(seq INTEGER PRIMARY KEY,
                scope TEXT NOT NULL,body TEXT NOT NULL,digest TEXT NOT NULL,
                actor TEXT NOT NULL,ts TEXT NOT NULL,receipt TEXT UNIQUE)""")
            db.execute("CREATE INDEX IF NOT EXISTS timeline ON events(scope,seq)")
            if q["op"] == "compare":
                return rule("enbekCompare", q)
            if q["op"] in ("send", "answer", "inbox", "status"):
                db.execute("""CREATE TABLE IF NOT EXISTS channel_ids(
                    business TEXT PRIMARY KEY, address TEXT UNIQUE NOT NULL, original TEXT NOT NULL)""")
                queries = [
                    "SELECT * FROM channel_ids ORDER BY business",
                    """SELECT * FROM events WHERE scope LIKE '["exchange",%' ORDER BY seq""",
                ]
                with checkpoint(
                    db, self.path, "receiver", queries, "recipientStatusRequired"
                ):
                    return exchange(db, actor, q, grant, self.evidence, today)
            return slips(db, actor, q)


def signature_key(organization, month, row, attempt):
    return fingerprint(
        [
            ["exchange", organization, "bank", month],
            row["id"],
            row["version"],
            row["payload"],
            attempt,
        ]
    )


def exchange(db, actor, q, grant, evidence, today):
    op = q["op"]
    root = ["exchange", q["organization"], q["route"], q["month"]]
    if op == "inbox":
        packets = [latest(db, root + [key]) for key in q["ids"]]
        statuses = [packet["state"]["status"] if packet else None for packet in packets]
        pending = rule("pendingIndexes", dict(statuses=statuses))
        return dict(messages=[packets[i] for i in pending])
    outgoing = op == "send"
    if outgoing or op == "status":
        checks = rule(
            "channelRequest",
            dict(
                week=grant.get("week", 5),
                route=q["route"],
                month=q["month"],
                rows=q["rows"],
                basis=grant.get("basis", ""),
            ),
        )
        # The recipient resolves technical aliases under the same write lock
        # as the delivery. Only Lean defines which payload fields identify it.
        keys = rule("channelKeys", dict(route=q["route"], items=q["rows"]))
        resolved = []
        aliases = {}
        for row in q["rows"]:
            business = canonical([*root, keys[row["id"]]])
            existing = db.execute(
                "SELECT original FROM channel_ids WHERE business=?", (business,)
            ).fetchone()
            if existing:
                aliases[row["id"]] = existing[0]
                row = dict(row, id=existing[0])
                if latest(db, root + [row["id"]]) is None:
                    raise ValueError("recipientStatusRequired")
            elif outgoing:
                if latest(db, root + [row["id"]]) is not None:
                    raise ValueError("changedOperation")
                db.execute(
                    "INSERT INTO channel_ids VALUES(?,?,?)",
                    (business, canonical(root + [row["id"]]), row["id"]),
                )
            if op == "status":
                observed = latest(db, root + [row["id"]]) if existing else None
                digest = fingerprint([root, row["id"], row["version"], row["payload"]])
                resolved.append(
                    rule(
                        "channelStatus",
                        dict(
                            id=row["id"],
                            version=row["version"],
                            digest=digest,
                            state=observed["state"] if observed else None,
                        ),
                    )
                )
            else:
                resolved.append(row)
        if op == "status":
            return dict(rows=resolved, send=[])
        for limit in checks["deadlines"]:
            limit["id"] = aliases.get(limit["id"], limit["id"])
        deadlines = {limit["id"]: limit["due"] for limit in checks["deadlines"]}
        q = dict(q, rows=resolved)
    answers = [] if outgoing else q["answers"]
    inputs = q["rows"] if outgoing else answers
    if not inputs:
        raise ValueError("emptyBatch")
    batch = []
    prior = []
    packets = {}
    for row in inputs:
        key = row["id"]
        old = latest(db, root + [key])
        if old:
            prior.append(old["state"])
        if outgoing:
            version = row["version"]
            body = row["payload"]
            digest = fingerprint([root, key, version, body])
            item = dict(id=key, version=version, digest=digest, due=deadlines.get(key))
            if old:
                item.update(previousPayload=old["payload"], payload=body)
            batch.append(item)
            packets[key] = dict(payload=body)
        else:
            if not old:
                raise ValueError("unknownAnswer")
            batch.append({k: old["state"][k] for k in ("id", "version", "digest")})
            packets[key] = old
    result = rule(
        "exchangeRows", dict(batch=batch, prior=prior, answers=answers, today=today)
    )
    send = set(result["send"])
    for state in result["rows"]:
        key = state["id"]
        if outgoing and key not in send:
            continue
        if not outgoing and packets[key]["state"] == state:
            continue
        receipt = root[:3] + [state["receipt"]] if state["receipt"] else None
        if outgoing and q["route"] == "bank":
            pointer = signature_key(
                q["organization"],
                q["month"],
                dict(state, payload=packets[key]["payload"]),
                state["attempt"],
            )
            proof = rule(
                "signatureCheck",
                dict(evidence=evidence.get(pointer), actor=actor, today=today),
            )
            packets[key]["signature"] = proof
            receipt = ["signature", q["organization"], proof["id"]]
        append(db, root + [key], dict(packets[key], state=state), actor, receipt)
    if outgoing:
        result.update(checks)
    return result
