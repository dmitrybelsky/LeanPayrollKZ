"""Local, serialised observations. No transport or bank operations."""

from contextlib import closing
import json
import sqlite3
from control_journal import canonical, fingerprint
from lean_bridge import rule
from journal_guard import checkpoint


def record(path, request, pin, response, trust):
    if not path or str(path) == ":memory:":
        raise ValueError("journalRequired")
    dispatch = request["data"]["dispatch"]
    org = dispatch["organization"]
    keys = {
        row["id"]: canonical([org, row["route"], row["reference"]])
        for row in dispatch["items"]
    }
    with closing(sqlite3.connect(path)) as db, db:
        db.execute("BEGIN IMMEDIATE")
        db.execute("""CREATE TABLE IF NOT EXISTS observations(
            seq INTEGER PRIMARY KEY, operation TEXT, body TEXT, digest TEXT,
            manifest TEXT, issuer TEXT, payload TEXT, UNIQUE(operation,payload))""")
        db.execute("CREATE INDEX IF NOT EXISTS history ON observations(operation,seq)")
        db.execute(
            "CREATE TABLE IF NOT EXISTS receipts(name TEXT PRIMARY KEY, owner TEXT)"
        )
        db.execute("""CREATE TABLE IF NOT EXISTS identities(
             business TEXT PRIMARY KEY, operation TEXT NOT NULL UNIQUE)""")
        queries = [
            "SELECT * FROM observations ORDER BY seq",
            "SELECT * FROM receipts ORDER BY name",
            "SELECT * FROM identities ORDER BY business",
        ]
        with checkpoint(db, path, "channels", queries, "recipientStatusRequired"):
            natural = rule("channelKeys", dict(items=dispatch["items"]))
            for row in dispatch["items"]:
                name = canonical([org, dispatch["month"], natural[row["id"]]])
                key = keys[row["id"]]
                db.execute("INSERT OR IGNORE INTO identities VALUES(?,?)", (name, key))
                if db.execute(
                    "SELECT operation FROM identities WHERE business=?", (name,)
                ).fetchone() != (key,):
                    raise ValueError("reusedReceipt")
            prior = []
            for key in keys.values():
                row = db.execute(
                    """SELECT body,digest FROM observations WHERE operation=?
                                    ORDER BY seq DESC LIMIT 1""",
                    (key,),
                ).fetchone()
                if row:
                    if fingerprint([key, row[0]]) != row[1]:
                        raise ValueError("damagedJournal")
                    prior.append(json.loads(row[0]))
            result = rule(
                "channelEvidence",
                dict(
                    request=request,
                    manifest=pin,
                    response=response,
                    trust=trust,
                    prior=prior,
                ),
            )
            interfaces = {spec["route"]: spec for spec in dispatch["interfaces"]}
            for ack in response["answers"]:
                key = keys[ack["id"]]
                for attempt in ack["history"]:
                    owner = canonical([key, attempt["attempt"]])
                    claims = [["receipt", org, attempt["receipt"]]]
                    if "signature" in attempt:
                        claims.append(["signature", org, attempt["signature"]["id"]])
                    for claim in claims:
                        name = canonical(claim)
                        db.execute(
                            "INSERT OR IGNORE INTO receipts VALUES(?,?)", (name, owner)
                        )
                        if (
                            db.execute(
                                "SELECT owner FROM receipts WHERE name=?", (name,)
                            ).fetchone()[0]
                            != owner
                        ):
                            raise ValueError("reusedReceipt")
                body = canonical(
                    dict(
                        ack,
                        interface=interfaces[ack["item"]["route"]],
                        month=dispatch["month"],
                        signedOn=response["signedOn"],
                    )
                )
                db.execute(
                    """INSERT OR IGNORE INTO observations
                            (operation,body,digest,manifest,issuer,payload) VALUES(?,?,?,?,?,?)""",
                    (
                        key,
                        body,
                        fingerprint([key, body]),
                        pin,
                        trust["key"],
                        trust["payload"],
                    ),
                )
    return result
