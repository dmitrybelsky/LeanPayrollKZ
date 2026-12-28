"""Local immutable evidence, not proof of a bank signature or bank acceptance."""

from contextlib import closing
import json
import sqlite3

from control_journal import canonical, fingerprint
from zup import identifier
from lean_bridge import rule


def store(path, kind, data, result, payload=None, claims=()):
    if not path:
        raise ValueError("archiveRequired")
    if payload is not None:
        a = data["approval"]
        identifier(a["actor"])
        identifier(a["document"])
        rule(
            "dispatchPolicy",
            dict(kind="approval", approved=a["checksum"], checksum=result["checksum"]),
        )
    key = fingerprint([kind, result["checksum"], payload is not None])
    body = canonical(dict(source=data, report=result, export=payload))
    with closing(sqlite3.connect(path)) as db, db:
        db.execute("BEGIN IMMEDIATE")
        db.execute(
            "CREATE TABLE IF NOT EXISTS packets(id TEXT PRIMARY KEY, body TEXT NOT NULL, digest TEXT NOT NULL)"
        )
        db.execute(
            "CREATE TABLE IF NOT EXISTS claims(name TEXT PRIMARY KEY, packet TEXT NOT NULL)"
        )
        if not db.execute(
            "INSERT OR IGNORE INTO packets VALUES(?,?,?)",
            (key, body, fingerprint(body)),
        ).rowcount:
            raise ValueError("duplicatePacket")
        for claim in claims:
            if claim[0] in ("pay", "advance"):
                opposite = "advance" if claim[0] == "pay" else "pay"
                prev = db.execute(
                    "SELECT packet FROM claims WHERE name=?",
                    (canonical([opposite, *claim[1:]]),),
                ).fetchone()
                rule(
                    "dispatchPolicy",
                    dict(
                        kind=claim[0],
                        previous=prev[0] if prev else None,
                        priorAdvance=data.get("priorAdvance"),
                    ),
                )
            if not db.execute(
                "INSERT OR IGNORE INTO claims VALUES(?,?)", (canonical(claim), key)
            ).rowcount:
                raise ValueError("duplicateDispatch")
    return key


def read_packet(path, key):
    from pathlib import Path

    with closing(
        sqlite3.connect(Path(path).resolve().as_uri() + "?mode=ro", uri=True)
    ) as db:
        row = db.execute(
            "SELECT body,digest FROM packets WHERE id=?", (key,)
        ).fetchone()
        if not row or fingerprint(row[0]) != row[1]:
            raise ValueError("invalidPacket")
        return json.loads(row[0])
