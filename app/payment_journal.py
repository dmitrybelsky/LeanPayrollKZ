"""Serialise cumulative payment imports. All reconciliation decisions are in Lean."""

from contextlib import closing
import json
import sqlite3

from control_journal import canonical, fingerprint
from lean_bridge import rule
from journal_guard import checkpoint


def record_book(path, data):
    if not path or str(path) == ":memory:":
        raise ValueError("journalRequired")
    org, month = data["organization"], data["month"]
    with closing(sqlite3.connect(path)) as db, db:
        db.execute("BEGIN IMMEDIATE")
        db.execute("""CREATE TABLE IF NOT EXISTS payment_books(
            seq INTEGER PRIMARY KEY, organization TEXT NOT NULL, month INTEGER NOT NULL,
            body TEXT NOT NULL, digest TEXT NOT NULL UNIQUE)""")
        with checkpoint(
            db,
            path,
            "payments",
            ["SELECT * FROM payment_books ORDER BY seq"],
            "paymentHistory",
        ):
            prior = []
            for ym, body, digest in db.execute(
                """SELECT month,body,digest FROM payment_books
                   WHERE seq IN (SELECT max(seq) FROM payment_books
                   WHERE organization=? GROUP BY month)""",
                (org,),
            ):
                if fingerprint([org, ym, body]) != digest:
                    raise ValueError("damagedJournal")
                prior.append(json.loads(body))
            result = rule("statementBook", dict(data, prior=prior))
            body = canonical(data)
            db.execute(
                """INSERT OR IGNORE INTO payment_books(organization,month,body,digest)
                          VALUES(?,?,?,?)""",
                (org, month, body, fingerprint([org, month, body])),
            )
            return result
