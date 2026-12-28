"""Atomic local journal for one version chain. Submit normalized P51 data on stdin."""

import argparse
import hashlib
import json
from pathlib import Path
import sqlite3
import sys

from lean_bridge import rule
from report import unique


def encode(value):
    return json.dumps(
        value, sort_keys=True, separators=(",", ":"), allow_nan=False
    ).encode()


def submit(path, request, export):
    with sqlite3.connect(path, timeout=20) as db:
        db.execute("BEGIN IMMEDIATE")
        db.execute(
            "CREATE TABLE IF NOT EXISTS revisions(seq INTEGER PRIMARY KEY, body BLOB NOT NULL)"
        )
        history = [
            json.loads(row[0], object_pairs_hook=unique)
            for row in db.execute("SELECT body FROM revisions ORDER BY seq")
        ]
        snapshot = dict(history=history)
        result = rule("shiftJournal", dict(snapshot, request=request))
        if result["matched"] and not result.get("replayed"):
            db.execute("INSERT INTO revisions(body) VALUES (?)", (encode(request),))
            if export:
                body = encode(snapshot)
                with export.open("xb") as stream:
                    stream.write(body)
                result["archivePin"] = hashlib.sha256(body).hexdigest()
        return result


if __name__ == "__main__":
    args = argparse.ArgumentParser()
    args.add_argument("--archive", type=Path, required=True)
    args.add_argument("--export", type=Path)
    opts = args.parse_args()
    try:
        result = submit(
            opts.archive, json.load(sys.stdin, object_pairs_hook=unique), opts.export
        )
    except (ValueError, TypeError, KeyError, OSError, sqlite3.Error):
        result = dict(matched=False, revoked=[], error="invalidShiftArchive")
    print(json.dumps(result, ensure_ascii=False))
    sys.exit(int(not result["matched"]))
