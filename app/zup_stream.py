"""Local JSONL transport and temporary on-disk index for EPF/2."""

import json
import sqlite3
from contextlib import closing
from datetime import datetime
from hashlib import sha256

from lean_bridge import rule
from report import unique
from zup_adapter import flag, reconcile, source_key


def decode(raw):
    frame = json.loads(raw, object_pairs_hook=unique)
    if not isinstance(frame, dict):
        raise ValueError("epfFrame")
    return frame


class Staging:
    def __init__(self, db, header, config):
        self.db = db
        self.objects = header["objects"]
        self.keys = (
            {s["entity"]: s["order"] for s in config["sources"]} if config else {}
        )
        db.execute("""CREATE TABLE items(
            source INTEGER, ref TEXT, line INTEGER, active INTEGER, flags INTEGER,
            payload TEXT, identity TEXT, month INTEGER, UNIQUE(source,ref,line), UNIQUE(source,identity))""")

    def insert(self, frame):
        idx = frame["source"]
        obj = self.objects[idx - 1]
        entity = obj["entity"]
        doc = entity.startswith("Document_")
        order = self.keys.get(entity)

        def records():
            for row in frame["rows"]:
                identity = None
                if doc:
                    ref = row["Ref_Key"].lower()
                    line = row["LineNumber"] if obj["table"] else 0
                    flags = int(flag(row, "Posted")) + 2 * int(
                        flag(row, "DeletionMark")
                    )
                    active = flags == 1
                else:
                    ref = row.get("Recorder", "").lower()
                    line = row.get("LineNumber") if ref else None
                    flags = 0
                    active = flag(row, "Active") if order or "Active" in row else True
                    if order:
                        identity = json.dumps([source_key(row[k]) for k in order])
                yield (
                    idx,
                    ref,
                    line,
                    active,
                    flags,
                    json.dumps(row, ensure_ascii=False) if order else None,
                    identity,
                    frame.get("month"),
                )

        try:
            self.db.executemany("INSERT INTO items VALUES(?,?,?,?,?,?,?,?)", records())
        except sqlite3.IntegrityError as exc:
            raise ValueError("epfDuplicateRow") from exc

    def check_headers(self):
        if self.db.execute("""SELECT 1 FROM items WHERE flags!=0 OR ref!=''
            GROUP BY source,ref HAVING min(flags)<>max(flags) LIMIT 1""").fetchone():
            raise ValueError("epfHeaderConflict")

    def read_rows(self, source, audit):
        idx = next(
            i for i, o in enumerate(self.objects, 1) if o["entity"] == source["entity"]
        )
        record = (
            "count(distinct ref)"
            if source["entity"].startswith("Document_")
            else "count(*)"
        )
        records, n = self.db.execute(
            f"SELECT {record},count(*) FROM items WHERE source=?", (idx,)
        ).fetchone()
        if records != source.get("expectedRows", records):
            raise ValueError("sourceCountMismatch")
        inactive = self.db.execute(
            f"SELECT {record} FROM items WHERE source=? AND NOT active", (idx,)
        ).fetchone()[0]
        audit.update(
            records=records, sourceLines=n, accepted=0, inactive=inactive, outside=0
        )
        for (payload,) in self.db.execute(
            "SELECT payload FROM items WHERE source=? AND active", (idx,)
        ):
            row = json.loads(payload)
            date = datetime.fromisoformat(row[source["fields"]["month"]])
            yield row, date.year * 100 + date.month


def stream_report(file, head, first, config, *, compare=reconcile):
    state = rule("zupEpfBegin", head)
    header = {k: v for k, v in head.items() if k not in ("binding", "baseline")}
    digest = sha256(first)
    with closing(sqlite3.connect("")) as db:
        stage = Staging(db, header, config)
        for raw in file:
            digest.update(raw)
            frame = decode(raw)
            state = rule("zupEpfStep", dict(header=header, state=state, frame=frame))
            if frame["mode"] == "end":
                if file.read(1):
                    raise ValueError("epfTrailingFrame")
                break
            stage.insert(frame)
        else:
            raise ValueError("epfMissingEnd")
        stage.check_headers()
        state.update(sourceSHA256=digest.hexdigest(), schemaChecked="baseline" in head)
        if config and state["status"] == "extracted":
            if config.get("expectedSHA256", digest.hexdigest()) != digest.hexdigest():
                raise ValueError("snapshotChanged")
            state["comparison"], _ = compare(
                config, digest.hexdigest(), stage.read_rows
            )
        return state
