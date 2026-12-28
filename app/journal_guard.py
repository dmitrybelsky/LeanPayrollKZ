"""Detect a missing or rolled back local journal while its checkpoint survives."""

from contextlib import contextmanager
from hashlib import sha256
import os
from pathlib import Path
from tempfile import NamedTemporaryFile

from control_journal import canonical


def _digest(db, queries):
    state = sha256()
    count = 0
    for query in queries:
        state.update(query.encode())
        for row in db.execute(query):
            count += 1
            state.update(canonical(row).encode())
    return count, state.hexdigest()


@contextmanager
def checkpoint(db, path, suffix, queries, failure):
    # Hold BEGIN IMMEDIATE throughout. A crash between the checkpoint and
    # SQLite commit leaves different digests, forcing an explicit enquiry.
    marker = Path(str(path) + "." + suffix)
    count, before = _digest(db, queries)
    if marker.exists():
        if marker.read_text() != before:
            raise ValueError(failure)
    elif count:
        raise ValueError(failure)
    yield
    n, after = _digest(db, queries)
    if n and after != before:
        with NamedTemporaryFile("w", dir=marker.parent, delete=False) as tmp:
            tmp.write(after)
            tmp.flush()
            os.fsync(tmp.fileno())
        try:
            os.replace(tmp.name, marker)
        finally:
            Path(tmp.name).unlink(missing_ok=True)
