"""Initialize a new synthetic demo workspace. Never reuse the generated demo identities."""

import hashlib
import json
import os
from pathlib import Path
import secrets
import shutil
import sys


def create(root):
    os.umask(0o077)
    root.mkdir(mode=0o700, parents=True, exist_ok=False)
    for file in ["plan.json", "actual.json"]:
        shutil.copyfile(Path(__file__).with_name(file), root / file)
    users = {}
    for name, role in [
        ("accountant", "payroll"),
        ("deputy", "payroll"),
        ("chief", "approver"),
        ("hr", "hr"),
        ("audit", "auditor"),
    ]:
        key = secrets.token_hex(32)
        (root / (name + ".key")).write_text(key)
        users[name] = dict(
            digest=hashlib.sha256(key.encode()).hexdigest(),
            role=role,
            scope={"KZ": ["*"]},
        )
    (root / "access.json").write_text(json.dumps(users, indent=2))


if __name__ == "__main__":
    create(Path(sys.argv[1]))
