"""Offline P43 and P44 adapters. No connection to production systems."""

import argparse
import csv
import io
import json
import struct
import sys
import os
import sqlite3
from contextlib import closing
from hashlib import sha256
from pathlib import Path
from copy import deepcopy

from lean_bridge import rule
from register import payroll, contract_rows
from report import unique
from zup import CORE


def require(condition, code):
    if not condition:
        raise ValueError(code)


def flat_accounts(data, encoding):
    """Strict dBase III character-only export. Decode before writing any rows."""
    require(len(data) >= 129 and data[0] == 3, "badDbf")
    count, offset, width = struct.unpack_from("<IHH", data, 4)
    end = offset + width * count
    require(
        offset == 129
        and data[128] == 13
        and len(data) >= end
        and data[end:] in (b"", b"\x1a"),
        "badDbf",
    )
    sizes = []
    names = ["PERSON", "NAME", "ACCOUNT"]
    for i, name in enumerate(names, 1):
        desc = data[32 * i : 32 * (i + 1)]
        require(
            desc[:11].split(b"\0")[0] == name.encode()
            and desc[11] == 67
            and desc[16] > 0,
            "dbfSchema",
        )
        sizes.append(desc[16])
    require(sum(sizes) + 1 == width, "badDbf")
    buf = io.StringIO(newline="")
    writer = csv.writer(buf)
    writer.writerow(names)
    seen = set()
    for pos in range(offset, end, width):
        if data[pos] == 42:
            continue
        require(data[pos] == 32, "badDbf")
        fields = []
        pos += 1
        for size in sizes:
            value = data[pos : pos + size].decode(encoding).strip()
            require(
                value and value.isprintable() and value[0] not in "=+-@", "badDbfText"
            )
            fields.append(value)
            pos += size
        key = fields[0], fields[2]
        require(key not in seen, "duplicateAccount")
        seen.add(key)
        writer.writerow(fields)
    require(seen, "emptyAccounts")
    return buf.getvalue().encode("utf-8-sig")


def canonical(data):
    return json.dumps(
        data, ensure_ascii=False, allow_nan=False, sort_keys=True, separators=(",", ":")
    )


def assess(payload, *, recovered_rows=None):
    data = deepcopy(payload)
    for area in data["areas"]:
        register = area.pop("register")
        records = list(contract_rows(payroll(register)))
        if recovered_rows is not None:
            recovered_rows.extend(records)
        for period in area["periods"]:
            require(not {"trial", "target", "targetDoc"} & period.keys(), "derivedOnly")
            label = str(period["month"])
            current = [r for r in records if r["period"] == label[:4] + "-" + label[4:]]
            require(
                current and not any(r["warnings"] for r in current), "reviewPayroll"
            )
            period["targetOrganization"] = register["organization"]
            period["target"] = "Lean"
            period["trial"] = [
                dict(person=r["person"], contract=r["contract"], kind=k, amount=r[k])
                for r in current
                for k in CORE
            ]
            period["targetDoc"] = sha256(canonical(current).encode()).hexdigest()
    return rule("pilotAudit", data)


def save_copy(source, path):
    try:
        fd = os.open(path, os.O_CREAT | os.O_EXCL | os.O_RDWR, 0o600)
    except FileExistsError as exc:
        raise ValueError("alreadyExists") from exc
    os.close(fd)
    try:
        with closing(sqlite3.connect(path)) as dest:
            source.backup(dest)
            require(
                dest.execute("PRAGMA integrity_check").fetchall() == [("ok",)],
                "copyFailed",
            )
            require(
                dest.execute("SELECT * FROM pilot").fetchall()
                == source.execute("SELECT * FROM pilot").fetchall(),
                "copyFailed",
            )
        return sha256(path.read_bytes()).hexdigest()
    except BaseException:
        path.unlink(missing_ok=True)
        raise


def archive(path, request, report):
    with closing(sqlite3.connect(":memory:")) as db:
        db.execute(
            "CREATE TABLE pilot(version INTEGER PRIMARY KEY, payload TEXT, report TEXT)"
        )
        db.execute(
            "INSERT INTO pilot VALUES(1,?,?)", (canonical(request), canonical(report))
        )
        db.commit()
        return save_copy(db, path)


def restore(path, output, pin, *, include_refs=False):
    require(sha256(path.read_bytes()).hexdigest() == pin, "archiveMismatch")
    with closing(
        sqlite3.connect(path.resolve().as_uri() + "?immutable=1&mode=ro", uri=True)
    ) as db:
        db.execute("PRAGMA trusted_schema = OFF")
        require(
            db.execute("PRAGMA integrity_check").fetchall() == [("ok",)], "badArchive"
        )
        new_pin = save_copy(db, output)
    with closing(
        sqlite3.connect(output.resolve().as_uri() + "?mode=ro", uri=True)
    ) as restored:
        [(version, raw, report)] = restored.execute("SELECT * FROM pilot").fetchall()
        require(version == 1, "archiveVersion")
        request = json.loads(raw, object_pairs_hook=unique)
        recovered = []
        replay = assess(request, recovered_rows=recovered if include_refs else None)
        require(canonical(replay) == report, "replayMismatch")
    refs = []
    if include_refs:
        refs.extend(request["evidence"].values())
        refs.extend(request["window"][k] for k in ("act", "exchange", "report"))
        for area in request["areas"]:
            refs.extend([area["training"], area["decision"]])
            refs.extend(p["sourceDoc"] for p in area["periods"])
        refs.extend(c["document"] for c in request["policy"].get("cycleResults", []))
    return dict(
        **(
            {
                "references": refs,
                "remote": request["policy"]["remote"],
                "ledger": recovered,
            }
            if include_refs
            else {}
        ),
        reproduced=True,
        scope=request.get("scope", {}),
        lastMonth=request["areas"][0]["periods"][-1]["month"],
        organizations=[area["register"]["organization"] for area in request["areas"]],
        pin=new_pin,
        eligible=replay["eligible"],
        productionApproved=False,
    )


def tariff_csv(report):
    headers = [
        "month",
        "program",
        "source",
        "revision",
        "org",
        "id",
        "profile",
        "position",
        "grade",
        "order",
        "person",
        "contract",
        "loadType",
        "load",
        "standard",
        "norm",
        "actual",
        "gross",
        "parts",
    ]
    buf = io.StringIO(newline="")
    writer = csv.writer(buf)
    writer.writerow(headers)
    for unit in report["units"]:
        for line in unit["lines"]:
            item = dict(unit, **line, month=report["month"])
            item["parts"] = canonical(item["parts"])
            values = [item[k] for k in headers]
            require(
                all(
                    not isinstance(v, str)
                    or (
                        v.isprintable()
                        and not v.lstrip().startswith(("=", "+", "-", "@"))
                    )
                    for v in values
                ),
                "csvText",
            )
            writer.writerow(values)
    return buf.getvalue().encode("utf-8-sig")


def main():
    parser = argparse.ArgumentParser(description=__doc__)
    cmds = parser.add_subparsers(dest="command", required=True)
    dbf = cmds.add_parser("dbf")
    dbf.add_argument(
        "--encoding", required=True, choices=["kz1048", "cp866", "cp1251", "utf-8"]
    )
    sheet = cmds.add_parser("workforce")
    sheet.add_argument("--csv", action="store_true")
    run = cmds.add_parser("run")
    run.add_argument("--archive", type=Path)
    copy = cmds.add_parser("restore")
    copy.add_argument("--archive", type=Path, required=True)
    copy.add_argument("--output", type=Path, required=True)
    copy.add_argument("--pin", required=True)
    args = parser.parse_args()
    try:
        if args.command == "dbf":
            sys.stdout.buffer.write(
                flat_accounts(sys.stdin.buffer.read(), args.encoding)
            )
            return
        if args.command == "workforce":
            result = rule("workforce", json.load(sys.stdin, object_pairs_hook=unique))
            if args.csv:
                require(result["matched"], "unreconciledWorkforce")
                sys.stdout.buffer.write(tariff_csv(result))
            else:
                print(canonical(result))
            return 0 if result["matched"] else 1
        if args.command == "restore":
            result = restore(args.archive, args.output, args.pin)
        else:
            data = json.load(sys.stdin, object_pairs_hook=unique)
            result = assess(data)
            if args.archive:
                result["pin"] = archive(args.archive, data, result)
        print(canonical(result))
        return 0 if result["eligible"] else 1
    except (ValueError, TypeError, KeyError, OSError, sqlite3.Error) as exc:
        print(
            json.dumps(
                dict(error=str(exc) if type(exc) is ValueError else "invalidInput")
            )
        )
        return 2


if __name__ == "__main__":
    sys.exit(main())
