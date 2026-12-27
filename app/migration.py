"""Local cutover reconciliation. All amounts are integer tiyn, never floats."""

import argparse
from contextlib import closing
import sqlite3
from hashlib import sha256
import json
from decimal import InvalidOperation
from xml.etree.ElementTree import ParseError
from subprocess import SubprocessError
import sys
from pathlib import Path
from zipfile import BadZipFile
from datetime import date
from report import unique
from zup import identifier

KEY = "organization person contract month section kind analytics document line".split()


def require(ok):
    if not ok:
        raise ValueError("invalid migration")


SECTIONS = set(
    (
        "directory person position history assignment average trip leave reserve "
        "terms balance accumulator account payroll payment time"
    ).split()
)


def history(data, values, issues):
    have = {(k[1], k[2], k[3], k[5]) for k in values if k[4] == "average"}
    end = data["scope"]["asOf"] // 100
    last = end // 100 * 12 + end % 100 - 1
    for link in data.get("averageFrom", []):
        p, c = identifier(link["person"]), identifier(link["contract"])
        start = link["month"]
        require(
            type(start) is int and 1 <= start % 100 <= 12 and 202201 <= start <= end
        )
        for i in range(max(last - 11, start // 100 * 12 + start % 100 - 1), last + 1):
            ym = (i // 12) * 100 + i % 12 + 1
            for kind in ("earnings", "minutes"):
                if (p, c, ym, kind) not in have:
                    issues.append(
                        dict(
                            code="missingAverageMonth",
                            rule="F051",
                            person=p,
                            contract=c,
                            month=ym,
                            kind=kind,
                        )
                    )


def validate_scope(scope):
    require(
        set(scope) == set("organization snapshot base release quarter asOf".split())
    )
    for k in scope.keys() - {"asOf"}:
        identifier(scope[k])
    n = scope["asOf"]
    require(type(n) is int and 20230101 <= n <= 20271231)
    dt = date(n // 10000, n // 100 % 100, n % 100)
    require(scope["quarter"] == f"{dt.year}-Q{(dt.month - 1) // 3 + 1}")


def index(rows, scope, side, issues):
    values = {}
    refs = {}
    for n, row in enumerate(rows, 1):
        try:
            key = tuple(row[k] if k == "month" else identifier(row[k]) for k in KEY)
            ym = row["month"]
            require(
                type(ym) is int
                and 1 <= ym % 100 <= 12
                and (202201 if row["section"] == "average" else 202301)
                <= ym
                <= scope["asOf"] // 100
            )
            require(row["organization"] == scope["organization"])
            amount = row["value"]
            require(row["section"] in SECTIONS and type(amount) is int)
            require(set(row) <= set(KEY) | {"value", "attrs", "status"})
            attrs = row.get("attrs", {})
            require(isinstance(attrs, dict))
            for name, v in attrs.items():
                identifier(name)
                require(type(v) in (str, int, bool) and str(v).strip())
            if row["section"] in {"directory", "person", "position"}:
                ref = (row["section"], row["kind"], identifier(attrs["ref"]))
                if ref in refs and refs[ref] != key:
                    issues.append(
                        dict(code="duplicateReference", rule="F129", side=side, row=n)
                    )
                refs[ref] = key
        except (ValueError, KeyError, TypeError):
            issues.append(dict(code="invalidKeyOrValue", rule="V003", side=side, row=n))
            continue
        if row.get("status", "accepted") != "accepted":
            issues.append(
                dict(zip(KEY, key), code="rejected", rule="V004", side=side, row=n)
            )
        if key in values:
            issues.append(
                dict(zip(KEY, key), code="duplicate", rule="V004", side=side, row=n)
            )
        else:
            values[key] = (amount, canonical(attrs))
    return values


def canonical(obj):
    return json.dumps(
        obj, ensure_ascii=False, sort_keys=True, separators=(",", ":"), allow_nan=False
    )


def digest(obj):
    return sha256(canonical(obj).encode()).hexdigest()


def rows_for(values):
    return [
        dict(zip(KEY, k), value=values[k][0], attrs=json.loads(values[k][1]))
        for k in sorted(values)
    ]


def totals(values):
    out = {}
    for key, (value, _) in values.items():
        row = out.setdefault(key[4], dict(count=0, positive=0, negative=0, net=0))
        row["count"] += 1
        row["positive"] += max(0, value)
        row["negative"] += min(0, value)
        row["net"] += value
    return out


def personnel(saved):
    from personnel import report

    data = dict(
        organization=saved["scope"]["organization"],
        asOf=saved["scope"]["asOf"],
        people=[],
        positions=[],
        orders=[],
        balances=[],
    )
    for row in saved["rows"]:
        attrs = row["attrs"]
        section = row["section"]
        if section == "person":
            data["people"].append(dict(attrs, id=row["person"]))
        elif section == "position":
            data["positions"].append(
                dict(
                    attrs,
                    id=attrs["ref"],
                    department=row["analytics"],
                    capacity=row["value"],
                )
            )
        elif section == "history":
            require(attrs["date"] // 100 == row["month"])
            data["orders"].append(
                dict(
                    attrs,
                    id=row["document"],
                    kind=row["kind"],
                    person=row["person"],
                    contract=row["contract"],
                    fte=row["value"],
                )
            )
        elif section == "leave":
            data["balances"].append(
                dict(
                    attrs,
                    person=row["person"],
                    contract=row["contract"],
                    kind=row["kind"],
                    opening=row["value"],
                )
            )
    require(data["people"] and data["positions"] and data["orders"])
    return report(data)


def read_stage(args, stream):
    require(args.db.is_file())
    with closing(
        sqlite3.connect(args.db.resolve().as_uri() + "?mode=ro", uri=True)
    ) as db:
        record = db.execute(
            "SELECT checksum,payload FROM stages WHERE stream=? AND version=?",
            (stream, args.read),
        ).fetchone()
        require(record)
        saved = json.loads(record[1])
        require(digest(saved) == record[0])
    require(saved["stream"] == stream and saved["version"] == args.read)
    require(args.source_pin is None or args.source_pin == record[0])
    result = dict(saved, version=args.read, checksum=record[0], endToEnd=False)
    if args.personnel:
        result["personnel"] = personnel(saved)
    return result


def stage(data, args, sent, report, stream):
    scope = data["scope"]
    version = data["version"]
    require(type(version) is int and version > 0)
    payload = dict(
        scope=scope,
        stream=stream,
        version=version,
        control=data.get("control"),
        averageFrom=data.get("averageFrom", []),
        manifest=(report["chain"] or {}).get("manifest"),
        owner=identifier(data["owner"]),
        rows=rows_for(sent),
    )
    checksum = digest(payload)
    report["sourcePinned"] = checksum == args.source_pin
    if args.source_pin is not None and not report["sourcePinned"]:
        report["issues"].append(dict(code="sourcePinMismatch", rule="F059"))
    report.update(version=version, checksum=checksum, totals=totals(sent), replay=False)
    if not args.apply and args.read is None:
        return report
    with closing(sqlite3.connect(args.db)) as db, db:
        db.execute("BEGIN IMMEDIATE")
        db.execute("""CREATE TABLE IF NOT EXISTS stages(
        stream TEXT,version INTEGER,checksum TEXT,payload TEXT,PRIMARY KEY(stream,version))""")
        prior = db.execute(
            "SELECT version,checksum,payload FROM stages WHERE stream=? ORDER BY version DESC LIMIT 1",
            (stream,),
        ).fetchone()
        before = {}
        if prior:
            saved = json.loads(prior[2])
            require(digest(saved) == prior[1])
            require(saved["stream"] == stream and saved["version"] == prior[0])
            before = index(saved["rows"], saved["scope"], "stored", report["issues"])
            if version < prior[0]:
                report["issues"].append(dict(rule="F139", code="staleVersion"))
            elif version > prior[0] and scope["asOf"] < saved["scope"]["asOf"]:
                report["issues"].append(dict(rule="F139", code="staleCutoff"))
            elif version == prior[0]:
                if checksum != prior[1]:
                    report["issues"].append(dict(rule="F139", code="versionConflict"))
                elif not report["issues"]:
                    report["replay"] = True
        report["delta"] = dict(
            inserted=len(sent.keys() - before.keys()),
            deleted=len(before.keys() - sent.keys()),
            updated=sum(before[k] != sent[k] for k in sent.keys() & before.keys()),
        )
        if not report["issues"] and not report["replay"]:
            db.execute(
                "INSERT INTO stages VALUES(?,?,?,?)",
                (stream, version, checksum, canonical(payload)),
            )
            report["applied"] = True
    return report


def reconcile(args, scope, sent, issues):
    from chain200 import audit
    from zup import CORE

    controls = {}

    def observe(key, raw, metric, value):
        org, dep, person, contract, period = key
        if metric not in CORE:
            return
        item = (
            org,
            person,
            contract,
            int(period.replace("-", "")),
            "payroll",
            metric,
            dep,
            identifier(raw["Recorder"]),
            identifier(str(raw["LineNumber"])),
        )
        require(item not in controls)
        controls[item] = value

    chain, actual, _ = audit(args.manifest, args.pin, observe=observe)
    require(scope == actual)
    payroll = {k: v[0] for k, v in sent.items() if k[4] == "payroll" and k[5] in CORE}
    for key in sorted(controls.keys() | payroll.keys()):
        if controls.get(key) != payroll.get(key):
            issues.append(
                dict(
                    zip(KEY, key),
                    code="registerDifference",
                    rule="F144",
                    expected=controls.get(key),
                    actual=payroll.get(key),
                )
            )
    if chain["status"] == "different":
        issues.append(dict(code="chainDifference", rule="KZ22"))
    declaration = chain["declaration"]
    return dict(
        manifest=chain["manifestSHA256"],
        status=chain["status"],
        evidence=chain["evidence"],
        metrics=len(controls),
        cells=declaration["compared"],
        sections=declaration.get("coverage", {}),
        warnings=chain["warnings"],
        settlement=chain["settlement"]["status"],
        endToEnd=chain["endToEnd"],
        filingVerified=False,
    )


def openings(path):
    from openpyxl import load_workbook
    from openpyxl.utils.exceptions import InvalidFileException

    try:
        book = load_workbook(path, read_only=True, data_only=False, keep_links=False)
    except InvalidFileException as exc:
        raise ValueError("invalid workbook") from exc
    with closing(book):
        require(len(book.sheetnames) == 1)
        rows = iter(book.active.rows)
        fields = [c.value for c in next(rows, [])]
        require(
            len(set(fields)) == len(fields)
            and set(fields) in (set(KEY + ["value"]), set(KEY + ["value", "year"]))
        )
        for cells in rows:
            require(all(c.data_type not in ("e", "f") for c in cells))
            row = dict(zip(fields, [c.value for c in cells], strict=True))
            require(row["section"] in ("leave", "reserve", "balance", "accumulator"))
            year = row.pop("year", None)
            if row["section"] == "leave":
                require(type(year) is int)
            if year is not None:
                row["attrs"] = dict(year=year)
            yield row


def verify_controls(data, sent, issues):
    control = data.get("control")
    if control is None:
        return False
    before = len(issues)
    expected = control["expected"]
    actual = totals(sent)
    for section in sorted(set(expected) | set(actual)):
        fields = ("count", "positive", "negative")
        if (
            section not in expected
            or section not in actual
            or any(
                type(expected[section].get(f)) is not int
                or expected[section][f] != actual[section][f]
                for f in fields
            )
        ):
            issues.append(dict(rule="F059", code="sourceTotals", section=section))

    def as_date(n):
        require(type(n) is int)
        return date(n // 10000, n // 100 % 100, n % 100)

    cutoff = as_date(data["scope"]["asOf"])
    check = as_date(control["lastReview"])
    require(check <= cutoff)
    if (cutoff - check).days > 7:
        issues.append(dict(rule="F060", code="weeklyReviewDue", owner=data["owner"]))
    if control.get("closed") is True:
        if check != cutoff:
            issues.append(dict(rule="F060", code="closeReviewDue", owner=data["owner"]))
        if not control.get("closeAct"):
            issues.append(
                dict(rule="F060", code="missingCloseAct", owner=data["owner"])
            )
        else:
            identifier(control["closeAct"])
    return len(issues) == before


def verify(data, args):
    scope = data["scope"]
    require(identifier(data["source"]) != identifier(data["target"]))
    validate_scope(scope)
    stream = digest(
        [
            scope["base"],
            scope["organization"],
            data["source"],
            data["target"],
            scope["quarter"],
        ]
    )
    if args.read is not None:
        return read_stage(args, stream)
    require(not args.personnel)
    if args.openings:
        data["sent"].extend(openings(args.openings))
    require(
        isinstance(data["sent"], list)
        and data["sent"]
        and isinstance(data["received"], list)
    )
    issues = []
    sent = index(data["sent"], scope, "sent", issues)
    received = index(data["received"], scope, "received", issues)
    for k in sorted(sent.keys() ^ received.keys()):
        issues.append(
            dict(
                zip(KEY, k), rule="V004", code="missing" if k in sent else "unexpected"
            )
        )
    for k in sorted(sent.keys() & received.keys()):
        if sent[k][1] != received[k][1]:
            issues.append(dict(zip(KEY, k), rule="F143", code="attributes"))
        if sent[k][0] != received[k][0]:
            issues.append(
                dict(
                    zip(KEY, k),
                    rule="F059",
                    code="difference",
                    expected=sent[k][0],
                    actual=received[k][0],
                    delta=received[k][0] - sent[k][0],
                )
            )
    history(data, sent, issues)
    require(bool(args.manifest) == bool(args.pin))
    present = {k[4] for k in sent}
    empty = data.get("control", {}).get("empty", {})
    for section, basis in empty.items():
        require(section in SECTIONS and identifier(basis))
        if section in present or section in {
            "payroll",
            "person",
            "history",
            "assignment",
            "time",
            "average",
        }:
            issues.append(dict(code="falseEmpty", rule="F059", section=section))
    missing = sorted(SECTIONS - present - set(empty))
    chain = reconcile(args, scope, sent, issues) if args.manifest else None
    report = dict(
        issues=issues,
        applied=False,
        endToEnd=False,
        chain=chain,
        missingSections=missing,
        confirmedEmpty=empty,
    )
    report["controlsMatch"] = verify_controls(data, sent, issues)
    report["receivedTotals"] = totals(received)
    report["owner"] = identifier(data["owner"])
    result = stage(data, args, sent, report, stream)
    if args.read is None:
        result["endToEnd"] = bool(
            chain
            and chain["endToEnd"]
            and not issues
            and not missing
            and report["sourcePinned"]
            and report["controlsMatch"]
            and data["control"].get("closed") is True
            and data.get("averageFrom")
        )
    return result


if __name__ == "__main__":
    cli = argparse.ArgumentParser()
    cli.add_argument("--db", type=Path, required=True)
    cli.add_argument("--personnel", action="store_true")
    cli.add_argument("--manifest", type=Path)
    cli.add_argument("--pin")
    cli.add_argument("--source-pin")
    cli.add_argument("--openings", type=Path)
    commands = cli.add_mutually_exclusive_group()
    commands.add_argument("--apply", action="store_true")
    commands.add_argument("--read", type=int)
    args = cli.parse_args()
    try:
        report = verify(json.load(sys.stdin, object_pairs_hook=unique), args)
    except (
        BadZipFile,
        InvalidOperation,
        ParseError,
        SubprocessError,
        sqlite3.Error,
        ValueError,
        KeyError,
        TypeError,
        IndexError,
        AttributeError,
        OSError,
        OverflowError,
    ):
        report = dict(error="invalidMigration")
    print(json.dumps(report, ensure_ascii=False))
    sys.exit(2 if "error" in report else 0 if report["endToEnd"] else 1)
