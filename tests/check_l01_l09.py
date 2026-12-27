"""Compare synthetic CLI reports with a trusted, prebuilt pre-migration checkout."""

import argparse
import json
import subprocess
import sys
from calendar import monthrange
from decimal import Decimal
from pathlib import Path
from random import Random

from test_settlement import ROOT, pay, year_data


def reports():
    for app, sample in [
        ("replay", "corrections"),
        ("timecard", "timecard"),
        ("timecard", "pay-terms"),
        ("accounting", "accounting"),
        ("personnel", "personnel"),
        ("settlement", "settlement"),
        ("settlement", "collection-settlement"),
    ]:
        yield app, sample, (ROOT / "examples" / f"{sample}.json").read_bytes()

    rng = Random(18)
    for year in range(2023, 2028):
        for month in range(1, 13):
            label = f"{year}-{month:02}"
            first = year * 10000 + month * 100
            row = dict(person="P", contract="A", plan=[], actual=[], rates=[])
            row.update({"from": 20230101, "to": 20271231})
            for i, day in enumerate((1, 7, 14, 20, 25)):
                start = rng.randrange(1440)
                stop = start + rng.randint(128, 1280)
                shift = dict(
                    date=first + day,
                    start=start,
                    end=stop,
                    id=str(i),
                    breaks=[[start + 12, start + 44]],
                )
                row["actual"].append(shift)
                row["plan"].append(dict(shift, end=stop + 1))
                rate = [
                    dict(hour=rng.randrange(1000000)),
                    dict(daily=rng.randrange(3000000), standard=480),
                    dict(monthly=rng.randrange(50000000), norm=10320, loadBP=9500),
                ][i % 3]
                row["rates"].append({**rate, "order": str(i), "from": first + day})
            row["awards"] = [
                dict(id="A", kind="mentoring", order="F", average=True, bp=3123)
            ]
            card = dict(organization="ORG", year=year, month=month, rows=[row])
            yield "timecard", label, json.dumps(card).encode()

            ledger = year_data(year)
            ledger["forms"] = [
                dict(quarter=f"{year}-Q{q}", confirmed=True) for q in range(1, 5)
            ]
            ledger["events"] = [
                pay(
                    period=label,
                    date=first + monthrange(year, month)[1],
                    amount=50000 + month,
                    ipn=2345 * month,
                    opv=13000,
                    paidIncome=110050,
                )
            ]
            yield "settlement", label, json.dumps(ledger).encode()


def run(root, app, payload):
    p = subprocess.run(
        [sys.executable, f"app/{app}.py"],
        input=payload,
        cwd=root,
        capture_output=True,
        timeout=40,
    )
    if p.returncode not in (0, 1) or not p.stdout:
        raise RuntimeError(
            f"{root.name}/{app} exited {p.returncode}: {p.stderr[:180]!r}"
        )
    return p.returncode, json.loads(p.stdout, parse_float=Decimal)


def mismatch(a, b, path="$"):
    if type(a) is not type(b):
        return path
    if isinstance(a, dict):
        if a.keys() != b.keys():
            return path
        pairs = a.keys()
    elif isinstance(a, (list, tuple)):
        if len(a) != len(b):
            return path
        pairs = range(len(a))
    else:
        return None if a == b else path
    for k in pairs:
        diff = mismatch(a[k], b[k], f"{path}.{k}")
        if diff:
            return diff
    return None


def main():
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("baseline", type=Path)
    baseline = parser.parse_args().baseline.resolve()
    if baseline == ROOT.resolve():
        parser.error("supply a separate checkout for comparison")
    for root in (baseline, ROOT):
        if not (root / ".lake/build/bin/payroll").is_file():
            parser.error(f"run make build in {root} first")
    count = 0
    for app, name, payload in reports():
        expected = run(baseline, app, payload)
        actual = run(ROOT, app, payload)
        diff = mismatch(expected, actual)
        if diff:
            raise AssertionError(f"{app}/{name} differs at {diff}")
        count += 1
    print(f"{count} reports matched, including exit codes and audit order")


if __name__ == "__main__":
    main()
