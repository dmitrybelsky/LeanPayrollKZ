"""Compare ZUP row matching and SONO reports with a trusted checkout and local pinned packages."""

import argparse
from importlib import util
from random import Random
import json
from pathlib import Path
import subprocess
import sys

from check_l01_l09 import mismatch
from test_payroll import ROOT
from test_sono import complete


def evaluate(root, data, package):
    reply = subprocess.run(
        [sys.executable, "app/sono.py", "--package", str(package)],
        input=json.dumps(data).encode(),
        cwd=root,
        capture_output=True,
        timeout=40,
    )
    if not reply.stdout:
        raise RuntimeError(f"{root.name}/sono exited {reply.returncode}")
    return reply.returncode, json.loads(reply.stdout)


def compare_rows(baseline):
    # The 74aaa07 row matcher is a standalone module. Use its totalSO calculation
    # to build the control data independently from the current implementation.
    sys.path.insert(0, str(ROOT / "app"))
    import zup

    spec = util.spec_from_file_location("prior_zup", baseline / "app/zup.py")
    prev = util.module_from_spec(spec)
    spec.loader.exec_module(prev)
    rng = Random(314159)
    out = {}
    for i in range(1000):
        rows = []
        other = {}
        fields = list(zup.CORE if i % 2 else zup.LABELS)
        if i % 3 == 1:
            fields.remove("opvr")
        for p in ["A", "Б", "X", "К", "a"]:
            header = dict(
                organization="O",
                department=str(i % 5),
                person=p,
                contract=f"D{i}",
                period=f"{2023 + i % 5}-{i % 12 + 1:02d}",
            )
            row = {k: rng.randrange(-(10**12), 10**12) for k in zup.LABELS}
            row.update(header)
            if i % 7 == 0:
                row["services"] = dict(totalSO=row["so"] + rng.randrange(50))
            amounts = {k: row[k] for k in fields}
            if "totalSO" in amounts:
                amounts["totalSO"] = prev.total_so(row)
            if i % 4 == 2:
                amounts[rng.choice(fields)] += rng.choice([-1, 1])
            if i % 8 == 5:
                amounts[rng.choice(fields)] = None
            if i % 10 == 7:
                row.pop("gross")
            if i % 11 or p != "X":
                rows.append(row)
            if i % 13 or p != "A":
                other[tuple(header[k] for k in zup.KEYS)] = amounts
        rng.shuffle(rows)
        before = prev.compare_rows(rows, other, fields)
        after = zup.compare_rows(rows, other, fields)
        diff = mismatch(before, after)
        if diff:
            raise RuntimeError(f"ZUP sample {i} mismatch at {diff}")
        out[after["status"]] = out.get(after["status"], 0) + 1
    print("ZUP", out)


def main():
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("baseline", type=Path)
    parser.add_argument(
        "packages",
        type=Path,
        nargs="?",
        help="Folder with SONO 200.00 v33 r141 and r142",
    )
    args = parser.parse_args()
    baseline = args.baseline.resolve()
    if baseline == ROOT.resolve():
        parser.error("supply a separate checkout for comparison")
    compare_rows(baseline)
    if args.packages is None:
        print("SONO skipped (no package directory)")
        return
    packages = {
        revision: args.packages.resolve() / f"form_200_00_v33_r{revision}.tar.bz2"
        for revision in (141, 142)
    }
    for revision, package in packages.items():
        for copies in (1, 2):
            for changed in (False, True):
                data = complete()
                data["revision"] = revision
                data["forms"]["04"] = data["forms"]["04"][:copies]
                if changed:
                    data["forms"]["01"][0]["fields"]["field_200_01_020_2"] = 100
                expected = evaluate(baseline, data, package)
                actual = evaluate(ROOT, data, package)
                diff = mismatch(expected, actual)
                label = f"r{revision} copies={copies} changed={changed}"
                if diff or actual[0] not in (0, 1):
                    raise RuntimeError(f"{label} mismatch or invalid input at {diff}")
                template = actual[1]["template"]
                reasons = [row["reason"] for row in template["unresolved"]]
                codes = {row.get("message") for row in actual[1]["errors"]}
                if ("147923" in codes) != changed or template["compiled"] != 678:
                    raise RuntimeError(f"{label} unexpected rule coverage")
                print(label, template["evaluations"], reasons)
        conflict = evaluate(ROOT, data, packages[142 if revision == 141 else 141])
        if conflict != (2, {"error": "unknownPackage"}):
            raise RuntimeError(f"r{revision} did not reject the other package")


if __name__ == "__main__":
    main()
