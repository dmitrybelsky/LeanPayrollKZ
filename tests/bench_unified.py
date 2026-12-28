"""Run one mixed payroll ledger per person in a single Lean request."""

import argparse
import json
from pathlib import Path
from time import perf_counter

from lean_bridge import rule
from zup_period import load


def population(size):
    folder = Path(__file__).resolve().parents[1] / "examples/zup-unified"
    data = load(folder, 2025, 2026, load(folder, 2025, 2026, None)["sha256"])
    # Only opaque keys from this synthetic fixture are replicated. Contract
    # codes can repeat across people. Payment IDs and approvals cannot.
    names = {"P", "R1"}
    for item in data["events"]["payments"]:
        names.update([item["id"], item["operation"]])
    for item in data["flows"]["shifts"]:
        names.add(item["id"])
        names.add(item["request"]["confirmation"]["attempts"][0]["receipt"])

    def expand(x):
        if isinstance(x, list):
            raw = json.dumps(x)
            return [row for i in range(size) for row in json.loads(renamed(raw, i))]
        if isinstance(x, dict):
            return {
                k: expand(v) if k not in ("fields", "editions", "codes") else v
                for k, v in x.items()
            }
        return x

    def renamed(raw, i):
        for name in names:
            raw = raw.replace(json.dumps(name), json.dumps(f"{name}-{i}"))
        return raw

    return expand(data)


def check(size):
    start = perf_counter()
    data = population(size)
    prepared = perf_counter()
    result = rule("existingBase", data)
    elapsed = perf_counter() - prepared
    expected = {
        "status": "matched",
        "people": size,
        "compared": 26 * size,
        "componentsCompared": 14 * size,
    }
    totals = {
        "gross": 740000000 * size,
        "paid": 585270000 * size,
        "net": 585270000 * size,
        "closing": 0,
    }
    for actual, control in ((result, expected), (result["totals"], totals)):
        for k, v in control.items():
            if actual[k] != v:
                raise ValueError((k, actual[k], v))
    print(
        json.dumps(
            dict(
                expected,
                prepareSeconds=round(prepared - start, 3),
                replaySeconds=round(elapsed, 3),
                totals=totals,
            )
        ),
        flush=True,
    )


if __name__ == "__main__":
    args = argparse.ArgumentParser()
    args.add_argument("sizes", type=int, nargs="*", default=[1, 10, 100])
    for n in args.parse_args().sizes:
        check(n)
