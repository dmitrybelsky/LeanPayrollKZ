import argparse
import json
import resource
from concurrent.futures import ProcessPoolExecutor
from pathlib import Path
from tempfile import TemporaryDirectory
from time import perf_counter

from lean_bridge import close, run
from test_p85_p98 import fixture
from zup_period import load

with TemporaryDirectory() as tmp:
    p = Path(tmp)
    fixture(p, 2023, 2027)
    j = load(p, 2023, 2027, load(p, 2023, 2027, None)["sha256"])


def batch(start, n):
    a = dict(
        j,
        scope=dict(j["scope"], assignments=[]),
        events=dict(payments=[], adjustments=[]),
        t13=[],
        schedule=[],
        profiles=[],
        external=[],
    )
    for i in range(start, start + n):
        who = f"P{i}"
        a["scope"]["assignments"].append(
            dict(j["scope"]["assignments"][0], source=who, person=who)
        )
        for k in ("t13", "schedule", "profiles", "external"):
            a[k].extend(dict(r, person=who) for r in j[k])
        a["events"]["payments"].extend(
            dict(r, person=who, id=who + r["id"], operation=who + r["operation"])
            for r in j["events"]["payments"]
        )
    return a


def measure(args):
    start, n, expected = args
    data = batch(start, n)
    reply = run(dict(mode="rules", op="existingBase", data=data), timeout=300)
    r = reply["result"]
    if r["status"] != "matched" or r["compared"] != n * 60 or r["people"] != n:
        raise RuntimeError("population")
    if expected and r["totals"] != {k: v * n for k, v in expected.items()}:
        raise RuntimeError("amount")
    return r["totals"], r["compared"]


def main():
    parser = argparse.ArgumentParser()
    parser.add_argument("--workers", type=int, default=5)
    parser.add_argument(
        "--sizes", type=int, nargs="+", default=[100, 1000, 10000, 50000, 100000]
    )
    args = parser.parse_args()
    reference, _ = measure((0, 1, None))
    close()
    for size in args.sizes:
        t = perf_counter()
        with ProcessPoolExecutor(max_workers=args.workers) as pool:
            chunks = [(i, min(100, size - i), reference) for i in range(0, size, 100)]
            results = list(pool.map(measure, chunks))
        print(
            json.dumps(
                dict(
                    people=size,
                    months=sum(count for _, count in results),
                    workers=args.workers,
                    net=sum(totals["net"] for totals, _ in results),
                    seconds=round(perf_counter() - t, 3),
                    maxChildRSS=resource.getrusage(resource.RUSAGE_CHILDREN).ru_maxrss,
                )
            ),
            flush=True,
        )


if __name__ == "__main__":
    main()
