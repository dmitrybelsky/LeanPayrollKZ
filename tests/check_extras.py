"""Seeded independent differential sample for the public Lean batch endpoint."""

from test_extras import line, collect, row, ledger
from test_payroll import compute
import random

rng = random.Random(18019)


def half(n, d):
    return (n + d // 2) // d


checks = []
for y, mrp, mzp, pm in zip(
    range(2023, 2028),
    [345000, 369200, 393200, 432500, 469300],
    [7000000, 8500000, 8500000, 8500000, 11000000],
    [4056700, 4340700, 4622800, 5085100, 5517300],
):

    def net(g):
        p = half(min(g, mzp * 50), 10)
        h = 100 * half(min(g, (10 if y < 2026 else 20) * mzp), 5000)
        b = g - p - h
        t = half(b, 10) if y < 2026 and g <= mrp * 25 else b
        return b - (
            half(t, 10) if y < 2026 else half(t * 10 + max(0, t - 8500 * mrp) * 5, 100)
        )

    for g in [
        0,
        2320,
        2480,
        7470,
        mrp * 25 - 300,
        mrp * 25 + 1,
        mzp * 10 - 300,
        mzp * 20 - 300,
        mzp * 50 - 300,
        mrp * 8500 + 5 * mzp,
    ] + [rng.randrange(10**10) for _ in range(40)]:
        target = net(g) + rng.randrange(1, 220)
        expected = next((i for i in range(600) if net(g + i) >= target), None)
        if expected is not None:
            checks.append(
                (
                    ledger(row(y * 100 + 1, g, basic=False, targetNet=target)),
                    expected,
                    "target",
                )
            )
    for i in range(150):
        g = rng.randrange(100000, 50000000)
        a = net(g)
        orders = [
            line(str(j), "other", amount=rng.randrange(1, 10000000)) for j in range(5)
        ]
        rng.shuffle(orders)
        checks.append(
            (
                ledger(row(y * 100 + 1, g, basic=False, collection=collect(*orders))),
                (a, pm, orders),
                "orders",
            )
        )
assert len(checks) == 1000
for i in range(0, len(checks), 32):
    chunk = checks[i : i + 32]
    batch = compute(dict(mode="batch", ledgers=[x[0] for x in chunk]))
    for (_, expected, k), r in zip(chunk, batch["results"], strict=True):
        m = r["months"][0]
        if k == "target":
            assert m["topUp"] == expected, (m, expected)
        else:
            a, pm, orders = expected
            total = sum(x["amount"] for x in orders)
            pool = min(a // 2, max(0, a - pm), total)
            paid = m["collection"]["orders"]
            assert sum(x["taken"] for x in paid) == pool and m["balance"] == a - pool
            assert all(
                abs(x["current"] * pool - x["taken"] * total) < total
                and x["current"] == x["remaining"] + x["taken"]
                for x in paid
            )
print(len(checks), "verified", sum(x[2] == "target" for x in checks), "target cases")
