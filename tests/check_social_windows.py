"""Check cap boundaries with an independent Decimal oracle against the Lean JSON batch."""

import json
import random
import subprocess
from decimal import ROUND_CEILING, ROUND_HALF_UP, Decimal

from test_extended import ledger, split
from test_register import ROOT
from test_tax_decisions import mixed


def ceil(n):
    return int((Decimal(n) / 2000).to_integral_value(rounding=ROUND_CEILING)) * 100


def opv(n):
    return int(
        (Decimal(min(n, 425000000)) / 10).to_integral_value(rounding=ROUND_HALF_UP)
    )


def check(qs):
    proc = subprocess.run(
        [ROOT / ".lake/build/bin/payroll"],
        input=json.dumps(dict(mode="batch", ledgers=qs)),
        capture_output=True,
        text=True,
        check=True,
        timeout=30,
    )
    return json.loads(proc.stdout)["results"]


def verify():
    rng = random.Random(1112)
    n = 0
    for period, policy in [
        (202512, "shared"),
        (202512, "separate"),
        (202601, "shared"),
    ]:
        for mode in ["sources", "combined"] if policy == "shared" else ["sources"]:
            cases = []
            for i in range(200):
                salary = rng.choice(
                    [66111111, 60000000, 425000000, 9444444, 424000000, 62222300]
                ) + rng.randint(-105, 105)
                fee = rng.choice([10000000, 9444444, 3888900, 66111111]) + rng.randint(
                    -115, 115
                )
                x = mixed(period, salary, fee, socialLimit=policy)
                if mode == "combined":
                    x["services"]["socialRounding"] = dict(
                        method=mode, evidence="example"
                    )
                cases.append(ledger(x))
            for q, res in zip(cases, check(cases), strict=True):
                x = q["months"][0]
                s = x["gross"]
                fee = x["services"]["fee"]
                wage = min(max(s - opv(s), 8500000), 59500000)
                base = min(
                    max(fee - opv(s + fee) + opv(s), 8500000 if period < 202601 else 0),
                    59500000,
                )
                if policy == "shared":
                    base = min(base, 59500000 - wage)
                total = (
                    ceil(wage) + ceil(base) if mode == "sources" else ceil(wage + base)
                )
                a = res["months"][0]
                c = a["services"]
                assert (c["wageBase"], c["feeBase"], c["totalSO"], c["so"]) == (
                    wage,
                    base,
                    total,
                    total - ceil(wage),
                ), (x, c)
                slip = a["slip"]
                assert (
                    slip["net"]
                    == s + fee - slip["ipn"] - slip["opv"] - slip["vosms"] - c["so"]
                )
                n += 1
    print(n, "mixed")
    for i in range(5):
        cases = []
        for j in range(100):
            a, b = rng.randrange(1, 33000000), rng.randrange(1, 540000000)
            x = split(202601, 31, "retired", a, b)
            x.update(
                funds=dict(pension=dict(window="start", evidence="E")),
                opvAllocation=dict(method="proportional", evidence="D"),
            )
            cases.append(ledger(x, birth=1963))
        for q, res in zip(cases, check(cases), strict=True):
            x = q["months"][0]
            w = res["months"][0]["windowAudit"]
            first = x["segments"][0]["gross"]
            g = x["gross"]
            expected = int(
                (Decimal(opv(g)) * first / g).to_integral_value(rounding=ROUND_HALF_UP)
            )
            assert w["opvForSO"] == expected and expected + w["opvOutsideSO"] == opv(g)
            taxable = first - expected
            assert w["selected"]["so"] == (
                ceil(max(8500000, taxable)) if taxable else 0
            )
    print(500, "split")


if __name__ == "__main__":
    verify()
