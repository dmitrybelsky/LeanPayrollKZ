"""One continuous five-year registry, amended in December 2027. All figures in tiyn."""

from test_settlement import result, sample


def main():
    rates = {
        # Employer pension, social contributions and social tax on +100,000 KZT.
        2023: (0, 315000, 521000),
        2024: (150000, 315000, 521000),
        2025: (250000, 450000, 518000),
        2026: (350000, 450000, 528000),
        2027: (450000, 450000, 528000),
    }
    months = [year * 100 + m for year in rates for m in range(1, 13)]
    q = sample(months)
    q.update(
        asOf=20271231,
        corrections=[
            dict(
                id=f"R{ym}",
                person="A",
                month=ym,
                amount=10000000,
                date=20271231,
                reason="documented correction",
            )
            for ym in months
        ],
    )
    r = result(q)
    expected = {}
    for ym in months:
        period = f"{ym // 100}-{ym % 100:02}"
        expected[period] = (10000000, 880000, 1000000, 200000, 300000, 7920000, *rates[ym // 100])
    fields = "gross ipn opv vosms oosms netBeforeOrders opvr so sn".split()
    actual = {a["period"]: tuple(a[f] for f in fields) for a in r["taxReplay"]}
    if actual != expected or len(r["taxReplay"]) != len(months):
        raise AssertionError(
            [(p, v, actual.get(p)) for p, v in expected.items() if actual.get(p) != v][:4]
        )
    if r["totals"]["due"] != 60 * 31680000:
        raise AssertionError(r["totals"])
    print("60 accrual months, 540 fields and closing debt verified")


if __name__ == "__main__":
    main()
