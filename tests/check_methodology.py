"""Independent Decimal checks of the five annual registers and summed leave."""

from decimal import Decimal, ROUND_HALF_UP

from test_disputes import leave, summed
from test_methodology15 import months
from test_payroll import compute


def rounded(x):
    return int(x.to_integral_value(rounding=ROUND_HALF_UP))


def verify():
    count = 0
    for year, mrp in [
        (2023, 3450),
        (2024, 3692),
        (2025, 3932),
        (2026, 4325),
        (2027, 4693),
    ]:
        families = ["none", "sole", "split"] if year == 2025 else ["none"]
        for family in families:
            register = compute(dict(mode="deductions", months=months(year, 12, family)))
            for row in register["months"]:
                for edition, rate in [
                    ("original", {"none": "0", "sole": "23", "split": "12"}),
                    ("amended", {"none": "0", "sole": "23.5", "split": "11.75"}),
                ]:
                    # 288,000 gross, below every contribution cap and above low-pay relief.
                    base = Decimal(253440) - mrp * (
                        (14 if year < 2026 else 30) + Decimal(rate[family])
                    )
                    expected = rounded(base * 10)
                    assert row[edition]["ipn"] == expected, (year, row)
                    assert row[edition]["net"] == 25344000 - expected
                count += 1
    print(count, "monthly pairs")
    count = 0
    # Annual production balances, 40-hour week. Public holidays excluded from divisor.
    for year, five, six, divisor in [
        (2023, 1968, 1979, 352),
        (2024, 1992, 2007, 353),
        (2025, 1968, 1990, 352),
        (2026, 1976, 1993, 353),
        (2027, 1976, 1993, 352),
    ]:
        for week, hours in [(5, five), (6, six)]:
            for days in (1, 2, 7, 14, 28, 31, 45):
                q = summed(year * 100 + 1, leave(year * 10000 + 201, days))
                q["week"] = week
                event = compute(q)["events"][0]
                expected = rounded(Decimal(hours) * 200000 * days / divisor)
                assert (
                    event["gross"]
                    == expected
                    == sum(x["amount"] for x in event["lines"])
                ), (year, week, days, event["gross"], expected)
                count += 1
    print(count, "annual balance checks")


if __name__ == "__main__":
    verify()
