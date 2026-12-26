"""Compare Lean intervals with an exact day-by-day sum for 1–14 February.

February has no holidays in this sample. Only the annual totals for summed
time come from the project's calendar API. See test_leave_changes for fixed
year-by-year control amounts and exercises with actual shift minutes.
"""

import unittest
from datetime import date
from fractions import Fraction
from itertools import product

from test_benefits import leave, row
from test_leave_changes import revised, raise_on
from test_payroll import compute


def work_minutes(weekday, week, hours):
    if weekday >= week:
        return 0
    if week == 5:
        return hours * 12
    if hours == 36:
        return 360
    return 300 if weekday == 5 else 420


def daily_sum(year, week, hours, annual, basis, share, method, worked):
    total = Fraction()
    for day in range(1, 15):
        minutes = work_minutes(date(year, 2, day).weekday(), week, hours)
        salary = 20_000_000
        load = 5000
        if day >= 4:
            salary, load = 21_000_300, share
        if day >= 11:
            salary, load = 26_323_100, 4000
        if method == "initial":
            load = 5000
        if basis == "day":
            units = int(minutes > 0)
        else:
            units = Fraction(load, 10000) * (annual if basis == "summed" else minutes)
        total += Fraction(10_000_123, worked) * Fraction(salary, 20_000_000) * units
    return int(total + Fraction(1, 2))


class DailyReference(unittest.TestCase):
    def test_two_raises_and_two_changes_of_hours(self):
        for year, week, hours in product(range(2023, 2028), (5, 6), (36, 40)):
            cal = compute(dict(mode="calendar", year=year, week=week, hours=hours))
            days = sum(not d["holiday"] for d in cal["days"])
            annual = Fraction(cal["minutes"], days)
            for basis, share, method in product(
                ("day", "hour", "summed"), (2500, 3333, 10000), ("initial", "effective")
            ):
                with self.subTest(
                    schedule=(year, week, hours),
                    basis=basis,
                    share=share,
                    method=method,
                ):
                    hired = year * 100 + 1
                    feb = year * 10000 + 200
                    q = revised(
                        raise_on(feb + 4, 21_000_300, loadBP=share),
                        raise_on(feb + 11, 26_323_100, loadBP=4000),
                        basis=basis,
                    )["secondary"]["benefits"]
                    worked = 19 if basis == "day" else 4393
                    q.update(
                        hired=hired,
                        history=[row(hired, 10_000_123, worked, worked)],
                        week=week,
                        hours=hours,
                        events=[leave(feb + 1, 14)],
                    )
                    expected = daily_sum(
                        year, week, hours, annual, basis, share, method, worked
                    )
                    q["leaveChange"]["decision"] = dict(
                        document="ref", method=method, expected=expected
                    )
                    result = compute(q)
                    self.assertIn("events", result)
                    event = result["events"][0]
                    self.assertEqual(event["gross"], expected)
                    self.assertEqual(
                        sum(p["amount"] for p in event["revision"]["segments"]),
                        expected,
                    )
