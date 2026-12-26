"""Public JSON contract for v2. Dates use local civil time in Kazakhstan."""
from datetime import date, timedelta
from fractions import Fraction
import unittest

from test_payroll import compute, facts


def calendar(year, week=5, hours=40):
    return compute(dict(mode="calendar", year=year, week=week, hours=hours))


def shift(day, start=540, stop=1080, breaks=None):
    return dict(date=day, start=start, stop=stop,
                breaks=[[780, 840]] if breaks is None else breaks)


def month(ym, salary, deduction="no"):
    return dict(month=ym, version=f"kz-{ym//100}-v2", salary=salary,
                deduction=deduction, adjustment=0, relief=0)


def period():
    return dict(mode="period", first=20261201, last=20261231, termination=0,
                week=5, hours=40, schedule="standard", offDays=[], confirmed=True,
                close=True, priorOvertime=0, birthYear=1990, profile="ordinary-resident",
                opening=facts()["opening"], disputes=[], months=[month(202612, 35200000)],
                shifts=[shift(20261200 + d["day"]) for d in facts()["days"]])


def new_year():
    p = period()
    p.update(last=20270131, shifts=[shift(20261231, 1320, 1800, [[1560, 1620]])])
    p["months"].append(month(202701, 28800000))
    return p


class Calendar(unittest.TestCase):
    def test_all_days_against_independent_dates(self):
        holidays = {101, 102, 308, 321, 322, 323, 501, 507, 509, 706, 1025, 1216}
        for y in [2026, 2027]:
            special = {107, 527 if y == 2026 else 516}
            for week in [5, 6]:
                transfers = {(2026, 5): {309, 324, 325, 511, 1026}, (2026, 6): {309, 324, 1026},
                             (2027, 5): {104, 324, 503, 510, 705, 1217}, (2027, 6): {324, 510}}[y, week]
                working = {703, 1211} if (y, week) == (2027, 5) else set()
                for hours in [36, 40]:
                    cal = calendar(y, week, hours)
                    self.assertEqual(len(cal["days"]), 365)
                    for i, row in enumerate(cal["days"]):
                        d = date(y, 1, 1) + timedelta(days=i)
                        md = d.month * 100 + d.day
                        holiday = md in holidays or (y == 2027 and md == 315)
                        off = holiday or md in transfers | special or (d.weekday() >= week and md not in working)
                        full = (480 if hours == 40 else 432) if week == 5 else (
                            360 if hours == 36 else (300 if d.weekday() == 5 else 420))
                        self.assertEqual(row, dict(date=y*10000+md, minutes=0 if off else full,
                                                   holiday=holiday, mandatoryOff=md in special))
                    self.assertEqual(cal["workingDays"], 247 if week == 5 else 299)
                    self.assertEqual(cal["minutes"], {(5, 40): 118560, (5, 36): 106704,
                                                     (6, 40): 119580, (6, 36): 107640}[week, hours])
                    self.assertEqual(sum(cal["monthlyMinutes"]), cal["minutes"])

    def test_invalid_calendar(self):
        for args in [(2022,), (2028,), (2027, 7), (2026, 5, 37)]:
            self.assertEqual(calendar(*args), {"error": "invalidCalendar"})


class Period(unittest.TestCase):
    def test_T03_cross_year(self):
        r = compute(new_year())
        dec, jan = r["months"]
        self.assertEqual((r["actual"], r["night"], r["special"], r["overlap"]), (420, 420, 300, 300))
        self.assertEqual((dec["actual"], jan["actual"]), (120, 300))
        self.assertEqual((dec["slip"]["gross"], jan["slip"]["gross"]), (600000, 3000000))
        self.assertEqual(jan["slip"]["closing"]["taxable"], jan["slip"]["taxable"])
        self.assertEqual(jan["holiday"], 300)
        self.assertEqual(jan["slip"]["opvr"], 495000)

    def test_K09_only_union_removed(self):
        p = period()
        p["shifts"].append(shift(20261216, 960, 1440, []))
        p["shifts"].sort(key=lambda x: x["date"])
        r = compute(p)
        self.assertEqual((r["norm"], r["actual"], r["special"], r["night"], r["overtime"]),
                         (10560, 11040, 480, 120, 0))
        self.assertEqual(r["months"][0]["slip"]["gross"], 38200000)

    def test_roster_and_january_7(self):
        p = new_year()
        p.update(schedule="roster", offDays=[20270109],
                 shifts=[shift(i) for i in (20270107, 20270109, 20270110)])
        r = compute(p)
        self.assertEqual((r["special"], r["holiday"], r["actual"]), (960, 0, 1440))

    def test_balancing_and_early_close(self):
        p = period()
        p["shifts"][0]["stop"] += 60
        p.update(last=20270131)
        p["months"].append(month(202701, 28800000))
        self.assertEqual(compute(p)["overtime"], 0)
        p.update(termination=20261231, close=False)
        p["months"].pop()
        r = compute(p)
        self.assertEqual((r["overtime"], r["months"][0]["overtimePremium"]), (60, 100000))
        self.assertEqual(r["months"][0]["slip"]["gross"], 35500000)
        p.update(termination=0, last=20261231)
        r = compute(p)
        self.assertFalse(r["closed"])
        self.assertIsNone(r["overtime"])
        self.assertEqual(r["months"][0]["overtimePremium"], 0)
        p.update(close=True, priorOvertime=7141)
        self.assertEqual(compute(p), {"error": "annualOvertimeLimit"})

    def test_shift_overlap_and_invalid_inputs(self):
        for patch, reason in [
            (dict(shifts=[shift(20261231, 1320, 1800, []), shift(20270101, 359, 500, [])]), "overlap"),
            (dict(shifts=[shift(20261201, 540, 900, [[600, 700], [650, 680]])]), "invalidBreak"),
            (dict(shifts=[shift(20261232)]), "invalidShift"),
            (dict(first=20221231), "invalidPeriod"),
            (dict(confirmed=False), "unconfirmed"),
            (dict(months=[]), "monthMismatch"),
            (dict(disputes=["K15"]), "reviewRequired"),
            (dict(last=20270229), "invalidPeriod"),
            (dict(schedule="custom"), "invalidSchedule"),
        ]:
            with self.subTest(reason=reason):
                p = new_year()
                p.update(patch)
                self.assertEqual(compute(p)["error"], reason)

    def test_rest_and_excess(self):
        p = period()
        p["shifts"][0]["stop"] += 121
        self.assertEqual(compute(p)["overtime"], 121)
        self.assertIn("dailyOvertimeReview", compute(p)["warnings"])
        p["shifts"] = [shift(20261201, 900, 1440, []), shift(20261202)]
        self.assertIn("shortRest", compute(p)["warnings"])

    def test_rounding_from_fractions(self):
        # No binary floats. Medical whole KZT, SO ceiling, others nearest tiyn.
        def nearest(x):
            return int(x + Fraction(1, 2))
        p = period()
        for g in (30002499, 30002500, 30002501, 30000005, 30000100, 30000200):
            p["months"][0]["salary"] = g
            slip = compute(p)["months"][0]["slip"]
            opv = nearest(Fraction(g, 10))
            vosms = 100 * nearest(Fraction(g * 2, 10000))
            income = g - opv - vosms
            ipn = nearest(Fraction(income, 10))
            expected = dict(opv=opv, vosms=vosms, ipn=ipn, net=income-ipn,
                            oosms=100 * nearest(Fraction(g * 3, 10000)),
                            opvr=nearest(Fraction(g * 35, 1000)),
                            so=100 * ((g-opv+1999)//2000), sn=nearest(Fraction(income*6, 100)))
            for key, val in expected.items():
                self.assertEqual(slip[key], val, (g,key))

    def test_original_contract_rounded_version(self):
        # Legacy exact-only snapshots must keep their behavior.
        data = facts()
        data["salary"] = 30002500
        self.assertEqual(compute(data), {"error": "roundingRequired"})
        data["versions"] = ["kz-2026-v2"]
        ref = period()
        ref["months"][0] = month(202612, data["salary"], "yes")
        self.assertEqual(compute(data), compute(ref)["months"][0]["slip"])

    def test_all_60_salaried_months(self):
        for y in range(2023, 2028):
            rows = calendar(y)["days"]
            for m in range(1, 13):
                data = facts("2027-01")
                data.update(period=f"{y}-{m:02}", versions=[f"kz-{y}-v2"],
                            days=[dict(day=r["date"]%100, spans=[[540,780],[840,1080]], unpaid=0)
                                  for r in rows if r["date"]//100%100 == m and r["minutes"]])
                self.assertEqual(compute(data)["gross"], 30000000)

    def test_wrong_prior_months_or_overcredit(self):
        p = period()
        p["opening"].update(unused=31*432500, basic=0)
        self.assertEqual(compute(p), {"error": "invalidOpening"})
        p = period()
        p["months"][0]["relief"] = 10561
        self.assertEqual(compute(p), {"error": "invalidRelief"})

    def test_monthly_rounding_is_invariant_to_split(self):
        p = period()
        p["months"][0]["salary"] = 33333333
        expected = compute(p)["months"]
        p["shifts"][0]["breaks"] = [[780,800],[800,840]]
        self.assertEqual(compute(p)["months"], expected)

    def test_partial_norm_and_calendar_reduction(self):
        p = period()
        p.update(week=6, hours=36, termination=20261205, shifts=[])
        p["months"][0]["relief"] = 360
        r = compute(p)
        self.assertEqual(r["norm"], 4*360)
        self.assertEqual(r["months"][0]["slip"]["gross_plus_employer"], 0)

    def test_external_unused_deduction_stops_but_internal_does_not_carry(self):
        p = period()
        p["opening"].update(basic=0, unused=100)
        self.assertEqual(compute(p), {"error":"reviewRequired", "disputes":["K12"]})
        p.update(first=20270101, last=20270228, opening=facts("2027-01")["opening"],
                 months=[month(202701, 28800000, "yes"), month(202702, 32000000, "yes")],
                 shifts=[shift(20270105)] + [shift(20270200+i) for i in range(1,13)])
        jan, feb = compute(p)["months"]
        self.assertGreater(jan["slip"]["closing"]["unused"], 0)
        self.assertEqual(feb["slip"]["basic_deduction"], 14079000)

    def test_roster_holiday_and_rest_are_not_counted_twice(self):
        p = new_year()
        p.update(schedule="roster", offDays=[20270101])
        r = compute(p)
        self.assertEqual((r["holiday"], r["special"], r["overlap"]), (300, 300, 300))
        self.assertEqual(r["months"][1]["slip"]["gross"], 3000000)

    def test_break_over_midnight_and_exact_rest(self):
        p = new_year()
        p["shifts"][0]["breaks"] = [[1410, 1470]]
        p["shifts"].append(shift(20270101,1080,1200,[]))
        r = compute(p)
        self.assertEqual((r["actual"],r["night"],r["special"],r["overlap"]), (540,420,450,330))
        self.assertNotIn("shortRest", r["warnings"])
        p["shifts"][1]["start"] -= 1
        self.assertIn("shortRest", compute(p)["warnings"])

    def test_closing_month_rate(self):
        p = period()
        p.update(last=20270131)
        p["months"].append(month(202701, 43200000))
        p["shifts"][0]["stop"] += 60
        p["shifts"] += [shift(20270100 + d["day"]) for d in facts("2027-01")["days"]]
        r = compute(p)
        self.assertEqual(r["overtime"], 60)
        self.assertEqual([m["overtimePremium"] for m in r["months"]], [0, 150000])
        self.assertIn("closingRateReview", r["warnings"])
