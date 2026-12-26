"""Historical public inputs. Golden totals from the ministry calendars, as amended."""
import unittest
from datetime import date, timedelta

from test_payroll import compute, facts
from test_period import calendar, month, period, shift
from test_benefits import request, row, sick, leave, term, account
from test_replay import replay


class Historical(unittest.TestCase):
    def test_calendar(self):
        for year, week, days, hours in [
            (2023, 5, 246, 1968), (2023, 6, 297, 1979),
            (2024, 5, 249, 1992), (2024, 6, 301, 2007),
            (2025, 5, 246, 1968), (2025, 6, 298, 1990),
        ]:
            for length in (40, 36):
                with self.subTest(year=year, week=week, length=length):
                    result = calendar(year, week, length)
                    self.assertEqual(result.get("workingDays"), days)
                    expected = hours*60 if length == 40 else days*(2160//week)
                    self.assertEqual(result["minutes"], expected)
                    self.assertEqual(sum(result["monthlyMinutes"]), expected)
                    start = date(year, 1, 1)
                    expected_dates = [int((start + timedelta(days=i)).strftime("%Y%m%d"))
                                      for i in range((date(year+1, 1, 1)-start).days)]
                    self.assertEqual([d["date"] for d in result["days"]], expected_dates)

                    self.check_rows(year, week, length, result["days"])

    def check_rows(self, year, week, length, rows):
        # Standard holidays transfer when they fall on rest days. Religious
        # days do not. Separate ministerial orders move particular weekends.
        holidays = {101,102,308,321,322,323,501,507,509,706,830,1025,1216}
        religious = {107, {2023:628, 2024:616, 2025:606}[year]}
        moved = {2023: (701,707), 2024: (504,508), 2025: (105,103)}
        work, rest = moved[year] if week == 5 or year == 2025 else (None, None)
        pending = 0
        for row in rows:
            md = row["date"] % 10000
            weekday = date(year, md//100, md%100).weekday()
            regular = weekday < week
            if md in holidays and not regular:
                pending += 1
            can_work = regular and md not in holidays | religious
            if pending and can_work:
                can_work = False
                pending -= 1
            if md == work or md == rest:
                can_work = md == work
            minutes = length*12 if week == 5 else (
                360 if length == 36 else 300 if weekday == 5 else 420)
            self.assertEqual((row["holiday"], row["mandatoryOff"], row["minutes"]),
                             (md in holidays, md in religious, minutes if can_work else 0), row)

    def test_salary_300000_old_code(self):
        for year, deduction, ipn, opvr, so, sn, net in [
            (2023, 4830000, 2157000,      0,  945000, 1563000, 24243000),
            (2024, 5168800, 2123120, 450000,  945000, 1563000, 24276880),
            (2025, 5504800, 2089520, 750000, 1350000, 1554000, 24310480),
        ]:
            with self.subTest(year=year):
                p = monthly(year)
                r = compute(p)
                self.assertNotIn("error", r)
                self.assertEqual([r[k] for k in ("basic_deduction", "ipn", "opvr", "so", "sn", "net")],
                                 [deduction, ipn, opvr, so, sn, net])
                p["versions"] = ["kz-2026-v2"]
                self.assertEqual(compute(p), {"error": "wrongVersion"})


def monthly(year, m=1):
    p = facts()
    rows = calendar(year)["days"]
    p.update(period=f"{year}-{m:02}", versions=[f"kz-{year}-v2"],
             opening=facts("2027-01")["opening"],
             days=[dict(p["days"][0], day=d["date"] % 100)
                   for d in rows if d["minutes"] and d["date"]//100%100 == m])
    return p


def historical(first, last, shifts, months):
    p = period()
    p.update(first=first, last=last, shifts=shifts, opening=facts("2027-01")["opening"],
             months=[month(ym, 30000000) for ym in months])
    return p


class HistoricalShifts(unittest.TestCase):
    def test_whole_leap_year_is_one_period(self):
        p = historical(20240101, 20241231, [], range(202401, 202413))
        self.assertEqual(compute(p)["norm"], 1992*60)
        p["last"] = 20250101
        self.assertEqual(compute(p), {"error": "invalidPeriod"})

    def test_special_time_changes_at_june_8(self):
        for day, expected in ((20230101, 60), (20260607, 60), (20260613, 0)):
            with self.subTest(day=day):
                p = historical(day, day, [shift(day, 600, 660, [])], [day//100])
                r = compute(p)
                self.assertEqual((r["special"], r["overtime"]), (60, expected))
        p = historical(20260607, 20260608, [shift(20260607, 480, 1020, []),
                                           shift(20260608, 600, 660, [])], [202606])
        p.update(schedule="roster", offDays=[20260607, 20260608])
        r = compute(p)
        self.assertEqual((r["actual"], r["special"], r["norm"], r["overtime"]), (600,600,480,60))
        self.assertIn("overtimeTransitionReview", r["warnings"])

    def test_unused_deduction_carries_inside_year_only(self):
        p = historical(20250101, 20250228, [], [202501, 202502])
        p["months"] = [month(m, 30000000, "yes") for m in [202501, 202502]]
        p["months"][1]["adjustment"] = 30000000
        jan, feb = compute(p)["months"]
        self.assertEqual(jan["slip"]["closing"]["unused"], 5504800)
        self.assertEqual(feb["slip"]["basic_deduction"], 11009600)
        self.assertEqual(feb["slip"]["ipn"], 1539040)
        p = historical(20251201, 20260131, [], [202512, 202601])
        p["months"][0]["deduction"] = "yes"
        self.assertEqual(compute(p)["months"][1]["opening"], p["opening"])

    def test_rollover_2023_24(self):
        p = historical(20231231, 20240101, [shift(20231231, 1320, 1560, [])], [202312,202401])
        dec, jan = compute(p)["months"]
        self.assertEqual((dec["night"], jan["night"], jan["holiday"]), (120,120,120))
        self.assertEqual((dec["slip"]["opvr"], jan["slip"]["opvr"]), (0,127500))

    def test_clock_change_needs_actual_time(self):
        s = shift(20240229, 1200, 1920, [])
        p = historical(20240229, 20240301, [s], [202402, 202403])
        self.assertEqual(compute(p), {"error":"clockChangeRequired"})
        for repeated in (0, 30, 60):
            s["rollbackMinutes"] = repeated
            r = compute(p)
            self.assertEqual((r["actual"], r["night"], r["overtime"]),
                             (720+repeated, 480+repeated, repeated))
            self.assertEqual([m["actual"] for m in r["months"]], [240+repeated, 480])
        p["months"][0]["relief"] = 480
        self.assertEqual(compute(p)["overtime"], 300)
        s["rollbackMinutes"] = 61
        self.assertEqual(compute(p), {"error":"invalidRollback"})
        s.update(date=20240301, start=0, stop=60, rollbackMinutes=60)
        self.assertEqual(compute(p), {"error":"invalidRollback"})


class HistoricalBenefits(unittest.TestCase):
    def test_june_july_one_certificate_and_limit_used(self):
        p = request(sick(20230630, 4))
        p.update(hired=202305, history=[row(202305, 13000000, 1)])
        e = compute(p)["events"][0]
        self.assertEqual([l["amount"] for l in e["lines"]], [5175000, 8625000])
        p["used"] = [[202306,5175000]]
        self.assertEqual(compute(p)["events"][0]["gross"], 8625000)
        p["used"][0][1] += 1
        self.assertEqual(compute(p), {"error":"invalidUsed"})

    def test_january_leave_uses_prior_history_and_prior_due_date(self):
        p = request(leave(20230104, 3))
        p.update(hired=202201, history=[row(202200+m) for m in range(1,13)])
        for week, due in [(5, 20221228), (6, 20221229)]:
            p["week"] = week
            e = compute(p)["events"][0]
            self.assertEqual((e["due"], e["gross"]), (due, 3000000))

    def test_august_holiday_and_close_with_advance(self):
        p = request(leave(20230829, 2), term(20230831, 0))
        p.update(hired=202307, history=[row(202307)], account=account(28000000))
        p["account"]["opening"] = facts("2027-01")["opening"]
        p["account"]["months"][0].update(month=202308, advances=[["A1",5000000]])
        r = compute(p)
        self.assertEqual(r["events"][0]["last"], 20230831)
        self.assertEqual(r["events"][1]["due"], 20230905)
        self.assertEqual(r["settlements"][0]["due"], 19243000)

    def test_2023_correction_recomputes_old_contributions(self):
        p = historical(20230101, 20230131, [], [202301])
        p["months"][0]["adjustment"] = 30000000
        journal = dict(original=p, corrections=[dict(id="A", reason="bonus", month=202301, amount=1000000)])
        delta = replay(journal)["versions"][1]["changes"][0]
        self.assertEqual((delta["opvr"], delta["so"], delta["sn"], delta["ipn"]), (0,31500,52100,88000))


class HistoricalChecks(unittest.TestCase):
    def test_health_caps_opvr_age_and_social_ceiling(self):
        for year, health, employer, social in [(2023,1400000,2100000,1715000),
                                               (2024,1700000,2550000,2082500),
                                               (2025,1700000,2550000,2975000)]:
            p = monthly(year)
            p["salary"] = 100000000
            r = compute(p)
            self.assertEqual((r["vosms"], r["oosms"], r["so"]), (health, employer, social))
        p = monthly(2024)
        for year, value in [(1974, 0), (1975, 450000)]:
            p["birthYear"] = year
            self.assertEqual(compute(p)["opvr"], value)

    def test_no_future_progressive_rate_or_annual_rounding(self):
        p = monthly(2025)
        p["salary"] = 5000000000
        r = compute(p)
        self.assertEqual(r["ipn"], 495029520)
        p = historical(20240101, 20240229, [], [202401, 202402])
        for m in p["months"]:
            m["adjustment"] = 56  # 50 tiyn after OPV, 5 after the 90% reduction
        jan, feb = compute(p)["months"]
        self.assertEqual(jan["slip"]["taxable"], 5)
        self.assertEqual(feb["slip"]["closing"]["tax"], 2)

    def test_historical_report_uses_old_code(self):
        import json
        from test_report import report
        html = report(json.dumps(monthly(2023))).stdout
        for text in ("Стандартный вычет", "ст. 346", "ст. 484", "242 430"):
            self.assertIn(text, html)
        self.assertNotIn("ст. 441", html)
        self.assertNotIn("СК ст.", html)

    def test_2023_monthly_overtime_review_uses_months(self):
        p = historical(20230101, 20230228, [shift(20230104, 480, 1200, []),
                                          shift(20230201, 480, 1200, [])], [202301,202302])
        for m in p["months"]:
            m["relief"] = 9600
        self.assertEqual(compute(p)["overtime"], 1440)
        self.assertNotIn("monthlyOvertimeReview", compute(p)["warnings"])
        p["shifts"][1]["stop"] += 1
        self.assertIn("monthlyOvertimeReview", compute(p)["warnings"])

    def test_summed_sick_roster_before_new_hour_limit(self):
        for y, expected in [(2023, 10800), (2024,10080)]:
            ym = 100*y+1
            missed = [[ym*100+i,720] for i in range(1,16)]
            p = request(sick(ym*100+1,15,missed=missed))
            p.update(hired=ym-89, basis="summed", history=[row(ym-89,9600000,9600,9600)])
            r = compute(p)
            self.assertEqual(r["events"][0]["lines"][0]["units"], expected)
            if y == 2023:
                self.assertIn("historicalBenefitReview", r["warnings"])

    def test_december_allowance_expires_in_benefit_settlement(self):
        p = request({"average":dict(id="A",date=20251231)})
        p.update(hired=202511, history=[row(202511)], account=account(0))
        p["account"].update(opening=facts("2027-01")["opening"], months=[
            dict(month=202512, wages=0, deduction="yes", advances=[]),
            dict(month=202601, wages=30000000, deduction="yes", advances=[])])
        dec, jan = compute(p)["settlements"]
        self.assertEqual(dec["slip"]["closing"]["unused"], 5504800)
        self.assertEqual(jan["slip"]["basic_deduction"], 12975000)

    def test_five_annual_timesheets_close_with_same_net_as_salary(self):
        for y, net in enumerate([24243000,24276880,24310480,25057500,25167900], 2023):
            rows = calendar(y)["days"]
            p = historical(y*10000+101, y*10000+1231,
                           [shift(d["date"]) for d in rows if d["minutes"]],
                           range(y*100+1,y*100+13))
            for m in p["months"]:
                m["deduction"] = "yes"
            r = compute(p)
            self.assertEqual(r["overtime"], 0)
            self.assertEqual(r["actual"], r["norm"])
            self.assertEqual([m["slip"]["net"] for m in r["months"]], [net]*12)

    def test_historical_close_with_leave_compensation(self):
        p = historical(20230101, 20230131, [shift(20230104)], [202301])
        p.update(termination=20230104, close=False)
        p["months"][0].update(salary=32000000, deduction="yes")
        b = request(term(20230104, 7))
        b.update(basis="summed", hired=202212, history=[row(202212,32000000,9600,9600)])
        r = compute(dict(mode="close", period=p, benefits=b, advances=[[202301,[["A",1000000]]]]))
        self.assertIn("historicalBenefitReview", r["time"]["warnings"])
        self.assertEqual(r["events"][0]["due"], 20230109)
        self.assertEqual(r["settlements"], [])
        final = r["previews"][0]
        self.assertEqual(final["slip"]["gross"], 1600000+round(200000*1968*7/352))
        self.assertEqual(final["due"], final["slip"]["net"]-1000000)
