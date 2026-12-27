"""Public time, pay and statement checks. Money in tiyn."""

import unittest

from test_history import historical
from test_payroll import compute
from test_period import shift


def first_trip(first=20260610, last=20260614, months=(202606,), basis="day"):
    p = historical(first, last, [], months)
    p["months"][0]["salary"] = 35200000
    p["firstTrip"] = dict(
        hireDate=first, start=first, last=last, order="K-1", basis=basis
    )
    return p


class FirstTrip(unittest.TestCase):
    def test_hired_mid_month_no_history_three_workdays_five_calendar_days(self):
        r = compute(first_trip())
        self.assertIn("months", r)
        m = r["months"][0]
        trip = m["trip"]
        self.assertEqual(
            (trip["calendarDays"], trip["paidDays"], trip["minutes"]), (5, 3, 1440)
        )
        self.assertEqual((trip["fullDays"], trip["fullMinutes"]), (22, 10560))
        self.assertEqual((trip["dayRate"], trip["hourRate"]), (1600000, 200000))
        self.assertEqual((trip["basePay"], m["slip"]["gross"]), (4800000, 4800000))
        self.assertEqual((r["actual"], r["overtime"]), (1440, 0))

    def test_six_day_saturday_and_later_monday_are_two_days_rounded_once(self):
        p = first_trip(20260613, 20260615)
        p["firstTrip"]["last"] = 20260614
        p["week"] = 6
        p["months"][0]["salary"] = 26000007
        p["shifts"] = [shift(20260615, 540, 1020, [[720, 780]])]
        m = compute(p)["months"][0]
        self.assertEqual(m["trip"]["basePay"], 1000000)
        self.assertEqual(m["trip"]["minutes"], 300)
        self.assertEqual(m["slip"]["gross"], 2000001)
        self.assertEqual(m["actual"], 720)
        p["shifts"][0]["stop"] -= 1
        self.assertEqual(compute(p), {"error": "tripHourlyRequired"})

    def test_summed_overnight_is_paid_once_only_for_the_supplied_minutes(self):
        p = first_trip(20260607, 20260609, basis="hour")
        p.update(
            schedule="roster",
            periodEnds=[20260607],
            shifts=[shift(20260607, 1320, 1890, [[1425, 1455]])],
        )
        plan = [[20260607, 105], [20260608, 435], [20260609, 0]]
        p["firstTrip"]["plan"] = plan
        r = compute(p)
        self.assertIn("months", r)
        m = r["months"][0]
        self.assertEqual((r["actual"], r["night"], r["overtime"]), (540, 450, 105))
        self.assertEqual((m["trip"]["minutes"], m["trip"]["basePay"]), (540, 1800000))
        self.assertEqual(m["slip"]["gross"], (540 * 2 + 450 + 105) * 200000 // 120)
        plan[1][1] = 405
        self.assertEqual(compute(p), {"error": "tripRosterMismatch"})
        del p["firstTrip"]["plan"]
        self.assertEqual(compute(p), {"error": "tripPlanRequired"})

    def test_tax_ledger_reports_the_hire_and_includes_salary_only_once(self):
        from test_taxes import ledger, row

        m = row(202606, basic=False, employmentChange=True)
        del m["gross"]
        q = ledger(m, source=first_trip())
        r = compute(q)
        self.assertIn("months", r)
        item = r["months"][0]
        self.assertEqual(item["slip"]["gross"], 4800000)
        self.assertEqual(item["time"]["trip"]["basePay"], 4800000)
        self.assertEqual(
            item["slip"]["sn"], compute(q["source"])["months"][0]["slip"]["sn"]
        )
        m["employmentChange"] = False
        self.assertEqual(compute(q), {"error": "sourceConflict"})

    def test_conflicting_absence_and_prior_payroll_are_not_silently_accepted(self):
        p = first_trip()
        p["months"][0].update(relief=480, reliefDays=[[20260610, 480]])
        self.assertEqual(compute(p), {"error": "tripTimeConflict"})
        p = first_trip(basis="hour")
        p["shifts"] = [shift(20260610), shift(20260611), shift(20260612)]
        from test_disputes import summed

        avg = {"average": {"id": "A", "date": 20260610}}
        q = dict(mode="close", period=p, benefits=summed(202605, avg), advances=[])
        self.assertEqual(compute(q), {"error": "tripHireConflict"})
        q["benefits"].update(hired=202606, history=[], salary=35200000)
        r = compute(q)
        self.assertEqual(r["events"][0]["average"]["source"], "salary")
        self.assertEqual(r["events"][0]["average"]["rate"], 200000)
        self.assertEqual(r["settlements"][0]["slip"]["gross"], 4800000)
        q["benefits"]["bonuses"] = [
            dict(id="P", kind="monthly", first=202605, paid=202605, amount=1000)
        ]
        self.assertEqual(compute(q), {"error": "tripHireConflict"})

    def test_calendar_evidence_reconciles_at_june_amendment_and_each_period(self):
        p = first_trip(20260605, 20260610)
        r = compute(p)
        t = r["transition"]
        self.assertEqual((t["pre"]["actual"], t["post"]["actual"]), (480, 1440))
        self.assertEqual(
            r["months"][0]["trip"]["byDate"],
            [
                [20260605, 480],
                [20260606, 0],
                [20260607, 0],
                [20260608, 480],
                [20260609, 480],
                [20260610, 480],
            ],
        )
        p["periodEnds"] = [20260607]
        self.assertEqual([x["actual"] for x in compute(p)["windows"]], [480, 1440])

    def test_html_explains_salary_without_adding_an_average(self):
        import json
        from test_report import report

        p = first_trip()
        p["firstTrip"]["order"] = "<K1>"
        page = report(json.dumps(p)).stdout
        for text in (
            "Командировка с первого дня",
            "&lt;K1&gt;",
            "ст. 127",
            "п. 12",
            "16 000 ₸",
            "2 000 ₸",
            "48 000 ₸",
            "22 дн.",
            "176:00",
        ):
            self.assertIn(text, page)
        self.assertNotIn("<K1>", page)

    def test_statement_detects_double_posting_and_wrong_trip_time(self):
        import json
        from test_register import person, invoke

        emp = person("A", 0)
        emp["ledger"]["source"] = first_trip()
        m = emp["ledger"]["months"][0]
        del m["gross"]
        m.update(month=202606, employmentChange=True)
        org = dict(organization="KZ", employees=[emp])
        csv = (
            "Организация;Подразделение;Физлицо;Договор;Месяц;Начислено;Командировка мин;Оклад за командировку\n"
            "KZ;D;A;CA;2026-06;48000;1440;48000\n"
        )
        good = invoke(org, csv)
        self.assertEqual(good.returncode, 1, good.stderr)
        self.assertEqual(json.loads(good.stdout)["status"], "partial")
        for flag in ("--html", "--csv"):
            printed = invoke(org, None, flag)
            self.assertEqual(printed.returncode, 0, printed.stderr)
            self.assertIn("Оклад за командировку", printed.stdout)
            self.assertIn("Командировка мин", printed.stdout)
        self.assertEqual(json.loads(good.stdout)["differences"], [])
        bad = invoke(org, csv.replace("48000;1440;48000", "96000;960;96000"))
        diffs = json.loads(bad.stdout)["differences"]
        self.assertEqual(
            {x["field"]: x["delta"] for x in diffs},
            dict(gross=4800000, tripMinutes=-480, tripBasePay=4800000),
        )

    def test_no_empty_history_fallback_for_a_later_event_after_paid_trip_days(self):
        from test_benefits import request

        p = first_trip()
        b = request({"average": {"id": "A", "date": 20260610}})
        b.update(history=[], hired=202606, salary=35200000)
        q = dict(mode="close", period=p, benefits=b, advances=[])
        r = compute(q)
        self.assertEqual(
            r["events"][0]["average"],
            dict(numerator=1600000, denominator=1, rate=1600000, source="salary"),
        )
        self.assertEqual(r["settlements"][0]["slip"]["gross"], 4800000)
        b["events"][0]["average"]["date"] = 20260611
        self.assertEqual(compute(q), {"error": "tripAverageReview"})

    def test_year_boundary_reprices_each_month_and_ignores_nonworking_days(self):
        p = first_trip(20251231, 20260105, (202512, 202601))
        p["months"][1]["salary"] = 38000000
        r = compute(p)
        self.assertEqual([m["slip"]["gross"] for m in r["months"]], [1600000, 2000000])
        self.assertEqual([m["trip"]["calendarDays"] for m in r["months"]], [1, 5])
        self.assertEqual([m["trip"]["fullDays"] for m in r["months"]], [22, 19])
        weekend = first_trip(20260613, 20260614)
        m = compute(weekend)["months"][0]
        self.assertEqual((m["trip"]["paidDays"], m["slip"]["gross"]), (0, 0))

    def test_transfer_dates_and_shorter_week(self):
        for d, expected in [
            (20230701, 432),
            (20230707, 0),
            (20240504, 432),
            (20240508, 0),
            (20250105, 432),
            (20260107, 0),
            (20270104, 0),
        ]:
            with self.subTest(d=d):
                p = first_trip(d, d, (d // 100,))
                p["hours"] = 36
                r = compute(p)
                self.assertEqual(r["actual"], expected)
                self.assertEqual(r["months"][0]["trip"]["minutes"], expected)

    def test_first_day_is_evidenced_and_excludes_duplicate_clock_punches(self):
        for bad in (
            dict(start=20260611),
            dict(hireDate=20260609),
            dict(last=20260615),
            dict(order=" "),
        ):
            p = first_trip()
            p["firstTrip"].update(bad)
            self.assertEqual(compute(p), {"error": "invalidFirstTrip"})
        p = first_trip()
        p["shifts"] = [shift(20260610)]
        self.assertEqual(compute(p), {"error": "tripTimeConflict"})
        p = first_trip(basis="hour")
        self.assertEqual(compute(p), {"error": "tripRosterMismatch"})

    def test_rotation_uses_approved_plan_and_does_not_add_travel_to_trip_hours(self):
        from test_rotation import rotation

        p = rotation()
        p["firstTrip"] = dict(
            hireDate=20260101, start=20260101, last=20260104, order="R", basis="hour"
        )
        r = compute(p)
        self.assertEqual(r["rotation"]["travel"], 360)
        self.assertEqual(r["months"][0]["trip"]["minutes"], 660)
        self.assertEqual(r["months"][0]["trip"]["basePay"], 2200000)
        p["firstTrip"]["plan"] = []
        self.assertEqual(compute(p), {"error": "tripTimeConflict"})

    def test_standard_calendar_cannot_be_replaced_with_zero_hours(self):
        p = first_trip(basis="hour")
        p["firstTrip"]["plan"] = [[20260610 + i, 0] for i in range(5)]
        self.assertEqual(compute(p), {"error": "tripTimeConflict"})

    def test_example_per_diems_cover_calendar_days_not_only_paid_workdays(self):
        from test_payroll import facts

        org = facts("methodology/first-trip-register")
        led = org["employees"][0]["ledger"]
        m = compute(led)["months"][0]
        self.assertEqual(m["time"]["trip"]["paidDays"], 3)
        self.assertEqual(len(m["expenses"]), 5)
        self.assertEqual(sum(x["exempt"] for x in m["expenses"]), 5000000)
        self.assertEqual(m["slip"]["gross"], 9800000)
        self.assertEqual(m["slip"]["net"], 8801600)
        self.assertEqual(m["slip"]["opv"], 480000)

    def test_full_month_conserves_contract_salary_for_every_month_and_calendar(self):
        import calendar

        for year in range(2023, 2028):
            for month in range(1, 13):
                ym = year * 100 + month
                last = calendar.monthrange(year, month)[1]
                for week in [5, 6]:
                    p = first_trip(ym * 100 + 1, ym * 100 + last, [ym])
                    p["week"] = week
                    p["months"][0]["salary"] = 35200007
                    r = compute(p)
                    self.assertIn("months", r)
                    m = r["months"][0]
                    self.assertEqual(m["slip"]["gross"], 35200007, (ym, week))
                    self.assertEqual(m["trip"]["basePay"], 35200007)
                    self.assertEqual(r["overtime"], 0)
                    self.assertEqual(m["trip"]["minutes"], m["fullNorm"])
