"""Public payroll calculations for a trip in a still-open hiring month."""

import unittest
from test_first_trip import first_trip
from test_period import shift
from test_payroll import compute


def june():
    p = first_trip(20260601, 20260605)
    p["shifts"] = [shift(20260600 + i) for i in (1, 2, 3)]
    p["firstTrip"].update(
        start=20260604,
        before=dict(
            byDate=[[20260601, 480], [20260602, 480], [20260603, 480]],
            regularExtra=600000,
            excluded=0,
            document="PAY-3",
            gross=5400000,
        ),
    )
    return p


class HiringMonth(unittest.TestCase):
    def test_actual_earnings_before_trip_not_tacked_onto_preserved_salary(self):
        r = compute(june())
        self.assertIn("months", r)
        m = r["months"][0]
        a = m["trip"]["before"]
        self.assertEqual(
            (a["workedDays"], a["minutes"], a["included"]), (3, 1440, 5400000)
        )
        self.assertEqual(a["average"]["rate"], 1800000)
        self.assertEqual(m["trip"]["basePay"], 3200000)
        self.assertEqual(
            (r["actual"], r["overtime"], m["slip"]["gross"]), (2400, 0, 8600000)
        )

    def test_close_uses_cutoff_only_for_average_on_departure(self):
        from test_benefits import request

        b = request({"average": {"id": "A", "date": 20260604}})
        b.update(hired=202606, history=[], salary=35200000)
        q = dict(mode="close", period=june(), benefits=b, advances=[])
        r = compute(q)
        self.assertIn("events", r)
        e = r["events"][0]
        self.assertEqual(
            (e["average"]["source"], e["average"]["rate"], e["gross"]),
            ("beforeTrip", 1800000, 0),
        )
        self.assertEqual(r["settlements"][0]["slip"]["gross"], 8600000)
        b["events"][0]["average"]["date"] = 20260605
        self.assertEqual(compute(q), {"error": "tripAverageReview"})

    def test_night_cutoff_before_change_in_law_and_after_break(self):
        p = first_trip(20260607, 20260608, basis="hour")
        p.update(
            schedule="roster", shifts=[shift(20260607, 1320, 1890, [[1425, 1455]])]
        )
        prior = dict(
            document="N",
            gross=525000,
            regularExtra=0,
            excluded=0,
            byDate=[[20260607, 105]],
        )
        p["firstTrip"].update(start=20260608, plan=[[20260608, 435]], before=prior)
        for ends, gross, rate in [([], 525000, 300000), ([20260607], 700000, 400000)]:
            if ends:
                p["periodEnds"] = ends
            prior["gross"] = gross
            r = compute(p)
            self.assertIn("months", r)
            t = r["months"][0]["trip"]
            self.assertEqual(
                (t["minutes"], t["before"]["minutes"], t["before"]["average"]["rate"]),
                (435, 105, rate),
            )

    def test_unposted_preliminary_average_cannot_be_paid_or_taxed(self):
        from test_benefits import request
        from test_taxes import ledger, row

        p = june()
        del p["firstTrip"]["before"]["gross"]
        b = request({"average": {"id": "A", "date": 20260604}})
        b.update(hired=202606, history=[], salary=35200000)
        r = compute(dict(mode="close", period=p, benefits=b, advances=[]))
        self.assertIn("time", r)
        self.assertIn("tripAccrualReview", r["time"]["warnings"])
        self.assertEqual(r["settlements"], [])
        self.assertEqual(r["events"][0]["average"]["rate"], 1800000)
        self.assertEqual(r["previews"][0]["slip"]["gross"], 8600000)
        m = row(202606, basic=False, employmentChange=True)
        del m["gross"]
        self.assertEqual(compute(ledger(m, source=p)), {"error": "sourceReview"})

    def test_proven_weekend_before_first_workday_distinct_from_missing_work(self):
        p = first_trip(20260606, 20260608)
        p["firstTrip"].update(
            start=20260608,
            before=dict(
                document="WE",
                gross=0,
                regularExtra=0,
                excluded=0,
                byDate=[[20260606, 0], [20260607, 0]],
            ),
        )
        r = compute(p)
        self.assertIn("months", r)
        self.assertEqual(
            r["months"][0]["trip"]["before"]["average"]["source"], "salary"
        )
        p = june()
        p["shifts"].pop()
        p["firstTrip"]["before"]["byDate"][-1][1] = 0
        p["firstTrip"]["before"]["gross"] = 3800000
        self.assertEqual(compute(p), {"error": "tripBasisMismatch"})

    def test_html_separates_reference_and_exclusions(self):
        from test_report import report
        import json

        p = june()
        p["firstTrip"]["before"].update(document="<A>", excluded=100000, gross=5500000)
        page = report(json.dumps(p)).stdout
        for text in [
            "Командировка в месяце приёма",
            "&lt;A&gt;",
            "54 000 ₸",
            "1 000 ₸",
            "18 000 ₸",
            "32 000 ₸",
            "87 000",
        ]:
            self.assertTrue(text in page, text)
        self.assertNotIn("п. 12", page)
        self.assertNotIn("с первого дня", page)
        self.assertNotIn("<A>", page)

    def test_documented_trip_supplement_is_not_in_prior_average(self):
        p = june()
        p["firstTrip"]["supplements"] = [[202606, 400000]]
        m = compute(p)["months"][0]
        self.assertEqual(m["slip"]["gross"], 9000000)
        self.assertEqual(m["trip"]["supplement"], 400000)
        self.assertEqual(m["trip"]["before"]["average"]["rate"], 1800000)
        for rows in [[[202605, 1]], [[202606, 1], [202606, 2]]]:
            p["firstTrip"]["supplements"] = rows
            self.assertEqual(compute(p), {"error": "tripBasisMismatch"})

    def test_hiring_month_all_years_ordinary_and_short_saturday(self):
        from test_period import calendar

        for year in range(2023, 2028):
            for week in [5, 6]:
                ds = [
                    d
                    for d in calendar(year, week)["days"]
                    if d["date"] // 100 == year * 100 + 6
                ]
                work = [d["date"] for d in ds if d["minutes"]]
                first, start, last = work[0], work[6], work[8]
                p = first_trip(first, last, [first // 100])
                p["week"] = week
                facts = [
                    [d["date"], d["minutes"]] for d in ds if first <= d["date"] < start
                ]
                p["shifts"] = [shift(d, 540, 540 + n, []) for d, n in facts if n]
                p["months"][0]["salary"] = len(work) * 1500000
                p["firstTrip"].update(
                    start=start,
                    before=dict(
                        document="P",
                        regularExtra=600000,
                        excluded=150000,
                        byDate=facts,
                        gross=9750000,
                    ),
                )
                r = compute(p)
                self.assertIn("months", r, (year, week, r.get("error")))
                m = r["months"][0]
                self.assertEqual(m["trip"]["before"]["average"]["rate"], 1600000)
                self.assertEqual(m["slip"]["gross"], 14250000)

    def test_invalid_prior_evidence(self):
        for change in [
            dict(gross=0),
            dict(gross=5400001),
            dict(document=" "),
            dict(byDate=[[20260601, 480]] * 3),
            dict(byDate=[[20260604, 1440]]),
        ]:
            p = june()
            p["firstTrip"]["before"].update(change)
            self.assertEqual(compute(p), {"error": "tripBasisMismatch"})
        p = june()
        p["months"][0]["adjustment"] = 600000
        self.assertEqual(compute(p), {"error": "tripBasisMismatch"})

    def test_year_boundary_prior_added_once(self):
        p = first_trip(20251230, 20260105, [202512, 202601])
        p["shifts"] = [shift(20251230)]
        p["months"][1]["salary"] = 38000000
        p["firstTrip"].update(
            start=20251231,
            before=dict(
                document="P",
                gross=1800000,
                regularExtra=200000,
                excluded=0,
                byDate=[[20251230, 480]],
            ),
        )
        a, b = compute(p)["months"]
        self.assertEqual([a["slip"]["gross"], b["slip"]["gross"]], [3400000, 2000000])
        self.assertIsNone(b["trip"].get("before"))

    def test_hourly_close_and_organization_require_the_same_evidence(self):
        import json
        from test_disputes import summed
        from test_register import invoke, person

        p = june()
        p["firstTrip"]["basis"] = "hour"
        p["shifts"].extend([shift(20260604), shift(20260605)])
        b = summed(202605, {"average": {"id": "A", "date": 20260604}})
        b.update(hired=202606, history=[], salary=35200000)
        r = compute(dict(mode="close", period=p, benefits=b, advances=[]))
        self.assertEqual(r["events"][0]["average"]["rate"], 225000)
        self.assertEqual(r["settlements"][0]["slip"]["gross"], 8600000)

        emp = person("A", 0)
        emp["ledger"]["source"] = p
        m = emp["ledger"]["months"][0]
        del m["gross"]
        m.update(month=202606, employmentChange=True)
        org = dict(organization="KZ", employees=[emp])
        self.assertEqual(json.loads(invoke(org, None).stdout)["status"], "calculated")
        del p["firstTrip"]["before"]["gross"]
        review = json.loads(invoke(org, None).stdout)
        self.assertEqual(review["status"], "review")
        self.assertIn("tripAccrualReview", review["rows"][0]["warnings"])
