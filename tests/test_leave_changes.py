"""Contract-specific leave revisions. Public JSON, integer tiyn."""

import unittest
import json
from test_report import report as render_report
from test_payroll import compute, facts
from test_benefits import row, leave, account
from test_concurrent_leave import pair


def raise_on(date=20261221, salary=24000000, reason="raise", **other):
    return dict(
        date=date, fullSalary=salary, reason=reason, document=f"A-{date}", **other
    )


def revised(*changes, basis="day"):
    q = pair()
    b = q["secondary"]["benefits"]
    if basis != "day":
        b.update(basis=basis, history=[row(202611, 10000000, 4800, 4800)])
    b["leaveChange"] = dict(event="L", fullSalary=20000000, changes=list(changes))
    return q


class LeaveChanges(unittest.TestCase):
    def test_only_secondary_raise_from_effective_day(self):
        q = revised(raise_on())
        r = compute(q)
        self.assertIn("jobs", r)
        a, b = [j["event"] for j in r["jobs"]]
        # Dec 14-28. Four working days before Monday 21, six starting on 21.
        self.assertEqual(
            (a["gross"], b["gross"], r["months"][0]["gross"]),
            (10000000, 5600000, 15600000),
        )
        self.assertEqual(
            (b["revision"]["original"], b["revision"]["delta"]), (5000000, 600000)
        )
        self.assertEqual(
            [s["amount"] for s in b["revision"]["segments"]], [2000000, 3600000]
        )

    def test_exclusions_and_lower_salary_do_not_discount_average(self):
        for reason, value in [
            ("transfer", 24000000),
            ("grade", 24000000),
            ("seniority", 24000000),
            ("decrease", 17000000),
        ]:
            with self.subTest(reason=reason):
                r = compute(revised(raise_on(reason=reason, salary=value)))
                self.assertIn("jobs", r)
                self.assertEqual(r["jobs"][1]["event"]["gross"], 5000000)

    def test_hourly_simultaneous_changes_need_a_dated_decision(self):
        q = revised(raise_on(loadBP=2500), basis="hour")
        r = compute(q)
        self.assertIn("previews", r)
        self.assertEqual(r["months"], [])
        self.assertIn("leaveLoadReview", r["warnings"])
        rev = r["jobs"][1]["event"]["revision"]
        self.assertEqual((rev["initial"], rev["effective"]), (5600000, 3800000))
        p = q["secondary"]["benefits"]["leaveChange"]
        p["decision"] = dict(method="effective", document="schedule", expected=3800000)
        r = compute(q)
        self.assertIn("jobs", r)
        b = r["jobs"][1]["event"]
        self.assertEqual(
            (b["gross"], b["lines"][0]["units"], b["revision"]["delta"]),
            (3800000, 1680, -1200000),
        )
        self.assertEqual(r["months"][0]["gross"], 13800000)
        p["decision"]["expected"] += 1
        self.assertEqual(compute(q), {"error": "staleLeaveDecision"})

    def test_summed_balance_splits_calendar_days_excluding_holiday(self):
        q = revised(raise_on(loadBP=2500), basis="summed")
        q["secondary"]["benefits"]["leaveChange"]["decision"] = dict(
            method="effective", document="time", expected=3778470
        )
        r = compute(q)
        self.assertIn("jobs", r)
        e = r["jobs"][1]["event"]
        # 6 calendar days before, 8 after, 1,976 h / 353 days, 1,250 KZT/hour.
        self.assertEqual(e["gross"], 3778470)
        self.assertEqual(
            (e["revision"]["initial"], e["revision"]["original"]), (5457790, 4898017)
        )
        self.assertEqual(e["roundedHoursGross"], 3780000)

    def test_2023_actual_roster_not_scaled_again_and_balance_is_revised(self):
        q = facts("roster-2023")
        q.update(
            loadBP=5000,
            leaveChange=dict(
                event="L",
                fullSalary=44000000,
                changes=[raise_on(20230208, 52800000, loadBP=2500)],
                decision=dict(method="effective", document="roster", expected=16720000),
            ),
        )
        r = compute(q)
        self.assertIn("events", r)
        e = r["events"][0]
        self.assertEqual((e["gross"], e["comparison"]["roster"]), (16720000, 16720000))
        self.assertEqual(e["comparison"]["balance"], 6261818)
        self.assertEqual(e["revision"]["delta"], 1320000)
        self.assertEqual(
            [s["amount"] for s in e["revision"]["segments"]], [8800000, 7920000]
        )
        q["historical"]["method"] = "balance"
        q["leaveChange"]["decision"]["expected"] = 6261818
        e = compute(q)["events"][0]
        self.assertEqual((e["gross"], e["comparison"]["roster"]), (6261818, 16720000))

    def test_restoring_original_salary_is_not_an_automatic_raise(self):
        q = revised(
            raise_on(20261217, 18000000, "decrease"), raise_on(20261221, 20000000)
        )
        r = compute(q)
        self.assertIn("leaveSalaryReview", r["warnings"])
        self.assertEqual(r["months"], [])
        self.assertEqual(r["jobs"][1]["event"]["gross"], 5000000)
        plan = q["secondary"]["benefits"]["leaveChange"]
        plan["decision"] = dict(
            method="initial", document="comparison", expected=5000000
        )
        self.assertEqual(compute(q)["months"][0]["gross"], 15000000)
        plan["changes"][1]["fullSalary"] = 24000000
        self.assertEqual(compute(q), {"error": "staleLeaveDecision"})
        plan["decision"]["expected"] = 5600000
        self.assertEqual(compute(q)["jobs"][1]["event"]["gross"], 5600000)

    def test_two_changes_over_new_year_round_once(self):
        b = revised(raise_on(20270101), raise_on(20270106, 30000000))["secondary"][
            "benefits"
        ]
        b.update(events=[leave(20261228, 12)], history=[row(202611, 10000010)])
        e = compute(b)["events"][0]
        v = e["revision"]
        self.assertEqual(
            (e["last"], e["gross"], v["original"], v["delta"]),
            (20270110, 4100004, 3500004, 600000),
        )
        self.assertEqual([m["amount"] for m in v["months"]], [2000002, 2100002])
        self.assertEqual(
            [s["amount"] for s in v["segments"]], [2000002, 600001, 1500001]
        )

    def test_subsequent_events_cannot_use_obsolete_terms(self):
        b = revised(raise_on())["secondary"]["benefits"]
        b["events"].append({"average": dict(id="next", date=20261229)})
        self.assertEqual(compute(b), {"error": "leaveChangeScope"})

    def test_two_independent_raises_and_external_proof(self):
        q = revised(raise_on())
        q["main"]["benefits"]["leaveChange"] = dict(
            event="L", fullSalary=22000000, changes=[raise_on(20261228, 24200000)]
        )
        self.assertEqual(compute(q)["months"][0]["gross"], 15700000)
        q["main"] = dict(
            contract="EXT",
            employer="B",
            order=dict(start=20261214, days=16, document="other"),
        )
        self.assertEqual(compute(q)["months"][0]["gross"], 5600000)

    def test_report_distinguishes_proposals_and_escapes_evidence(self):
        def page(q):
            r = render_report(json.dumps(q))
            self.assertEqual(r.returncode, 0, r.stderr)
            return r.stdout

        q = revised(dict(date=20261221, loadBP=2500, document="<doc>"), basis="hour")
        b = q["secondary"]["benefits"]
        for data in [q, b]:
            report = page(data)
            for part in [
                "Перерасчёт отпуска",
                "&lt;doc&gt;",
                "21.12.2026",
                "50 000",
                "35 000",
                "изменение доли",
                "Предварительн",
            ]:
                self.assertIn(part, report)
            self.assertNotIn("<doc>", report)
        b["leaveChange"]["decision"] = dict(
            method="effective", document="<signed>", expected=3500000
        )
        report = page(q)
        self.assertIn("−15 000", report)
        self.assertIn("&lt;signed&gt;", report)
        self.assertNotIn("Предварительн", report)

    def test_all_balances_and_separate_historical_gate(self):
        for year, expected in enumerate(
            [3773864, 3809065, 3773864, 3778470, 3789205], 2023
        ):
            with self.subTest(year=year):
                b = revised(raise_on(year * 10000 + 207, loadBP=2500), basis="summed")[
                    "secondary"
                ]["benefits"]
                m = year * 100 + 1
                b.update(
                    hired=m,
                    events=[leave(year * 10000 + 201, 14)],
                    history=[row(m, 10000000, 4800, 4800)],
                )
                b["leaveChange"]["decision"] = dict(
                    method="effective", document="job", expected=expected
                )
                r = compute(b)
                self.assertIn("events", r)
                self.assertEqual(r["events"][0]["gross"], expected)
                self.assertEqual(
                    "historicalBenefitReview" in r.get("warnings", []), year == 2023
                )

    def test_unconfirmed_load_never_posts_to_tax_ledger(self):
        from test_taxes import ledger, row as tax_month

        b = revised(dict(date=20261221, document="change", loadBP=7500), basis="hour")[
            "secondary"
        ]["benefits"]
        b["account"] = account()
        r = compute(b)
        self.assertEqual(r["settlements"], [])
        self.assertEqual(r["previews"][0]["slip"]["gross"], 35000000)
        m = tax_month(202612)
        del m["gross"]
        data = ledger(m, source=b)
        self.assertEqual(compute(data), {"error": "sourceReview"})
        b["leaveChange"]["decision"] = dict(
            method="effective", document="review", expected=6500000
        )
        self.assertEqual(compute(data)["months"][0]["slip"]["gross"], 36500000)
        b["leaveChange"]["decision"].update(method="initial", expected=5000000)
        self.assertEqual(compute(data)["months"][0]["slip"]["gross"], 35000000)

    def test_first_last_holiday_weekend_and_prior_raise(self):
        for day, expected in [
            (14, 6000000),
            (16, 5800000),
            (19, 5600000),
            (28, 5100000),
        ]:
            b = revised(raise_on(20261200 + day))["secondary"]["benefits"]
            b.update(
                indexSalary=10000000,
                history=[dict(row(202611, 8000000), salary=8000000)],
            )
            self.assertEqual(compute(b)["events"][0]["gross"], expected)
        b["indexSalary"] = 12000000
        self.assertEqual(compute(b), {"error": "leaveSalaryMismatch"})

    def test_bad_amendments_rejected(self):
        for changes, err in [
            ([], "invalidLeaveChange"),
            ([raise_on(20261213)], "invalidLeaveChange"),
            ([raise_on(20261229)], "invalidLeaveChange"),
            ([raise_on(), raise_on()], "invalidLeaveChange"),
            ([raise_on(), raise_on(20261220, 26000000)], "invalidLeaveChange"),
            ([dict(raise_on(), document=" ")], "invalidLeaveChange"),
            ([raise_on(reason="other")], "invalidSalaryChange"),
            ([raise_on(salary=15000000)], "invalidSalaryChange"),
            ([raise_on(loadBP=0)], "invalidLoad"),
            ([raise_on(loadBP=10001)], "invalidLoad"),
            ([raise_on(loadBP=5000)], "invalidLoad"),
        ]:
            with self.subTest(changes=changes):
                self.assertEqual(compute(revised(*changes)), {"error": err})
        b = revised(raise_on())["secondary"]["benefits"]
        b["leaveChange"]["event"] = "missing"
        self.assertEqual(compute(b), {"error": "invalidLeaveChange"})
        b["events"] *= 2
        self.assertEqual(compute(b), {"error": "duplicateEvent"})

    def test_balance_at_start_and_share_only_after_new_year(self):
        b = revised(
            dict(date=20270101, loadBP=2500, document="change"), basis="summed"
        )["secondary"]["benefits"]
        b["events"] = [leave(20261228, 12)]
        r = compute(b)
        v = r["events"][0]["revision"]
        # 4 December days at half load and 8 in January at quarter load.
        self.assertEqual(v["effective"], round(125000 * 1976 * 4 / 353))
        self.assertEqual(v["initial"], v["original"])
        self.assertEqual(v["segments"][1]["index"], [1, 1])

    def test_change_excludes_overlapping_sick_leave_until_rescheduled(self):
        from test_benefits import sick

        b = revised(raise_on())["secondary"]["benefits"]
        b["events"].insert(0, sick(20261213, 10))
        self.assertEqual(compute(b), {"error": "leaveChangeScope"})
