"""End-to-end checks for disputed payroll rules, in tiyn and civil minutes."""
import unittest

from test_payroll import compute
from test_period import shift
from test_history import historical
from test_benefits import request, row, sick, leave, term, account


def summed(previous, *events):
    return dict(request(*events), basis="summed", hired=previous,
                history=[row(previous, 32000000, 9600, 9600)])


class Separation(unittest.TestCase):
    def test_summed_compensation_does_not_need_fictitious_future_roster(self):
        # Three payment days fit in 2027. A hypothetical 24-day vacation would not.
        p = summed(202711, term(20271224, 24))
        r = compute(p)
        self.assertNotIn("error", r)
        e = r["events"][0]
        self.assertEqual((e["last"], e["due"]), (20271224, 20271229))
        self.assertEqual(e["unusedPay"], round(200000 * 1976 * 24 / 352))

    def test_article_54_blocks_reduction_even_when_sick_leave_ends_that_day(self):
        for absence in (sick(20261217, 2), leave(20261217, 2)):
            for reason in ("reduction", "productionDrop", "seasonalReduction"):
                p = request(absence, term(reason=reason))
                self.assertEqual(compute(p), {"error": "protectedTermination"})
        for reason in ("liquidation", "resignation", "expiry"):
            p = request(sick(20261217, 2), term(reason=reason))
            self.assertNotIn("error", compute(p))

    def test_seasonal_liquidation_is_two_weeks_not_one_month(self):
        result = compute(request(term(20261211, 0, "seasonalLiquidation")))
        self.assertEqual(result["events"][0]["severance"], 9000000)

    def test_early_close_before_point_9(self):
        for start, early in ((20230630, True),(20230701, False)):
            p = historical(start, 20230731, [shift(start, 480, 1020, [])], [start // 100])
            p.update(termination=start, close=False)
            r = compute(p)
            self.assertEqual("earlyTerminationReview" in r["warnings"], early)


def crossover():
    # 5 working days, 4 days of confirmed relief. Sundays and Saturdays off.
    p = historical(20260607, 20260613,
                   [shift(20260607, 720, 810, []), shift(20260609, 480, 930, []),
                    shift(20260613, 600, 660, [])], [202606])
    p["months"][0].update(salary=35200000, relief=1920)
    return p


def approval(document="LEGAL-1"):
    return dict(document=document, first=20260607, through=20260613, actual=600, norm=480,
                before=90, after=60, overtime=60, premium=100000)


def closing(p):
    event = {"average": {"id": "A", "date": 20260608}}
    return dict(mode="close", period=p, benefits=summed(202605, event), advances=[])


class Amendment(unittest.TestCase):
    def test_single_norm_three_views_and_approval(self):
        p = crossover()
        r = compute(p)
        self.assertEqual((r["actual"], r["norm"], r["overtime"]), (600, 480, 60))
        t = r["transition"]
        self.assertEqual([t[k] for k in ("before", "after", "old", "byDate", "atClose")],
                         [90, 60, 120, 60, 0])
        self.assertEqual(t["premiumDifference"], 100000)
        self.assertIn("overtimeTransitionReview", r["warnings"])
        self.assertEqual(compute(closing(p)), {"error": "overtimeTransitionReview"})
        p["overtimeApproval"] = approval("   ")
        self.assertEqual(compute(p), {"error": "invalidTransitionApproval"})
        p["overtimeApproval"] = approval("LEGAL-1")
        final = compute(closing(p))
        self.assertEqual(final["time"]["transition"]["approval"], "LEGAL-1")
        self.assertNotIn("overtimeTransitionReview", final["time"]["warnings"])
        self.assertEqual(final["time"]["months"][0]["overtimePremium"], 100000)

    def test_midnight_and_termination_use_effective_end(self):
        p = historical(20260607, 20260630, [shift(20260607, 1200, 1920, [])], [202606])
        p.update(termination=20260608, close=False)
        r = compute(p)
        self.assertEqual((r["transition"]["before"], r["transition"]["after"]), (240, 0))
        self.assertEqual((r["overtime"], r["transition"]["atClose"]), (240, 0))
        p.update(termination=20260607, shifts=[shift(20260607, 1200, 1440, [])])
        r = compute(p)
        self.assertEqual(r["overtime"], 240)
        self.assertIsNone(r.get("transition"))
        p["overtimeApproval"] = approval("STALE")
        self.assertEqual(compute(p), {"error": "invalidTransitionApproval"})

    def test_no_difference_and_open_period(self):
        p = crossover()
        p["shifts"] = p["shifts"][1:2]
        r = compute(p)
        self.assertNotIn("overtimeTransitionReview", r["warnings"])
        self.assertEqual(r["transition"]["premiumDifference"], 0)
        p["close"] = False
        r = compute(p)
        self.assertIsNone(r["overtime"])
        self.assertIsNone(r.get("transition"))

    def test_direct_resubmission_with_changed_shift_or_salary(self):
        for field in ("stop", "salary"):
            p = crossover()
            p["overtimeApproval"] = approval()
            if field == "stop":
                p["shifts"][0]["stop"] += 1
            else:
                p["months"][0]["salary"] += 1000000
            self.assertEqual(compute(p), {"error":"invalidTransitionApproval"})

    def test_shift_correction_does_not_inherit_old_approval(self):
        from test_replay import replay
        p = crossover()
        p["overtimeApproval"] = approval("LEGAL-1")
        changed = [dict(p["shifts"][0], stop=820)] + p["shifts"][1:]
        journal = dict(original=p, corrections=[dict(id="R", reason="change", shifts=changed)])
        original, corrected = replay(journal)["versions"]
        self.assertNotIn("overtimeTransitionReview", original["result"]["warnings"])
        self.assertIn("overtimeTransitionReview", corrected["result"]["warnings"])


class IllnessAtExit(unittest.TestCase):
    def test_preview_preserves_the_unsettled_tail(self):
        p = request(sick(20261217, 5), term(reason="expiry"))
        p["splitAtTermination"] = True
        r = compute(p)
        self.assertNotIn("error", r)
        e, exit_event = r["events"]
        self.assertEqual((e["gross"], e["last"]), (2000000, 20261218))
        self.assertEqual(e["pendingDates"], [20261219, 20261220, 20261221])
        self.assertEqual(exit_event["due"], 20261223)
        self.assertEqual(r["settlements"], [])
        self.assertIn("postTerminationReview", r["warnings"])
        p["account"] = account()
        self.assertEqual(compute(p), {"error": "postTerminationReview"})

    def test_injury_act_and_employer_restrictions_still_apply(self):
        s = sick(20261217, 5)
        s["sick"]["injury"] = True
        p = dict(request(s, term()), splitAtTermination=True)
        self.assertEqual(compute(p), {"error": "missingInjuryAct"})
        s["sick"]["act"] = "A"
        p["events"][-1] = term(reason="reduction")
        self.assertEqual(compute(p), {"error": "protectedTermination"})
        p["events"][-1] = term(reason="liquidation")
        e = compute(p)["events"][0]
        self.assertEqual((e["kind"], len(e["pendingDates"])), ("injury", 3))


def leave_2023(method="roster"):
    p = summed(202301, leave(20230201, 14))
    minutes = [[20230201+i, 660 if i%4 in (1,2) else 0] for i in range(14)]
    p["historical"] = dict(method=method, document="HR-23", rosters=[["L", minutes]])
    return p


class HistoricalMethods(unittest.TestCase):
    def test_seven_eleven_hour_shifts_vs_annual_balance(self):
        for method, amount in (("roster", 15400000), ("balance", 15654545)):
            p = leave_2023(method)
            r = compute(p)
            self.assertNotIn("error", r)
            e = r["events"][0]
            self.assertEqual(e["gross"], amount)
            self.assertEqual(e["comparison"], dict(method=method, document="HR-23",
                             minutes=4620, roster=15400000, balance=15654545, difference=-254545))
            self.assertNotIn("historicalBenefitReview", r.get("warnings", []))

    def test_compensation_is_not_work_and_uses_the_same_method(self):
        p = summed(202212, term(20230104, 7))
        days = [[20230105+i, 0 if i in (2,3) else 480] for i in range(7)]
        p["historical"] = dict(method="roster", document="A", rosters=[["T", days]])
        t = historical(20230101, 20230131, [shift(20230104)], [202301])
        t.update(termination=20230104, close=False)
        r = compute(dict(mode="close",period=t,benefits=p,advances=[]))
        self.assertEqual(r["events"][0]["unusedPay"], 8000000)
        self.assertEqual(r["time"]["months"][0]["minutes"], 480)
        self.assertIn("earlyTerminationReview", r["time"]["warnings"])
        self.assertEqual(r["settlements"], [])
        self.assertEqual(r["previews"][0]["benefits"], 8000000)
        t["overtimeApproval"] = dict(document="EARLY",first=20230101,through=20230104,
                                     actual=480,norm=480,before=0,after=0,overtime=0,premium=0)
        r = compute(dict(mode="close",period=t,benefits=p,advances=[]))
        self.assertEqual(r["settlements"][0]["benefits"], 8000000)
        self.assertEqual(r["time"]["approval"], "EARLY")

    def test_incomplete_wrong_or_stale_evidence_fails(self):
        for patch in [dict(method="preferLow"), dict(document=" "), dict(rosters=[]),
                      dict(rosters=[["other",[]]])]:
            p = leave_2023()
            p["historical"].update(patch)
            self.assertEqual(compute(p), {"error":"invalidHistoricalPolicy"})
        for replacement in ([20230202, 300], [20230201,1441], [20230215,480]):
            p = leave_2023()
            p["historical"]["rosters"][0][1][0] = replacement
            self.assertEqual(compute(p), {"error":"invalidRoster"})
        p = leave_2023()
        p["events"] = [leave(20240201,14)]
        self.assertEqual(compute(p), {"error":"invalidHistoricalPolicy"})

    def test_round_once_and_skip_holiday_at_year_boundary(self):
        p = summed(202311, leave(20231231,2))
        p["history"] = [row(202311,100,3,3)]
        p["historical"] = dict(method="roster", document="D",
                               rosters=[["L",[[20231231,1],[20240103,1]]]])
        e = compute(p)["events"][0]
        self.assertEqual([l["amount"] for l in e["lines"]], [33,34])
        self.assertEqual((e["last"], e["gross"]), (20240103,67))


def employer_review():
    p = request(term(20261211, 0, "reduction"))
    p["account"] = account(13000000)
    p["severanceReview"] = dict(id="T", date=20261211, reason="reduction",
                                source="employer", taxTreatment="ordinaryPayroll",
                                amount=17000000, document="FIN-23")
    return p


class Severance(unittest.TestCase):
    def test_confirmed_ordinary_payroll_pools_bases_once(self):
        p = employer_review()
        r = compute(p)
        self.assertNotIn("error", r)
        slip = r["settlements"][0]["slip"]
        self.assertEqual((slip["gross"], slip["net"], slip["sn"]), (30000000,25057500,1584000))
        self.assertEqual(r["events"][0]["taxDocument"], "FIN-23")

    def test_approval_fails_closed_when_facts_change(self):
        for patch in (dict(id="L"),dict(reason="liquidation"),dict(source="budget"),
                      dict(amount=16999999),dict(date=20261212),dict(document=" "),
                      dict(taxTreatment="taxFree")):
            p = employer_review()
            p["severanceReview"].update(patch)
            self.assertEqual(compute(p), {"error":"specialTaxReview"})
        p = employer_review()
        p["events"] = [term(20261211,0,"resignation")]
        self.assertEqual(compute(p), {"error":"specialTaxReview"})

    def test_reason_matrix(self):
        for reason, expected in (("expiry",0),("resignation",0),("reduction",17),
                    ("liquidation",17),("employerBreach",17),("seasonalLiquidation",9),
                    ("seasonalReduction",9),("productionDrop",40)):
            with self.subTest(reason=reason):
                p = request(term(20261211,0,reason))
                self.assertEqual(compute(p)["events"][0]["severance"], expected*1000000)


class ReviewReports(unittest.TestCase):
    def test_report_explains_amounts_and_pending_decisions(self):
        import json
        from test_report import report
        leave_input = leave_2023()
        leave_input["historical"]["document"] = "<HR-23>"
        illness = dict(request(sick(20261217,5),term()),splitAtTermination=True)
        for p, values in [
            (crossover(), ["До 8 июня", "90 мин", "60 мин", "120 мин", "1 000 ₸"]),
            (leave_input, ["154 000", "156 545,45", "−2 545,45", "&lt;HR-23&gt;"]),
            (illness, ["19.12.2026", "21.12.2026", "после прекращения договора"]),
            (employer_review(), ["FIN-23", "170 000", "250 575"]),
        ]:
            result = report(json.dumps(p))
            self.assertEqual(result.returncode, 0, result.stderr)
            for v in values:
                self.assertIn(v, result.stdout)
            self.assertNotIn("<HR-23>", result.stdout)


class HistoricalSickDecision(unittest.TestCase):
    def test_shift_sick_check_requires_matching_certificate_and_minutes(self):
        s = sick(20230201, 2, missed=[[20230201,720],[20230202,600]])
        p = summed(202301, s)
        p["account"] = account(0)
        p["account"]["months"][0]["month"] = 202302
        p["account"]["opening"] = dict(taxable=0,tax=0,basic=0,unused=0)
        r = compute(p)
        self.assertEqual(r["settlements"], [])
        self.assertEqual(r["previews"][0]["benefits"], 4400000)
        p["sickReviews"] = [dict(id="S", certificate="doc-S", start=20230201,
                                last=20230202, minutes=1320, amount=4400000, document="A-23")]
        approved = compute(p)
        self.assertEqual(approved["settlements"][0]["benefits"], 4400000)
        self.assertEqual(approved["events"][0]["sickDocument"], "A-23")
        for key,value in [("certificate","other"),("minutes",1300),("amount",4500000)]:
            changed = dict(p,sickReviews=[dict(p["sickReviews"][0], **{key:value})])
            self.assertEqual(compute(changed), {"error":"invalidSickReview"})

    def test_split_flag_needs_a_real_overlap(self):
        self.assertEqual(compute(dict(request(sick()),splitAtTermination=True)),{"error":"invalidSplit"})
        p = dict(request(sick(), term()),splitAtTermination=True)
        self.assertEqual(compute(p),{"error":"invalidSplit"})
