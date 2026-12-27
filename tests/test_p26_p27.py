"""Effective personnel terms and incentives, through public JSON and reports. Tiyn."""

import json
import unittest
from copy import deepcopy

from test_payroll import compute
from test_benefits import request, leave
from test_report import report
from test_register import person, invoke


def hire(date=20230201, **kw):
    return dict(
        dict(
            date=date,
            document="H",
            reason="hire",
            position="engineer",
            department="A",
            week=5,
            hours=40,
            loadBP=10000,
            salary=20000000,
        ),
        **kw,
    )


def career(*changes, through=202302):
    return dict(
        mode="career",
        contract="CA",
        through=through,
        confirmed=True,
        changes=list(changes) or [hire()],
        absences=[],
        awards=[],
    )


def transfer():
    return career(
        hire(),
        hire(
            20230215,
            document="T",
            reason="transfer",
            position="lead",
            evidence="ADD",
            department="B",
            week=6,
            salary=24000000,
            loadBP=5000,
        ),
    )


class Personnel(unittest.TestCase):
    def test_midmonth_transfer_applies_new_schedule_and_load_on_effective_date(self):
        q = transfer()
        q["absences"] = [20230225]
        r = compute(q)
        self.assertIn("months", r)
        m = r["months"][0]
        # 10/20 of 200,000 plus 11/24 of 120,000.
        self.assertEqual(m["gross"], 15500000)
        self.assertEqual(
            [
                (x["start"], x["stop"], x["department"], x["gross"])
                for x in m["contracts"]
            ],
            [(20230201, 20230214, "A", 10000000), (20230215, 20230228, "B", 5500000)],
        )
        self.assertEqual((m["worked"], m["norm"]), (21, 22))
        self.assertEqual(m["terms"][1]["position"], "lead")

    def test_terms_reject_ambiguous_or_undocumented_changes(self):
        for fields, error in [
            ({"date": 20230201}, "careerOrder"),
            ({"date": 20230301}, "careerOrder"),
            ({"document": "H"}, "careerDocument"),
            ({"evidence": " "}, "careerDocument"),
            ({"reason": "raise"}, "careerReason"),
            ({"reason": "hire"}, "careerReason"),
            ({"hours": 32}, "invalidSchedule"),
            ({"loadBP": 10001}, "invalidLoad"),
        ]:
            q = transfer()
            q["changes"][1].update(fields)
            self.assertEqual(compute(q).get("error"), error, fields)
        q = career()
        q["absences"] = [20230211, 20230211]
        self.assertEqual(compute(q), {"error": "invalidAbsence"})

    def test_two_contracts_payroll_and_register_share_one_tax_base(self):
        emp = person("A", 0)
        m = emp["ledger"]["months"][0]
        del m["gross"]
        m.update(month=202302, employmentChange=True)
        side = career(hire(salary=10000000, loadBP=5000, department="C"))
        side["contract"] = "CB"
        emp["ledger"]["careers"] = [transfer(), side]
        reg = json.loads(invoke(dict(organization="KZ", employees=[emp])).stdout)
        self.assertIn("rows", reg)
        r = reg["rows"][0]
        self.assertEqual((r["gross"], r["opv"], r["ipn"]), (21000000, 2100000, 1848000))
        self.assertEqual(
            [reg["byDepartment"][k]["gross"] for k in "ABC"],
            [10000000, 6000000, 5000000],
        )
        self.assertEqual(r["staff"][0]["terms"][1]["document"], "T")
        m["gross"] = 1
        self.assertEqual(compute(emp["ledger"]), {"error": "careerSourceConflict"})

    def test_bonus_enters_only_month_and_department_of_accrual(self):
        c = transfer()
        c["awards"] = [
            award("monthly", 202302, 20230214, 6000000),
            award("once", 202302, 20230228, 5000000),
        ]
        r = compute(c)
        self.assertIn("months", r)
        m = r["months"][0]
        self.assertEqual([p["gross"] for p in m["contracts"]], [16000000, 11000000])
        self.assertEqual((m["wages"], m["gross"]), (16000000, 27000000))
        emp = person("A", 0)
        ledger = emp["ledger"]
        ledger["careers"] = [c]
        ledger["months"][0].update(month=202302, employmentChange=True)
        del ledger["months"][0]["gross"]
        slip = compute(ledger)["months"][0]
        self.assertEqual(slip["slip"]["gross"], 27000000)
        self.assertIn("basicShareReview", slip["warnings"])


def award(kind, first, accrued, amount, **kw):
    return dict(
        dict(
            id=kind,
            document="D-" + kind,
            kind=kind,
            first=first,
            accrued=accrued,
            category="system",
            amount=amount,
        ),
        **kw,
    )


class Awards(unittest.TestCase):
    def test_invalid_or_duplicate_awards_are_blocked(self):
        a = award("monthly", 202302, 20230222, 100000)
        for items in [[a, a], [a, dict(a, id="another", document="D2")]] + [
            [dict(a, **kw)]
            for kw in (
                dict(first=202303),
                dict(kind="bad"),
                dict(kind="quarter"),
                dict(amount=0),
                dict(document=" "),
                dict(id=""),
                dict(accrued=20230229),
                dict(paid=20230221),
                dict(category="stateExecutive"),
            )
        ]:
            self.assertEqual(
                compute(dict(career(), awards=items)), {"error": "invalidAward"}, items
            )

    def test_published_quarter_half_example_in_rolling_window(self):
        q = sample()
        r = compute(q)
        self.assertIn("events", r)
        e = r["events"][0]
        a = e["average"]
        # Q1 2/3 of 30k, Q2 45k, H2 120k. Jan before window, once excluded.
        self.assertEqual(
            a["numerator"] * e["career"]["worked"],
            a["denominator"] * (12 * 20000000 + 18500000),
        )
        self.assertEqual(e["career"]["excluded"], [["once", "once"]])


def benefit(c, date, **kw):
    t = next(t for t in reversed(c["changes"]) if t["date"] <= date)
    q = request({"average": dict(id="A", date=date)})
    q.update(
        hired=c["changes"][0]["date"] // 100,
        history=[],
        career=c,
        salary=(t["salary"] * t["loadBP"] + 5000) // 10000,
        week=t["week"],
        hours=t["hours"],
    )
    if t["loadBP"] != 10000:
        q["loadBP"] = t["loadBP"]
    return dict(q, **kw)


def sample():
    c = career(hire(20230101), through=202402)
    c["awards"] = [
        award("quarter", 202301, 20230331, 3000000),
        award("quarter", 202304, 20230630, 4500000, id="Q2", document="D2"),
        award("half", 202307, 20231231, 12000000),
        award("once", 202312, 20231231, 500000),
    ]
    return benefit(c, 20240205)


class Average(unittest.TestCase):
    def test_actual_payment_controls_annual_even_in_event_month(self):
        c = career(hire(20241201), through=202512)
        a = award("annual", 202401, 20250120, 12000000)
        for attrs, amount in [
            ({}, 0),
            ({"paid": 20251205}, 12000000),
            ({"paid": 20251215}, 0),
            ({"paid": 20250301}, 3000000),
            ({"paid": 20251205, "category": "stateExecutive"}, 0),
        ]:
            c["awards"] = [dict(a, **attrs)]
            r = compute(benefit(c, 20251214))
            self.assertIn("events", r)
            e = r["events"][0]
            av = e["average"]
            self.assertEqual(
                av["numerator"] * e["career"]["worked"],
                av["denominator"] * (240000000 + amount),
                attrs,
            )
        c["awards"] = [dict(a, paid=20251214)]
        self.assertEqual(compute(benefit(c, 20251214)), {"error": "awardPaymentOrder"})

    def test_budget_savings_boundary_uses_event_edition(self):
        c = career(hire(20251001), through=202511)
        c["awards"] = [
            award("monthly", 202510, 20251030, 1000000, category="budgetSavings")
        ]
        for day, excluded in [
            (2, []),
            (3, [["monthly", "budgetSavings"]]),
            (4, [["monthly", "budgetSavings"]]),
        ]:
            e = compute(benefit(c, 20251100 + day))["events"][0]
            self.assertEqual(e["career"]["excluded"], excluded)

    def test_only_real_raise_scales_month_and_prorated_bonus(self):
        for reason in ("raise", "transfer", "seniority", "grade", "load"):
            t = hire(
                20230310, reason=reason, salary=24000000, document="X", evidence="add"
            )
            if reason == "transfer":
                t.update(position="manager")
            if reason == "load":
                t.update(loadBP=5000, salary=20000000)
            c = career(hire(), t, through=202303)
            c["awards"] = [award("monthly", 202302, 20230228, 2000000)]
            c["absences"] = [20230201]
            q = benefit(c, 20230313, events=[leave(20230313, 1)])
            r = compute(q)
            self.assertIn("events", r)
            event = r["events"][0]
            self.assertEqual(
                event["gross"], 1320000 if reason == "raise" else 1100000, reason
            )
            self.assertEqual(
                event["career"]["factors"],
                [[202302, 6, 5] if reason == "raise" else [202302, 1, 1]],
            )

    def test_raises_compound_but_rebase_after_transfer_needs_evidence(self):
        t = hire(
            20230301, reason="raise", salary=24000000, document="R", evidence="add"
        )
        t2 = dict(t, date=20230401, document="R2", salary=30000000)
        c = career(hire(), t, t2, through=202304)
        e = compute(benefit(c, 20230410))["events"][0]
        self.assertEqual(e["career"]["factors"], [[202302, 3, 2], [202303, 5, 4]])
        t.update(reason="transfer", position="new")
        t2.update(position="new")
        self.assertEqual(compute(benefit(c, 20230410)), {"error": "careerRebaseReview"})
        c.update(comparability="approved by segment")
        e = compute(benefit(c, 20230410))["events"][0]
        self.assertEqual(e["career"]["factors"], [[202302, 1, 1], [202303, 5, 4]])

    def test_half_time_preserves_hourly_rate_across_years(self):
        for y in range(2023, 2028):
            c = career(hire(y * 10000 + 201, loadBP=5000), through=y * 100 + 3)
            for basis in ["hour", "summed"]:
                r = compute(benefit(c, y * 10000 + 305, basis=basis))
                self.assertIn("events", r)
                e = r["events"][0]
                days = {2023: 20, 2024: 21, 2025: 20, 2026: 20, 2027: 20}[y]
                self.assertEqual(e["career"]["worked"], days * 240)
                self.assertEqual(
                    e["average"]["rate"], (10000000 + days * 2) // (days * 4)
                )

    def test_mixed_contract_sources_and_leave_amendments(self):
        c = career(
            hire(),
            hire(
                20230314,
                reason="raise",
                document="R",
                salary=24000000,
                evidence="agreement",
            ),
            through=202303,
        )
        b = benefit(c, 20230313, events=[leave(20230313, 2)])
        self.assertEqual(compute(b), {"error": "careerLeaveAmendment"})
        b["leaveChange"] = dict(
            event="L",
            fullSalary=20000000,
            changes=[
                dict(date=20230314, document="R", fullSalary=24000000, reason="raise")
            ],
        )
        r = compute(b)
        self.assertEqual(r["events"][0]["gross"], 2200000)
        job = dict(employer="A", contract="CB", benefits=b)
        self.assertEqual(
            compute(dict(mode="singleLeave", job=job)), {"error": "careerContract"}
        )
        self.assertEqual(
            compute(dict(b, indexSalary=24000000)), {"error": "careerSourceConflict"}
        )


def employment(months=(202302,)):
    from test_settlement import sample

    q = sample(months)
    ledger = q["register"]["employees"][0]["ledger"]
    for m in ledger["months"]:
        del m["gross"]
        m["employmentChange"] = m["month"] == 202302
    ledger.update(careers=[career(through=months[-1])])
    return q, ledger


class Safeguards(unittest.TestCase):
    def test_duplicate_award_and_truncated_second_contract(self):
        _, ledger = employment((202302, 202303))
        a = award("monthly", 202302, 20230222, 500000)
        ledger["careers"][0]["awards"] = [a]
        second = deepcopy(ledger["careers"][0])
        second.update(contract="CB")
        ledger["careers"].append(second)
        self.assertEqual(compute(ledger), {"error": "duplicateCareerAward"})
        second.update(awards=[], through=202302)
        self.assertEqual(compute(ledger), {"error": "missingCareerMonth"})

    def test_pure_schedule_cannot_mask_load_change(self):
        q = career(
            hire(),
            hire(20230215, document="S", evidence="add", week=6, reason="schedule"),
        )
        self.assertEqual(
            [p["gross"] for p in compute(q)["months"][0]["contracts"]],
            [10000000, 10000000],
        )
        q["changes"][1]["loadBP"] = 5000
        self.assertEqual(compute(q), {"error": "careerReason"})

    def test_existing_employee_opening_prior_payroll_is_mandatory_for_early_2023(self):
        from test_benefits import row

        c = career(hire(20230101, reason="opening"), through=202301)
        prior = [row(202200 + m) for m in range(1, 13)]
        b = benefit(c, 20230116, hired=202001, history=prior)
        r = compute(b)
        self.assertIn("events", r)
        self.assertEqual(r["events"][0]["average"]["rate"], 1000000)
        self.assertEqual(
            compute(dict(b, history=prior[:-1])), {"error": "missingHistory"}
        )
        self.assertEqual(
            compute(dict(b, history=prior + [row(202301)])),
            {"error": "careerSourceConflict"},
        )

    def test_journal_append_and_late_raise_do_not_rewrite_closed_snapshot(self):
        from test_p24_p25 import Journal

        j = Journal()
        j.setUp()
        self.addCleanup(j.doCleanups)
        q, ledger = employment()
        q["asOf"] = 20230228
        self.assertEqual(j.call("post", "P", 0, data=q).get("revision"), 1)
        frozen = j.call("close", "C", 1, period="2023-02")
        self.assertEqual(frozen.get("closedThrough"), "2023-02")
        amended = deepcopy(ledger)
        amended["careers"][0]["changes"].append(
            hire(
                20230215,
                reason="raise",
                salary=22000000,
                document="R",
                evidence="order",
            )
        )
        amended["careers"][0]["awards"] = [award("monthly", 202302, 20230228, 1000000)]
        q.update(
            asOf=20230331,
            corrections=[
                dict(
                    person="A", id="F", reason="omitted", date=20230305, ledger=amended
                )
            ],
        )
        ledger["months"].append(
            dict(ledger["months"][0], month=202303, employmentChange=False)
        )
        c = ledger["careers"][0]
        c.update(
            through=202303,
            awards=[
                award("monthly", 202303, 20230322, 3000000, id="M2", document="M2")
            ],
        )
        r = j.call("post", "U", 2, data=q)
        self.assertIn("accounts", r)
        self.assertEqual([a["gross"] for a in r["accounts"]], [22000000, 25000000])
        self.assertEqual(r["versions"][0]["changes"][0]["delta"]["gross"], 2000000)
        self.assertEqual(j.call("post", "U", 2, data=q), r)
        self.assertEqual(j.call(revision=2), frozen)
        c["changes"][0]["salary"] = 23000000
        self.assertEqual(j.call("post", "V", 3, data=q), {"error": "journalHistory"})

    def test_fractional_minutes_and_three_segment_rounding(self):
        from fractions import Fraction

        salaries = [20000001, 24000001, 30000001]
        c = career(
            hire(salary=salaries[0]),
            hire(
                20230208,
                salary=salaries[1],
                document="RA",
                reason="raise",
                evidence="add1",
            ),
            hire(
                20230217,
                salary=salaries[2],
                document="RB",
                reason="raise",
                evidence="add2",
            ),
        )
        m = compute(c)["months"][0]
        exact = [Fraction(s * n, 20) for s, n in zip(salaries, [5, 7, 8])]
        self.assertEqual(sum(exact), m["gross"])
        self.assertEqual(
            [p["gross"] for p in m["contracts"]], [5000000, 8400001, 12000000]
        )
        c = career(hire(loadBP=3333), through=202303)
        a = compute(benefit(c, 20230303, basis="hour"))["events"][0]["average"]
        self.assertEqual(
            Fraction(a["numerator"], a["denominator"]), Fraction(20000000, 20 * 480)
        )

    def test_html_shows_effective_orders_and_basis(self):
        c = transfer()
        c["changes"][1]["document"] = "<order>"
        c["awards"] = [award("monthly", 202302, 20230228, 500000)]
        p = report(json.dumps(c))
        self.assertEqual(p.returncode, 0, p.stderr)
        for word in (
            "15.02.2023",
            "&lt;order&gt;",
            "lead",
            "D-monthly",
            "165 000",
            "50%",
        ):
            self.assertIn(word, p.stdout)
        self.assertNotIn("<order>", p.stdout)
        html = report(json.dumps(sample())).stdout
        for word in ("Коэффициенты", "2023-02", "D2", "Разовое поощрение"):
            self.assertIn(word, html)

    def test_hiring_flag_and_earliest_employment(self):
        _, ledger = employment()
        ledger["months"][0]["employmentChange"] = False
        self.assertEqual(compute(ledger), {"error": "careerEmploymentChange"})
        ledger["months"][0]["employmentChange"] = True
        ledger["careers"][0]["changes"][0].update(reason="opening", date=20230101)
        self.assertEqual(compute(ledger), {"error": "careerEmploymentChange"})

    def test_future_order_cannot_hide_behind_early_prior_correction(self):
        from test_settlement import invoke as settlement

        q, ledger = employment((202302, 202303, 202304))
        replacement = deepcopy(ledger)
        c = replacement["careers"][0]
        c["awards"] = [award("monthly", 202302, 20230228, 900000)]
        c["changes"].append(
            hire(
                20230415,
                reason="raise",
                salary=25000000,
                document="R",
                evidence="agreement",
            )
        )
        q["corrections"] = [
            dict(
                person="A", id="F", reason="omitted", date=20230305, ledger=replacement
            )
        ]
        self.assertEqual(
            json.loads(settlement(q).stdout).get("error"), "futureCorrection"
        )

    def test_summer_2026_and_late_quarter_do_not_move_bonus_to_event_month(self):
        c = career(hire(20260101), through=202606)
        c["awards"] = [
            award("quarter", 202601, 20260602, 3000000),
            award("monthly", 202605, 20260531, 500000),
        ]
        for day in (7, 8):
            e = compute(benefit(c, 20260600 + day))["events"][0]
            self.assertEqual(e["career"]["excluded"], [["quarter", "outsideAccrual"]])
            a = e["average"]
            self.assertEqual(
                a["numerator"] * e["career"]["worked"], a["denominator"] * 100500000
            )

    def test_raise_after_midmonth_transfer_is_not_applied_to_mixed_month(self):
        c = transfer()
        c.update(through=202303, comparability="signed")
        c["changes"].append(
            dict(
                c["changes"][1],
                date=20230301,
                document="R",
                reason="raise",
                salary=25000000,
            )
        )
        self.assertEqual(compute(benefit(c, 20230313)), {"error": "careerMixedMonth"})

    def test_five_year_closed_range_and_no_silent_truncation(self):
        c = career(hire(20230101), through=202712)
        months = compute(c)["months"]
        self.assertEqual(
            [m["month"] for m in months],
            [y * 100 + m for y in range(2023, 2028) for m in range(1, 13)],
        )
        self.assertTrue(all(m["gross"] == 20000000 for m in months))
        self.assertEqual(compute(dict(c, through=202801)), {"error": "invalidCareer"})

    def test_fixed_contract_supplement_is_already_prorated_and_can_be_corrected(self):
        from test_settlement import result

        q, ledger = employment()
        c = ledger["careers"][0]
        c.update(through=202303, absences=[20230201])
        extra = award("allowance", 202302, 20230228, 1900000)
        c["awards"] = [extra, award("monthly", 202302, 20230228, 6900000)]
        p = compute(ledger)
        self.assertIn("months", p)
        m = p["months"][0]
        self.assertEqual(m["payMix"]["base"], 20900000)
        self.assertNotIn("basicShareReview", m["warnings"])
        e = compute(benefit(c, 20230313))["events"][0]
        self.assertEqual(e["average"]["rate"], 1445000)
        corrected = deepcopy(ledger)
        corrected["careers"][0]["awards"][0]["amount"] += 100000
        q["corrections"] = [
            dict(
                person="A", id="F", reason="agreement", date=20230305, ledger=corrected
            )
        ]
        self.assertEqual(
            result(q)["versions"][0]["changes"][0]["delta"]["gross"], 100000
        )
