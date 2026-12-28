"""Synthetic 2025 payroll cases at the Lean JSON and report boundaries."""

import unittest

from test_p45_p57 import rule


def form(quarter, annual, **changes):
    data = dict(
        year=2025,
        quarter=quarter,
        annual=annual,
        months=[f"2025-{i:02d}" for i in range(quarter * 3 - 2, quarter * 3 + 1)],
        obligations=[],
        events=[],
    )
    return rule("formLedger", **dict(data, **changes))


class Open2025(unittest.TestCase):
    def test_annual_scope_follows_quarter_and_liquidation(self):
        for q, annual in ((1, True), (3, True), (4, False)):
            with self.assertRaisesRegex(ValueError, "invalidQuarter"):
                form(q, annual)
        form(4, True)
        form(2, True, liquidation=20250528)
        for day in (20250229, 20250331, 20250701):
            with self.assertRaisesRegex(ValueError, "incompleteQuarter"):
                form(2, True, liquidation=day)

    def test_liquidation_closes_the_actual_day_even_within_a_month(self):
        o = dict(
            person="A",
            form="200.05",
            period="2024-12",
            opening=True,
            category="1",
            row=dict(ipn=10000, opv=10000, net=80000),
        )
        e = dict(
            source=0,
            kind="payment",
            date=20250528,
            amount=80000,
            paidIncome=100000,
            ipn=10000,
            opv=10000,
        )

        def close(**changes):
            return form(
                2,
                True,
                liquidation=20250528,
                obligations=[o],
                events=[dict(e, **changes)],
            )

        self.assertEqual(close()["persons"][0]["columns"]["S"], 100000)
        for date in (20250529, 20250601):
            with self.assertRaisesRegex(ValueError, "eventScope"):
                close(date=date)
        o["period"] = "2025-06"
        with self.assertRaisesRegex(ValueError, "accrualScope"):
            close()

    def test_children_checked_on_january_first_not_each_payday(self):
        from test_taxes import compute, ledger, row

        children = [
            dict(document=f"C{i}", born=day)
            for i, day in enumerate([20070102, 20120229, 20120229, 20250101])
        ]
        jan = row(202501, family="sole", evidence="claim", familyChildren=children)
        feb = dict(jan, month=202502, family="split")
        r = compute(ledger(jan, feb))
        self.assertIn("months", r)
        self.assertEqual(
            [(m["familyMinors"], m["additional"]) for m in r["months"]],
            [(4, 9240200), (4, 4620100)],
        )
        for index, field, value, error in (
            (3, "born", 20250102, "familyEligibility"),
            (0, "born", 20070101, "familyEligibility"),
            (2, "born", 20130229, "invalidFamilyProof"),
            (2, "document", " C1 ", "invalidFamilyProof"),
        ):
            saved = children[index][field]
            children[index][field] = value
            self.assertEqual(compute(ledger(jan)), {"error": error})
            children[index][field] = saved
        del jan["familyChildren"]
        self.assertIn(
            "familyEligibilityReview", compute(ledger(jan))["months"][0]["warnings"]
        )

    def test_mixed_social_total_is_not_an_independent_input(self):
        from test_tax_decisions import mixed, ledger, compute

        for method, fee, total in (
            ("separate", 900000, 3600000),
            ("shared", 275000, 2975000),
        ):
            terms = mixed(202512, 60000000, 20000000, socialLimit=method)
            m = compute(ledger(terms))["months"][0]
            row = dict(
                m["slip"],
                services=m["services"],
                oppv=m["oppv"],
                person="P",
                department="D",
                contract="C",
                period="2025-12",
                organization="O",
            )

            def accrual():
                return rule(
                    "formAccrual",
                    year=2025,
                    quarter=4,
                    terms=terms,
                    form="200.05",
                    monthly=True,
                    row=row,
                )

            def funds():
                return rule("fundLots", month=202512, row=row, events=[])

            def register():
                return rule("registerTotals", fields=["gross", "so"], rows=[row])

            result = accrual()
            self.assertEqual(result["cells"]["200.00.008"], total)
            self.assertEqual(
                (result["detail"]["Z"], result["services"]["Z"]), (2700000, fee)
            )
            self.assertEqual(register()["totals"]["totalSO"], total)
            self.assertEqual(
                [i["amount"] for i in funds()["entries"] if i["fund"] == "so"], [total]
            )
            row["services"]["totalSO"] += 1
            for check in (accrual, register, funds):
                with self.assertRaisesRegex(ValueError, "serviceSOMismatch"):
                    check()

    def test_budget_savings_cutoff_also_applies_to_monthly_history(self):
        from test_benefits import request, compute, leave, term, sick, row

        bonus = dict(
            id="B",
            kind="monthly",
            first=202510,
            paid=202510,
            amount=1000000,
            category="budgetSavings",
        )
        for day, rate in ((20251102, 1050000), (20251103, 1000000)):
            for event in (leave(day, 4), term(day, 4), sick(day, 4)):
                p = dict(
                    request(event), hired=202510, history=[row(202510)], bonuses=[bonus]
                )
                r = compute(p)
                self.assertIn("events", r)
                self.assertEqual(r["events"][0]["average"]["rate"], rate)
        p["bonuses"].append(dict(bonus, id="regular", category="system"))
        self.assertEqual(compute(p)["events"][0]["average"]["rate"], 1050000)
        bonus["category"] = "typo"
        self.assertEqual(compute(p), {"error": "invalidBonus"})

    def test_family_year_report_distinguishes_prior_and_amended_excess(self):
        import json
        from test_methodology15 import months
        from test_payroll import compute
        from test_report import report

        q = dict(
            mode="deductions",
            months=months(2025, 12, "split"),
            otherParent=dict(
                through=202512,
                document="P",
                originalUsed=56620800,
                amendedUsed=55441200,
            ),
        )
        cap = compute(q)["annualCap"]
        self.assertEqual(
            (cap["originalStatus"], cap["amendedStatus"]), ("exceeded", "withinLimit")
        )
        self.assertEqual((cap["originalExcess"], cap["amendedExcess"]), (2359200, 0))
        q["familyChildren"] = [
            dict(document=f"ref-{i}", born=20100201 + i) for i in range(4)
        ]
        self.assertEqual(compute(q)["familyMinors"], 4)
        page = report(json.dumps(q)).stdout
        self.assertIn("После пересчёта превышения нет", page)
        self.assertNotIn("ref-1", page)
        q["familyChildren"].pop()
        self.assertEqual(compute(q), {"error": "familyEligibility"})

    def test_current_year_cannot_disappear_into_annual_opening(self):
        o = dict(
            person="A",
            form="200.05",
            opening=True,
            category="2",
            row=dict(net=80000, ipn=10000, opv=10000),
        )
        for label in ("2025-01", "2025-09", "2025-10", "2024-13", "2024-00", "2024-9"):
            with (
                self.subTest(period=label),
                self.assertRaisesRegex(ValueError, "accrualScope"),
            ):
                form(4, True, obligations=[dict(o, period=label)])
        result = form(4, True, obligations=[dict(o, period="2024-12")])
        self.assertEqual(result["lines"]["200.01.005"], 100)

    def test_yearly_persons_and_quarterly_opening_have_distinct_windows(self):
        from test_settlement import year_data, result, pay

        data = year_data(2025)
        data["forms"].append(dict(quarter="2025-Q4", confirmed=True))
        data["events"] = [
            pay(period="2025-01", date=20250930),
            pay(id="p2", period="2025-01", date=20251001),
        ]
        first, last = result(data)["forms"]
        self.assertFalse(first["persons"])
        self.assertEqual(last["lines"]["200.01.005"], 224400)
        self.assertEqual(last["lines"]["200.01.006"], 290400)
        self.assertEqual(last["lines"]["200.01.001"], [300000] * 3 + [900000])
        self.assertEqual(last["lines"]["200.00.001"], [13200, 0, 0, 13200])
        annual = last["persons"][0]["columns"]
        self.assertEqual(
            (annual["H"], annual["S"], annual["T"]), (3600000, 300000, 26400)
        )

    def test_unused_family_credit_rolls_forward_only_within_2025(self):
        from test_taxes import compute, ledger, row

        first = row(202501, 10000000, basic=False, evidence="A", family="sole")
        second = row(202502, 20000000, basic=False, evidence="A")
        a, b = compute(ledger(first, second))["months"]
        self.assertEqual(a["credits"]["carry"], 440200)
        self.assertEqual((b["slip"]["taxable"], b["slip"]["ipn"]), (17159800, 1715980))
        dec, jan = compute(
            ledger(dict(first, month=202512), dict(second, month=202601))
        )["months"]
        self.assertEqual(dec["credits"]["carry"], 440200)
        self.assertEqual(jan["additional"], 0)

    def test_unpaid_or_future_service_does_not_generate_cash_cells(self):
        row = dict(
            person="A",
            form="200.05",
            category="2",
            opening=True,
            period="2025-06",
            row=dict(net=80000, opv=10000, ipn=10000),
        )
        event = dict(
            source=0,
            kind="payment",
            date=20250930,
            amount=80000,
            paidIncome=100000,
            ipn=10000,
            opv=10000,
        )
        for change, reason in (
            (dict(amount=0), "invalidAmount"),
            (dict(date=20250531), "eventScope"),
        ):
            with self.assertRaisesRegex(ValueError, reason):
                form(3, False, obligations=[row], events=[dict(event, **change)])

    def test_executive_exception_is_limited_to_annual_bonus(self):
        from test_benefits import request, row, leave, compute

        bonus = dict(
            id="B",
            kind="monthly",
            first=202510,
            paid=202510,
            amount=1000000,
            category="stateExecutive",
        )
        p = dict(
            request(leave(20251104)),
            hired=202510,
            history=[row(202510)],
            bonuses=[bonus],
        )
        self.assertEqual(compute(p).get("error"), "invalidBonus")
        bonus.update(kind="annual", first=202410)
        self.assertEqual(compute(p)["events"][0]["average"]["rate"], 1000000)

    def test_after_night_only_the_missed_working_sunday_is_paid(self):
        from test_disputes import historical, shift, sick, summed, compute

        night = shift(20241231, 1200, 1920, [])
        p = historical(20241231, 20250105, [night], [202412, 202501])
        p["periodEnds"] = [20241231]
        p["months"][1].update(relief=480, reliefDays=[[20250105, 480]])
        b = summed(
            202412,
            sick(
                20250102,
                4,
                missed=[[20250102, 0], [20250103, 0], [20250104, 0], [20250105, 480]],
            ),
        )
        visit = dict(
            id="S", certificate="doc-S", shiftDate=20241231, date=20250101, minute=540
        )
        plan = [dict(night), shift(20250105, 540, 1020, [])]
        r = compute(
            dict(
                mode="close",
                period=p,
                benefits=b,
                advances=[],
                afterNight=dict(visits=[visit], plan=plan),
            )
        )
        self.assertIn("time", r)
        self.assertEqual(
            [(w["actual"], w["night"]) for w in r["time"]["windows"]],
            [(240, 120), (480, 360)],
        )
        visit = r["time"]["afterNight"][0]
        self.assertEqual((visit["worked"], visit["missed"]), (480, 480))
        self.assertEqual([m["benefits"] for m in r["settlements"]], [0, 1600000])

    def test_monthly_sick_cap_changes_at_new_year(self):
        from test_benefits import compute, request, row, sick

        p = dict(
            request(sick(20241231, 6)), hired=202411, history=[row(202411, 13000000, 1)]
        )
        self.assertEqual(
            [line["amount"] for line in compute(p)["events"][0]["lines"]],
            [9230000, 9830000],
        )

    def test_trip_after_one_working_sunday_in_hire_month(self):
        from test_first_trip import first_trip, shift, compute

        for d, mins in ((20250103, 0), (20250105, 480), (20250107, 0), (20250606, 0)):
            self.assertEqual(compute(first_trip(d, d, [d // 100]))["actual"], mins)
        p = first_trip(20250105, 20250108, [202501])
        p["months"][0]["salary"] = 30000000
        p["shifts"] = [shift(20250105)]
        p["firstTrip"].update(
            start=20250106,
            before=dict(
                byDate=[[20250105, 480]],
                regularExtra=100000,
                excluded=0,
                document="PAY",
                gross=1600000,
            ),
        )
        m = compute(p)["months"][0]
        self.assertEqual(m["trip"]["basePay"], 3000000)
        self.assertEqual(m["trip"]["before"]["average"]["rate"], 1600000)
        self.assertEqual(m["slip"]["gross"], 4600000)

    def test_no_2026_scale_on_2025_nonresident_wages(self):
        from test_extended import foreign, compute, ledger

        for ym in (202501, 202506, 202512):
            m = compute(ledger(foreign(ym, 4000000000)))["months"][0]
            self.assertEqual(m["foreignAudit"]["wageTax"], 400000000)
            self.assertNotIn("scale", m)

    def test_preliminary_election_is_separate_from_family_and_can_start_midyear(self):
        from test_taxes import compute, ledger, row

        month = row(202507, 200000000, basic=False, evidence="P", family="sole")
        for amount in (9240200, 110882400, 9240201):
            m = compute(ledger(dict(month, preliminary=amount)))["months"][0]
            self.assertEqual(m["additional"], 9240200 + amount)
            self.assertEqual(
                "preliminaryScheduleReview" in m["warnings"], amount == 9240201
            )
        year = dict(month, preliminary=110882400)
        self.assertEqual(
            compute(ledger(year, dict(month, month=202508, preliminary=1))),
            {"error": "invalidCredits"},
        )
