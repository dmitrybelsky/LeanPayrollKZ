"""Kazakhstan 2026 through Lean JSON and public reports. Money in tiyn."""

import unittest
from test_tax_decisions import mixed, compute, ledger


def facts(day=20260608, **kwargs):
    return dict(
        dict(signedOn=day, jobFunction=False, wage=False, personalSubordination=False),
        **kwargs,
    )


class Open2026(unittest.TestCase):
    def test_employment_reclassification_reaches_debt_funds_and_annual_person(self):
        from test_settlement import year_data, result

        d = year_data(2026)
        d["forms"] = [dict(quarter="2026-Q4", confirmed=True)]
        baseline = result(d)
        d["register"]["employees"][0]["ledger"]["months"][5] = mixed(
            202606, 20000000, 10000000, independent=False, facts=facts(jobFunction=True)
        )
        d["register"]["employees"][0]["ledger"]["months"][5]["basic"] = False
        actual = result(d)
        self.assertEqual(actual["accounts"][5].pop("qualification"), "employment")
        self.assertEqual(actual["accounts"][5].pop("reclassified")["amount"], 10000000)
        self.assertEqual(actual["accounts"], baseline["accounts"])
        self.assertEqual(actual["recognition"], baseline["recognition"])
        self.assertEqual(actual["forms"][0]["persons"], baseline["forms"][0]["persons"])
        self.assertEqual(actual["forms"][0]["lines"], baseline["forms"][0]["lines"])

    def test_standalone_contract_checks_facts_and_act_on_the_same_basis(self):
        from test_taxes import row

        x = row(202606, 10000000, regime="contract", basic=False)
        for day, code in (
            (20260607, "contractReview"),
            (20260608, "employmentRequired"),
        ):
            for flag in ("jobFunction", "personalSubordination", "wage"):
                x["contractFacts"] = facts(day, **{flag: True})
                self.assertEqual(compute(ledger(x)).get("error"), code)
        x["contractFacts"] = facts()
        x["serviceAct"] = dict(signedOn=20260607, document="act")
        self.assertEqual(compute(ledger(x)).get("error"), "invalidServiceAct")
        x["serviceAct"]["signedOn"] = 20260608
        m = compute(ledger(x))["months"][0]
        self.assertEqual(m["qualification"], "independent")
        self.assertNotIn("contractFactsReview", m["warnings"])
        self.assertEqual(
            compute(ledger(dict(x, regime="company"))).get("error"), "contractReview"
        )
        del x["contractFacts"]
        self.assertIn(
            "contractFactsReview", compute(ledger(x))["months"][0]["warnings"]
        )

    def test_new_signed_agreement_controls_review_not_the_original_contract_date(self):
        from test_taxes import row

        f = facts(20260501, renewedOn=20260608, wage=True)
        for m in (
            mixed(202606, facts=f),
            row(202606, regime="contract", contractFacts=f),
        ):
            self.assertEqual(compute(ledger(m)).get("error"), "employmentRequired")
            for renewed in (20260430, 20260631, 20260701):
                f["renewedOn"] = renewed
                self.assertEqual(compute(ledger(m)).get("error"), "invalidSigningDate")
            f.update(renewedOn=20260608, wage=False)
            m["serviceAct"] = dict(signedOn=20260607, document="A")
            self.assertEqual(compute(ledger(m)).get("error"), "invalidServiceAct")
            m["serviceAct"]["signedOn"] = 20260608
            self.assertEqual(
                compute(ledger(m))["months"][0]["qualification"], "independent"
            )
            f["wage"] = True

    def test_partial_payment_keeps_one_wage_and_an_auditable_source(self):
        from test_settlement import year_data, result, pay

        d = year_data(2026)
        d["forms"] = [dict(quarter=f"2026-Q{i}", confirmed=True) for i in (2, 3, 4)]
        d["events"] = [pay(date=20260701, period="2026-06")]
        baseline = result(d)
        m = mixed(
            202606,
            20000000,
            10000000,
            independent=False,
            facts=facts(20260501, renewedOn=20260608, wage=True),
        )
        m["basic"] = False
        d["register"]["employees"][0]["ledger"]["months"][5] = m
        actual = result(d)
        june = actual["accounts"][5]
        self.assertNotIn("services", june)
        self.assertEqual(
            june.get("reclassified"),
            dict(
                signedOn=20260501,
                effectiveSigning=20260608,
                amount=10000000,
                document="separate-scope",
            ),
        )
        self.assertEqual(june["due"], 11880000)
        for a, b in zip(actual["forms"], baseline["forms"], strict=True):
            self.assertEqual(a["persons"], b["persons"])
            self.assertEqual(a["lines"], b["lines"])
        self.assertEqual(
            actual["forms"][1]["lines"]["200.00.001"], [13200, 0, 0, 13200]
        )
        self.assertEqual(actual["forms"][2]["persons"][0]["columns"]["Q"], 150000)

    def test_reclassified_income_uses_wage_controls_across_the_progressive_band(self):
        from test_taxes import row

        def calc(x):
            q = ledger(x, openingSource="May")
            q["opening"].update(taxable=2000000000, tax=200000000)
            return compute(q)

        for options, blocked in (
            (dict(dependants=1, evidence="D"), "contractReview"),
            (
                dict(
                    healthCertificate=dict(previous=1000000, document="H"), matrix=True
                ),
                "invalidCertificate",
            ),
            (dict(targetNet=4000000000), "targetReview"),
            (
                dict(payMix=dict(oneTime=0, base=2000000000, evidence="P")),
                "invalidPayMix",
            ),
        ):
            with self.subTest(options=options):
                wage = row(202606, 4000000000, basic=False, **options)
                ref = calc(wage)
                source = mixed(
                    202606,
                    2000000000,
                    2000000000,
                    independent=False,
                    facts=facts(jobFunction=True),
                )
                source.update(options, basic=False)
                actual = calc(source)
                self.assertNotIn("error", actual)
                self.assertEqual(actual["nextCredits"], ref["nextCredits"])
                m = actual["months"][0]
                for key in ("slip", "topUp", "payMix", "warnings"):
                    self.assertEqual(m.get(key), ref["months"][0].get(key))
                if "healthCertificate" in options:
                    self.assertEqual(m["slip"]["vosms"], 3380000)
                if "payMix" in options:
                    self.assertIn("basicShareReview", m["warnings"])
                source["services"].update(independent=True, facts=facts())
                self.assertEqual(calc(source).get("error"), blocked)

    def test_signed_facts_and_service_act_cannot_post_after_the_cutoff(self):
        from test_settlement import year_data, invoke, result
        import json

        d = year_data(2026, 6)
        m = mixed(202606, 20000000, 10000000, facts=facts(20260501, renewedOn=20260608))
        d["register"]["employees"][0]["ledger"]["months"][5] = m
        d["forms"] = [dict(quarter="2026-Q2", confirmed=True, liquidation=20260608)]
        self.assertEqual(len(result(d)["forms"]), 1)
        m["services"]["facts"]["renewedOn"] = 20260609
        self.assertEqual(json.loads(invoke(d).stdout).get("error"), "futureContract")
        m["services"]["facts"]["renewedOn"] = 20260608
        m["serviceAct"] = dict(document="act", signedOn=20260609)
        self.assertEqual(json.loads(invoke(d).stdout).get("error"), "futureServiceAct")
        del m["serviceAct"]
        d.update(asOf=20260607, forms=[])
        self.assertEqual(json.loads(invoke(d).stdout).get("error"), "futureContract")

    def test_rule_908_protective_items_reconcile_with_excluded_once(self):
        from test_benefits import compute, request, row, leave, term, sick

        lines = [
            dict(id="one", date=20260607, kind="specialDiet", amount=300000),
            dict(id="two", date=20260608, kind="therapeuticDiet", amount=200000),
            dict(id="three", date=20260608, kind="preventiveDiet", amount=500000),
            dict(id="four", date=20260609, kind="ppe", amount=1000000),
        ]
        h = dict(row(202606, 22000000), excluded=2000000, safetyIssues=lines)
        for e in (leave(20260701, 3), term(20260701, 3), sick(20260701, 3)):
            q = dict(request(e), hired=202606, history=[h])
            r = compute(q)
            self.assertIn("events", r)
            self.assertEqual(r["events"][0]["average"]["rate"], 1000000)
        for field, value in (
            ("id", "one"),
            ("amount", 200001),
            ("kind", "specialDiet"),
            ("kind", "cash"),
            ("date", 20260607),
            ("date", 20260701),
            ("date", 20260631),
        ):
            q["history"] = [
                dict(
                    h,
                    safetyIssues=[
                        lines[0],
                        dict(lines[1], **{field: value}),
                        *lines[2:],
                    ],
                )
            ]
            self.assertEqual(compute(q).get("error"), "invalidSafetyIssue")

    def test_report_shows_both_contract_dates_without_exposing_markup(self):
        from test_report import report
        from test_taxes import row
        import json

        f = facts(20260501, renewedOn=20260608)
        for m in (
            mixed(202606, facts=f, review="<doc>"),
            row(202606, regime="contract", contractFacts=f),
        ):
            page = report(json.dumps(ledger(m)))
            self.assertEqual(page.returncode, 0, page.stderr)
            self.assertIn("Договор от 20260501", page.stdout)
            self.assertIn("Новое соглашение от 20260608", page.stdout)
            self.assertNotIn("<doc>", page.stdout)

    def test_nonresident_reclassification_moves_only_wages_into_the_band(self):
        from test_foreign_sector import dual
        from test_extended import foreign

        m = dual(202606, 3676250000, 100000000)
        n = foreign(202607, 100)
        a, b = compute(ledger(m, n))["months"]
        self.assertEqual(
            (a["foreignAudit"]["serviceTax"], a["scale"]["upper"]), (20000000, 0)
        )
        self.assertEqual((b["scale"]["prior"], b["slip"]["ipn"]), (3676250000, 15))
        m["services"].pop("socialLimit")
        m["services"].update(independent=False, facts=facts(jobFunction=True))
        a, b = compute(ledger(m, n))["months"]
        self.assertEqual(
            (a["foreignAudit"]["serviceTax"], a["scale"]["upper"]), (0, 100000000)
        )
        self.assertEqual(
            (a["slip"]["ipn"], b["scale"]["prior"]), (382625000, 3776250000)
        )

    def test_foreign_quarter_resident_and_single_year_are_independent(self):
        from test_settlement import year_data, result
        from test_extended import foreign
        from test_register import person

        d = year_data(2026)
        d["forms"] = [dict(quarter=f"2026-Q{i}", confirmed=True) for i in (2, 4)]
        nr = person("B", 0)
        ep = person("C", 0)
        nr["ledger"]["months"] = [foreign(202600 + i) for i in range(1, 13)]
        ep["ledger"]["months"] = [
            dict(
                ep["ledger"]["months"][0],
                month=202600 + i,
                gross=30000000,
                regime="single",
                evidence="ep",
            )
            for i in range(1, 13)
        ]
        d["register"]["employees"].extend([nr, ep])
        early, last = result(d)["forms"]
        self.assertEqual([x["form"] for x in early["persons"]], ["200.02"])
        cols = {x["form"]: x["columns"] for x in last["persons"]}
        self.assertEqual(
            (cols["200.02"]["O"], cols["200.05"]["H"], cols["200.06"]["E"]),
            (900000, 3600000, 3600000),
        )
        self.assertEqual(last["lines"]["200.00.015"][3], 223200)
        self.assertEqual(cols["200.06"]["M"], 892800)

    def test_hire_month_trip_after_work_and_two_rest_days(self):
        from test_first_trip import first_trip, shift

        for d, minutes in (
            (20260527, 0),
            (20260607, 0),
            (20260608, 480),
            (20260831, 480),
        ):
            self.assertEqual(compute(first_trip(d, d, [d // 100]))["actual"], minutes)
        p = first_trip(20260605, 20260609)
        p["shifts"] = [shift(20260605)]
        p["firstTrip"].update(
            start=20260608,
            before=dict(
                byDate=[[20260605, 480]],
                regularExtra=100000,
                excluded=0,
                gross=1700000,
                document="B",
            ),
        )
        self.assertEqual(compute(p), {"error": "tripBasisMismatch"})
        p["firstTrip"]["before"]["byDate"].extend([[20260606, 0], [20260607, 0]])
        m = compute(p)["months"][0]
        self.assertEqual(
            (
                m["trip"]["before"]["average"]["rate"],
                m["trip"]["basePay"],
                m["slip"]["gross"],
            ),
            (1700000, 3200000, 4900000),
        )

    def test_night_shift_on_legal_cutover_then_sick_on_roster_day(self):
        from test_after_night import night_case

        p = night_case()
        p["period"].update(schedule="roster", offDays=[20260608])
        t = compute(p)
        self.assertIn("time", t)
        a, b = t["time"]["windows"]
        self.assertEqual(
            [(w["actual"], w["night"], w["excluded"]) for w in (a, b)],
            [(105, 105, 0), (435, 345, 435)],
        )
        v = t["time"]["afterNight"][0]
        self.assertEqual(
            (v["worked"], v["expected"], v["missed"]), (435, 20260609, 450)
        )
        self.assertEqual(t["settlements"][0]["benefits"], 1500000)

    def test_sick_crosses_tax_year_with_no_second_cap_within_january(self):
        from test_benefits import compute, request, row, sick

        q = dict(
            request(sick(20251231, 6), sick(20260108, 2, "B")),
            hired=202511,
            history=[row(202511, 16000000, 1), row(202512, 16000000, 1)],
        )
        a, b = compute(q)["events"]
        self.assertEqual([x["amount"] for x in a["lines"]], [9830000, 10812500])
        self.assertEqual(b["lines"][0]["amount"], 0)

    def test_substitution_in_job_description_enters_june_pay_and_tax_only_from_eighth(
        self,
    ):
        from test_extras import line, row

        duties = [
            line(str(i), "substitute", date=20260600 + i, included=True, amount=1200000)
            for i in (7, 8)
        ]
        a = compute(ledger(row(202606, earnings=duties)))["months"][0]
        b = compute(ledger(row(202606, 31200000)))["months"][0]
        self.assertEqual(a["slip"], b["slip"])
        self.assertEqual(a["slip"]["opvr"], 1092000)
        self.assertEqual(a["slip"]["sn"], 1647360)

    def test_monthly_osms_caps_and_december_deductions_restart_in_january(self):
        from test_taxes import row

        a, b = compute(ledger(row(202512, 500000000), row(202601, 500000000)))["months"]
        self.assertEqual(
            [
                (m["slip"]["vosms"], m["slip"]["oosms"], m["slip"]["basic_deduction"])
                for m in (a, b)
            ],
            [(1700000, 2550000, 5504800), (3400000, 10200000, 12975000)],
        )
        c, d = compute(ledger(row(202601, 10000000), row(202602, 30000000)))["months"]
        self.assertEqual(d["slip"]["basic_deduction"], 12975000)
        self.assertEqual(d["slip"]["ipn"], 1342500)
        self.assertEqual(c["slip"]["ipn"], 0)

    def test_june_separate_shift_attendance_and_period_change_are_distinct(self):
        from test_p45_p57 import rule

        n = dict(
            person="A",
            contract="M",
            shift="night",
            date=20260607,
            start=1320,
            stop=1890,
            breaks=[[1425, 1455]],
        )
        secondary = dict(
            person="A", contract="S", shift="day", date=20260608, start=450, stop=540
        )
        rows = [n, secondary]

        def audit(cuts):
            return rule(
                "shiftAudit",
                approved=rows,
                t13=rows,
                absences=[],
                periodEnds=cuts,
                approvedPeriodEnds=[20260607, 20260630],
                version="1",
                approvedVersion="1",
            )

        self.assertTrue(audit([20260607, 20260630])["matched"])
        self.assertEqual(audit([20260630])["issues"][0]["code"], "periodChanged")
        secondary["start"] = 449
        r = audit([20260607, 20260630])
        self.assertFalse(r["matched"])
        self.assertEqual(r["issues"][0]["minutes"], 1)

    def test_transfer_then_rehire_and_personnel_number_around_july_first(self):
        from test_p45_p57 import cli, order, post

        transfer = order("T", "transfer", 20260630, material=False, position="Y")
        next_hire = order("R", on=20260702, person="Q", contract="D", position="Y")
        h = dict(
            organization="KZ",
            asOf=20260731,
            people=[dict(id="P", number="8"), dict(id="Q", number="8")],
            positions=[post(), post("Y")],
            orders=[
                order(on=20260101, material=True),
                transfer,
                order("E", "exit", 20260701),
                next_hire,
            ],
        )

        def codes():
            return {i["code"] for i in cli(["app/personnel.py"], h)["issues"]}

        self.assertIn("handoverRequired", codes())
        transfer["handover"] = "ACT"
        self.assertEqual(codes(), {"archivedPersonnelNumber"})
        next_hire["person"] = "P"
        self.assertFalse(codes())

    def test_waiver_for_june_seventh_does_not_authorize_june_eighth(self):
        from test_p45_p57 import rule

        s = dict(
            id="R",
            owner="A",
            priority="P1",
            revision=1,
            threshold=10,
            lead=1,
            group="G",
            document="D",
        )
        decision = dict(s, author="B", reason="order", action="waive", close=20260607)
        for day in (20260607, 20260608):
            r = rule(
                "signalReview",
                asOf=20260607,
                groups=[dict(id="G", close=day)],
                signals=[s],
                decisions=[decision],
            )
            self.assertEqual(r["matched"], day == 20260607)

    def test_safety_items_do_not_index_or_duplicate_interrupted_secondary_leave(self):
        from test_methodology18 import interrupted

        q = interrupted()
        baseline = compute(q)
        history = q["secondary"]["benefits"]["history"][0]
        history.update(
            gross=history["gross"] + 600000,
            excluded=600000,
            safetyIssues=[dict(id="P", date=20261116, kind="workwear", amount=600000)],
        )
        after = compute(q)
        self.assertIn("jobs", after)
        self.assertEqual(after["months"], baseline["months"])
        secondary = after["jobs"][1]
        self.assertEqual(
            (
                secondary["event"]["gross"],
                secondary["sickness"][0]["gross"],
                secondary["adjustment"]["deferred"],
            ),
            (4500000, 1100000, 4),
        )

    def test_student_status_in_june_respects_separate_health_windows(self):
        from test_tax_decisions import split

        m = split(202606, 30, "student", 15000000, 15000000)
        m["funds"] = dict(
            health=dict(window="end", evidence="worker"),
            employerHealth=dict(window="start", evidence="org"),
        )
        a = compute(ledger(m))["months"][0]
        self.assertIn("midMonthReview", a["warnings"])
        self.assertEqual((a["slip"]["vosms"], a["slip"]["oosms"]), (0, 900000))
        self.assertEqual(a["slip"]["so"], 1350000)
        m["funds"]["employerHealth"]["evidence"] = " "
        self.assertEqual(compute(ledger(m)).get("error"), "fundReview")
