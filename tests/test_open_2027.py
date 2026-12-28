"""Public payroll and report boundaries for the 2027 edition. Money in tiyn."""

import unittest
from test_payroll import compute
from test_p20_21 import family


def care(date=20270101, claimant="mother", **kwargs):
    q = family(date, "care", child=1, claimant=claimant, **kwargs)
    year, month = divmod(date // 100, 100)
    for i in range(1, 25):
        y, m = divmod(year * 12 + month - i - 1, 12)
        q["history"].append(dict(month=y * 100 + m + 1, payer="A", base=30000000))
    return q


class Open2027(unittest.TestCase):
    def test_december_birth_is_not_proof_of_a_december_award(self):
        f = care(20261231, "parent", appliedOn=20261231)
        self.assertEqual(compute(f).get("source"), "fund")
        f["appliedOn"] = 20270101
        self.assertEqual(compute(f), {"error": "claimantReview"})
        f["claimant"] = "mother"
        r = compute(f)
        self.assertIn("careTransitionReview", r["warnings"])
        self.assertEqual((r["gross"], r["cashAnniversary"]), (12000000, 20280630))
        for date in (20261230, 20270229):
            self.assertEqual(
                compute(dict(f, appliedOn=date)), {"error": "invalidApplicationDate"}
            )
        q = care(20250731, appliedOn=20270131)
        self.assertIn("gross", compute(q))
        self.assertEqual(
            compute(dict(q, appliedOn=20270201)), {"error": "careApplicationExpired"}
        )

    def test_active_december_recipient_keeps_award_without_budget_opv_subsidy(self):
        import json
        from test_report import report

        q = family(20250731, "care", child=1, claimant="parent")
        q["continuation"] = dict(
            asOf=20270131,
            awardedOn=20250812,
            activeAtYearEnd=True,
            document="GFSS<award>",
            gross=12000000,
        )
        r = compute(q)
        self.assertIn("gross", r)
        self.assertEqual(
            (r["gross"], r["opv"], r["net"], r["budgetOpvSubsidy"]),
            (12000000, 1200000, 10800000, 0),
        )
        self.assertEqual(
            (r["source"], r["continued"], r["cashAnniversary"]),
            ("fund", True, 20270131),
        )
        page = report(json.dumps(q))
        self.assertEqual(page.returncode, 0, page.stderr)
        self.assertIn("Назначение на 31.12.2026", page.stdout)
        self.assertIn("Субсидия на ОПВ прекращена", page.stdout)
        self.assertNotIn("<award>", page.stdout)
        for change in (
            dict(activeAtYearEnd=False),
            dict(awardedOn=20250730),
            dict(awardedOn=20270101),
            dict(asOf=20261231),
            dict(asOf=20270201),
            dict(gross=0),
            dict(document=" "),
        ):
            self.assertEqual(
                compute(dict(q, continuation=dict(q["continuation"], **change))),
                {"error": "invalidContinuation"},
            )
        for change in (
            dict(appliedOn=20270101),
            dict(history=[dict(month=202506, base=1, payer="A")]),
            dict(kind="birth", days=126),
        ):
            self.assertEqual(
                compute(dict(q, **change)), {"error": "invalidContinuation"}
            )

    def test_previous_month_receipt_after_application_cannot_reprice_care(self):
        f = care(appliedOn=20270110)
        f["history"][0].update(paid=20270103, received=20270111)
        r = compute(f)
        self.assertEqual((r["average"], r["gross"]), (28750000, 11500000))
        self.assertIn("afterApplication", r["warnings"])
        f["history"][0]["received"] = 20270110
        r = compute(f)
        self.assertEqual(r["gross"], 12000000)
        self.assertIn("lateContributionReview", r["warnings"])
        f["history"][1].update(received=20270102)
        self.assertEqual(compute(f)["gross"], 11500000)

    def test_representative_needs_evidence_before_new_insured_award(self):
        q = care(claimant="representative", appliedOn=20270105)
        self.assertEqual(compute(q), {"error": "claimantReview"})
        proof = dict(motherDiedOn=20270103, motherAwarded=False, document="authority-1")
        q["representation"] = proof
        r = compute(q)
        self.assertEqual(r.get("gross"), 12000000)
        self.assertIn("representativeReview", r["warnings"])
        for delta in [
            dict(motherAwarded=True),
            dict(document=" "),
            dict(motherDiedOn=20270106),
            dict(motherDiedOn=20261231),
        ]:
            self.assertEqual(
                compute(dict(q, representation=dict(proof, **delta))),
                {"error": "claimantReview"},
            )
        self.assertEqual(
            compute(dict(q, claimant="mother")), {"error": "claimantReview"}
        )
        self.assertEqual(compute(dict(q, history=[])), {"error": "claimantReview"})

    def test_uninsured_hazardous_work_cannot_close_on_one_professional_payment(self):
        from test_taxes import row, ledger

        x = dict(
            id="P",
            kind="occupationalBenefit",
            date=20270101,
            amount=5517300,
            evidence="award",
            direct=True,
        )

        def calculate(**change):
            return compute(
                ledger(
                    row(202701, 0, matrix=True, expenses=[dict(x, **change)]),
                    birth=1972,
                )
            )

        self.assertIn("accidentCoverReview", calculate()["months"][0]["warnings"])
        self.assertEqual(
            calculate(accidentCover="uninsured"),
            {"error": "threeProfessionalPaymentsRequired"},
        )
        self.assertEqual(
            calculate(accidentCover="stateInstitution"),
            {"error": "stateProfessionalReview"},
        )
        self.assertEqual(calculate(accidentCover=""), {"error": "invalidAccidentCover"})
        self.assertEqual(
            calculate(kind="ppe", accidentCover="insured"),
            {"error": "invalidAccidentCover"},
        )
        r = calculate(accidentCover="insured")["months"][0]
        self.assertNotIn("accidentCoverReview", r["warnings"])
        self.assertEqual(
            (r["slip"]["net"], sum(r["matrix"]["totals"].values())), (0, 0)
        )

    def test_fund_due_date_outside_edition_is_only_nominal(self):
        from test_p22_23 import funds, account

        q = funds(
            account(ym=202712),
            account(ym=202711),
            date=20271231,
            extension=dict(
                through=20271231, document="scenario", rates=[[20261227, 1500]]
            ),
        )
        a, b = q["items"]
        self.assertEqual(
            (a["deadline"], a.get("deadlineReview"), a["overdue"]),
            (20280125, "calendarRequired", 0),
        )
        self.assertEqual(b["deadline"], 20271227)
        self.assertNotIn("deadlineReview", b)
        self.assertEqual(
            funds(account(ym=202712), date=20280126), {"error": "invalidDate"}
        )

    def test_gph_cash_in_2027_needs_its_own_dictionary_even_without_carry(self):
        from test_p39_p40 import evaluate

        a = dict(accrual="2026-12", date=20270105)
        b = dict(accrual="2027-01", date=20270131)
        for payments, expected in [
            ([a, b], ["gphCarryReview", "gphDictionaryReview"]),
            ([b], ["gphDictionaryReview"]),
        ]:
            r = evaluate("gphStatus", dict(payments=payments))
            self.assertEqual(r["warnings"], expected)
            self.assertEqual(r["payments"][-1]["dictionaryAtPayment"], "unconfirmed")
        self.assertEqual(
            evaluate("gphStatus", dict(payments=[dict(a, date=20261230)]))["warnings"],
            [],
        )

    def test_month_and_payer_identity_before_combining_earnings(self):
        q = care()
        q["history"].append(dict(q["history"][0], payer=" A "))
        self.assertEqual(compute(q), {"error": "duplicateFundMonth"})
        for kind, months, expected in [
            ("care", 24, 30800000),
            ("birth", 12, 323400000),
        ]:
            f = care() if kind == "care" else family(20270101, days=126)
            f["history"] = [
                dict(m, payer=p, base=40000000)
                for m in care()["history"][:months]
                for p in ["A", "B"]
            ]
            self.assertEqual(compute(f)["gross"], expected)
        f = family(
            20261231,
            "care",
            child=1,
            claimant="mother",
            continuation=dict(
                asOf=20270101,
                awardedOn=20261231,
                activeAtYearEnd=True,
                document="D",
                gross=23800000,
            ),
        )
        self.assertEqual(compute(f)["gross"], 23800000)

    def test_budget_care_for_foreign_or_kandas_starts_at_registration(self):
        import json
        from test_report import report

        for category in ("foreign", "kandas"):
            proof = dict(
                category=category,
                registeredOn=20270108,
                permanent=True,
                document="registration",
            )
            if category == "foreign":
                proof["treaty"] = "agreement-1"
            f = family(
                20270102,
                "care",
                claimant="mother",
                child=2,
                appliedOn=20270110,
                residence=proof,
            )
            r = compute(f)
            self.assertEqual(
                (r.get("eligibleFrom"), r["gross"], r["source"]),
                (20270108, 2945400, "budget"),
            )
            self.assertIn("08.01.2027", report(json.dumps(f)).stdout)
            proof["registeredOn"] = 20261220
            self.assertEqual(compute(f)["eligibleFrom"], 20270102)
            for delta in (
                dict(registeredOn=20270111),
                dict(permanent=False),
                dict(document=" "),
                dict(registeredOn=20270230),
            ):
                self.assertEqual(
                    compute(dict(f, residence=dict(proof, **delta))),
                    {"error": "careResidenceReview"},
                )
            if category == "foreign":
                proof.pop("treaty")
                self.assertEqual(compute(f), {"error": "careResidenceReview"})
        self.assertEqual(
            compute(care(residence=proof)), {"error": "careResidenceReview"}
        )

    def test_december_act_and_january_gph_cash_have_separate_social_dates(self):
        from test_open_2026 import facts
        from test_settlement import result
        from test_p22_23 import settlement, payday

        d = settlement(202612)
        d["asOf"] = 20270124
        m = d["register"]["employees"][0]["ledger"]["months"][0]
        m.update(
            regime="contract",
            contractFacts=facts(),
            serviceAct=dict(signedOn=20261230, document="A"),
        )
        d["events"] = [
            payday(period="2026-12", date=20270108, amount=22545000, ipn=2505000)
        ]
        r = result(d)
        self.assertEqual(r["cash"]["2027-01"]["ipn"], 2505000)
        self.assertEqual(
            sorted((i["fund"], i["month"], i["amount"]) for i in r["funds"]["items"]),
            [
                ("ipn", 202701, 2505000),
                ("opv", 202701, 3000000),
                ("so", 202612, 1350000),
                ("vosms", 202701, 600000),
            ],
        )
        self.assertEqual(r["totals"]["due"], 0)

    def test_monthly_and_annual_limits_do_not_use_the_family_mrp(self):
        from test_taxes import row, ledger
        from test_extras import pension, line
        from test_foreign_sector import dual
        from test_extended import foreign
        from test_tax_decisions import mixed
        from test_open_2026 import facts

        a, b = compute(ledger(row(202612, 500000000), row(202701, 500000000)))["months"]
        self.assertEqual(
            [
                (
                    m["slip"]["vosms"],
                    m["slip"]["oosms"],
                    m["slip"]["basic_deduction"],
                    m["slip"]["opvr"],
                )
                for m in (a, b)
            ],
            [
                (3400000, 10200000, 12975000, 14875000),
                (4400000, 13200000, 14079000, 22500000),
            ],
        )
        s = compute(ledger(row(202701)))["months"][0]["slip"]
        self.assertEqual((s["ipn"], s["opvr"], s["net"]), (1232100, 1350000, 25167900))
        for extra in (-1, 0, 1):
            p = pension(202701, 5517300 + extra, line("X", "other", amount=100))
            self.assertEqual(
                compute(ledger(p, birth=1950))["months"][0]["withheld"], max(extra, 0)
            )
        x = mixed(202701, 80000000, 10000000, facts=facts())
        services = compute(ledger(x))["months"][0]["services"]
        self.assertEqual(
            (
                services["wageBase"],
                services["sharedBase"],
                services["so"],
                services["totalSO"],
            ),
            (72000000, 5000000, 250000, 3850000),
        )
        months = compute(
            ledger(
                foreign(202612, 4000000000),
                dual(202701, 3989050000, 100000000),
                foreign(202702, 100),
            )
        )["months"]
        self.assertEqual(
            (months[1]["foreignAudit"]["serviceTax"], months[1]["scale"]["upper"]),
            (20000000, 0),
        )
        self.assertEqual(
            (months[2]["scale"]["prior"], months[2]["slip"]["ipn"]), (3989050000, 15)
        )

    def test_december_salary_partial_and_three_independent_person_schedules(self):
        from test_settlement import sample, result, pay
        from test_register import person
        from test_extended import foreign

        d = sample((202612,) + tuple(202700 + i for i in range(1, 13)))
        d["asOf"] = 20271231
        d["forms"] = [dict(quarter=f"2027-Q{q}", confirmed=True) for q in (1, 4)]
        d["events"] = [pay(period="2026-12", date=20270105)]
        nr = person("B", 0)
        ep = person("C", 0)
        nr["ledger"]["months"] = [foreign(202700 + i) for i in range(1, 13)]
        ep["ledger"]["months"] = [
            dict(
                ep["ledger"]["months"][0],
                month=202700 + i,
                gross=30000000,
                regime="single",
                evidence="ep",
            )
            for i in range(1, 13)
        ]
        d["register"]["employees"].extend([nr, ep])
        r = result(d)
        first, last = r["forms"]
        self.assertEqual(r["cash"]["2027-01"]["ipn"], 1320000)
        self.assertEqual(r["accounts"][0]["due"], 11880000)
        self.assertEqual(first["lines"]["200.00.001"], [13200, 0, 0, 13200])
        self.assertEqual([x["form"] for x in first["persons"]], ["200.02"])
        cols = {x["form"]: x["columns"] for x in last["persons"]}
        self.assertEqual(
            (cols["200.02"]["O"], cols["200.05"]["H"], cols["200.06"]["E"]),
            (900000, 3600000, 3600000),
        )
        self.assertEqual(last["lines"]["200.00.015"][3], 232200)
        self.assertEqual(cols["200.06"]["M"], 928800)

    def test_transfers_and_hire_trip_after_worked_saturday(self):
        from test_first_trip import first_trip, shift

        for date, minutes in [
            (20270315, 0),
            (20270703, 480),
            (20270705, 0),
            (20270706, 0),
            (20271211, 480),
            (20271217, 0),
        ]:
            self.assertEqual(
                compute(first_trip(date, date, [date // 100]))["actual"], minutes
            )
        p = first_trip(20270703, 20270707, [202707])
        p["months"][0]["salary"] = 21000000
        p["shifts"] = [shift(20270703)]
        p["firstTrip"].update(
            start=20270707,
            before=dict(
                byDate=[[20270703, 480], [20270704, 0], [20270705, 0], [20270706, 0]],
                regularExtra=0,
                excluded=0,
                gross=1000000,
                document="B",
            ),
        )
        r = compute(p)
        self.assertIn("months", r)
        m = r["months"][0]
        self.assertEqual(
            (
                m["trip"]["before"]["average"]["rate"],
                m["trip"]["basePay"],
                m["slip"]["gross"],
            ),
            (1000000, 1000000, 2000000),
        )

    def test_sick_uses_general_mrp_and_one_limit_in_january(self):
        from test_benefits import compute, request, row, sick

        q = dict(
            request(sick(20261231, 6), sick(20270108, 2, "B")),
            hired=202611,
            history=[row(202611, 16000000, 1), row(202612, 16000000, 1)],
        )
        a, b = compute(q)["events"]
        self.assertEqual([x["amount"] for x in a["lines"]], [10812500, 11732500])
        self.assertEqual(b["lines"][0]["amount"], 0)

    def test_after_night_only_the_missed_working_tuesday_is_paid(self):
        from test_disputes import historical, shift, sick, summed, compute

        night = shift(20261231, 1200, 1920, [])
        p = historical(20261231, 20270105, [night], [202612, 202701])
        p["periodEnds"] = [20261231]
        p["months"][1].update(relief=480, reliefDays=[[20270105, 480]])
        b = summed(
            202612,
            sick(
                20270102,
                4,
                missed=[[20270102, 0], [20270103, 0], [20270104, 0], [20270105, 480]],
            ),
        )
        visit = dict(
            id="S", certificate="doc-S", shiftDate=20261231, date=20270101, minute=540
        )
        plan = [dict(night), shift(20270105, 540, 1020, [])]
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

    def test_new_year_separate_shift_attendance_and_period_change_are_distinct(self):
        from test_p45_p57 import rule

        n = dict(
            person="A",
            contract="M",
            shift="night",
            date=20261231,
            start=1320,
            stop=1890,
            breaks=[[1425, 1455]],
        )
        secondary = dict(
            person="A", contract="S", shift="day", date=20270101, start=450, stop=540
        )
        rows = [n, secondary]

        def audit(cuts):
            return rule(
                "shiftAudit",
                approved=rows,
                t13=rows,
                absences=[],
                periodEnds=cuts,
                approvedPeriodEnds=[20261231, 20270131],
                version="1",
                approvedVersion="1",
            )

        self.assertTrue(audit([20261231, 20270131])["matched"])
        self.assertEqual(audit([20270131])["issues"][0]["code"], "periodChanged")
        secondary["start"] = 449
        r = audit([20261231, 20270131])
        self.assertFalse(r["matched"])
        self.assertEqual(r["issues"][0]["minutes"], 1)

    def test_transfer_then_rehire_and_personnel_number_after_january(self):
        from test_p45_p57 import cli, order, post

        transfer = order("T", "transfer", 20270131, material=False, position="Y")
        next_hire = order("R", on=20270202, person="Q", contract="D", position="Y")
        h = dict(
            organization="KZ",
            asOf=20270228,
            people=[dict(id="P", number="8"), dict(id="Q", number="8")],
            positions=[post(), post("Y")],
            orders=[
                order(on=20260101, material=True),
                transfer,
                order("E", "exit", 20270201),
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

    def test_waiver_for_december_does_not_authorize_january(self):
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
        decision = dict(s, author="B", reason="order", action="waive", close=20261231)
        for day in (20261231, 20270101):
            r = rule(
                "signalReview",
                asOf=20261231,
                groups=[dict(id="G", close=day)],
                signals=[s],
                decisions=[decision],
            )
            self.assertEqual(r["matched"], day == 20261231)

    def test_student_status_in_june_respects_separate_health_windows(self):
        from test_tax_decisions import split, ledger

        m = split(202706, 30, "student", 15000000, 15000000)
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

    def test_known_and_documented_future_wage_delay_rates(self):
        from test_p39_p40 import evaluate

        q = dict(due=20261225, date=20261227, amount=14600000, policy="365")
        self.assertEqual(evaluate("wageDelay", q)["fee"], 15750)
        q.update(due=20261231, date=20270102)
        self.assertEqual(evaluate("wageDelay", q)["review"], "rateRequired")
        q.update(rateBP=1500, basis="scenario")
        self.assertEqual(evaluate("wageDelay", q)["fee"], 15000)
        with self.assertRaisesRegex(ValueError, "calendarRequired"):
            evaluate("payDeadline", dict(month=202712, day=10))

    def test_care_floor_follows_payment_year_but_cap_follows_original_right(self):
        q = family(20250731, "care", child=1, claimant="mother", appliedOn=20270110)
        self.assertEqual(compute(q)["gross"], 2491200)
        q["history"] = [dict(month=202506, payer="A", base=30000000)]
        self.assertEqual(compute(q)["gross"], 2768000)
        q = care(20261231, appliedOn=20270101)
        q["history"] = [
            dict(m, payer=p, base=40000000) for m in q["history"] for p in ("A", "B")
        ]
        self.assertEqual(compute(q)["gross"], 23800000)
        a = family(
            20250731,
            "care",
            child=1,
            claimant="mother",
            continuation=dict(
                asOf=20270101,
                awardedOn=20250801,
                activeAtYearEnd=True,
                document="A",
                gross=2600000,
            ),
        )
        r = compute(a)
        self.assertEqual((r["minimum"], r["gross"]), (2491200, 2600000))
        self.assertIn("awardDifference", r["warnings"])
        a["continuation"]["gross"] = 23800001
        self.assertEqual(compute(a), {"error": "invalidContinuation"})

    def test_fund_warning_survives_settlement_report(self):
        from test_p22_23 import settlement
        from test_settlement import invoke, result

        d = settlement(202712)
        d["asOf"] = 20271231
        r = result(d)["funds"]
        self.assertTrue(r["items"])
        for item in r["items"]:
            self.assertEqual(item.get("deadlineReview"), "calendarRequired")
        self.assertIn("номинально, требуется календарь", invoke(d, "--html").stdout)
