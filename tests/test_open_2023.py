"""2023 methodology. Public JSON and reports, synthetic employees only."""

import unittest

from test_p45_p57 import cli, order, post, rule


class Open2023(unittest.TestCase):
    def test_material_release_needs_own_handover(self):
        transfer = order("TR", "transfer", 20230301, material=False, position="Y")
        h = dict(
            organization="KZ",
            asOf=20231231,
            people=[dict(id="P")],
            positions=[post(), post("Y")],
            orders=[order(material=True), transfer, order("EX", "exit", 20230430)],
        )

        def report():
            return cli(["app/personnel.py"], h)

        self.assertEqual(
            [(i["code"], i["document"]) for i in report()["issues"]],
            [("handoverRequired", "TR")],
        )
        transfer["handover"] = "ACT-12"
        self.assertTrue(report()["ready"])
        transfer.pop("handover")
        h["asOf"] = 20230228
        self.assertTrue(report()["ready"])

    def test_archive_number_different_holder_only(self):
        h = dict(
            organization="KZ",
            asOf=20231231,
            people=[dict(id="P", number="7"), dict(id="Q", number="7")],
            positions=[post(), post("Y")],
            orders=[
                order(),
                order("EX", "exit", 20230430),
                order("NEW", on=20230501, person="Q", contract="D", position="Y"),
            ],
        )
        self.assertEqual(
            [i["code"] for i in cli(["app/personnel.py"], h)["issues"]],
            ["archivedPersonnelNumber"],
        )
        h["orders"][-1]["person"] = "P"
        self.assertTrue(cli(["app/personnel.py"], h)["ready"])

    def test_person_time_across_contracts_after_midnight(self):
        night = dict(
            person="P",
            contract="MAIN",
            date=20230630,
            start=1320,
            stop=1800,
            breaks=[[1440, 1470]],
            shift="N",
        )
        other = dict(
            person="P", contract="SECOND", date=20230701, start=0, stop=31, shift="A"
        )
        shifts = [other, night]

        def check():
            return rule(
                "shiftAudit",
                approved=shifts,
                t13=shifts,
                absences=[],
                periodEnds=[20230630, 20230731],
                approvedPeriodEnds=[20230630, 20230731],
                version="1",
                approvedVersion="1",
            )

        result = check()
        self.assertFalse(result["matched"])
        self.assertEqual(
            [(i["code"], i["date"], i["minutes"]) for i in result["issues"]],
            [("contractOverlap", 20230701, 1)],
        )
        other["stop"] = 30
        self.assertTrue(check()["matched"])
        other.update(person="Q", stop=60)
        self.assertTrue(check()["matched"])

    def test_approved_accounting_period_cannot_disappear(self):
        rows = [
            dict(
                person="P",
                contract="C",
                date=20230630,
                start=1320,
                stop=1800,
                shift="N",
            )
        ]
        ends = [20230630, 20230930]

        def check(actual):
            return rule(
                "shiftAudit",
                approved=rows,
                t13=rows,
                absences=[],
                periodEnds=actual,
                approvedPeriodEnds=ends,
                version="1",
                approvedVersion="1",
            )

        self.assertEqual(
            [i["code"] for i in check([20230930])["issues"]], ["periodChanged"]
        )
        self.assertEqual(
            [(p["periodEnd"], p["night"]) for p in check(ends)["pieces"]],
            [(20230630, 120), (20230930, 360)],
        )

    def test_decision_bound_to_calendar_close(self):
        s = dict(
            id="X",
            owner="A",
            priority="P1",
            revision=1,
            threshold=10,
            lead=1,
            group="G",
            document="ORD",
        )
        decision = dict(s, author="B", reason="ACT", action="waive", close=20230630)

        def check(close):
            return rule(
                "signalReview",
                asOf=20230630,
                groups=[dict(id="G", close=close)],
                signals=[s],
                decisions=[decision],
            )

        self.assertFalse(check(20230701)["matched"])
        self.assertTrue(check(20230630)["matched"])
        decision.pop("close")
        self.assertFalse(check(20230630)["matched"])

    def test_institution_report_applicability_is_visible(self):
        scope = dict(
            organization="KZ", month=202312, release="3.1", revision=1, snapshot="x"
        )
        approval = dict(scope, author="a", reviewer="b", manifest="pin")
        replay = dict(
            scope=dict(scope, evidence="export"),
            eligible=True,
            reproduced=True,
            lastMonth=202312,
            references=["r"],
            organizations=["KZ"],
        )

        def check(profile):
            return rule(
                "acceptanceGate",
                manifest=dict(scope, profile=profile, proofs={"r": "a" * 64}),
                approval=approval,
                replay=replay,
                pin="pin",
                reports={
                    "P55": dict(
                        scope, stage="P55", result=dict(issues=[], costMatched=False)
                    )
                },
            )

        self.assertEqual(check("company")["notApplicable"], ["P55"])
        self.assertIn("P55", check("institution")["blocked"])

    def test_payment_line_and_sent_date_survive_year_end(self):
        line = dict(
            id="S",
            person="P",
            contract="C",
            project="BANK",
            line="01",
            month=202312,
            sent=20231229,
            amount=100,
        )
        credit = dict(id="A", kind="credit", statement="S", date=20231229, amount=60)

        def check(first):
            return rule(
                "statementCheck",
                date=20240105,
                policy="strict",
                net=100,
                statement=line,
                frozen=line,
                events=[
                    first,
                    dict(credit, id="B", date=20240102, amount=40),
                    dict(
                        credit,
                        id="R",
                        date=20240105,
                        kind="return",
                        reference="A",
                        amount=25,
                    ),
                ],
            )

        for k in ("person", "contract", "project", "line"):
            with self.subTest(k=k), self.assertRaisesRegex(ValueError, "eventIdentity"):
                check(dict(credit, **{k: "OTHER"}))
        with self.assertRaisesRegex(ValueError, "eventBeforeDispatch"):
            check(dict(credit, date=20231228))
        self.assertEqual(check(credit)["paid"], 75)
        line.pop("sent")
        with self.assertRaisesRegex(ValueError, "eventBeforeDispatch"):
            check(dict(credit, date=20230101))

    def test_june_july_sick_approval_needs_dated_minutes(self):
        from test_disputes import summed, sick, compute

        roster = [[20230630, 480], [20230701, 240]]
        request = summed(202305, sick(20230630, 2, missed=roster))
        approval = dict(
            id="S",
            certificate="doc-S",
            start=20230630,
            last=20230701,
            minutes=720,
            amount=2400000,
            document="SHIFT",
        )
        request["sickReviews"] = [approval]
        self.assertEqual(compute(request).get("error"), "invalidSickReview")
        approval["roster"] = [[20230630, 480], [20230701, 240]]
        event = compute(request)["events"][0]
        self.assertEqual(
            [(v["limit"], v["amount"]) for v in event["sickBasis"]],
            [(5175000, 1600000), (8625000, 800000)],
        )
        roster[0][1], roster[1][1] = 240, 480
        self.assertEqual(compute(request)["error"], "invalidSickReview")

    def test_preexisting_document_and_later_change_are_not_interchangeable(self):
        from test_taxes import row, ledger, compute

        jan = row(202301, status="permanent12", statusFrom=20221231, evidence="ACT")
        x = compute(ledger(jan))
        self.assertNotIn("error", x)
        slip = x["months"][0]["slip"]
        self.assertEqual((slip["opv"], slip["vosms"], slip["oosms"]), (0, 0, 0))
        for day in (20220229, 20230102):
            self.assertEqual(
                compute(ledger(dict(jan, statusFrom=day)))["error"],
                "statusDateRequired",
            )

    def test_return_is_bounded_by_original_paid_income_not_all_payments(self):
        row = dict(
            gross=200000, ipn=0, opv=0, so=0, sn=0, vosms=0, oosms=0, opvr=0, oppv=0
        )
        a = dict(
            id="A",
            kind="payment",
            date=20230630,
            paidIncome=100000,
            ipn=0,
            opv=0,
            allocation={},
        )
        b = dict(a, id="B")
        r = dict(
            a, kind="return", id="R", reference="A", date=20230701, paidIncome=40000
        )

        def check(last):
            return rule("fundLots", month=202306, row=row, events=[a, b, r, last])

        with self.assertRaisesRegex(ValueError, "fundAllocationMismatch"):
            check(dict(r, id="R2", paidIncome=60001))
        self.assertEqual(check(dict(r, id="R2", paidIncome=60000))["pending"], {})
        with self.assertRaisesRegex(ValueError, "duplicateEvent"):
            check(r)
        with self.assertRaisesRegex(ValueError, "invalidReturn"):
            check(dict(r, id="R2", date=20230629))

    def test_200_05_for_2023_quarter_and_real_payment_scope(self):
        src = dict(
            person="A",
            form="200.05",
            category="2",
            period="2023-06",
            opening=True,
            row=dict(net=90000, ipn=10000),
        )
        event = dict(
            source=0,
            kind="payment",
            person="A",
            date=20230701,
            amount=90000,
            ipn=10000,
            opv=0,
            paidIncome=100000,
        )
        data = dict(
            year=2023,
            quarter=3,
            months=["2023-07", "2023-08", "2023-09"],
            annual=False,
            obligations=[src],
            events=[event],
        )

        def check(**changes):
            return rule("formLedger", **dict(data, **changes))

        for override in (
            dict(annual=True),
            dict(quarter=2),
            dict(months=["2023-07", "2023-07", "2023-09"]),
        ):
            with self.assertRaisesRegex(ValueError, "invalidQuarter"):
                check(**override)
        for day in (20230931, 20231001):
            with self.assertRaisesRegex(ValueError, "eventScope"):
                check(events=[dict(event, date=day)])
        with self.assertRaisesRegex(ValueError, "eventIdentity"):
            check(events=[dict(event, person="B")])
        r = check()
        self.assertEqual(r["lines"]["200.00.001"], [100, 0, 0, 100])
        self.assertEqual(r["persons"][0]["category"], "2")
        self.assertEqual(r["persons"][0]["columns"]["S"], 100000)

    def test_legacy_form_rejects_payments_from_later_editions(self):
        r = dict(
            gross=20000000,
            ipn=1000000,
            opv=2000000,
            opvr=0,
            oppv=0,
            sn=1100000,
            vosms=400000,
            oosms=300000,
            so=315000,
            taxable=10000000,
            services=dict(
                fee=10000000,
                opv=1000000,
                vosms=200000,
                ipn=500000,
                so=0,
                totalSO=315000,
            ),
        )

        def check():
            return rule(
                "formAccrual",
                year=2023,
                quarter=3,
                monthly=True,
                form="200.05",
                terms=dict(regime="company"),
                row=r,
            )

        r["opvr"] = 1
        with self.assertRaisesRegex(ValueError, "prematureOPVR"):
            check()
        r["opvr"] = 0
        for field in ("so", "totalSO"):
            r["services"][field] += 1
            with self.assertRaisesRegex(ValueError, "prematureServiceSO"):
                check()
            r["services"][field] -= 1
        result = check()
        self.assertEqual(result["cells"]["200.00.008"], 315000)
        self.assertNotIn("200.00.013", result["cells"])
        self.assertEqual(result["services"]["Z"], 0)

    def test_sliding_schedule_from_july_maximum_quarter(self):
        from test_history import historical, compute

        june = historical(20230630, 20230630, [], [202306])
        june.update(schedule="roster", slidingDocument="ORD")
        self.assertEqual(compute(june).get("error"), "slidingScope")
        q = historical(20230701, 20231001, [], [202307, 202308, 202309, 202310])
        q.update(schedule="roster", slidingDocument="ORD")
        self.assertEqual(compute(q).get("error"), "slidingPeriod")
        q["periodEnds"] = [20230930]
        self.assertEqual(len(compute(q)["windows"]), 2)
        q.update(slidingDocument=" ")
        self.assertEqual(compute(q).get("error"), "slidingScope")

    def test_sliding_11_hours_after_breaks_across_midnight(self):
        from test_history import historical, compute
        from test_period import shift

        night = shift(20230703, 1200, 1920, [[1410, 1470]])
        q = historical(20230703, 20230705, [night], [202307])
        q.update(schedule="roster", slidingDocument="ORD")
        self.assertNotIn("slidingHoursReview", compute(q)["warnings"])
        night["stop"] += 1
        r = compute(q)
        self.assertEqual(r["actual"], 661)
        self.assertIn("slidingHoursReview", r["warnings"])
        from test_disputes import summed

        b = summed(202306, {"average": {"id": "A", "date": 20230703}})
        close = compute(dict(mode="close", period=q, benefits=b, advances=[]))
        self.assertEqual(close["settlements"], [])
        self.assertTrue(close["previews"])
        q["shifts"] = [shift(20230703, 0, 360, []), shift(20230703, 1080, 1381, [])]
        self.assertIn("slidingHoursReview", compute(q)["warnings"])
        q.pop("slidingDocument")
        self.assertNotIn("slidingHoursReview", compute(q)["warnings"])

    def test_religious_rest_and_transfer_notice_across_new_year(self):
        from test_benefits import compute, leave, request, row

        for start, stop in (
            (20230106, 20230107),
            (20230627, 20230628),
            (20230705, 20230707),
        ):
            previous = 202212 if start == 20230106 else start // 100 - 1
            b = dict(request(leave(start, 2)), hired=previous, history=[row(previous)])
            self.assertEqual(compute(b)["events"][0]["last"], stop)
        b = dict(request(leave(20230101, 14)), hired=202212, history=[row(202212)])
        request_doc = dict(kind="schedule", date=20221219, order="T", request="N")
        payload = dict(
            mode="singleLeave",
            job=dict(employer="KZ", contract="M", benefits=b, transfer=request_doc),
        )
        self.assertEqual(compute(payload), {"error": "invalidTransferRequest"})
        request_doc["date"] = 20221218
        self.assertEqual(compute(payload)["months"][0]["gross"], 0)

    def test_hired_on_transferred_working_saturday_before_trip(self):
        from test_first_trip import first_trip, shift, compute

        p = first_trip(20230701, 20230704, [202307])
        p["months"][0]["salary"] = 30000000
        p["shifts"] = [shift(20230701)]
        p["firstTrip"].update(
            start=20230702,
            before=dict(
                byDate=[[20230701, 480]],
                regularExtra=100000,
                excluded=0,
                document="PAY",
                gross=1600000,
            ),
        )
        m = compute(p)["months"][0]
        self.assertEqual(m["trip"]["before"]["average"]["rate"], 1600000)
        self.assertEqual(m["trip"]["basePay"], 3000000)
        self.assertEqual(m["slip"]["gross"], 4600000)

    def test_foreign_salary_does_not_inherit_2026_scale(self):
        from test_extended import foreign, ledger, compute

        for ym in (202301, 202306, 202307, 202312):
            with self.subTest(month=ym):
                m = compute(ledger(foreign(ym, 4000000000)))["months"][0]
                self.assertEqual(m["foreignAudit"]["wageTax"], 400000000)
                self.assertNotIn("scale", m)
                self.assertEqual(
                    compute(ledger(dict(foreign(ym), basic=True)))["error"],
                    "nonresidentDeduction",
                )
