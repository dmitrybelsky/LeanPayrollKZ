"""Public Lean JSON. All amounts in tiyn, including independent controls."""

from copy import deepcopy
import unittest

from test_payroll import compute
from test_taxes import ledger, row


def bind(p):
    # These fixtures start from zero and have no unused deduction or professional pension.
    taxable = tax = basic = 0
    for c in p["expected"]:
        taxable += c.get("taxable", 0)
        tax += c.get("ipn", 0)
        basic += c.get("basic_deduction", 0)
        c.update(oppv=0, ytdBase=taxable, ytdTax=tax, ytdBasic=basic, unused=0)
    p["approved"] = deepcopy(
        {
            k: p[k]
            for k in ["agent", "person", "ledger", "document", "receipts"]
            if k in p
        }
    )
    return p


def profile(year, expected, **changes):
    q = ledger(row(year * 100 + 1))
    control = dict(
        month=year * 100 + 1,
        gross=30000000,
        opv=3000000,
        vosms=600000,
        oosms=900000,
        **expected,
    )
    return bind(
        dict(
            id=str(year),
            person="P",
            agent="A",
            document="sheet",
            ledger=q,
            expected=[control],
            **changes,
        )
    )


def check(*profiles):
    return compute(dict(mode="taxProfiles", profiles=list(profiles)))


class Profiles(unittest.TestCase):
    def test_annual_references_and_one_tiyn_isolated_difference(self):
        profiles = [
            profile(
                year,
                dict(
                    ipn=ipn,
                    opvr=opvr,
                    so=so,
                    sn=sn,
                    net=net,
                    taxable=base,
                    basic_deduction=basic,
                ),
            )
            for year, ipn, opvr, so, sn, net, base, basic in [
                (2023, 2157000, 0, 945000, 1563000, 24243000, 21570000, 4830000),
                (2024, 2123120, 450000, 945000, 1563000, 24276880, 21231200, 5168800),
                (2025, 2089520, 750000, 1350000, 1554000, 24310480, 20895200, 5504800),
                (
                    2026,
                    1342500,
                    1050000,
                    1350000,
                    1584000,
                    25057500,
                    13425000,
                    12975000,
                ),
                (
                    2027,
                    1232100,
                    1350000,
                    1350000,
                    1584000,
                    25167900,
                    12321000,
                    14079000,
                ),
            ]
        ]
        self.assertEqual(check(*profiles).get("blocked"), [])
        profiles[1]["expected"][0]["ytdTax"] += 1
        self.assertEqual(check(*profiles)["blocked"], ["2024"])
        profiles[1]["expected"][0]["ytdTax"] -= 1
        profiles[2]["expected"][0]["ipn"] += 1
        r = check(*profiles)
        self.assertEqual(r["blocked"], ["2025"])
        self.assertEqual(
            r["results"][2]["differences"], [dict(month=202501, field="ipn", delta=-1)]
        )

    def test_replaced_certificate_and_unchanged_amounts(self):
        from test_extended import split

        p = profile(
            2025,
            dict(
                ipn=2239520,
                opvr=0,
                so=675000,
                sn=2394000,
                taxable=22395200,
                basic_deduction=5504800,
                net=25660480,
            ),
        )
        p["expected"][0]["opv"] = 1500000
        p["ledger"] = ledger(
            split(202501, 31, "ageOnly", 15000000, 15000000), birth=1962
        )
        bind(p)
        self.assertEqual(check(p)["blocked"], ["2025"])
        p["decisions"] = [
            dict(
                month=202501,
                warning="midMonthReview",
                document="certificate",
                date=20250116,
            )
        ]
        self.assertEqual(check(p)["blocked"], [])
        p["ledger"]["months"][0]["segments"][1]["evidence"] = "another"
        self.assertEqual(check(p)["results"][0]["error"], "sourceMismatch")

    def test_services_limit_and_rounding_cannot_be_hidden_inside_total(self):
        from test_tax_decisions import mixed
        from test_open_2026 import facts

        for day in (20250207, 20250208):
            m = mixed(202502, 62222300, 3888900, socialLimit="shared", facts=facts(day))
            m["serviceAct"] = dict(signedOn=day, document="act")
            q = ledger(m)
            c = dict(
                month=202502,
                gross=66111200,
                opv=6611120,
                vosms=1322200,
                oosms=1866700,
                ipn=5249808,
                opvr=1555558,
                so=2800100,
                sn=3223024,
                net=52753072,
                taxable=52498080,
                basic_deduction=5504800,
                serviceSO=175000,
                serviceIPN=324721,
                totalSO=2975100,
            )
            p = dict(
                id="mix", agent="A", person="P", document="acts", ledger=q, expected=[c]
            )
            bind(p)
            r = check(p)["results"][0]
            self.assertEqual(r.get("differences"), [])
            self.assertTrue(r["blocked"])
            self.assertEqual(
                r["servicePeriods"][0]["beforeClarification"], day == 20250207
            )
            c["serviceSO"] += 100
            self.assertEqual(
                check(p)["results"][0]["differences"][0]["field"], "serviceSO"
            )

    def test_reclassification_decision_date(self):
        from test_open_2026 import facts

        for day, reason in [
            (20260607, "contractReview"),
            (20260608, "employmentRequired"),
        ]:
            p = profile(2026, {})
            p["ledger"] = ledger(
                row(
                    202606,
                    regime="contract",
                    basic=False,
                    contractFacts=facts(day, wage=True),
                )
            )
            bind(p)
            self.assertEqual(check(p)["results"][0]["error"], reason)


def revisions():
    from test_leave_chain import chain, sick

    q = chain()
    for j in [q["main"], q["secondary"]]:
        b = j["chain"][1]
        b.update(transfer=dict(kind="sick", date=20270202, order="TC", request="2"))
        b["benefits"]["events"].append(sick(20270202, 1, name="S2"))
    change = deepcopy(q)
    change["secondary"]["chain"][1]["benefits"]["history"][-1]["gross"] *= 2
    return dict(
        mode="benefitRevisions",
        person="P",
        order="L",
        versions=[
            dict(id="initial", date=20270203, request=q),
            dict(id="correction", parent="initial", date=20270301, request=change),
        ],
        payments=[
            dict(
                id="bank",
                date=20270210,
                contract="C2",
                employer="A",
                month=202702,
                amount=1000000,
            )
        ],
    )


class Revisions(unittest.TestCase):
    def test_sick_after_second_recall_then_paid_order_revised(self):
        q = revisions()
        r = compute(q)
        self.assertIn("changes", r)
        self.assertEqual(
            r["changes"][-1]["items"],
            [
                dict(
                    month=202702,
                    contract="C2",
                    employer="A",
                    leave=166667,
                    sickness=166667,
                    compensation=0,
                    total=333334,
                )
            ],
        )
        a = next(
            a for a in r["balances"] if a["contract"] == "C2" and a["month"] == 202702
        )
        self.assertEqual((a["paid"], a["balance"]), (1000000, 333334))
        self.assertEqual(r["current"]["jobs"][1]["orderBalance"]["deferred"], 3)
        q["versions"].append(deepcopy(q["versions"][0]))
        q["payments"] *= 2
        self.assertEqual(compute(q), r)
        q["versions"][-1]["date"] += 1
        self.assertEqual(compute(q), {"error": "duplicateRevision"})

    def test_deleted_month_preserves_actual_payment(self):
        q = revisions()
        for job in ("main", "secondary"):
            q["versions"][1]["request"][job]["chain"].pop()
        r = compute(q)
        self.assertIn("balances", r)
        a = next(
            a for a in r["balances"] if a["contract"] == "C2" and a["month"] == 202702
        )
        self.assertEqual((a["gross"], a["balance"]), (0, -1000000))
        q["versions"][1]["parent"] = "other"
        self.assertEqual(compute(q), {"error": "brokenRevision"})


class FamilyReview(unittest.TestCase):
    def test_birth_grant_separate_from_monthly_care_and_not_duplicated(self):
        for year, mrp in [
            (2023, 3450),
            (2024, 3692),
            (2025, 3932),
            (2026, 4325),
            (2027, 4325),
        ]:
            for child, multiple in [(1, 38), (3, 38), (4, 63), (5, 63)]:
                grant = dict(
                    id="award", date=year * 10000 + 215, amount=mrp * multiple * 100
                )
                q = dict(
                    mode="familyReview",
                    birth=year * 10000 + 201,
                    child=child,
                    grants=[grant, grant],
                    care=[],
                )
                self.assertEqual(compute(q).get("grant"), grant["amount"])
                q["grants"][1] = dict(grant, id="other")
                self.assertEqual(compute(q), {"error": "duplicateGrant"})

    def test_retroactive_floor_is_a_comparison_until_fund_decides(self):
        paid = dict(
            month=202701, gross=2600000, opv=260000, paidOn=20270205, document="A"
        )
        q = dict(mode="familyReview", birth=20261231, child=1, grants=[], care=[paid])
        r = compute(q)
        self.assertIn("months", r)
        a = r["months"][0]
        self.assertEqual(
            (a["minimum"], a["floor"], a["gap"], a["netDelta"]),
            (2491200, 2768000, 168000, 0),
        )
        self.assertTrue(r["blocked"])
        paid["revision"] = dict(date=20270301, document="B", gross=2768000)
        r = compute(q)
        self.assertFalse(r["blocked"])
        a = r["months"][0]
        self.assertEqual(
            (a["grossDelta"], a["opvDelta"], a["netDelta"]), (168000, 16800, 151200)
        )
        paid["revision"]["date"] = 20270129
        self.assertEqual(compute(q), {"error": "invalidAwardRevision"})


class Recognition(unittest.TestCase):
    def test_act_and_payment_years_are_independent(self):
        from test_open_2026 import facts

        for y in range(2023, 2027):
            ym = y * 100 + 12
            m = row(
                ym,
                regime="contract",
                basic=False,
                contractFacts=facts(y * 10000 + 1201),
                serviceAct=dict(signedOn=y * 10000 + 1220, document="act"),
            )
            tax = 2505000 if y >= 2025 else 2640000
            c = dict(
                month=ym,
                gross=30000000,
                opv=3000000,
                vosms=600000,
                oosms=0,
                ipn=tax,
                opvr=0,
                so=1350000 if y >= 2025 else 0,
                sn=0,
                net=tax * 9,
                taxable=tax * 10,
                basic_deduction=0,
            )
            p = dict(
                id="cross",
                person="P",
                agent="A",
                document="D",
                ledger=ledger(m),
                expected=[c],
                receipts=[
                    dict(
                        month=ym,
                        document="bank",
                        date=(y + 1) * 10000 + 110,
                        amount=30000000,
                    )
                ],
            )
            bind(p)
            r = check(p)["results"][0]
            self.assertFalse(r["blocked"], r)
            event = r["servicePeriods"][0]
            self.assertEqual(
                (event["soMonth"], event["vosmsMonths"]),
                (ym if y >= 2025 else None, [(y + 1) * 100 + 1]),
            )
            p["agent"] = "B"
            self.assertEqual(check(p)["results"][0]["error"], "sourceMismatch")
            p["receipts"][0]["amount"] += 1
            bind(p)
            self.assertEqual(check(p)["results"][0]["error"], "receiptMismatch")


class Regression(unittest.TestCase):
    def test_duplicate_remittance(self):
        from test_l10_l15 import rule

        pay = dict(id="X", kind="pay", amount=44000, date=20240212)
        q = dict(
            cash={"2024-01": dict(ipn=44000, remitted=0)},
            recognized={"2024-01": dict(ipn=44000)},
            remittedByDate={},
            items=[dict(month=202401, fund="ipn", events=[pay, pay])],
            warnings=[],
            journal=[],
        )
        self.assertEqual(
            rule("ipnReconcile", **q)["remittedByDate"], {"2024-02": 44000}
        )
        q["items"][0]["events"][1] = dict(pay, amount=44001)
        with self.assertRaisesRegex(ValueError, "duplicateRemittance"):
            rule("ipnReconcile", **q)

    def test_negative_gross(self):
        from test_l10_l15 import rule

        with self.assertRaisesRegex(ValueError, "negativeGross"):
            rule(
                "correctGross",
                months=[dict(month=202401, gross=500)],
                date=20240210,
                month=202401,
                amount=-501,
            )

    def test_positive_revised_net_is_not_a_debt(self):
        from test_leave_chain import recovery, pension

        q = recovery(pension(202612, 4000000))
        q["leaveRecovery"]["claims"][0].update(paidNet=1500000, revisedNet=1800000)
        for paid in (0, 1500000):
            q["leaveRecovery"]["claims"][0]["paidNet"] = paid
            debt = compute(q)["leaveDebts"][0]
            self.assertEqual(
                (debt["principal"], debt["taken"], debt["additionalDue"]),
                (0, 0, 1800000 - paid),
            )

    def test_short_replacement_reuses_recall(self):
        from test_leave_chain import jobs, recall, step

        q = jobs()
        j = q["secondary"]
        j["recall"] = recall()
        j["replacement"] = dict(
            order="O", benefits=step(j, "L", "R", 20270111, 8)["benefits"]
        )
        self.assertEqual(compute(q).get("error"), "duplicateChainOrder")


class Reports(unittest.TestCase):
    def test_html_escapes_references_and_renders_computed_balances(self):
        from test_report import report
        import json

        q = revisions()
        q["person"] = "<script>P</script>"
        for req, label in [
            (q, "3 333,34"),
            (dict(mode="taxProfiles", profiles=[profile(2026, {})]), "invalidInput"),
            (
                dict(
                    mode="familyReview",
                    birth=20270101,
                    child=4,
                    care=[],
                    grants=[dict(id="award", date=20270105, amount=27247500)],
                ),
                "272 475",
            ),
        ]:
            r = report(json.dumps(req))
            self.assertEqual(r.returncode, 0, r.stderr)
            self.assertIn(label, r.stdout)
            self.assertNotIn("<script>P", r.stdout)


class DatedControls(unittest.TestCase):
    def test_nonresident_crosses_annual_threshold_by_one_tenge(self):
        from test_extended import foreign

        for y, gross, sn, floor in [
            (2023, 4000000000, 380000000, 458850),
            (2024, 4000000000, 380000000, 491036),
            (2025, 4000000000, 440000000, 605528),
            (2026, 3676250000, 220575000, 363300),
            (2027, 3989050000, 239343000, 394212),
        ]:
            first = y * 100 + 1
            q = ledger(foreign(first, gross), foreign(first + 1, 100))

            def control(ym, base, social, ipn):
                return dict(
                    month=ym,
                    gross=base,
                    taxable=base,
                    ipn=ipn,
                    net=base - ipn,
                    sn=social,
                    opv=0,
                    opvr=0,
                    so=0,
                    vosms=0,
                    oosms=0,
                    basic_deduction=0,
                )

            p = bind(
                dict(
                    id="N",
                    agent="A",
                    person="P",
                    document="residence",
                    ledger=q,
                    expected=[
                        control(first, gross, sn, gross // 10),
                        control(first + 1, 100, floor, 10 if y < 2026 else 15),
                    ],
                )
            )
            r = check(p)["results"][0]
            self.assertEqual(r["differences"], [])
            self.assertEqual(r["blocked"], y >= 2026)
            if y >= 2026:
                self.assertEqual(r["pending"][0]["warning"], "nonresidentScaleReview")

    def test_contract_and_due_date_survive_removal_and_duplicate(self):
        q = revisions()
        q["payments"] = []
        for v in q["versions"]:
            v["request"] = dict(mode="singleLeave", job=v["request"]["secondary"])
        q["versions"][1]["request"]["job"]["chain"].pop()
        q["versions"].append(deepcopy(q["versions"][1]))
        r = compute(q)
        self.assertIn("changes", r)
        self.assertEqual(len(r["changes"]), 2)
        original = r["changes"][0]["jobs"][0]
        self.assertEqual(original["chain"][1]["event"]["due"], 20270127)
        self.assertEqual(len(r["current"]["jobs"][0]["chain"]), 1)
        q["versions"].pop()
        q["versions"][1]["request"]["job"]["contract"] = "third"
        self.assertEqual(compute(q), {"error": "changedOwners"})

    def test_trip_pay_and_average_do_not_duplicate_open_month(self):
        from test_hiring_trip import june
        from test_first_trip import first_trip

        for q, paid, prior, total in [
            (first_trip(), 4800000, None, 4800000),
            (june(), 3200000, 1800000, 8600000),
        ]:
            m = compute(q)["months"][0]
            self.assertEqual((m["trip"]["basePay"], m["slip"]["gross"]), (paid, total))
            self.assertEqual(
                m["trip"].get("before", {}).get("average", {}).get("rate"), prior
            )

    def test_all_years_salary_history_adjustment_single_contract(self):
        from test_leave_breaks import jobs

        for year in range(2023, 2028):
            j = jobs()["secondary"]
            del j["book"]
            b = j["benefits"]
            b["history"][0]["month"] = b["hired"] = year * 100 + 5
            b["events"][0]["leave"].update(start=year * 10000 + 605, days=7)
            a = dict(mode="singleLeave", job=j)
            changed = deepcopy(a)
            changed["job"]["benefits"]["history"][0]["gross"] = 12000000
            q = dict(
                mode="benefitRevisions",
                person="P",
                order="L",
                payments=[],
                versions=[
                    dict(id="base", date=year * 10000 + 601, request=a),
                    dict(
                        id="change",
                        parent="base",
                        date=year * 10000 + 701,
                        request=changed,
                    ),
                ],
            )
            # June 6, 2025 is a nonworking day.
            self.assertEqual(
                compute(q)["changes"][1]["items"][0]["total"],
                400000 if year == 2025 else 500000,
            )


class Examples(unittest.TestCase):
    def test_review_reports_show_amounts_and_payment_date(self):
        from test_payroll import ROOT
        from test_report import report

        for name, text in [
            ("tax-profiles", "251 679"),
            ("benefit-revisions", "20270210"),
            ("family-review", "1 512"),
        ]:
            with self.subTest(name=name):
                r = report((ROOT / "examples" / (name + ".json")).read_text())
                self.assertEqual(r.returncode, 0, r.stderr)
                self.assertIn(text, r.stdout)
