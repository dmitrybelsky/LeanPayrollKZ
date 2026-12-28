"""RFP v6 P77/P78. The controls come from a separate, signed inventory."""

from copy import deepcopy
import unittest

from test_p45_p57 import example, rule
from test_p62_p63 import bind
from test_taxes import ledger, row


def tax_control(person, q, expected):
    c = bind(
        dict(
            id="ref-" + person,
            person=person,
            agent="KZ",
            document="ACCRUE",
            ledger=q,
            expected=expected,
        )
    )
    c["bases"] = []
    for m in expected:
        pay = m["gross"]
        bases = dict.fromkeys(["vosms", "so", "sn", "opvr", "opv", "oosms", "ipn"], pay)
        bases.update(oppv=0, opvr=pay if m["month"] >= 202401 else 0)
        c["bases"].append(
            [dict(id="@base", kind="salary", rule="ordinary", amount=pay, bases=bases)]
        )
    del c["ledger"]
    return c


def control_month(ym):
    opvr, so, sn = [
        (0, 945000, 1563000),
        (450000, 945000, 1563000),
        (750000, 1350000, 1554000),
        (1050000, 1350000, 1584000),
        (1350000, 1350000, 1584000),
    ][ym // 100 - 2023]
    return dict(
        month=ym,
        gross=30000000,
        opv=3000000,
        vosms=600000,
        oosms=900000,
        opvr=opvr,
        so=so,
        sn=sn,
        ipn=2640000,
        net=23760000,
        taxable=26400000,
        basic_deduction=0,
    )


class TaxGate(unittest.TestCase):
    def test_one_tiyn_in_prior_month_isolated_in_five_editions(self):
        for year in range(2023, 2028):
            ym = year * 100 + 2
            q = ledger(row(ym - 1, basic=False), row(ym, basic=False))
            register = dict(
                organization="KZ",
                employees=[
                    dict(person=p, contract="C" + p, department="D", ledger=q)
                    for p in "AB"
                ],
            )
            refs = [
                tax_control(p, q, [control_month(ym - 1), control_month(ym)])
                for p in "BA"
            ]
            data = dict(
                register=register, taxProfiles=refs, month=ym, asOf=year * 10000 + 301
            )
            self.assertEqual(rule("taxAcceptance", **data)["blocked"], [])
            refs[0]["expected"][0]["ytdTax"] += 1
            self.assertEqual(rule("taxAcceptance", **data)["blocked"], ["ref-B"])

    def test_relief_and_date_are_bound_even_when_amounts_match(self):
        from test_extended import split

        q = ledger(split(202501, 31, "ageOnly", 15000000, 15000000), birth=1962)
        c = tax_control(
            "A",
            q,
            [
                dict(
                    control_month(202501),
                    opv=1500000,
                    ipn=2239520,
                    opvr=0,
                    so=675000,
                    sn=2394000,
                    taxable=22395200,
                    basic_deduction=5504800,
                    net=25660480,
                )
            ],
        )
        split_base = dict.fromkeys(
            ["vosms", "so", "sn", "opv", "oosms", "ipn"], 15000000
        )
        split_base.update(oppv=0, opvr=0)
        c["bases"] = [
            [
                dict(
                    id="@20250101",
                    rule="segment",
                    kind="salary",
                    amount=15000000,
                    bases=split_base,
                ),
                dict(
                    id="@20250116",
                    rule="segment",
                    kind="salary",
                    amount=15000000,
                    bases=dict(split_base, so=0, opv=0),
                ),
            ]
        ]
        c["decisions"] = [
            dict(
                month=202501,
                warning="midMonthReview",
                document="certificate",
                date=20250116,
            )
        ]
        d = dict(
            register=dict(organization="KZ", employees=[dict(person="A", ledger=q)]),
            taxProfiles=[c],
            month=202501,
            asOf=20250201,
        )
        a = dict(
            document="application",
            payment="ipn",
            kind="basic",
            date=20250101,
            start=20250101,
            end=20251231,
        )
        b = dict(
            document="proof",
            payment="opv",
            kind="relief",
            date=20250116,
            start=20250116,
            end=20250131,
        )
        c["evidence"] = [dict(month=202501, proofs=[a, b], soleAgentConfirmed=True)]
        d["taxProofs"] = [
            dict(person="A", month=202501, proofs=["application", "proof"])
        ]
        self.assertEqual(rule("taxAcceptance", **d)["blocked"], [])
        b["date"] -= 1
        self.assertEqual(rule("taxAcceptance", **d)["blocked"], ["ref-A"])
        b["date"] += 2
        self.assertEqual(rule("taxAcceptance", **d)["blocked"], ["ref-A"])
        b["date"] -= 1
        d["taxProofs"][0]["proofs"][1] = "wrong"
        self.assertEqual(rule("taxAcceptance", **d)["blocked"], ["ref-A"])
        d["taxProofs"][0]["proofs"][1] = "proof"
        c["evidence"][0]["soleAgentConfirmed"] = False
        self.assertEqual(rule("taxAcceptance", **d)["blocked"], ["ref-A"])
        c["evidence"][0]["soleAgentConfirmed"] = True
        self.assertEqual(rule("taxAcceptance", **d)["blocked"], [])
        shifted = deepcopy(d)
        x, y = shifted["taxProfiles"][0]["bases"][0]
        x["bases"]["so"] -= 1
        y["bases"]["so"] += 1
        self.assertEqual(rule("taxAcceptance", **shifted)["blocked"], ["ref-A"])
        c["decisions"][0]["date"] = 20250202
        self.assertEqual(rule("taxAcceptance", **d)["blocked"], ["ref-A"])
        c["decisions"][0]["date"] = 20250116
        q["months"][0]["segments"][1]["evidence"] = "other"
        self.assertEqual(rule("taxAcceptance", **d)["blocked"], ["ref-A"])
        with self.assertRaisesRegex(ValueError, "taxCoverage"):
            rule("taxAcceptance", **dict(d, taxProfiles=[]))

    def test_december_2027_can_be_reviewed_after_the_close(self):
        q = ledger(row(202712, basic=False))
        c = tax_control("A", q, [control_month(202712)])
        d = dict(
            register=dict(organization="KZ", employees=[dict(person="A", ledger=q)]),
            taxProfiles=[c],
            month=202712,
            asOf=20280101,
        )
        self.assertEqual(rule("taxAcceptance", **d)["blocked"], [])

    def test_wrong_terminal_month(self):
        q = ledger(row(202601, basic=False))
        c = tax_control("A", q, [control_month(202601)])
        d = dict(
            register=dict(organization="KZ", employees=[dict(person="A", ledger=q)]),
            taxProfiles=[c],
            month=202602,
            asOf=20260301,
        )
        self.assertEqual(rule("taxAcceptance", **d)["blocked"], ["ref-A"])


def empty_benefits():
    return dict(orders=[], payments=[], sources=[], families=[])


def leave_gate():
    from test_p62_p63 import revisions
    from test_payroll import compute

    q = revisions()
    r = compute(q)
    refs = empty_benefits()
    refs["orders"] = [
        dict(
            request=q,
            expected=dict(balances=r["balances"], changes=r["changes"]),
            review=dict(
                date=20270301,
                document="check",
                warnings=["splitLeaveReview", "leaveInAdvance"],
            ),
        )
    ]
    refs["payments"] = [dict(person="P", reference="bank:1", **q["payments"][0])]
    rows = []
    for version, contract, amount in [
        ("initial", "C1", 1000000),
        ("initial", "C2", 500000),
        ("correction", "C2", 166667),
    ]:
        for kind in ["leave", "sickness"]:
            rows.append(
                dict(
                    person="P",
                    contract=contract,
                    order="L",
                    version=version,
                    origin=202702,
                    kind=kind,
                    value=amount,
                )
            )
    return dict(
        asOf=20270301,
        register=dict(
            organization="A", employees=[dict(person="P", contract="C1", ledger={})]
        ),
        inventory=dict(month=202702, benefits=refs, registers=rows, t13=[]),
    )


class BenefitGate(unittest.TestCase):
    def test_full_paid_revision_after_two_recalls_and_sickness(self):
        d = leave_gate()
        r = rule("benefitAcceptance", **d)
        self.assertEqual(r["postings"], 6)
        self.assertEqual(r["balance"], 2333334)
        regs = d["inventory"]["registers"]
        regs[-1]["value"] += 1
        regs[-2]["value"] -= 1
        with self.assertRaisesRegex(ValueError, "benefitPosting"):
            rule("benefitAcceptance", **d)

    def test_external_payment_cannot_return_with_another_id(self):
        from test_payroll import compute

        d = leave_gate()
        c = d["inventory"]["benefits"]
        order = c["orders"][0]
        q = order["request"]
        pay = q["payments"][0]
        q["payments"] = [dict(pay, amount=500000), dict(pay, id="P2", amount=500000)]
        c["payments"] = [dict(p, reference="bank:1", person="P") for p in q["payments"]]
        self.assertEqual(compute(q)["balances"], order["expected"]["balances"])
        with self.assertRaisesRegex(ValueError, "paymentReuse"):
            rule("benefitAcceptance", **d)
        c["payments"][1]["reference"] = "bank:2"
        q["payments"].append(deepcopy(q["payments"][0]))
        self.assertEqual(rule("benefitAcceptance", **d)["balance"], 2333334)
        c["payments"][1]["date"] += 1
        with self.assertRaisesRegex(ValueError, "paymentMismatch"):
            rule("benefitAcceptance", **d)

    def test_night_tail_on_leave_or_sick_date_and_stale_review(self):
        d = leave_gate()
        inv = d["inventory"]
        inv["t13"] = [
            dict(
                person="P",
                contract="C2",
                shift="N",
                date=20270131,
                start=1320,
                stop=1440,
            )
        ]
        self.assertEqual(rule("benefitAcceptance", **d)["postings"], 6)
        for date, start, stop in [(20270131, 1320, 1441), (20270202, 30, 31)]:
            inv["t13"][0].update(date=date, start=start, stop=stop)
            with self.assertRaisesRegex(ValueError, "workedDuringAbsence"):
                rule("benefitAcceptance", **d)
        inv["t13"] = []
        inv["benefits"]["orders"][0]["review"]["date"] = 20270228
        with self.assertRaisesRegex(ValueError, "benefitReview"):
            rule("benefitAcceptance", **d)

    def test_changed_history_or_unreconciled_overpayment(self):
        from test_payroll import compute

        d = leave_gate()
        entry = d["inventory"]["benefits"]["orders"][0]
        q = entry["request"]
        q["versions"][-1]["request"]["secondary"]["chain"][1]["benefits"]["history"][
            -1
        ]["gross"] //= 2
        with self.assertRaisesRegex(ValueError, "benefitRevisionMismatch"):
            rule("benefitAcceptance", **d)
        q["payments"][0]["amount"] += 1
        r = compute(q)
        entry["expected"] = dict(changes=r["changes"], balances=r["balances"])
        with self.assertRaisesRegex(ValueError, "overpaymentReview"):
            rule("benefitAcceptance", **d)


def source_gate(source, ym):
    from test_payroll import compute

    d = leave_gate()
    d["asOf"] = ym * 100 + 101 if ym % 100 != 12 else ym * 100 + 8901
    d["register"]["employees"][0]["ledger"] = dict(source=source)
    c = empty_benefits()
    c["sources"] = [dict(person="P", expected=compute(source))]
    d["inventory"].update(month=ym, benefits=c, registers=[])
    return d


class SourceGate(unittest.TestCase):
    def test_hiring_month_trip_preserves_the_base(self):
        from test_hiring_trip import june
        from test_benefits import request

        b = request({"average": {"id": "A", "date": 20260604}})
        b.update(hired=202606, history=[], salary=35200000)
        p = june()
        d = source_gate(dict(mode="close", period=p, benefits=b, advances=[]), 202606)
        c = d["inventory"]["benefits"]
        self.assertEqual(
            c["sources"][0]["expected"]["events"][0]["average"]["rate"], 1800000
        )
        self.assertEqual(rule("benefitAcceptance", **d)["sources"], 1)
        p["firstTrip"]["before"].update(excluded=100000, gross=5500000)
        with self.assertRaisesRegex(ValueError, "benefitSource"):
            rule("benefitAcceptance", **d)
        c["sources"] = []
        with self.assertRaisesRegex(ValueError, "benefitCoverage"):
            rule("benefitAcceptance", **d)

    def test_termination_and_advance_with_late_annual_bonus(self):
        from test_benefits import request, term, account, row

        b = request(term())
        b.update(
            hired=202610,
            history=[row(202610), row(202611)],
            bonuses=[
                dict(id="Y", kind="annual", first=202601, paid=202612, amount=24000000)
            ],
        )
        b["account"] = account()
        b["account"]["months"][0]["advances"] = [["A1", 2000000]]
        d = source_gate(b, 202612)
        c = d["inventory"]["benefits"]
        c["payments"] = [
            dict(
                id="A1",
                reference="bank:2",
                person="P",
                contract="C1",
                employer="A",
                month=202612,
                amount=2000000,
                date=20261210,
            )
        ]
        d["inventory"]["registers"] = [
            dict(kind="event", person="P", contract="C1", event="T", value=5000000)
        ]
        expected = c["sources"][0]["expected"]
        self.assertEqual(expected["settlements"][0]["due"], 27017500)
        self.assertEqual(rule("benefitAcceptance", **d)["postings"], 1)
        c["payments"][0]["amount"] += 1
        with self.assertRaisesRegex(ValueError, "paymentMismatch"):
            rule("benefitAcceptance", **d)
        c["payments"][0]["amount"] -= 1
        b["bonuses"][0]["paid"] = 202611
        with self.assertRaisesRegex(ValueError, "benefitSource"):
            rule("benefitAcceptance", **d)

    def test_child_grant_and_care_correction_require_the_actual_decision(self):
        from test_payroll import compute

        d = leave_gate()
        q = example("family-review")
        c = d["inventory"]["benefits"]
        c["families"] = [dict(person="P", request=q, expected=compute(q))]
        self.assertEqual(rule("benefitAcceptance", **d)["families"], 1)
        q["care"][0].pop("revision")
        c["families"][0]["expected"] = compute(q)
        with self.assertRaisesRegex(ValueError, "familyReview"):
            rule("benefitAcceptance", **d)


class RevisionYears(unittest.TestCase):
    def test_paid_leave_repriced_in_each_calendar_and_no_second_posting(self):
        from test_leave_breaks import jobs
        from test_payroll import compute

        for year in range(2023, 2028):
            m = year * 100 + 6
            job = jobs()["secondary"]
            del job["book"]
            b = job["benefits"]
            b["history"][0]["month"] = b["hired"] = m - 1
            b["events"][0]["leave"].update(start=m * 100 + 5, days=7)
            first = dict(mode="singleLeave", job=job)
            second = deepcopy(first)
            second["job"]["benefits"]["history"][0]["gross"] = 12000000
            due = 400000 if year == 2025 else 500000
            paid = dict(
                id="P1",
                contract="C2",
                employer="A",
                month=m,
                date=m * 100 + 2,
                amount=due * 5,
            )
            q = dict(
                mode="benefitRevisions",
                person="P",
                order="L",
                payments=[paid],
                versions=[
                    dict(id="v1", date=m * 100 + 1, request=first),
                    dict(id="v2", date=m * 100 + 101, parent="v1", request=second),
                ],
            )
            expected = dict(
                changes=compute(q)["changes"],
                balances=[
                    dict(
                        month=m,
                        contract="C2",
                        employer="A",
                        gross=due * 6,
                        paid=due * 5,
                        balance=due,
                    )
                ],
            )
            c = empty_benefits()
            c["orders"].append(dict(request=q, expected=expected))
            c["payments"].append(dict(paid, person="P", reference="bank-row1"))
            regs = [
                dict(
                    person="P",
                    contract="C2",
                    order="L",
                    origin=m,
                    version=v,
                    kind="leave",
                    value=value,
                )
                for v, value in [("v1", due * 5), ("v2", due)]
            ]
            d = dict(
                register=dict(
                    organization="A",
                    employees=[dict(person="P", contract="C2", ledger={})],
                ),
                asOf=m * 100 + 101,
                inventory=dict(month=m, benefits=c, registers=regs, t13=[]),
            )
            self.assertEqual(rule("benefitAcceptance", **d)["balance"], due)
            regs.append(deepcopy(regs[-1]))
            with self.assertRaisesRegex(ValueError, "duplicateBenefitPosting"):
                rule("benefitAcceptance", **d)


class CriticalBoundaries(unittest.TestCase):
    def test_trip_period_without_benefit_wrapper_cannot_overlap_attendance(self):
        from test_hiring_trip import june

        d = source_gate(june(), 202606)
        self.assertEqual(rule("benefitAcceptance", **d)["sources"], 1)
        d["inventory"]["t13"] = [
            dict(
                person="P",
                contract="C1",
                shift="ordinary",
                date=20260604,
                start=540,
                stop=541,
            )
        ]
        with self.assertRaisesRegex(ValueError, "workedDuringAbsence"):
            rule("benefitAcceptance", **d)
        d["inventory"]["t13"] = []
        d["inventory"]["benefits"]["sources"] = []
        with self.assertRaisesRegex(ValueError, "benefitCoverage"):
            rule("benefitAcceptance", **d)

    def test_decisions_do_not_replace_gph_payment_or_the_service_base(self):
        from test_tax_decisions import mixed
        from test_open_2026 import facts

        m = mixed(
            202502, 62222300, 3888900, socialLimit="shared", facts=facts(20250208)
        )
        m["serviceAct"] = dict(signedOn=20250208, document="act")
        q = ledger(m)
        ref = tax_control(
            "A",
            q,
            [
                dict(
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
            ],
        )
        wage = ref["bases"][0][0]
        wage.update(amount=62222300, bases=dict.fromkeys(wage["bases"], 62222300))
        wage["bases"]["oppv"] = 0
        fee = dict.fromkeys(wage["bases"], 0)
        fee.update(vosms=3888900, so=3888900, opv=3888900, ipn=3888900)
        ref["bases"][0].append(
            dict(id="@fee", rule="gph", kind="services", amount=3888900, bases=fee)
        )
        ref["receipts"] = [
            dict(month=202502, date=20250210, document="ord", amount=3888900)
        ]
        ref["approved"]["receipts"] = deepcopy(ref["receipts"])
        ref["decisions"] = [
            dict(month=202502, date=20250228, document="M", warning=w)
            for w in ("mixedLimitReview", "socialRoundingReview")
        ]
        ref["evidence"] = [
            dict(
                month=202502,
                soleAgentConfirmed=True,
                proofs=[
                    dict(
                        document="ap",
                        kind="basic",
                        payment="ipn",
                        date=20250201,
                        start=20250101,
                        end=20251231,
                    )
                ],
            )
        ]
        d = dict(
            month=202502,
            asOf=20250301,
            register=dict(organization="KZ", employees=[dict(person="A", ledger=q)]),
            taxProfiles=[ref],
            taxProofs=[dict(person="A", month=202502, proofs=["ap"])],
        )
        self.assertEqual(rule("taxAcceptance", **d)["blocked"], [])
        fee["so"] -= 1
        self.assertEqual(rule("taxAcceptance", **d)["blocked"], ["ref-A"])
        fee["so"] += 1
        ref["receipts"][0]["amount"] -= 1
        ref["approved"]["receipts"] = deepcopy(ref["receipts"])
        self.assertEqual(rule("taxAcceptance", **d)["blocked"], ["ref-A"])

    def test_foreign_tax_and_social_coverage_are_distinct_for_each_year(self):
        from test_extended import foreign

        for y, sn in enumerate([2850000, 2850000, 3300000, 1800000, 1800000], 2023):
            ym = y * 100 + 1
            q = ledger(foreign(ym))
            ref = tax_control(
                "A",
                q,
                [
                    dict(
                        control_month(ym),
                        opv=0,
                        vosms=0,
                        oosms=0,
                        opvr=0,
                        so=0,
                        taxable=30000000,
                        ipn=3000000,
                        net=27000000,
                        sn=sn,
                    )
                ],
            )
            ref["bases"][0][0]["bases"].update(vosms=0, so=0, opvr=0, opv=0, oosms=0)
            proof = dict(
                kind="residence",
                payment="ipn",
                document="residence",
                date=ym * 100 + 1,
                start=ym * 100 + 1,
                end=ym * 100 + 31,
            )
            ref["evidence"] = [
                dict(
                    month=ym,
                    proofs=[
                        proof,
                        dict(proof, kind="relief", payment="so", document="coverage"),
                    ],
                )
            ]
            d = dict(
                register=dict(
                    organization="KZ", employees=[dict(person="A", ledger=q)]
                ),
                taxProfiles=[ref],
                month=ym,
                asOf=y * 10000 + 201,
                taxProofs=[
                    dict(person="A", month=ym, proofs=["residence", "coverage"])
                ],
            )
            self.assertEqual(rule("taxAcceptance", **d)["blocked"], [])
            ref["evidence"][0]["proofs"].pop()
            d["taxProofs"][0]["proofs"].pop()
            self.assertEqual(rule("taxAcceptance", **d)["blocked"], ["ref-A"])

    def test_full_month_relief_needs_full_validity_and_the_same_document(self):
        q = ledger(
            row(
                202602, status="ageOnly", evidence="E", basic=False, statusFrom=20240201
            ),
            birth=1960,
        )
        ref = tax_control(
            "A",
            q,
            [
                dict(
                    control_month(202602),
                    opv=0,
                    so=0,
                    opvr=0,
                    sn=1764000,
                    taxable=29400000,
                    ipn=2940000,
                    net=26460000,
                )
            ],
        )
        ref["bases"][0][0]["bases"].update(so=0, opvr=0, opv=0)
        proof = dict(
            kind="relief",
            payment="opv",
            document="E",
            start=20240201,
            end=20260228,
            date=20260201,
        )
        ref["evidence"] = [dict(month=202602, proofs=[proof])]
        d = dict(
            register=dict(organization="KZ", employees=[dict(person="A", ledger=q)]),
            taxProfiles=[ref],
            month=202602,
            asOf=20260301,
            taxProofs=[dict(person="A", month=202602, proofs=["E"])],
        )
        self.assertEqual(rule("taxAcceptance", **d)["blocked"], [])
        proof["end"] -= 1
        self.assertEqual(rule("taxAcceptance", **d)["blocked"], ["ref-A"])
        proof["end"] += 1
        proof["document"] = d["taxProofs"][0]["proofs"][0] = "another"
        self.assertEqual(rule("taxAcceptance", **d)["blocked"], ["ref-A"])


class Examples(unittest.TestCase):
    def test_public_preflights_and_annual_opening(self):
        from test_payroll import compute

        q = example("p77-tax")
        self.assertEqual(compute(q)["result"], {"blocked": []})
        data = q["data"]
        ledger_input = data["register"]["employees"][0]["ledger"]
        ledger_input["opening"]["tax"] = 1
        ledger_input["openingSource"] = "prior"
        c = data["taxProfiles"][0]
        c["approved"]["ledger"] = deepcopy(ledger_input)
        c["expected"][0]["ytdTax"] += 1
        self.assertEqual(compute(q)["result"]["blocked"], ["ref-A"])
        exit_case = example("p78-exit")
        self.assertEqual(compute(exit_case)["result"]["postings"], 1)
        employee = exit_case["data"]["register"]["employees"][0]
        self.assertEqual(compute(employee["ledger"])["months"][0]["paid"], 2000000)
