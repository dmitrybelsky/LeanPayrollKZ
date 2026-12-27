"""P32 13–14. Public Lean, register and settlement tests in tiyn."""

import json
import unittest

from test_extended import agreement, compute, foreign, ledger, report, row, services
from test_settlement import invoke, result, sample


def dual(ym, wage=2595000000, fee=1297500000, **options):
    x = foreign(ym, wage, **options)
    x["services"] = services(
        fee,
        facts=dict(
            signedOn=ym * 100 + 1,
            jobFunction=False,
            personalSubordination=False,
            wage=False,
        ),
    )
    return x


class Nonresident(unittest.TestCase):
    def test_service_does_not_use_salary_threshold(self):
        for year in range(2023, 2028):
            ym = year * 100 + 1
            a, b = compute(ledger(dual(ym), foreign(ym + 1, 1500000000)))["months"]
            self.assertEqual(
                (a["slip"]["ipn"], a["services"]["ipn"]), (519000000, 259500000)
            )
            self.assertEqual(a["slip"]["closing"]["taxable"], 2595000000)
            self.assertEqual(a["slip"]["taxable"], 3892500000)
            self.assertEqual(a["slip"]["net"], 3373500000)
            if year >= 2026:
                self.assertEqual(a["scale"]["annualIPN"], 259500000)
                self.assertEqual(b["scale"]["prior"], 2595000000)
            self.assertEqual(
                b["slip"]["ipn"],
                {2026: 170937500, 2027: 155297500}.get(year, 150000000),
            )

    def test_same_trip_different_articles(self):
        for end, wage_tax, fee_tax in [
            (20260701, 0, 0),
            (20260702, 0, 2000000),
            (20260703, 3000000, 2000000),
        ]:
            z = agreement("CN", end)
            m = dual(202607, 30000000, 10000000, treaty=z)
            m["services"]["treaty"] = dict(z)
            m["matrix"] = True
            a = compute(ledger(m))["months"][0]
            self.assertEqual(
                (a["treaty"]["article"], a["services"]["treaty"]["article"]), (15, 14)
            )
            self.assertEqual(
                (a["slip"]["ipn"], a["services"]["ipn"]), (wage_tax + fee_tax, fee_tax)
            )
            self.assertEqual(a["matrix"]["totals"]["ipn"], wage_tax * 10 + fee_tax * 5)
            self.assertEqual(a["scale"]["lower"], wage_tax * 10)
        m["services"]["treaty"] = agreement("CN", 20260701)
        self.assertEqual(compute(ledger(m))["error"], "inconsistentTreatyHistory")

    def test_correct_presence_once_for_both_articles_and_following_wages(self):
        d = sample([202607, 202608])
        z = agreement("CN", 20260702, received=20260731)
        m = dual(202607, 2000000000, 10000000, treaty=z)
        m["services"]["treaty"] = dict(z)
        d["register"]["employees"][0]["ledger"] = ledger(m, foreign(202608, 2000000000))
        d["corrections"] = [
            dict(
                id="travel",
                date=20260901,
                person="A",
                reason="border report",
                presence=dict(
                    country="CN", previous=z["stays"], stays=[[20260101, 20260703]]
                ),
            )
        ]
        r = result(d)
        self.assertEqual([e["ipn"] for e in r["taxReplay"]], [200000000, 16187500])
        self.assertEqual(r["accounts"][0]["services"]["treaty"]["days"], 184)
        self.assertEqual(r["accounts"][1]["scale"]["prior"], 2000000000)
        self.assertEqual(r["versions"][0]["presence"]["years"][0]["fromDays"], 183)
        self.assertEqual(r["versions"][0]["presence"]["years"][0]["toDays"], 184)
        self.assertIn("Дни пребывания", invoke(d, "--html").stdout)
        d["corrections"][0]["presence"]["previous"] = []
        self.assertIn("stalePresence", invoke(d).stdout)

    def test_late_residence_changes_mixed_fee_and_progression_without_cash(self):
        for year in range(2023, 2028):
            ym = year * 100 + 1
            d = sample([ym])
            d["asOf"] = year * 10000 + 331
            d["register"]["employees"][0]["ledger"] = ledger(
                dual(ym, 30000000, 10000000)
            )
            d["corrections"] = [
                dict(
                    id="R",
                    date=year * 10000 + 313,
                    person="A",
                    reason="certificate",
                    residence=dict(
                        fromMonth=ym,
                        throughMonth=ym,
                        previous="nonresident",
                        crossBorder=foreign(ym, tax="resident")["crossBorder"],
                    ),
                )
            ]
            r = result(d)
            self.assertEqual(r["taxReplay"][0]["ipn"], -1000000)
            self.assertEqual(r["accounts"][0]["paid"], 0)
            self.assertEqual(r["accounts"][0]["services"]["ipn"], 1000000)
            self.assertEqual(
                r["versions"][0]["routes"][0]["after"],
                "200.05" if year >= 2026 else "200.02",
            )

    def test_annual_trace_has_alternative_for_status_change_and_no_fee_carry(self):
        jan = foreign(202601, 3000000000, tax="resident")
        feb = dual(202602, 1000000000, 50000000)
        feb["residenceChange"] = dict(
            previous="resident",
            effective=20260201,
            confirmedOn=20260320,
            document="confirmation",
        )
        mar = foreign(202603, 3000000000)
        a, b, c = compute(ledger(jan, feb, mar))["months"]
        self.assertEqual(b["slip"]["ipn"], 126187500)
        f = b["foreignAudit"]
        self.assertEqual(
            (f["calendarYear"], f["wageTax"], f["serviceTax"]),
            (2026, 116187500, 10000000),
        )
        self.assertEqual(
            (f["nonresidentOnlyPrior"], f["nonresidentOnlyTax"]), (0, 100000000)
        )
        self.assertEqual(c["foreignAudit"]["nonresidentOnlyTax"], 316187500)
        self.assertEqual(c["foreignAudit"]["nonresidentOnlyPrior"], 1000000000)
        self.assertEqual(c["scale"]["prior"], 4000000000)


def mixed_sector(ym, kind, ordinary=20000000, special=10000000, **kwargs):
    a = ym * 100
    parts = [
        dict(
            id="W",
            start=a + 1,
            stop=a + 15,
            kind="ordinary",
            amount=ordinary,
            document="T",
        ),
        dict(
            id="S", start=a + 16, stop=a + 28, kind=kind, amount=special, document="P"
        ),
    ]
    return row(
        ym,
        ordinary + special,
        basic=False,
        matrix=True,
        sector=dict(
            kind=kind, start=a + 16, stop=a + 28, document="D", parts=parts, **kwargs
        ),
    )


class Sectors(unittest.TestCase):
    def test_new_code_excludes_hub_wages_before_nonresident_progression(self):
        from test_extended import international

        for ym in [202501, 202601, 202701]:
            m = mixed_sector(ym, "hub", 3000000000, 1500000000)
            m["crossBorder"] = international()
            if ym < 202601:
                self.assertEqual(compute(ledger(m))["error"], "sectorReview")
                continue
            next_month = foreign(ym + 1, 1500000000)
            a, b = compute(ledger(m, next_month))["months"]
            self.assertEqual(
                (a["slip"]["ipn"], a["slip"]["sn"]), (300000000, 180000000)
            )
            self.assertEqual(b["scale"]["prior"], 3000000000)
            m["sector"].update(start=ym * 100 + 1, stop=ym * 100 + 31)
            del m["sector"]["parts"]
            a, b = compute(ledger(m, next_month))["months"]
            self.assertEqual(
                (a["slip"]["ipn"], a["slip"]["sn"], b["scale"]["prior"]), (0, 0, 0)
            )

    def test_taxable_travel_excess_cannot_exceed_park_expenses(self):
        m = mixed_sector(202501, "park", priorityCosts=21000000, totalCosts=30000000)
        m["expenses"] = [
            dict(
                id="D",
                kind="domestic",
                date=20250104,
                firstDay=20250104,
                amount=2359200,
                evidence="trip",
            )
        ]
        m["sector"]["parts"][0]["items"] = ["D"]
        self.assertTrue(compute(ledger(m))["months"][0]["sectorAudit"]["parkRelief"])
        m["expenses"][0]["amount"] += 1
        self.assertEqual(compute(ledger(m))["error"], "sectorReview")

    def test_part_identification_and_limits(self):
        for patch, error in [
            (dict(id="W"), "invalidSectorPart"),
            (dict(amount=10000001), "sectorMismatch"),
            (dict(start=20260115), "sectorDates"),
            (dict(document=" "), "invalidSectorPart"),
            (dict(kind="park"), "invalidSectorPart"),
        ]:
            m = mixed_sector(202601, "grant")
            m["sector"]["parts"][1].update(patch)
            self.assertEqual(compute(ledger(m))["error"], error)
        m = mixed_sector(202601, "agriculture", 400000000, 400000000)
        r = compute(ledger(m))["months"][0]
        self.assertEqual(
            (r["slip"]["opv"], r["slip"]["vosms"], r["slip"]["so"]),
            (42500000, 3400000, 2975000),
        )
        self.assertEqual(r["sectorAudit"]["opvSpecial"], 21250000)

    def test_grant_exclusion_and_one_monthly_social_offset(self):
        for ym, sn in [
            (202301, 727000),
            (202307, 727000),
            (202401, 727000),
            (202501, 586000),
            (202601, 1584000),
            (202701, 1584000),
        ]:
            m = mixed_sector(ym, "grant")
            a = compute(ledger(m))["months"][0]
            self.assertEqual((a["slip"]["sn"], a["slip"]["ipn"]), (sn, 2640000))
            self.assertEqual(
                a["matrix"]["totals"]["sn"], 20000000 if ym < 202601 else 30000000
            )
            self.assertEqual(a["sectorAudit"]["ordinaryBase"], 17600000)
            self.assertEqual(
                a["sectorAudit"]["specialBase"], 0 if ym < 202601 else 8800000
            )
            self.assertEqual(a["sectorAudit"]["opvSpecial"], 1000000)
            self.assertIn("sectorSplitReview", a["warnings"])

    def test_agro_and_park_only_reduce_the_documented_share(self):
        for ym, expected, park in [
            (202301, 1198300, 1042000),
            (202501, 1191400, 1036000),
            (202601, 1214400, 1584000),
        ]:
            m = mixed_sector(ym, "agriculture")
            if ym < 202601:
                m["agroRelief"] = True
            a = compute(ledger(m))["months"][0]
            self.assertEqual(a["slip"]["sn"], expected)
            x = mixed_sector(ym, "park", priorityCosts=70000000, totalCosts=100000000)
            x["sector"]["start"] = ym * 100 + 27
            if ym >= 202601:
                self.assertEqual(compute(ledger(x))["error"], "sectorDates")
                x["sector"]["start"] = ym * 100 + 16
            b = compute(ledger(x))["months"][0]
            self.assertEqual(b["slip"]["sn"], park)
            self.assertEqual(b["matrix"]["totals"]["sn"], 30000000)
            x["sector"]["priorityCosts"] -= 1
            self.assertEqual(
                compute(ledger(x))["months"][0]["slip"]["sn"],
                compute(ledger(row(ym, basic=False)))["months"][0]["slip"]["sn"],
            )
        m = mixed_sector(202601, "agriculture", 1000000, 1000000)
        a = compute(ledger(m))["months"][0]
        self.assertEqual(a["slip"]["sn"], 236145)
        self.assertEqual(
            a["sectorAudit"]["ordinaryBase"] + a["sectorAudit"]["specialBase"], 6055000
        )

    def test_hub_only_relieves_the_covered_part(self):
        from test_extended import international

        for ym, sn_kz, sn_kg in [
            (202301, 1582000, 727000),
            (202501, 1576000, 586000),
            (202601, 1596000, 1056000),
        ]:
            for code, sn in [("KZ", sn_kz), ("KG", sn_kg)]:
                m = mixed_sector(ym, "hub")
                if code != "KZ":
                    m["crossBorder"] = international(
                        tax="resident", citizenship="KG", social="eaeu"
                    )
                a = compute(ledger(m))["months"][0]
                s = a["slip"]
                self.assertEqual(
                    (s["taxable"], s["ipn"], s["opv"]), (17600000, 1760000, 3000000)
                )
                self.assertEqual(
                    (s["vosms"], s["oosms"], s["sn"]), (400000, 600000, sn)
                )
                self.assertEqual(
                    (s["net"], s["closing"]["taxable"]), (24840000, 17600000)
                )
                self.assertEqual(a["matrix"]["totals"]["ipn"], 20000000)
                self.assertEqual(a["matrix"]["totals"]["so"], 30000000)
                self.assertEqual(
                    a["matrix"]["totals"]["sn"], 30000000 if code == "KZ" else 20000000
                )

    def test_reimbursements_and_earnings_must_be_assigned_once(self):
        from test_extras import line

        m = mixed_sector(202601, "hub")
        m["earnings"] = [
            line("B", "bonus", amount=5000000),
            line("F", "funeral", amount=1000000),
        ]
        m["expenses"] = [
            dict(id="R", kind="fare", amount=3500000, date=20260121, evidence="ticket"),
            dict(
                id="D",
                kind="domestic",
                date=20260104,
                firstDay=20260104,
                amount=3000000,
                evidence="trip",
            ),
        ]
        ordinary, hub = m["sector"]["parts"]
        ordinary["items"] = ["D", "F"]
        hub["items"] = ["B", "R"]
        a = compute(ledger(m))["months"][0]
        rows = {i["id"]: i["bases"] for i in a["matrix"]["lines"]}
        self.assertEqual(a["slip"]["gross"], 42500000)
        self.assertEqual(a["sectorAudit"]["special"], 15000000)
        self.assertEqual(sum(rows["R"].values()), 0)
        self.assertEqual(rows["D"]["ipn"], 405000)
        self.assertEqual((rows["B"]["ipn"], rows["B"]["opv"]), (0, 5000000))
        self.assertEqual((rows["F"]["sn"], rows["F"]["opv"]), (1000000, 0))
        self.assertEqual(a["slip"]["opv"], 3540500)
        self.assertEqual(a["slip"]["vosms"], 408100)
        self.assertEqual(a["slip"]["sn"], 1947384)
        for invalid in (["B"], ["B", "R", "R"], ["B", "R", "D"], ["B", "R", "no"]):
            hub["items"] = invalid
            self.assertIn("error", compute(ledger(m)))

    def test_separate_agricultural_form_lines(self):
        from test_settlement import year_data

        for year, regular, agro in [
            (2023, 10420, 1563),
            (2024, 10420, 1563),
            (2025, 10360, 1554),
            (2026, 10560, 1584),
        ]:
            d = year_data(year, 3)
            m = mixed_sector(year * 100 + 1, "agriculture")
            if year < 2026:
                m["agroRelief"] = True
            d["register"]["employees"][0]["ledger"]["months"][0] = m
            r = result(d)
            f = r["forms"][0]["lines"]
            self.assertEqual((f["200.00.005"][0], f["200.00.006"][0]), (regular, agro))
            a = r["accounts"][0]
            self.assertEqual(
                a["sectorAudit"]["ordinaryTax"] + a["sectorAudit"]["specialTax"],
                a["sn"],
            )


class Evidence(unittest.TestCase):
    def test_service_certificate_reprices_only_fee_and_preserves_paid_amounts(self):
        from test_settlement import year_data

        d = year_data(2026, 3)
        d["asOf"] = 20260430
        m = dual(202601, 30000000, 10000000)
        d["register"]["employees"][0]["ledger"] = ledger(
            m, foreign(202602), foreign(202603)
        )
        d["events"] = [
            dict(
                id="B",
                kind="payment",
                date=20260131,
                person="A",
                basis="statement",
                paidIncome=40000000,
                ipn=5000000,
                amount=35000000,
                opv=0,
                parts=[
                    dict(
                        id="W",
                        period="2026-01",
                        incomeType="wage",
                        paidIncome=30000000,
                        amount=27000000,
                        ipn=3000000,
                        opv=0,
                    ),
                    dict(
                        id="S",
                        period="2026-01",
                        incomeType="contract",
                        paidIncome=10000000,
                        amount=8000000,
                        ipn=2000000,
                        opv=0,
                    ),
                ],
            )
        ]
        proof = agreement(
            "CN", 20260131, workDay=20260101, paidOn=20260131, received=20260301
        )
        d["corrections"] = [
            dict(
                id="C",
                person="A",
                date=20260301,
                reason="certificate",
                treatyChange=dict(
                    month=202601, incomeType="contract", previous=None, treaty=proof
                ),
            )
        ]
        r = result(d)
        self.assertEqual(r["taxReplay"][0]["ipn"], -2000000)
        self.assertEqual(
            (r["accounts"][0]["ipn"], r["accounts"][0]["ipnPaid"]), (3000000, 5000000)
        )
        self.assertEqual(
            r["forms"][0]["residenceAudit"][0]["serviceTreaty"]["article"], 14
        )
        self.assertNotIn("treatyPaymentReview", r["warnings"])
        self.assertEqual(r["forms"][0]["persons"][1]["columns"]["W"], 20000)
        d["funds"] = dict(
            opening=[], transfers=[], allocations=[dict(payment="W", amounts={})]
        )
        r = result(d)
        self.assertEqual(r["funds"]["byFund"]["ipn"]["amount"], 3000000)
        self.assertEqual(r["accounts"][0]["ipnPaid"], 5000000)
        self.assertIn("fundRevisionReview", r["warnings"])
        d["corrections"][0]["date"] = 20260228
        self.assertIn("futureTreatyEvidence", invoke(d).stdout)
        d["corrections"][0]["date"] = 20260301
        del d["funds"]
        d["forms"] = []
        bank = d["events"][0]
        for entry in (bank, bank["parts"][1]):
            entry["amount"] += 2000000
            entry["ipn"] -= 2000000
        self.assertIn("splitExceedsAccrual", invoke(d).stdout)

    def test_residence_removes_previous_foreign_treaty(self):
        d = sample([202601])
        m = dual(202601, 30000000, 10000000)
        m["services"]["treaty"] = agreement(
            "CN", 20260131, workDay=20260101, paidOn=20260131, received=20260201
        )
        d["register"]["employees"][0]["ledger"] = ledger(m)
        d["corrections"] = [
            dict(
                id="R",
                date=20260301,
                person="A",
                reason="residence",
                residence=dict(
                    fromMonth=202601,
                    throughMonth=202601,
                    previous="nonresident",
                    crossBorder=foreign(202601, tax="resident")["crossBorder"],
                ),
            )
        ]
        r = result(d)
        self.assertNotIn("treaty", r["accounts"][0]["services"])
        self.assertEqual(r["taxReplay"][0]["ipn"], 1000000)

    def test_reports_explain_sources_and_monthly_objects(self):
        m = dual(202607, 30000000, 10000000)
        m["services"]["treaty"] = agreement("CN", 20260701)
        h = report(json.dumps(ledger(m)))
        for text in (
            "календарный год",
            "ИПН с зарплаты",
            "ГПХ · ст. 14",
            "Освобождение по услугам",
        ):
            self.assertIn(text, h.stdout)
        x = mixed_sector(202601, "agriculture")
        x["sector"]["parts"][1]["document"] = "<ref>"
        h = report(json.dumps(ledger(x)))
        for text in (
            "Обычная деятельность",
            "Льготная часть",
            "&lt;ref&gt;",
            "10 560",
            "1 584",
        ):
            self.assertIn(text, h.stdout)
