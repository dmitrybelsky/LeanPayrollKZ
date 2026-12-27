"""Public payroll ledger and 1C adapter contracts."""

import unittest

from test_extended import claim
from test_payroll import compute
from test_taxes import ledger, row


class Industry(unittest.TestCase):
    def test_agro_monthly_minimum_and_caps(self):
        for ym, low, high in [
            (202301, 64155, 4575600),
            (202401, 58061, 4456800),
            (202501, 54158, 4991400),
        ]:
            for amount, expected in [(0, 0), (5000000, low), (200000000, high)]:
                x = row(
                    ym, amount, regime="agriculture", evidence="SNR", agroRelief=True
                )
                self.assertEqual(
                    compute(ledger(x))["months"][0]["slip"]["sn"], expected
                )

    def test_agriculture_after_social_offset(self):
        for year, sn in zip(
            range(2023, 2028), (468900, 468900, 466200, 475200, 475200)
        ):
            month = row(
                year * 100 + 1, regime="agriculture", evidence="FARM", basic=False
            )
            if year < 2026:
                month["agroRelief"] = True
            result = compute(ledger(month))["months"][0]
            normal = compute(ledger(row(year * 100 + 1, basic=False)))["months"][0]
            self.assertEqual(result["slip"]["sn"], sn)
            self.assertEqual(
                result["employer"] - normal["employer"], sn - normal["slip"]["sn"]
            )
            self.assertEqual(result["slip"]["net"], normal["slip"]["net"])

    def test_election_only_for_old_special_regime(self):
        for month, opts in [(202512, {}), (202601, {"agroRelief": True})]:
            self.assertEqual(
                compute(ledger(row(month, regime="agriculture", evidence="F", **opts)))[
                    "error"
                ],
                "agricultureReview",
            )


class Conventions(unittest.TestCase):
    def test_employment_and_independent_services(self):
        for code in "AM BY KG IN TR DE GB TJ GE AZ".split():
            with self.subTest(country=code):
                work = compute(ledger(claim(code)))["months"][0]
                self.assertEqual(work["treaty"]["article"], 14 if code == "AM" else 15)
                self.assertEqual(work["slip"]["ipn"], 0)
                for opts in (
                    dict(localEmployer=True),
                    dict(localCost=True),
                    dict(end=20260703),
                ):
                    self.assertEqual(
                        compute(ledger(claim(code, **opts)))["months"][0]["slip"][
                            "ipn"
                        ],
                        3000000,
                    )
                if code in ("AM", "BY"):
                    self.assertEqual(
                        compute(ledger(claim(code, True)))["error"], "independentReview"
                    )
                    continue
                for day in (1, 2, 3):
                    service = compute(ledger(claim(code, True, 20260700 + day)))[
                        "months"
                    ][0]
                    exempt = code in ("KG", "TR") or day < (2 if code == "IN" else 3)
                    self.assertEqual(service["slip"]["ipn"], 0 if exempt else 6000000)
                fixed = compute(ledger(claim(code, True, fixedBase=True)))["months"][0]
                self.assertEqual(fixed["slip"]["ipn"], 6000000)


class SectorWages(unittest.TestCase):
    def test_grant_wages_keep_ipn_and_lose_sn_exclusion_in_2026(self):
        for year in range(2023, 2028):
            ym = year * 100 + 1
            grant = dict(kind="grant", start=20230101, stop=20271231, document="G")
            result = compute(ledger(row(ym, sector=grant, matrix=True)))["months"][0]
            normal = compute(ledger(row(ym)))["months"][0]["slip"]
            self.assertEqual(result["slip"]["sn"], 0 if year < 2026 else normal["sn"])
            self.assertEqual(
                result["matrix"]["totals"]["sn"], 0 if year < 2026 else 30000000
            )
            self.assertEqual(result["slip"]["ipn"], normal["ipn"])

    def test_resident_hub_wages(self):
        from test_extended import international

        for year in range(2023, 2028):
            ym = year * 100 + 1
            hub = dict(kind="hub", start=20230101, stop=20271231, document="H")
            for citizen in ["KZ", "KG"]:
                x = row(ym, basic=False, sector=hub, matrix=True)
                if citizen == "KG":
                    x["crossBorder"] = international(
                        tax="resident", citizenship="KG", social="eaeu"
                    )
                r = compute(ledger(x))["months"][0]
                s = r["slip"]
                self.assertEqual(
                    (
                        s["net"],
                        s["opv"],
                        s["ipn"],
                        s["taxable"],
                        s["oosms"],
                        s["vosms"],
                    ),
                    (27000000, 3000000, 0, 0, 0, 0),
                )
                self.assertEqual(s["so"], 945000 if year < 2025 else 1350000)
                self.assertEqual(s["sn"], 1620000 if citizen == "KZ" else 0)
                self.assertEqual(
                    r["matrix"]["totals"]["sn"], 30000000 if citizen == "KZ" else 0
                )
                self.assertEqual(r["matrix"]["totals"]["ipn"], 0)

    def test_hub_requires_complete_qualified_month(self):
        from test_extended import international

        hub = dict(kind="hub", start=20240201, stop=20240229, document="H")
        for invalid in (dict(start=20240202), dict(stop=20240228), dict(document=" ")):
            self.assertEqual(
                compute(ledger(row(202402, basic=False, sector=dict(hub, **invalid))))[
                    "error"
                ],
                "sectorReview",
            )
        x = row(202402, basic=False, sector=hub)
        self.assertEqual(
            compute(ledger(dict(x, crossBorder=international())))["error"],
            "sectorReview",
        )
        months = compute(ledger(row(202401), x, row(202403)))["months"]
        self.assertEqual(months[0]["slip"]["closing"], months[1]["slip"]["closing"])

    def test_tax_year_windows_include_later_visit(self):
        x = claim("IN", True, stays=[[20260701, 20260701], [20270301, 20270831]])
        decision = compute(ledger(x))["months"][0]["treaty"]
        self.assertEqual((decision["days"], decision["exempt"]), (184, False))

    def test_report_shows_basis(self):
        import json

        from test_report import report

        hub = dict(kind="hub", start=20230101, stop=20271231, document="<x>")
        html = report(json.dumps(ledger(row(202302, basic=False, sector=hub))))
        self.assertTrue("Astana Hub" in html.stdout and "&lt;x&gt;" in html.stdout)

    def test_employer_exemptions_do_not_exempt_worker(self):
        for ym in [202301, 202307, 202402, 202512, 202601, 202712]:
            for regime in ["specialized", "retail", "farmSpecial"]:
                x = row(ym, regime=regime, evidence="registered", matrix=True)
                result = compute(ledger(x))
                if regime == "retail" and ym >= 202601:
                    self.assertEqual(result["error"], "unsupportedProfile")
                    continue
                a = result["months"][0]
                self.assertEqual((a["slip"]["sn"], a["matrix"]["totals"]["sn"]), (0, 0))
                self.assertEqual(
                    a["slip"]["net"],
                    compute(ledger(row(ym)))["months"][0]["slip"]["net"],
                )

    def test_park_priority_expenses_at_seventy_percent(self):
        sector = dict(
            kind="park",
            start=20230125,
            stop=20271231,
            document="PIT",
            priorityCosts=70000000,
            totalCosts=100000000,
        )
        for ym in (202301, 202407, 202512, 202601, 202712):
            for amount in (69999999, 70000000):
                x = row(ym, sector=dict(sector, priorityCosts=amount), matrix=True)
                result = compute(ledger(x))["months"][0]
                self.assertEqual(
                    result["slip"]["sn"] == 0, ym < 202601 and amount == 70000000
                )
                self.assertEqual(result["matrix"]["totals"]["sn"], 30000000)
        bad = row(202501, sector=dict(sector, totalCosts=0))
        self.assertEqual(compute(ledger(bad))["error"], "sectorReview")
