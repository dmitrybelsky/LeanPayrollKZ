"""2025 head-office checks via the original public declaration CLI."""

import unittest
from test_isna_evidence import reconcile


class Control016(unittest.TestCase):
    def test_annual_x_exceeds_all_three_months_before_including_ag(self):
        r = reconcile("expanded")
        data = r["evidence"]["control016"]
        self.assertFalse(data["fixedAmountsPass"])
        self.assertEqual(data["serverStatus"], "unverified")
        self.assertEqual(data["blockedPeriods"], [1, 2, 3, 4])
        for q, values in zip(r["quarters"], data["periods"], strict=True):
            failed = [t for t in q["controls"]["checks"] if not t["passed"]]
            self.assertEqual(
                [(t["line"], t["source"]) for t in failed],
                [("01.016", "KGD25:02.AG+05.X")],
            )
            self.assertEqual(values["monthSumTiyn"], 79200000)
            self.assertIsNone(values["agTiyn"])
            self.assertFalse(values["liquidationQ1"])
        self.assertEqual(
            [p["xTiyn"] for p in data["periods"]], [None, None, None, 316800000]
        )
        self.assertEqual(
            [p["requiredAgTiyn"] for p in data["periods"]],
            [79200000] * 3 + [-237600000],
        )
        self.assertEqual(data["periods"][3]["minimumExcessTiyn"], 237600000)
        self.assertFalse(data["periods"][3]["nonnegativeAgPossible"])
        self.assertFalse(r["localPassed"])

    def test_order_39_months_and_annual_05_are_independent_of_literal_rule(self):
        r = reconcile("expanded")
        control = r["evidence"]["control016"]
        self.assertTrue(control["periodReconciliationPassed"])
        self.assertEqual(control["annualFromMonthsTiyn"], 316800000)
        self.assertEqual(control["annualFromAnnexesTiyn"], 316800000)
        self.assertEqual(control["priorDomesticTiyn"], 237600000)
        self.assertEqual(control["q4AnnualOverhangTiyn"], 237600000)
        self.assertFalse(control["fixedAmountsPass"])
        self.assertFalse(r["filingVerified"])

        incomplete = reconcile("source")["evidence"]["control016"]
        self.assertFalse(incomplete["periodReconciliationPassed"])
        self.assertIsNone(incomplete["annualFromMonthsTiyn"])
        self.assertIsNone(incomplete["priorDomesticTiyn"])
        self.assertEqual(incomplete["incompletePeriods"], [1, 2, 3])
        self.assertEqual(incomplete["blockedPeriods"], [4])

    def test_explicit_zero_is_detected_but_cannot_resolve_annual_conflict(self):
        def zero(docs):
            for row in docs[1]["fnoContent"]["application_02"]:
                row["AG"] = 0

        r = reconcile("expanded", zero)
        c = r["evidence"]["control016"]
        self.assertEqual(c["periods"][1]["agTiyn"], 0)
        self.assertIsNone(c["periods"][3]["agTiyn"])
        self.assertEqual(c["blockedPeriods"], [1, 2, 3, 4])
        self.assertFalse(r["localPassed"])

    def test_arithmetic_is_possible_when_foreign_quarter_base_is_complete(self):
        c = reconcile("exact")["evidence"]["control016"]
        self.assertEqual(c["blockedPeriods"], [])
        self.assertTrue(c["fixedAmountsPass"])
        self.assertTrue(c["periodReconciliationPassed"])
        self.assertEqual(c["priorDomesticTiyn"], 0)
        self.assertTrue(all(x["nonnegativeAgPossible"] for x in c["periods"]))

    def test_equal_quarter_and_year_sums_are_insufficient_for_monthly_bases(self):
        def swap(docs):
            row = docs[0]["fnoContent"]["application_01"]["_016"]
            row["I"] += 1
            row["III"] -= 1

        c = reconcile("expanded", swap)["evidence"]["control016"]
        self.assertFalse(c["periodReconciliationPassed"])
        self.assertEqual(c["annualFromMonthsTiyn"], 316800000)
        self.assertEqual(c["mismatchedMonths"], ["2025-01", "2025-03"])
