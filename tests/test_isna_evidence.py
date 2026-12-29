"""Read-only ISNA 2025 reconciliation through the public CLI."""

import json
from pathlib import Path
import subprocess
import sys
import tempfile
import unittest

ROOT = Path(__file__).resolve().parents[1]
INPUT = ROOT / "examples/advance-org"
DOCS = ROOT / "examples/r142"


def reconcile(name, edit=None, *, rc=1, payroll=None, pin=None):
    company = (
        payroll
        or (INPUT if name in ("source", "expanded") else DOCS / name) / "company.json"
    )
    with tempfile.TemporaryDirectory() as tmp:
        paths = sorted((DOCS / name).glob("2025-Q?.json"))
        if edit:
            docs = [json.loads(p.read_bytes()) for p in paths]
            edit(docs)
            paths = [Path(tmp) / p.name for p in paths]
            for p, doc in zip(paths, docs, strict=True):
                p.write_text(json.dumps(doc))
        r = subprocess.run(
            [
                sys.executable,
                "app/strict200.py",
                "--year",
                "2025",
                "--payroll",
                company,
                "--advance-period",
                INPUT / "period",
                pin or (INPUT / "pin.txt").read_text().strip(),
                *reversed(paths),
            ],
            capture_output=True,
            cwd=ROOT,
        )
        if r.returncode != rc:
            raise AssertionError((r.returncode, r.stderr[:360], r.stdout[:280]))
        return json.loads(r.stdout)


class Evidence(unittest.TestCase):
    def test_real_quarters_and_annual_annex_keep_both_verdicts(self):
        r = reconcile("expanded")
        self.assertFalse(r["filingVerified"])
        self.assertFalse(r["localPassed"])
        self.assertTrue(r["annual"][0]["passed"])
        a = r["evidence"]
        self.assertTrue(a["ledgerPassed"])
        self.assertFalse(a["literalPassed"])
        self.assertEqual(a["issues"], [])
        self.assertEqual(a["annual016Tiyn"], 316800000)
        self.assertEqual(a["annualXTiyn"], 316800000)
        self.assertEqual(
            [x["literalDeltaTiyn"] for x in a["quarters"]],
            [79200000] * 3 + [-237600000],
        )
        for q in a["quarters"]:
            self.assertTrue(q["scopeConflict"])
            self.assertEqual(q["residentBaseTiyn"], 79200000)
            self.assertEqual(q["monthlyBaseTiyn"], [26400000] * 3)
        self.assertEqual(a["quarters"][1]["incomeCodes"], ["1050"])

    def test_annual_rounding_needs_exact_month_and_person_evidence(self):
        r = reconcile("deduction")
        a = r["evidence"]
        self.assertFalse(r["annual"][0]["passed"])
        self.assertFalse(r["localPassed"])
        self.assertTrue(a["literalPassed"])
        self.assertTrue(a["ledgerPassed"])
        self.assertTrue(a["roundingExplained"])
        self.assertEqual(a["roundingGapTiyn"], 400)
        self.assertEqual(a["monthlyIpnSumTiyn"], 26114000)
        self.assertEqual(a["annexIpnSumTiyn"], 26114400)
        self.assertEqual([q["quarterIpnGapTiyn"] for q in a["quarters"]], [100] * 4)
        self.assertEqual(
            a["quarters"][1]["monthlyIpnTiyn"], [2089520, 2089520, 3129520]
        )
        self.assertEqual(a["quarters"][1]["annex02IpnTiyn"], 7308600)
        original = reconcile("expanded")["evidence"]
        self.assertEqual(original["roundingGapTiyn"], 0)
        self.assertFalse(original["roundingExplained"])

    def test_unchanged_totals_cannot_hide_a_tenge(self):
        def months(docs):
            row = docs[0]["fnoContent"]["application_01"]["_003"]
            row["I"] += 1
            row["II"] -= 1

        def people(docs):
            rows = docs[1]["fnoContent"]["application_02"]
            rows[1]["Z"] += 1
            rows[2]["Z"] -= 1

        for change in [months, people]:
            with self.subTest(change=change.__name__):
                a = reconcile("deduction", change)["evidence"]
                self.assertEqual(a["roundingGapTiyn"], 400)
                self.assertFalse(a["roundingExplained"])
                self.assertFalse(a["ledgerPassed"])

    def test_dictionary_membership_does_not_certify_resident_employment(self):
        r = reconcile("exact")
        self.assertTrue(r["evidence"]["ledgerPassed"])
        self.assertTrue(r["evidence"]["literalPassed"])
        self.assertFalse(r["localPassed"])
        self.assertEqual(r["evidence"]["issues"], ["residentEmployment1200"])
        for q in r["quarters"]:
            self.assertEqual(q["controls"]["incomeReviews"], ["residentEmployment1200"])

        def other(docs):
            docs[0]["fnoContent"]["application_02"][1]["I"] = "1340"

        self.assertIn(
            "residentIncomeNeedsBasis", reconcile("exact", other)["evidence"]["issues"]
        )

    def test_1050_cannot_be_swapped_for_wages_or_unknown_income(self):
        for code in ["1200", "1201", "1350"]:

            def change(docs):
                docs[1]["fnoContent"]["application_02"][1]["I"] = code

            r = reconcile("expanded", change, rc=2)
            self.assertEqual(
                r["error"],
                "advanceClassification" if code == "1200" else "incomeDictionary25",
            )

    def test_only_the_register_can_establish_the_missing_values(self):
        r = reconcile("source")
        a = r["evidence"]
        self.assertFalse(a["ledgerPassed"])
        self.assertFalse(a["literalPassed"])
        self.assertIsNone(a["quarters"][0]["literalDeltaTiyn"])
        self.assertIsNone(a["annual016Tiyn"])
        self.assertTrue(a["quarters"][3]["scopeConflict"])
        self.assertEqual(
            [len(q["differencesKZT"]) for q in a["quarters"]], [5, 6, 5, 0]
        )
        self.assertIn(
            dict(field="200.02.AH", actual=None, expected=0),
            a["quarters"][1]["differencesKZT"],
        )

    def test_annual_x_cannot_be_replaced_by_one_quarter(self):
        def adjust(docs):
            for row in docs[3]["fnoContent"]["application_05"]:
                row["X"] = 792000

        a = reconcile("expanded", adjust)["evidence"]
        self.assertFalse(a["ledgerPassed"])
        self.assertFalse(a["quarters"][3]["scopeConflict"])
        self.assertEqual(a["quarters"][3]["differencesKZT"][0]["field"], "200.05.X")

    def test_wrong_snapshot_or_worker_is_rejected(self):
        self.assertIn("error", reconcile("expanded", pin="0" * 64, rc=2))

        def change(docs):
            docs[3]["fnoContent"]["application_05"][1]["C"] = "800101300006"

        self.assertEqual(
            reconcile("expanded", change, rc=2)["error"], "missingOrAmbiguousPerson"
        )

    def test_change_of_salary_is_not_averaged_across_quarters(self):
        with tempfile.TemporaryDirectory() as tmp:
            company = json.loads((INPUT / "company.json").read_bytes())
            company["register"]["employees"][0]["ledger"]["months"][0]["gross"] += (
                100000
            )
            f = Path(tmp) / "company.json"
            f.write_text(json.dumps(company))
            a = reconcile("expanded", payroll=f)["evidence"]
        self.assertFalse(a["ledgerPassed"])
        self.assertEqual(
            [q["residentBaseTiyn"] for q in a["quarters"]], [79288000] + [79200000] * 3
        )
        self.assertFalse(a["quarters"][0]["scopeConflict"])
        self.assertFalse(a["quarters"][3]["scopeConflict"])

    def test_source_to_expanded_only_fills_proven_blanks(self):
        proof = reconcile("source")["evidence"]
        for q in proof["quarters"]:
            name = "2025-Q%d.json" % q["period"]
            src = json.loads((DOCS / "source" / name).read_bytes())
            for change in q["differencesKZT"]:
                self.assertIsNone(change["actual"])
                _, code, key = change["field"].split(".")
                section = src["fnoContent"]["application_" + code]
                if code == "01":
                    cells = section["_" + key]
                    self.assertTrue(all(v is None for v in cells.values()))
                    cells.update(
                        zip(
                            ("I", "II", "III", "total"), change["expected"], strict=True
                        )
                    )
                else:
                    self.assertEqual(change["field"], "200.02.AH")
                    for row in section:
                        self.assertIsNone(row[key])
                        row[key] = change["expected"]
            self.assertEqual(src, json.loads((DOCS / "expanded" / name).read_bytes()))
