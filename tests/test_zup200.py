"""Black-box checks for third-party records, never send or sign a declaration."""

import json
import os
import subprocess
import sys
import unittest
from pathlib import Path

from test_isna import cli, draft, BIN, IIN

ROOT = Path(__file__).resolve().parents[1]
NOTICE = ROOT / "examples/zup-notice-2025q2.json"


def notice(data, *args, rc=0):
    p = subprocess.run(
        [sys.executable, ROOT / "app/zup_notice.py", *args],
        input=json.dumps(data),
        text=True,
        capture_output=True,
        timeout=15,
    )
    if p.returncode != rc or p.stderr:
        raise AssertionError((p.returncode, p.stderr[:320], p.stdout[:400]))
    return json.loads(p.stdout)


class Notification(unittest.TestCase):
    @unittest.skipUnless(os.getenv("ZUP_KZ_31221_PDF"), "optional published 1C PDF")
    def test_read_twenty_printed_values_from_public_pdf(self):
        p = subprocess.run(
            [sys.executable, ROOT / "cases/read_zup_notice.py", os.environ["ZUP_KZ_31221_PDF"]],
            capture_output=True,
            text=True,
            timeout=30,
        )
        self.assertEqual(p.returncode, 0, p.stderr[:250])
        self.assertEqual(json.loads(p.stdout), json.loads(NOTICE.read_text())["rows"])

    def test_published_receipt_cannot_pass_as_full_declaration(self):
        r = notice(json.loads(NOTICE.read_text()), rc=1)
        self.assertEqual(r["status"], "partialEvidence")
        self.assertEqual(r["codes"]["101201"]["sumVisible"], 159381)
        self.assertEqual(r["codes"]["901101"]["sumVisible"], 124000)
        self.assertEqual(r["codes"]["901101"]["amounts"], [62000, 62000, None])
        self.assertFalse(r["payrollVerified"])
        self.assertEqual(r["codes"]["101201"]["dueDates"][0], "2025-05-26")

    def test_compare_only_independent_notice_level_deltas(self):
        import tempfile

        doc = json.loads(NOTICE.read_text())
        doc["subject"] = "Company-A"
        doc["adjustment"] = "A1"
        with tempfile.TemporaryDirectory() as td:
            path = Path(td) / "deltas.json"
            independent = dict(
                form="200.00",
                version=34,
                quarter="2025-Q2",
                ogd="1816",
                subject="Company-A",
                adjustment="A1",
                kind="ADDITIONAL",
                basis="delta",
                rows=[
                    dict(kbc="101201", due="2025-05-26", amount=53000, ogd="1816"),
                    dict(kbc="901101", due="2025-05-26", amount=62000, ogd="1816"),
                ],
            )
            path.write_text(json.dumps(independent))
            r = notice(doc, "--deltas", path, rc=3)
            self.assertEqual(r["comparison"], "different")
            self.assertEqual((r["matched"], r["different"], r["unverified"]), (1, 1, 3))
            self.assertEqual(r["differences"][0]["delta"], 127)
            independent["adjustment"] = "A2"
            path.write_text(json.dumps(independent))
            self.assertIn("Scope", notice(doc, "--deltas", path, rc=2)["error"])
            independent["adjustment"] = "A1"
            independent["kind"] = "NEXT_PRIORITY"
            path.write_text(json.dumps(independent))
            self.assertIn("Scope", notice(doc, "--deltas", path, rc=2)["error"])
            doc["rows"].append(doc["rows"][0])
            self.assertIn("ambiguous", notice(doc, rc=2)["error"])


PAY = ROOT / "examples/isna-payroll.json"


class RawZup(unittest.TestCase):
    def test_real_release_defect_not_zero_income(self):
        d = draft()
        d["fnoContent"]["application_05"] = [dict(A="000001", B="", C="", D="", G=0, index=0)]
        self.assertIn("zupEmpty20005G", cli(d, rc=2)["errors"][0])
        d["fnoContent"]["application_05"][0].update(B="Test", C=IIN, D="1", G=False, H=0)
        self.assertIn("annualApplications", cli(d, rc=2)["errors"][0])

    def test_inputs_are_never_filled_from_the_comparator(self):
        d = cli(draft(), "--payroll", PAY, "--json")
        c = d["fnoContent"]
        del c["calculatedIndicators"]["_001"]["total"]
        del c["calculatedIndicators"]["_003"]["II"]
        c["application_01"]["_001"]["I"] -= 100
        c["application_01"]["_001"]["II"] += 100
        r = cli(d, "--reconcile-payroll", PAY, rc=1)
        self.assertEqual(r["status"], "different")
        self.assertTrue(r["reviewRequired"])
        self.assertEqual({v["delta"] for v in r["differences"]}, {-100, 100})
        self.assertEqual(sorted(v["slot"] for v in r["missing"]), ["II", "total"])
        self.assertNotIn(BIN, json.dumps(r))
        self.assertFalse(r["filingVerified"])

    def test_mixed_pay_needs_explicit_status_and_payment_split(self):
        import tempfile
        from test_settlement import year_data

        data = year_data(2026, 3)
        data["register"]["organization"] = BIN
        emp = data["register"]["employees"][0]
        emp["person"] = IIN
        m = json.loads((ROOT / "examples/ext-mixed.json").read_text())["months"][0]
        emp["ledger"]["months"] = [dict(m, month=202600 + n) for n in (1, 2, 3)]
        data["forms"][0]["liquidation"] = 20260330
        d = draft()
        d["declarationTypes"] = ["LIQUIDATION"]
        d["fnoContent"]["application_05"] = [
            dict(C=IIN, B="Test", D="12"),
            dict(C=IIN, B="Test", D="1"),
        ]
        with tempfile.TemporaryDirectory() as td:
            path = Path(td) / "ledger.json"
            path.write_text(json.dumps(data))
            args = ["--gph-status", "12"]
            doc = cli(d, "--payroll", path, "--json", *args)
            people = doc["fnoContent"]["application_05"]
            self.assertIsNone(people[1]["Q"])
            self.assertEqual([r["H"] for r in people], [180000, 300000])
            run = ["--reconcile-payroll", path]
            self.assertIn("gphStatus", cli(doc, *run, rc=2)["errors"][0])
            people[0]["H"] += 10
            people[1]["H"] -= 10
            people[0]["Q"] = 1000
            result = cli(doc, *run, *args, rc=1)
            self.assertEqual([x["delta"] for x in result["differences"]], [-10, 10])
            self.assertNotIn(IIN, json.dumps(result))
            self.assertIn("splitPaymentReview", result["warnings"])
            self.assertTrue(any(x.get("slot") == "Q" for x in result["unsupported"]))
            people[0]["D"] = "2"
            self.assertIn("unmatched", str(cli(doc, *run, *args, rc=1)["unsupported"]))

    def test_unused_tax_or_wrong_kind_cannot_silently_pass(self):
        d = cli(draft(), "--payroll", PAY, "--json")
        args = ["--reconcile-payroll", PAY]
        self.assertEqual(cli(d, *args)["status"], "matchedCells")
        d["fnoContent"]["calculatedIndicators"]["_014"].update(I=120, total=120)
        r = cli(d, *args, rc=1)
        self.assertEqual(r["status"], "review")
        self.assertEqual([x["line"] for x in r["unsupported"]], ["200.00.014"] * 2)
        d["declarationTypes"] = []
        self.assertIn("Kind", cli(d, *args, rc=2)["errors"][0])

    def test_computed_cells_do_not_override_missing_attachment_flag(self):
        d = cli(draft(), "--payroll", PAY, "--json")
        d["fnoContent"]["commonInfo"]["selectedApplications"] = []
        r = cli(d, "--reconcile-payroll", PAY, rc=1)
        self.assertIn("selectionMismatch", r["sourceIssues"])
        self.assertEqual(r["status"], "review")
        self.assertEqual(r["compared"], 51)
