"""End-to-end tests against the original XML and KGD client JSON."""

import json
import os
import subprocess
import sys
import tempfile
import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[1]
MIX = ROOT / "examples/mixed-200"
FIX = ROOT / "examples/strict-200"
PACKAGE = os.environ.get("SONO_200_PACKAGE")


def check(*files, rc=0, both=False, six=False, year=None):
    args = [sys.executable, "app/strict200.py"]
    if six:
        args.append("--require-all-sections")
    if year:
        args.extend(["--year", str(year)])
    if both:
        args.append("--two-years")
    if PACKAGE:
        args.extend(["--package", PACKAGE, "--typenp-u"])
    p = subprocess.run([*args, *files], cwd=ROOT, capture_output=True, text=True)
    if p.returncode != rc or not p.stdout:
        raise AssertionError((p.returncode, p.stderr[:500], p.stdout[:500]))
    return json.loads(p.stdout)


class Strict200(unittest.TestCase):
    @unittest.skipUnless(PACKAGE, "requires r142")
    def test_ordinary_first_quarter_is_not_exempt(self):
        result = check(MIX / "2025-Q1.xml", rc=1)
        self.assertFalse(result["filingVerified"])
        q = result["quarters"][0]
        self.assertEqual(
            sorted(e["id"] for e in q["sono"]["errors"]), [219, 244, 553, 607, 652]
        )
        self.assertFalse(result["localPassed"])
        self.assertEqual(q["sono"]["template"]["compiled"], 678)

    def changed(self, doc, rc=1):
        with tempfile.TemporaryDirectory() as folder:
            file = Path(folder) / "document.json"
            file.write_text(json.dumps(doc))
            return check(file, rc=rc)

    def test_native_cannot_repair_total_or_lose_annex_floor(self):
        doc = json.loads((MIX / "2026-Q2.json").read_text())
        q = check(FIX / "expanded/2026-Q2.json")["quarters"][0]
        self.assertIsNone(q["sono"])
        self.assertTrue(q["controls"]["passed"])
        c = doc["fnoContent"]
        c["application_02"][0]["Y"] = 13201
        q = self.changed(doc)["quarters"][0]
        self.assertIn(
            "00.001", [t["line"] for t in q["controls"]["checks"] if not t["passed"]]
        )
        c["calculatedIndicators"]["_001"]["total"] = None
        self.assertEqual(self.changed(doc, rc=2)["error"], "incompleteOriginal")

    @unittest.skipUnless(PACKAGE, "requires r142")
    def test_full_period_keeps_all_blockers(self):
        files = sorted(MIX.glob("202?-Q*.*"))
        result = check(*files, rc=1, both=True)
        self.assertEqual(result["packageErrors"], 24)
        self.assertEqual(
            [len(q["sono"]["errors"]) for q in result["quarters"][:4]], [5, 8, 5, 6]
        )
        self.assertFalse(result["localPassed"])
        self.assertEqual(
            [e["line"] for e in result["annual"][0]["checks"] if not e["passed"]],
            ["01.016"],
        )
        self.assertEqual(
            [e["line"] for e in result["annual"][1]["checks"] if not e["passed"]],
            ["00.011"],
        )
        self.assertEqual(
            check(*files[:-1], rc=2, both=True)["error"], "incompleteTwoYears"
        )
        self.assertEqual(
            check(*files, files[0], rc=2, both=True)["error"], "duplicateQuarter"
        )

    @unittest.skipUnless(PACKAGE, "requires r142")
    def test_positive_controls_each_year(self):
        result = check(FIX / "2025-six.xml", FIX / "2026-six.json", six=True)
        for row in result["quarters"]:
            self.assertEqual(row["sections"], [f"0{i}" for i in range(7)])
            self.assertTrue(row["controls"]["passed"])
        package = result["quarters"][0]["sono"]
        self.assertTrue(package["activePassed"])
        self.assertFalse(package["coverageComplete"])
        self.assertEqual(package["errors"], [])
        self.assertIsNone(result["quarters"][1]["sono"])
        self.assertFalse(result["filingVerified"])
        self.assertTrue(check(FIX / "2025-Q2-nr.xml")["localPassed"])

    def test_native_all_sections_fail_closed(self):
        for name, path, rc in [
            ("00", ("calculatedIndicators", "_015", "I"), 2),
            ("01", ("application_01", "_016", "total"), 2),
            ("02", ("application_02", 0, "O"), 1),
            ("03", ("application_03", 0, "_004", "II"), 2),
            ("04", ("application_04", 0, "_003", "III"), 2),
            ("05", ("application_05", 0, "X"), 1),
            ("06", ("application_06", 0, "table", 0, "G"), 1),
        ]:
            with self.subTest(name=name):
                doc = json.loads((FIX / "2026-six.json").read_text())
                o = doc["fnoContent"]
                for k in path[:-1]:
                    o = o[k]
                o[path[-1]] += 1000000
                self.assertFalse(self.changed(doc, rc)["localPassed"])

    def test_branch_and_contract_do_not_silently_disappear(self):
        for code, keys in [
            ("03", ["001", "002", "003", "004", "005", "006", "007", "008", "009"]),
            ("04", ["001", "002", "003"]),
        ]:
            with self.subTest(code=code):
                doc = json.loads((FIX / "2026-six.json").read_text())
                b = doc["fnoContent"]["application_" + code][0]
                for k in keys:
                    for v in b["_" + k]:
                        b["_" + k][v] = None
                self.assertFalse(self.changed(doc, 2)["localPassed"])

    @unittest.skipUnless(PACKAGE, "requires r142")
    def test_expanded_copies_preserve_package_errors_but_balance_years(self):
        r = check(*sorted((FIX / "expanded").glob("202?-Q*.*")), rc=1, both=True)
        self.assertEqual(
            [len(q["sono"]["errors"]) for q in r["quarters"][:4]], [6, 9, 6, 6]
        )
        self.assertTrue(all(a["passed"] for a in r["annual"]))
        self.assertTrue(all(q["controls"]["passed"] for q in r["quarters"][4:]))

    def test_required_even_if_missing_amount_would_be_zero(self):
        self.assertEqual(check(MIX / "2026-Q2.json", rc=1)["localPassed"], False)
        self.assertEqual(
            check(FIX / "expanded/2026-Q2.json", six=True, rc=2)["error"],
            "missingSections",
        )
        for name, index, key in [
            ("02", 0, "F"),
            ("02", 0, "M"),
            ("05", 0, "Y"),
            ("05", 0, "U"),
            ("06", 0, "N"),
        ]:
            with self.subTest(name=name, key=key):
                doc = json.loads((FIX / "2026-six.json").read_text())
                r = doc["fnoContent"]["application_" + name][index]
                if name == "06":
                    r = r["table"][0]
                r[key] = None
                self.assertTrue(
                    any(
                        t["source"].startswith("required") and not t["passed"]
                        for t in self.changed(doc)["quarters"][0]["controls"]["checks"]
                    )
                )

    @unittest.skipUnless(PACKAGE, "requires r142")
    def test_xml_each_section_rejects_one_changed_cell(self):
        from xml.etree import ElementTree as ET

        with tempfile.TemporaryDirectory() as folder:
            path = Path(folder) / "form.xml"
            for code, key in enumerate(
                ["001_1", "001_2", "P", "004_1", "003_1", "H", "F"]
            ):
                with self.subTest(section=code):
                    tree = ET.parse(FIX / "2025-six.xml")
                    field = tree.find(f".//field_200_0{code}_{key}")
                    field.text = str(int(field.text) + 1)
                    tree.write(path, encoding="utf-8")
                    self.assertFalse(check(path, rc=1)["localPassed"])

    @unittest.skipUnless(PACKAGE, "requires r142")
    def test_expanded_fields_tied_to_original_register(self):
        from test_mixed200 import check as ledger

        files = sorted((FIX / "expanded").glob("202?-Q*.*"))
        summary = ledger(files)
        self.assertEqual(summary["status"], "balanced")
        self.assertEqual(summary["compared"], 716)
        self.assertEqual(summary["explained"], 27)
        with tempfile.TemporaryDirectory() as folder:
            path = Path(folder) / "2026-Q4.json"
            doc = json.loads(files[-1].read_text())
            doc["fnoContent"]["application_05"][0]["U"] += 1
            path.write_text(json.dumps(doc))
            self.assertEqual(ledger(files[:-1] + [path])["status"], "different")

    def test_one_native_year_without_sono(self):
        files = sorted((FIX / "expanded").glob("2026-Q?.json"))
        r = check(*reversed(files), year=2026)
        self.assertEqual(len(r["annual"][0]["checks"]), 12)
        self.assertTrue(r["annual"][0]["passed"])
        self.assertTrue(r["localPassed"])
        self.assertEqual(check(*files[:-1], year=2026, rc=2)["error"], "incompleteYear")
        self.assertEqual(check(*files, year=2025, rc=2)["error"], "incompleteYear")
        # Replacing a populated row by a syntactically valid but malformed one must fail.
        doc = json.loads(files[1].read_text())
        doc["fnoContent"]["application_02"][0]["D"] = "ABC"
        self.assertEqual(self.changed(doc, rc=2)["error"], "countryCode")
