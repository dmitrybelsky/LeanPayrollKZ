"""Public offline report, including generated and independent control XML."""

import json
import os
import subprocess
import sys
import tempfile
import unittest
from pathlib import Path
from xml.etree import ElementTree as ET

ROOT = Path(__file__).resolve().parents[1]


def document(year=2024, q=1):
    return dict(
        quarter=f"{year}-Q{q}",
        revision=142,
        forms={
            "00": [
                dict(
                    fields=dict(
                        iin="990140000017",
                        dt_regular=1,
                        currency_code="KZT",
                        payer_name1="ТОО А & Б",
                        filler_name="Тест",
                        rating_auth_code="6001",
                        submit_date=f"15.02.{year + 1}",
                        empl_1=1,
                        empl_2=1,
                        empl_3=1,
                        empl_not_res_1=0,
                        empl_not_res_2=0,
                        empl_not_res_3=0,
                        field_200_00_001_1=10,
                        field_200_00_001_2=20,
                        field_200_00_001_3=30,
                    )
                )
            ],
            "01": [
                dict(
                    fields=dict(field_200_01_003_1=10, field_200_01_003_2=20, field_200_01_003_3=30)
                )
            ],
        },
    )


def run(d, *args):
    value = d if isinstance(d, bytes) else json.dumps(d).encode()
    return subprocess.run(
        [sys.executable, ROOT / "app/sono.py", *args], capture_output=True, input=value, timeout=30
    )


def report(d, *args, rc=0):
    p = run(d, *args)
    if p.returncode != rc:
        raise AssertionError((p.returncode, p.stderr[:350], p.stdout[:520]))
    return json.loads(p.stdout)


class Sono(unittest.TestCase):
    def test_export_and_read_quarters(self):
        for y in (2023, 2024, 2025):
            p = run(document(y), "--xml")
            self.assertEqual(p.returncode, 0, p.stderr)
            f = ET.fromstring(p.stdout)
            self.assertEqual(f.tag, "fno")
            self.assertEqual(f.get("code"), "200.00")
            self.assertEqual(f.get("version"), "33")
            main = f.find("form_200_00/sheet/page_200_00_01")
            self.assertEqual(main.findtext("payer_name1"), "ТОО А & Б")
            self.assertEqual(main.findtext("field_200_00_001_4"), "60")
            self.assertEqual(main.findtext("pril_1"), "1")
            self.assertEqual(f.findtext("form_200_01/sheet/page_200_01_02/period_year"), str(y))
            r = report(p.stdout)
            self.assertEqual(r["quarter"], f"{y}-Q1")
            self.assertFalse(r["filingVerified"])

    def test_reject_lossy_structure_and_calendar(self):
        for field, value in (
            ("iin", "990140000019"),
            ("empl_2", True),
            ("dt_main", 1),
            ("submit_date", "29.02.2025"),
            ("rating_auth_code", "611"),
            ("unknown", 1),
            ("field_200_00_001_1", "2.2"),
            ("period_year", "2026"),
            ("pril_2", 1),
            ("payer_name1", "x" * 22),
            ("dt_regular", 0),
            ("submit_date", ""),
            ("iin", "000000000000"),
        ):
            d = document()
            d["forms"]["00"][0]["fields"][field] = value
            p = run(d, "--xml")
            self.assertEqual((p.returncode, p.stdout), (2, b""), field)
        xml = run(document(), "--xml").stdout
        for raw in (
            xml.replace(b"</iin>", b"</iin><iin>990140000017</iin>", 1),
            xml.replace(b"<sheet>", b"<sheet test='1'>", 1),
            xml.replace(b"<fno ", b"<!DOCTYPE fno><fno ", 1),
            xml.replace(b"page_200_00_02", b"page_200_01_02"),
            xml.replace(b"form_200_01", b"form_200_07"),
            xml.replace(b'33"', b'32"'),
        ):
            self.assertEqual(run(raw).returncode, 2)

    def test_all_attachments_clone_pages_rounding_and_totals(self):
        d = complete()
        p = run(d, "--xml")
        self.assertEqual(p.returncode, 0, p.stderr)
        root = ET.fromstring(p.stdout)
        self.assertEqual(len(root.findall("form_200_04")), 2)
        self.assertEqual(root.findtext(".//field_200_04_003_1"), "96")
        self.assertEqual(root.findtext(".//field_200_03_001_4"), "44")
        for code, col, amount in (("02", "P", "800"), ("05", "H", "1100"), ("06", "M", "150.75")):
            forms = root.findall(f"form_200_{code}/sheet")
            self.assertEqual(len(forms), 2)
            self.assertEqual(forms[-1].findtext(f".//field_200_{code}_{col}_SUM"), amount)
        r = report(p.stdout)
        self.assertEqual(r["rows"], {"02": 16, "05": 11, "06": 15})
        for change in (
            p.stdout.replace(b">1100<", b">1101<"),
            p.stdout.replace(b">96<", b">95<", 1),
            p.stdout.replace(b">60<", b">59<", 1),
        ):
            self.assertEqual(run(change).returncode, 1)
        d["forms"]["04"][1]["fields"]["num_ap1"] = "N1"
        self.assertEqual(run(d).returncode, 2)


def complete():
    d = document()
    d["forms"].update(
        {
            "02": [
                dict(
                    fields={},
                    rows=[dict(B="Test", C="900101300017", D="UZ", E="2", P=50) for _ in range(16)],
                )
            ],
            "03": [
                dict(
                    fields=dict(
                        iin_fil="850101400011",
                        dt_regular_ap2=1,
                        rating_auth_code_ap2="6001",
                        rating_auth_code_struct_ap2="6002",
                        field_200_03_001_2=44,
                    )
                )
            ],
            "04": [
                dict(
                    fields=dict(
                        num_ap1=key,
                        date_ap1="01.01.2020",
                        field_200_04_001_1=1006,
                        field_200_04_002_1="9.5",
                    )
                )
                for key in ("N1", "N2")
            ],
            "05": [
                dict(
                    fields={},
                    rows=[dict(B="Test", C="900101300017", D=1, H=100) for _ in range(11)],
                )
            ],
            "06": [
                dict(
                    fields={},
                    rows=[
                        dict(
                            B="Test", C="900101300017", D="1", E=50, F="10.05", G="10.05", M="10.05"
                        )
                        for _ in range(15)
                    ],
                )
            ],
        }
    )
    return d


class Editions(unittest.TestCase):
    def test_no_silent_relabelling_or_disallowed_annex(self):
        d = complete()
        d["quarter"] = "2025-Q2"
        self.assertIn("annualOnly", [x["rule"] for x in report(d, rc=1)["errors"]])
        d["forms"]["00"][0]["fields"].update(dt_final=1, dt_regular=0)
        self.assertFalse(report(d)["errors"])
        d = document(2023)
        d["forms"]["00"][0]["fields"]["field_200_00_013_1"] = 100
        self.assertIn("opvrBefore2024", [x["rule"] for x in report(d, rc=1)["errors"]])
        d = document(2026)
        self.assertIn("legacy2026", report(d, rc=1)["warnings"])
        p = run(d, "--xml")
        self.assertEqual((p.returncode, p.stdout), (1, b""))
        self.assertEqual(ET.fromstring(run(d, "--xml", "--draft").stdout).get("version"), "33")
        d["revision"] = 141
        self.assertEqual(run(d).returncode, 2)

    @unittest.skipUnless(os.environ.get("SONO_200_PACKAGE"), "Local SONO template archive")
    def test_template_native_control_147923_and_rule_inventory(self):
        path = os.environ["SONO_200_PACKAGE"]
        d = complete()
        d["revision"] = int(path.split("_r")[-1].split(".")[0])
        d["forms"]["01"][0]["fields"]["field_200_01_020_2"] = 100
        p = report(d, "--package", path, rc=1)
        self.assertEqual(p["template"]["checks"], 552)
        self.assertEqual(p["template"]["calculations"], 126)
        self.assertEqual(p["template"]["pages"], 28)
        self.assertEqual(p["template"]["compiled"], 678)
        self.assertGreater(p["template"]["evaluations"], 250)
        self.assertIn("147923", [e.get("message") for e in p["errors"]])
        self.assertNotIn(
            "147923",
            [
                e.get("message")
                for e in report(complete() | {"revision": d["revision"]}, "--package", path, rc=1)[
                    "errors"
                ]
            ],
        )

    def test_zup_match_counts_identical_zero_rows_and_ignores_sort(self):
        d = complete()
        rows = d["forms"]["05"][0]["rows"]
        rows.extend([dict(B="Second", C="850101400011", D=1, H=0)] * 2)
        original = run(d, "--xml")
        self.assertEqual(original.returncode, 0)
        with tempfile.TemporaryDirectory() as tmp:
            f = Path(tmp) / "zup.xml"
            f.write_bytes(original.stdout)
            rows.reverse()
            d["forms"]["04"].reverse()
            matched = report(d, "--zup", f)
            self.assertEqual(matched["comparison"]["status"], "matched")
            rows.pop(0)
            diff = report(d, "--zup", f, rc=1)["comparison"]["differences"]
            self.assertEqual(len(diff), 1)
            self.assertEqual((diff[0]["form"], diff[0]["kind"]), ("05", "extraZupRow"))
            rows.insert(0, dict(rows[0]))
            d["forms"]["00"][0]["fields"]["field_200_00_001_2"] = 30
            diff = report(d, "--zup", f, rc=1)["comparison"]["differences"]
            self.assertEqual(
                {x["field"] for x in diff}, {"field_200_00_001_2", "field_200_00_001_4"}
            )
            d["quarter"] = "2024-Q2"
            self.assertEqual(run(d, "--zup", f).returncode, 2)

    def test_fill_from_payroll_and_block_existing_conflicts(self):
        from test_settlement import year_data

        with tempfile.TemporaryDirectory() as tmp:
            f = Path(tmp) / "register.json"
            data = year_data(2025, 3)
            data["register"]["organization"] = "990140000017"
            f.write_text(json.dumps(data))
            d = document(2025)
            d["forms"]["01"][0]["fields"].clear()
            h = d["forms"]["00"][0]["fields"]
            for k in list(h):
                if k.startswith("field_"):
                    del h[k]
            p = run(d, "--payroll", f, "--xml")
            self.assertEqual(p.returncode, 0, p.stderr)
            root = ET.fromstring(p.stdout)
            self.assertEqual(root.findtext(".//field_200_01_001_4"), "900000")
            self.assertEqual(root.findtext(".//field_200_00_013_4"), "22500")
            self.assertEqual(root.findtext(".//field_200_01_004"), "712800")
            self.assertEqual(root.findtext(".//field_200_00_001_4"), "0")
            h["field_200_00_013_4"] = 999
            self.assertEqual(run(d, "--payroll", f).returncode, 2)
            data["register"]["organization"] = "B"
            f.write_text(json.dumps(data))
            self.assertEqual(run(d, "--payroll", f).returncode, 2)

    @unittest.skipUnless(os.environ.get("SONO_200_PACKAGE"), "Local SONO template archive")
    def test_real_package_numeric_message_and_unknown_package(self):
        path = os.environ["SONO_200_PACKAGE"]
        d = document(2025)
        d["revision"] = int(path.split("_r")[-1].split(".")[0])
        d["forms"]["01"][0]["fields"]["field_200_01_001_1"] = 0
        r = report(d, "--package", path, rc=1)
        self.assertIn("264102", [e.get("message") for e in r["errors"]])
        self.assertEqual(run(d, "--package", ROOT / "README.md").returncode, 2)

    @unittest.skipUnless(os.environ.get("SONO_200_PACKAGE"), "Local SONO template archive")
    def test_liquidation_payroll_verified_with_local_directory_and_reimport(self):
        path = os.environ["SONO_200_PACKAGE"]
        d = json.loads((ROOT / "examples/sono-200.json").read_text())
        d["revision"] = int(path.split("_r")[-1].split(".")[0])
        package = ("--package", path)
        pay = ("--payroll", ROOT / "examples/sono-payroll.json")
        pending = report(d, *package, *pay, rc=1)
        self.assertIn("unresolvedRules", pending["warnings"])
        opts = (*package, "--typenp-u")
        positive = report(d, *opts, *pay)
        self.assertEqual(positive["template"]["unresolved"], [])
        self.assertFalse(positive["filingVerified"])
        p = run(d, *opts, *pay, "--xml")
        self.assertEqual(p.returncode, 0, p.stderr)
        self.assertEqual(ET.fromstring(p.stdout).findtext(".//field_200_05_AA_SUM"), "46620")
        with tempfile.TemporaryDirectory() as tmp:
            zup = Path(tmp) / "test.xml"
            zup.write_bytes(p.stdout)
            self.assertEqual(
                report(d, *opts, *pay, "--zup", zup)["comparison"]["status"], "matched"
            )

    def test_sono_wrapper_without_revision_requires_explicit_selection(self):
        d = document(2025)
        raw = run(d, "--xml").stdout
        no_rev = raw.replace(b' revisionNumber="142"', b"")
        wrapper = no_rev.replace(b'<fno code="200.00"', b'<document type="d200.00"').replace(
            b"</fno>", b"</document>"
        )
        for sample in (wrapper, no_rev):
            self.assertEqual(run(sample).returncode, 2)
            self.assertEqual(report(sample, "--revision", "142")["quarter"], "2025-Q1")
        self.assertEqual(run(raw, "--revision", "141").returncode, 2)
        with tempfile.TemporaryDirectory() as tmp:
            path = Path(tmp) / "legacy.xml"
            path.write_bytes(wrapper)
            self.assertEqual(
                report(d, "--zup", path, "--revision", "142")["comparison"]["status"], "matched"
            )

    def test_radio_flags_and_empty_fields_cannot_disappear(self):
        d = document()
        h = d["forms"]["00"][0]["fields"]
        h.update(Struct1=1, Struct2=1)
        self.assertEqual(run(d).returncode, 2)
        h.update(Struct1=0, Struct2=1)
        original = run(d, "--xml").stdout
        h["payer_name2"] = ""
        with tempfile.TemporaryDirectory() as tmp:
            f = Path(tmp) / "zup.xml"
            f.write_bytes(original)
            self.assertEqual(
                report(d, "--zup", f, rc=1)["comparison"]["differences"][0]["field"], "payer_name2"
            )
        xml = run(d, "--xml").stdout
        self.assertIsNotNone(ET.fromstring(xml).find(".//payer_name2"))

    def test_shifted_sheets_report_only_the_break(self):
        d = complete()
        tree = ET.fromstring(run(d, "--xml").stdout)
        a, b = tree.findall("form_200_02/sheet")
        for left, right in zip(a, b, strict=True):
            body = left.find("rowset")
            tail = body[-1]
            body.remove(tail)
            right.find("rowset").insert(0, tail)
        with tempfile.TemporaryDirectory() as tmp:
            f = Path(tmp) / "zup.xml"
            f.write_bytes(ET.tostring(tree))
            differences = report(d, "--zup", f, rc=1)["comparison"]["differences"]
            self.assertEqual([x["kind"] for x in differences], ["pageShift"])

    def test_payroll_cannot_be_put_in_another_filing_kind(self):
        d = json.loads((ROOT / "examples/sono-200.json").read_text())
        d["forms"]["00"][0]["fields"].update(dt_final=0, dt_regular=1)
        p = run(d, "--payroll", ROOT / "examples/sono-payroll.json")
        self.assertEqual(p.returncode, 2)
        self.assertIn("payrollKindMismatch", p.stdout.decode())

    def test_blank_numeric_optional_is_distinct_from_zero(self):
        d = document()
        h = d["forms"]["00"][0]["fields"]
        h["field_200_00_002_1"] = ""
        p = run(d, "--xml")
        self.assertEqual(p.returncode, 0, p.stderr)
        root = ET.fromstring(p.stdout)
        self.assertIsNone(root.find(".//field_200_00_002_4"))
        h["field_200_00_002_1"] = 0
        root = ET.fromstring(run(d, "--xml").stdout)
        self.assertEqual(root.findtext(".//field_200_00_002_4"), "0")
