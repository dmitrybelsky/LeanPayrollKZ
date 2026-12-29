"""Verify the original package from its public report, without changing it."""

import json
import os
import subprocess
import sys
import unittest
from pathlib import Path
from xml.etree import ElementTree as ET

ROOT = Path(__file__).resolve().parents[1]
FIX = ROOT / "examples/strict-200"
MIX = ROOT / "examples/mixed-200"
PACKAGE = os.environ.get("SONO_200_PACKAGE")


def sono(raw, rc=0):
    p = subprocess.run(
        [sys.executable, "app/sono.py", "--package", PACKAGE, "--typenp-u"],
        cwd=ROOT,
        input=raw,
        capture_output=True,
    )
    if p.returncode != rc:
        raise AssertionError((p.returncode, p.stderr[:400], p.stdout[:400]))
    return json.loads(p.stdout)


@unittest.skipUnless(PACKAGE, "requires r142")
class Binding(unittest.TestCase):
    def test_inventory_has_a_disposition_for_each_unbound_target(self):
        r = sono((MIX / "2025-Q2.xml").read_bytes(), 1)
        t = r["template"]
        audit = t["bindingAudit"]
        self.assertEqual(len(t["unbound"]), 46)
        self.assertEqual(len(audit["decisions"]), 46)
        by_id = {x["id"]: x for x in audit["decisions"]}
        self.assertEqual(set(by_id), {x["id"] for x in t["unbound"]})
        self.assertEqual(sum(x["reason"] == "absentPage" for x in by_id.values()), 20)
        self.assertEqual(
            {n: x["coveredBy"] for n, x in by_id.items() if "coveredBy" in x},
            {37: 658, 258: 623, 263: 580, 287: 498, 592: 214},
        )
        self.assertEqual(by_id[544]["reason"], "differentOperands")
        self.assertEqual(by_id[111]["reason"], "missingOperands")
        self.assertEqual(
            {x["id"] for x in r["errors"]}, {128, 168, 219, 244, 336, 553, 607, 652}
        )

    def test_disabled_calculations_are_evaluated_without_overwriting_the_choice(self):
        for file, choice in [
            ("2025-six.xml", "Struct1"),
            ("2025-Q2-nr.xml", "Struct2"),
        ]:
            raw = (FIX / file).read_bytes()
            t = sono(raw)["template"]
            radio = t["bindingAudit"]["radio"]
            self.assertEqual(radio["selected"], choice)
            self.assertEqual(radio["suggested"], [1, 1])
            self.assertEqual(radio["simulated"], [9, 201])
            self.assertTrue(radio["valid"])
            self.assertTrue(t["bindingAudit"]["fullyClassified"])
            self.assertEqual(len(t["radioConflicts"]), 2)
        root = ET.fromstring(raw)
        root.find(".//Struct2").text = "0"
        r = sono(ET.tostring(root), 1)
        self.assertFalse(r["template"]["bindingAudit"]["radio"]["valid"])
        self.assertIn(208, [e.get("id") for e in r["errors"]])
        root.find(".//Struct1").text = root.find(".//Struct2").text = "1"
        self.assertEqual(sono(ET.tostring(root), 2)["error"], "conflictingRadio")

    def test_mixed_foreign_resident_and_nonresident_keep_all_ordinary_amounts(self):
        files = sorted((ROOT / "examples/r142/foreign").glob("2025-Q?.xml"))
        self.assertEqual(len(files), 4)
        for xml in files:
            raw = xml.read_bytes()
            baseline = ET.parse(FIX / "expanded" / xml.name)
            root = ET.fromstring(raw)
            self.assertEqual(root.findtext(".//dt_regular"), "1")
            for code in ("00", "01"):

                def money(node):
                    return {
                        e.tag: e.text
                        for e in node.find("form_200_" + code).iter()
                        if e.tag.startswith("field_")
                    }

                self.assertEqual(money(root), money(baseline))
            self.assertEqual(sono(raw)["errors"], [])
            if "Q2" in xml.name:
                self.assertEqual(
                    sorted(e.text for e in root.iter("field_200_02_E")), ["1", "2"]
                )
                self.assertEqual(root.findtext(".//field_200_02_AB_SUM"), "202000")
                self.assertEqual(root.findtext(".//field_200_02_AC_SUM"), "23600")

    def test_discrepancy_of_one_tenge_isolated_to_128(self):
        root = ET.parse(ROOT / "examples/r142/exact/2025-Q2.xml").getroot()
        for name in ["field_200_02_AB", "field_200_02_AB_SUM"]:
            x = root.find(".//" + name)
            x.text = str(int(x.text) - 1)
        result = sono(ET.tostring(root), 1)
        self.assertEqual(
            [(e["id"], e["message"]) for e in result["errors"]], [(128, "263765")]
        )


class Native25(unittest.TestCase):
    def convert(self, n):
        p = subprocess.run(
            [
                sys.executable,
                "app/isna25.py",
                "--draft",
                FIX / f"expanded/2025-Q{n}.xml",
                "--metadata",
                ROOT / "examples/r142/header.json",
            ],
            cwd=ROOT,
            capture_output=True,
        )
        self.assertEqual(p.returncode, 0, p.stderr[:200])
        return json.loads(p.stdout)

    def test_summary_is_not_a_person(self):
        import tempfile

        from test_strict200 import check

        docs = [self.convert(n) for n in range(1, 5)]
        for n, code, key, expected in [(1, "02", "P", 52000), (3, "05", "X", 3168000)]:
            c = docs[n]["fnoContent"]
            self.assertNotIn("_015", c["calculatedIndicators"])
            rows = c["application_" + code]
            self.assertEqual(
                [(r["A"], r["index"]) for r in rows], [("000001", 0), ("000002", 1)]
            )
            self.assertEqual(rows[0]["C"], "")
            self.assertEqual(rows[0][key], expected)
        with tempfile.TemporaryDirectory() as folder:
            files = []
            for i, doc in enumerate(docs):
                path = Path(folder) / f"{i}.json"
                files.append(path)
                path.write_text(json.dumps(doc))
            r = check(*files, year=2025, rc=1)
            self.assertTrue(r["annual"][0]["passed"])
            for quarter in r["quarters"]:
                self.assertIsNone(quarter["sono"])
                self.assertEqual(
                    [
                        t["line"]
                        for t in quarter["controls"]["checks"]
                        if not t["passed"]
                    ],
                    ["01.016"],
                )
            docs[1]["fnoContent"]["application_02"][0]["P"] += 1
            files[1].write_text(json.dumps(docs[1]))
            self.assertEqual(
                check(*files, year=2025, rc=2)["error"], "invalidSummary:02"
            )

    def test_mixed_2025_layout_has_manual_amount_and_distinct_sector_codes(self):
        doc = self.convert(2)
        c = doc["fnoContent"]
        self.assertEqual(c["application_01"]["_002"], {"manual": False, "value": None})
        self.assertEqual(c["application_02"][1]["I"], "1050")
        self.assertEqual(c["application_02"][1]["H3"], "01.01.2023")
        self.assertEqual(c["application_02"][0]["AH"], 0)
        self.assertIsNone(c["application_02"][0]["AG"])
        self.assertEqual(c["calculatedIndicators"]["_001"]["total"], 23600)
        self.assertIsNone(doc["id"])


@unittest.skipUnless(PACKAGE, "requires r142")
class Deducted(unittest.TestCase):
    def test_unexplained_rounding_is_never_accepted_as_tolerance(self):
        from test_strict200 import check

        for suffix in ("xml", "json"):
            files = sorted((ROOT / "examples/r142/deduction").glob("2025-Q?." + suffix))
            r = check(*files, year=2025, rc=1)
            self.assertTrue(all(q["controls"]["passed"] for q in r["quarters"]))
            self.assertEqual(
                [
                    (t["line"], t["actual"], t["expected"])
                    for t in r["annual"][0]["checks"]
                    if not t["passed"]
                ],
                [("01.003", 26114000, 26114400)],
            )

    def test_synthetic_eaeu_with_claimed_deduction_passes_both_profiles(self):
        from test_strict200 import check

        files = sorted((ROOT / "examples/r142/exact").glob("2025-Q?.xml"))
        self.assertEqual(len(files), 4)
        r = check(*files, year=2025)
        self.assertTrue(r["annual"][0]["passed"])
        self.assertTrue(r["localPassed"])
        for q in r["quarters"]:
            self.assertTrue(q["sono"]["activePassed"])
            self.assertTrue(q["controls"]["passed"])
        xml = ET.parse(files[1])
        self.assertEqual(xml.findtext(".//field_200_02_V"), "1")
        self.assertEqual(xml.findtext(".//field_200_02_W_SUM"), "165144")
        self.assertEqual(xml.findtext(".//field_200_01_003_4"), "73244")
        native = check(
            *sorted((ROOT / "examples/r142/exact").glob("2025-Q?.json")), year=2025
        )
        self.assertTrue(native["localPassed"])
        self.assertEqual(native["annual"], r["annual"])
