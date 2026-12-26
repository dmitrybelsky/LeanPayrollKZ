"""Public CLI tests against separately transcribed public demonstrations."""

import json
import subprocess
import sys
import tempfile
import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[1]
VIDEOS = ROOT / "examples/videos"


def read(name):
    return json.loads((VIDEOS / (name + ".json")).read_text())


def report(name, observations=None, facts=None, rc=1):
    if observations is None:
        observations = read(name + "-observed")
    with tempfile.TemporaryDirectory() as td:
        path = VIDEOS / (name + "-facts.json")
        if facts is not None:
            path = Path(td) / "source.json"
            path.write_text(json.dumps(facts))
        p = subprocess.run(
            [sys.executable, ROOT / "app/video200.py", "--facts", path],
            input=json.dumps(observations),
            text=True,
            capture_output=True,
            timeout=15,
        )
    if p.returncode != rc or p.stderr:
        raise AssertionError((p.returncode, p.stdout[:450], p.stderr[:300]))
    return json.loads(p.stdout)


class Video200(unittest.TestCase):
    def test_april_archived_payslip_and_retroactive_rule_are_distinct(self):
        r = report("zup")
        self.assertEqual(r["status"], "partialEvidence")
        self.assertFalse(r["filingVerified"])
        self.assertEqual((r["compared"], r["matched"]), (30, 29))
        self.assertEqual([(v["cell"], v["delta"]) for v in r["differences"]], [("5.ipn", -904360)])
        self.assertEqual(r["checks"]["documentGross"]["expected"], 310710000)
        self.assertEqual(r["checks"]["3.ipn"]["expected"], 2969520)
        self.assertEqual(r["checks"]["4.ipn"]["expected"], 2065160)
        self.assertEqual(r["checks"]["closingRow4"]["expected"], 33134840)
        self.assertEqual(r["checks"]["5.sn"]["expected"], 1491840)
        self.assertEqual(
            r["restatedRow4"], dict(ipnTiyn=2045500, netTiyn=33154500, ipnChangeTiyn=-19660)
        )
        changed = read("zup-facts")
        changed["postingGross"][1] -= 1
        changed["rows"]["4"]["soleFamilyDeduction"] = 9240200
        other = report("zup", facts=changed)
        self.assertEqual(other["checks"]["documentGross"]["delta"], 1)
        self.assertEqual(other["checks"]["4.ipn"]["delta"], 19660)
        self.assertEqual(other["checks"]["5.ipn"]["delta"], -904360)

    def test_selected_annual_register_plus_contract_reaches_20005(self):
        r = report("annual")
        self.assertEqual(r["checks"]["200.05.H"]["expected"], 7300000)
        self.assertEqual(r["checks"]["netMovement"]["expected"], 7515000)
        self.assertEqual(r["checks"]["contractK"]["expected"], 10000)
        self.assertEqual((r["matched"], r["compared"]), (4, 4))
        self.assertFalse(r["filingVerified"])
        self.assertEqual(r["status"], "partialEvidence")
        changed = read("annual-observed")
        changed["200.05.H"] -= 100000
        self.assertEqual(report("annual", changed)["differences"][0]["delta"], -100000)

    def test_company_head_and_branch_are_separate_quarterly_controls(self):
        r = report("quarter")
        self.assertEqual(r["differences"], [])
        self.assertEqual(r["matched"], 10)
        self.assertEqual(r["checks"]["200.00.001"]["expected"], 4677967)
        self.assertEqual(r["checks"]["200.00.002"]["expected"], 1074748)
        self.assertEqual(r["checks"]["200.01.003"]["expected"], 4798117)
        self.assertEqual(r["checks"]["200.03.001"]["expected"], 120150)
        self.assertEqual(r["checks"]["200.03.002"]["expected"], 225000)
        self.assertEqual(r["checks"]["200.01.004"]["expected"], 5386346)
        self.assertEqual(r["checks"]["200.01.001"]["expected"], 92797478)
        self.assertFalse(r["filingVerified"])
        self.assertIn("200.01.007", r["unverifiedTotals"])
        changed = read("quarter-observed")
        changed["after"]["200.00.001"] += 120150
        changed["after"]["200.03.001"] = 0
        self.assertEqual(
            [d["delta"] for d in report("quarter", changed)["differences"]], [120150, -120150]
        )

    def test_legal_period_is_not_inferred_from_matching_turnovers(self):
        r = report("quarter")
        self.assertEqual(r["recognition"], "unverified")
        self.assertEqual(
            r["correctionsKZT"],
            {
                "200.00.001": 3750000,
                "200.01.001.B": 75000000,
                "200.01.004": -241710,
                "200.01.007": 206862,
            },
        )
        self.assertEqual(r["movementDifferences"], [])
        self.assertEqual(r["gph"]["matched"], 5)
        self.assertEqual(r["gph"]["netTiyn"], 20686200)
        facts = read("quarter-facts")
        facts["basic"] = False
        other = report("quarter", facts=facts)
        self.assertEqual(other["gph"]["netTiyn"], 19388700)
        self.assertEqual(other["gph"]["matched"], 3)
        self.assertEqual(other["matched"], 10)
        raw = read("quarter-observed")
        raw["after"]["200.01.007"] += 34848
        other = report("quarter", raw)
        self.assertEqual(other["movementDifferences"], [{"cell": "200.01.007", "deltaKZT": 34848}])
        self.assertEqual(other["matched"], 10)

    def test_movements_cannot_prove_the_payment_policy(self):
        r = report("quarter")
        self.assertEqual(r["unattributedDebtChangeKZT"], -34848)
        self.assertEqual(r["registerHypothesisGapKZT"], 0)
        self.assertEqual(r["closingGapTiyn"], 0)
        self.assertEqual(r["paymentGapTiyn"], 0)
        self.assertFalse(r["hasDiscrepancies"])
        changed = read("quarter-observed")
        changed["closing3350"] += 1
        alt = report("quarter", changed)
        self.assertTrue(alt["hasDiscrepancies"])
        self.assertEqual(alt["closingGapTiyn"], 1)
        facts = read("quarter-facts")
        facts["priorRegister"]["amount"] = 0
        alt = report("quarter", facts=facts)
        self.assertEqual(alt["registerHypothesisGapKZT"], -34848)
        self.assertEqual(alt["matched"], 10)
        self.assertEqual(alt["movementDifferences"], [])
        self.assertTrue(alt["hasDiscrepancies"])

    def test_mixed_sources_missing_or_extra_values_never_validate(self):
        for change in [
            dict(product="ZUP-KZ-3.1"),
            dict(period="2026-Q2"),
            dict(frames=[]),
            dict(video="fQey3nkIgo0"),
        ]:
            raw = dict(read("quarter-observed"), **change)
            self.assertIn("error", report("quarter", raw, rc=2))
        for value in [None, True, 20651.60]:
            raw = read("zup-observed")
            raw["rows"]["4"]["ipn"] = value
            self.assertIn("error", report("zup", raw, rc=2))
        raw = read("quarter-observed")
        raw["after"]["200.00.003"] = 0
        self.assertIn("error", report("quarter", raw, rc=2))
        data = read("quarter-facts")
        data["payment"]["date"] = "2026-04-01"
        self.assertIn("error", report("quarter", facts=data, rc=2))
