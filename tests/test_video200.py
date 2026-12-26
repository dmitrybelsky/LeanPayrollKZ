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
        self.assertEqual(
            [(v["cell"], v["delta"]) for v in r["differences"]], [("5.ipn", -904360)]
        )
        self.assertEqual(r["checks"]["documentGross"]["expected"], 310710000)
        self.assertEqual(r["checks"]["3.ipn"]["expected"], 2969520)
        self.assertEqual(r["checks"]["4.ipn"]["expected"], 2065160)
        self.assertEqual(r["checks"]["closingRow4"]["expected"], 33134840)
        self.assertEqual(r["checks"]["5.sn"]["expected"], 1491840)
        self.assertEqual(
            r["restatedRow4"],
            dict(ipnTiyn=2045500, netTiyn=33154500, ipnChangeTiyn=-19660),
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
            [d["delta"] for d in report("quarter", changed)["differences"]],
            [120150, -120150],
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
        self.assertEqual(
            other["movementDifferences"], [{"cell": "200.01.007", "deltaKZT": 34848}]
        )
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

    def test_bank_register_matches_nine_individual_balances_before_payment(self):
        r = report("zup")
        bank = r["settlement"]
        self.assertEqual(bank["netTiyn"], 268079120)
        self.assertEqual(bank["unallocatedTiyn"], 0)
        self.assertFalse(bank["bankExecutionVerified"])
        self.assertEqual(bank["differences"], [])
        modified = read("zup-observed")
        modified["bank"][0] += 1
        modified["bank"][1] -= 1
        changed = report("zup", modified)["settlement"]
        self.assertEqual(changed["unallocatedTiyn"], 0)
        self.assertEqual([v["delta"] for v in changed["differences"]], [1, -1])

    def test_debt_and_current_month_are_separate_for_five_transfers(self):
        r = report("zup")
        b = r["contributions"]
        self.assertEqual(b["openingTiyn"], 67185222)
        self.assertEqual(b["currentTiyn"], 53886650)
        self.assertEqual(b["transfersTiyn"], 121071872)
        self.assertEqual(b["differences"], [])
        self.assertEqual(b["rowCount"], 40)
        self.assertEqual(b["checks"]["oosms.statement"]["expected"], 13977000)
        self.assertEqual(b["checks"]["opv.current"]["actual"], 23071000)
        self.assertEqual(b["checks"]["opv.statement"]["actual"], 57491972)
        self.assertEqual(b["checks"]["oosms.order"]["actual"], 13977000)
        self.assertEqual(b["differentDocumentMonths"], ["oosms"])
        facts = read("zup-facts")
        facts["debts"]["opv"][0][0] -= 1
        facts["debts"]["opv"][1][0] += 1
        changed = report("zup", facts=facts)["contributions"]
        self.assertEqual([d["delta"] for d in changed["differences"]], [1, -1])
        self.assertEqual(changed["checks"]["opv.statement"]["delta"], 0)

    def test_missing_debt_lines_and_invalid_month_do_not_count_as_zero(self):
        facts = read("zup-facts")
        obs = read("zup-observed")
        facts["debts"]["so"].pop()
        obs["transfers"]["so"].pop()
        self.assertIn("error", report("zup", obs, facts, rc=2))
        facts = read("zup-facts")
        facts["debts"]["vosms"][2][0] = None
        self.assertIn("error", report("zup", facts=facts, rc=2))
        obs = read("zup-observed")
        obs["oosmsOrder"]["orderDate"] = "2025-05-01"
        self.assertIn("error", report("zup", obs, rc=2))
        obs = read("zup-observed")
        obs["transferStatements"]["ipn"] = 14945680
        self.assertIn("error", report("zup", obs, rc=2))

    def test_q2_candidates_use_current_debt_columns_and_never_claim_a_return(self):
        r = report("zup")
        b = r["contributions"]
        self.assertEqual(b["blankOpening"], ["opvr.row.7", "oosms.row.8", "so.row.9"])
        self.assertEqual(r["settlement"]["blankWithholding"], ["bank.1"])
        form = r["form200"]
        self.assertEqual(form["quarter"], "2025-Q2")
        self.assertEqual(form["missingMonths"], ["2025-05", "2025-06"])
        self.assertEqual(
            form["sectionsWithoutEvidence"], [f"200.0{i}" for i in range(7)]
        )
        self.assertEqual(form["compared"], 0)
        self.assertEqual(
            form["candidateTiyn"],
            {
                "200.00.005": 17946160,
                "200.00.008": 14041400,
                "200.00.010": 6921300,
                "200.00.011": 4614200,
                "200.00.013": 5238750,
                "200.01.001": 310710000,
                "200.01.003": 14945680,
            },
        )
        self.assertEqual(
            form["paymentDependentTiyn"],
            {"200.00.001": 14945680, "200.00.002": 23071000},
        )
        self.assertFalse(form["recognitionVerified"])
        changed = read("zup-observed")
        changed["transferStatements"]["opv"] += 10000
        other = report("zup", changed)
        self.assertEqual(
            other["form200"]["paymentDependentTiyn"], form["paymentDependentTiyn"]
        )
        self.assertEqual(other["contributions"]["differences"][0]["delta"], 10000)
        self.assertFalse(other["filingVerified"])

    def test_hourly_alternative_does_not_override_the_observed_discrepancy(self):
        r = report("zup")
        scenario = r["hourlyIpn"]
        self.assertFalse(scenario["deductionVerified"])
        self.assertEqual(scenario["standardOnlyTiyn"], 1983920)
        self.assertEqual(scenario["with23Tiyn"], 1079560)
        self.assertEqual(scenario["with23_5Tiyn"], 1059900)
        self.assertEqual(r["checks"]["5.ipn"]["delta"], -904360)
        self.assertEqual(r["form200"]["payrollControls"]["differences"], [])
        raw = read("zup-observed")
        raw["rows"]["5"]["ipn"] = 1983920
        other = report("zup", raw)
        self.assertEqual(other["hourlyIpn"], scenario)
        self.assertEqual(other["differences"], [])
        self.assertTrue(other["hasDiscrepancies"])
        self.assertEqual(other["settlement"]["checks"]["5.withheld"]["delta"], -904360)

    def test_equal_totals_cannot_hide_swapped_document_lines(self):
        facts = read("zup-facts")
        facts["postingGross"][0] += 100
        facts["postingGross"][6] -= 100
        raw = read("zup-observed")
        raw["bank"][4] += 100
        raw["bank"][1] -= 100
        changed = report("zup", raw, facts)
        self.assertEqual(changed["checks"]["documentGross"]["delta"], 0)
        self.assertEqual(changed["settlement"]["unallocatedTiyn"], 0)
        self.assertEqual(
            [(v["cell"], v["delta"]) for v in changed["settlement"]["differences"]],
            [("2.gross", -100), ("5.gross", 100)],
        )
