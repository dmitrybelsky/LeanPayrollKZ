"""Black-box checks. Only source events are sent to the Lean executable."""
import csv
import json
import subprocess
import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[1]


def facts(period="2026-12"):
    return json.loads((ROOT / f"examples/{period}.json").read_text())


def compute(data):
    proc = subprocess.run([ROOT / ".lake/build/bin/payroll"], input=json.dumps(data),
                          capture_output=True, text=True, check=True, timeout=10)
    return json.loads(proc.stdout)


class Monthly(unittest.TestCase):
    def test_T01_original_csv(self):
        with (ROOT / "examples/payroll.csv").open() as f:
            rows = list(csv.DictReader(f))
        self.assertEqual(len(rows), 2)
        for row in rows:
            with self.subTest(month=row["period"]):
                result = compute(facts(row["period"]))
                for field, value in row.items():
                    if field.endswith("_kzt"):
                        self.assertEqual(result[field[:-4]], int(value) * 100, field)
                    elif field.endswith("_hours"):
                        self.assertEqual(result[field[:-6] + "_minutes"], int(value) * 60)
                    else:
                        self.assertEqual(result[field], value)
                self.assertEqual(result["version"], facts(row["period"])["versions"][0])

    def test_T02_unpaid_half_month(self):
        data = facts()
        data["salary"] = 40000000
        for day in data["days"][:11]:
            day.update(spans=[], unpaid=480)
        self.assertEqual(compute(data)["gross"], 20000000)
        data["days"][0]["unpaid"] = 0
        self.assertEqual(compute(data), {"error": "incompleteDay"})

    def test_T04_intervals(self):
        data = facts()
        baseline = compute(data)
        day = data["days"][0]
        day["spans"] = [[540, 600], [600, 780], [840, 1080]]
        self.assertEqual(compute(data), baseline)
        day["spans"][1][0] -= 1
        self.assertEqual(compute(data), {"error": "invalidInterval"})

    def test_T06_application(self):
        data = facts("2027-01")
        data["deduction"] = "no"
        self.assertEqual(compute(data)["ipn"], 2640000)
        data["deduction"] = "unknown"
        self.assertEqual(compute(data), {"error": "missingApplication"})

    def test_T07_caps(self):
        data = facts()
        data["salary"] = 200000000
        result = compute(data)
        self.assertEqual([result[k] for k in ("vosms", "oosms", "so")],
                         [3400000, 6000000, 2975000])

    def test_T08_cutoff(self):
        for year, expected in [(1974, 0), (1975, 1050000)]:
            data = facts()
            data["birthYear"] = year
            self.assertEqual(compute(data)["opvr"], expected)

    def test_T14_preconditions(self):
        for field, value, error in [
            ("versions", [], "missingVersion"),
            ("versions", ["kz-2026-v1"] * 2, "versionConflict"),
            ("versions", ["kz-2027-v1"], "wrongVersion"),
            ("profile", "unknown", "unsupportedProfile"),
            ("opening", None, "missingOpening"),
            ("period", "2026-11", "unsupportedPeriod"),
            ("salary", 30000001, "roundingRequired"),
            ("salary", 8000000, "belowMinimum"),
            ("salary", -1, "invalidInput"),
            ("birthYear", 2030, "unsupportedProfile"),
        ]:
            with self.subTest(field=field, value=value):
                data = facts()
                data[field] = value
                self.assertEqual(compute(data), {"error": error})

    def test_inconsistent_opening(self):
        data = facts()
        data["opening"]["tax"] += 100
        self.assertEqual(compute(data), {"error": "invalidOpening"})
        data = facts("2027-01")
        data["opening"] = facts()["opening"]
        self.assertEqual(compute(data), {"error": "invalidOpening"})

    def test_missing_or_substituted_day(self):
        for wrong in (0, 1, 16, 32):
            data = facts()
            if wrong:
                data["days"][1]["day"] = wrong
            else:
                data["days"].pop()
            self.assertEqual(compute(data), {"error": "calendarMismatch"})

    def test_disputes_block_final_amounts(self):
        cases = json.loads((ROOT / "cases/cases.json").read_text())["cases"]
        ids = [c["id"] for c in cases if c["mode"] == "разбор"]
        self.assertEqual(len(ids), 9)
        for key in ids + ["unknown"]:
            with self.subTest(key=key):
                data = facts()
                data["disputes"] = [key]
                self.assertEqual(compute(data), {"error": "reviewRequired", "disputes": [key]})
        data = facts()
        data["opening"]["basic"] -= 2975000
        data["opening"]["unused"] = 2975000
        self.assertEqual(compute(data), {"error": "reviewRequired", "disputes": ["K12"]})

    def test_special_hours_or_unexpected_payment(self):
        data = facts()
        data["days"][0]["spans"] = [[0, 480]]
        self.assertEqual(compute(data), {"error": "outsideSchedule"})
        data = facts()
        data["bonus"] = 100000
        self.assertEqual(compute(data), {"error": "invalidInput"})

    def test_T05_crossing_in_full_slip(self):
        data = facts()
        data.update(salary=8500000, deduction="no",
                    opening=dict(taxable=3668780000, tax=366878000, basic=0, unused=0))
        result = compute(data)
        self.assertEqual(result["taxable"], 7480000)
        # 74,700 KZT at 10% and the last 100 KZT at 15%.
        self.assertEqual(result["ipn"], 748500)
        self.assertEqual(result["net"], 6731500)
        self.assertEqual(result["closing"]["taxable"], 3676260000)
        self.assertEqual(result["closing"]["tax"], 367626500)

    def test_minimum_salary_in_january(self):
        data = facts("2027-01")
        data.update(salary=11000000, deduction="no")
        result = compute(data)
        for key, kzt in dict(gross=110000, opv=11000, vosms=2200, ipn=9680,
                             net=87120, opvr=4950, oosms=3300, so=5500, sn=5808,
                             gross_plus_employer=129558).items():
            self.assertEqual(result[key], 100 * kzt, key)
        data["deduction"] = "yes"
        result = compute(data)
        self.assertEqual(result["ipn"], 0)
        self.assertEqual(result["closing"]["unused"], 4399000)

    def test_fractional_contribution_or_invalid_history(self):
        data = facts()
        data["salary"] = 8500100
        self.assertEqual(compute(data), {"error": "roundingRequired"})
        data = facts()
        data["opening"]["basic"] += 100
        self.assertEqual(compute(data), {"error": "invalidOpening"})

    def test_nested_fields_and_types(self):
        data = facts()
        data["days"][0]["payment"] = 0
        self.assertEqual(compute(data), {"error": "invalidInput"})
        data = facts()
        data["salary"] = "30000000"
        self.assertEqual(compute(data), {"error": "invalidInput"})
