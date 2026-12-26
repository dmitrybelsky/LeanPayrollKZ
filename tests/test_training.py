"""Public CLI. Synthetic fixtures cannot establish the provenance of a 1C export."""

import unittest
import json
import tempfile
from pathlib import Path
from test_isna import BIN, IIN, ROOT, cli, draft

PAY = ROOT / "examples/isna-payroll.json"

OTHER = "850101400011"


def months(x, last=None):
    z = x if last is None else last
    return dict(I=x, II=x, III=z, total=2 * x + z)


def allocation():
    return dict(
        organization=BIN, quarter="2026-Q1", units=[dict(bin=BIN, people=[IIN])], contracts=[]
    )


class Training(unittest.TestCase):
    def test_coverage_never_counts_absent_annexes_or_rebuilt_totals(self):
        doc = cli(draft(), "--payroll", PAY, "--json")
        del doc["fnoContent"]["calculatedIndicators"]["_001"]["total"]
        r = cli(doc, "--reconcile-payroll", PAY, rc=1)
        rows = r["coverage"]
        self.assertEqual(set(rows), {f"200.0{i}" for i in range(7)})
        self.assertEqual(sum(x["compared"] for x in rows.values()), 50)
        self.assertEqual(rows["200.00"]["missing"], 1)
        self.assertEqual(rows["200.01"]["status"], "matchedCells")
        self.assertEqual(rows["200.03"]["status"], "noEvidence")
        self.assertFalse(r["hasComparedCellInEverySection"])

    def allocated(self, doc, data, controls, rc=0, *args):
        with tempfile.TemporaryDirectory() as td:
            ledger = Path(td) / "ledger.json"
            ledger.write_text(json.dumps(data))
            plan = Path(td) / "controls.json"
            plan.write_text(json.dumps(controls))
            return cli(doc, "--reconcile-payroll", ledger, "--allocations", plan, *args, rc=rc)

    def test_recompute_head_and_branch_keep_consolidated_income(self):
        data = json.loads(PAY.read_text())
        led = data["register"]["employees"]
        led.append(dict(led[0], person=OTHER, contract="C2"))
        controls = allocation()
        controls["units"].append(dict(bin=OTHER, people=[OTHER]))
        doc = cli(draft(), "--payroll", PAY, "--json")
        c = doc["fnoContent"]
        c["commonInfo"].update(_11=True, _13=1)
        c["commonInfo"]["selectedApplications"].append("application_03")
        c["application_03"] = [
            dict(
                _7=OTHER,
                _3="6001",
                _5=["NEXT_PRIORITY"],
                _8="Branch",
                _9="6002",
                _001=months(0),
                _002=months(0),
                _003=months(0),
                _004=months(15840),
                _005=months(13500),
                _006=months(9000),
                _007=months(6000),
                _008=months(10500),
            )
        ]
        income = c["application_01"]
        income.update(
            _001=months(600000, 650000),
            _003=months(52800, 57200),
            _008=months(528000, 572000),
            _004=1108800,
            _006=123200,
        )
        r = self.allocated(doc, data, controls)
        self.assertEqual(r["coverage"]["200.03"]["compared"], 32)
        c["application_03"][0]["_004"].update(I=15839, II=15841)
        r = self.allocated(doc, data, controls, 1)
        self.assertEqual([x["delta"] for x in r["differences"]], [-1, 1])
        self.assertNotIn(OTHER, json.dumps(r))
        controls["units"][0]["people"].append(OTHER)
        self.assertIn("allocationPartition", self.allocated(doc, data, controls, 2)["errors"])

    def test_contract_monthly_rounding_leading_zeros_and_missing_total(self):
        doc = cli(draft(), "--payroll", PAY, "--json")
        c = doc["fnoContent"]
        c["commonInfo"].update(_14=1)
        c["commonInfo"]["selectedApplications"].append("application_04")
        row = dict(
            _4=dict(A="001", B="01.02.2020"),
            _001=months(25),
            _002=dict(I=6, II=6, III=6),
            _003=months(2),
        )
        c["application_04"] = [row]
        plan = allocation()
        plan["contracts"] = [dict(number="001", date="01.02.2020", base=[25] * 3, rate=[6] * 3)]
        data = json.loads(PAY.read_text())
        r = self.allocated(doc, data, plan, 1)
        self.assertEqual(r["coverage"]["200.04"]["compared"], 11)
        self.assertIn("contractTaxScopeReview", r["warnings"])
        del row["_003"]["total"]
        self.assertEqual(self.allocated(doc, data, plan, 1)["missing"][0]["slot"], "total")
        row["_4"]["A"] = "1"
        r = self.allocated(doc, data, plan, 1)
        self.assertEqual(len(r["missing"]), 11)
        self.assertEqual(r["unsupported"][0]["reason"], "unmatchedZupSection")
        plan["contracts"] *= 2
        self.assertIn("duplicateContract", self.allocated(doc, data, plan, 2)["errors"])

    def test_same_person_under_different_bin_is_not_a_match(self):
        from test_settlement import year_data

        data = year_data(2026, 3)
        data["register"]["organization"] = BIN
        employee = data["register"]["employees"][0]
        employee["person"] = IIN
        month = json.loads((ROOT / "examples/tax-single.json").read_text())["months"][0]
        employee["ledger"]["months"] = [dict(month, month=202600 + i) for i in (1, 2, 3)]
        data["forms"][0]["liquidation"] = 20260330
        doc = draft()
        doc["declarationTypes"] = ["LIQUIDATION"]
        doc["fnoContent"]["application_06"] = [
            dict(commonInfo=dict(_3=BIN), table=[dict(B="Test", C=IIN, D="1")])
        ]
        with tempfile.TemporaryDirectory() as td:
            path = Path(td) / "single"
            path.write_text(json.dumps(data))
            raw = cli(doc, "--payroll", path, "--json")
            doc["fnoContent"]["application_06"][0]["commonInfo"]["_3"] = OTHER
            self.assertIn(
                "unallocatedSingleGroup", cli(doc, "--payroll", path, "--json", rc=2)["errors"]
            )
        self.assertEqual(
            self.allocated(raw, data, allocation(), 1)["coverage"]["200.06"]["compared"], 9
        )
        raw["fnoContent"]["application_06"][0]["commonInfo"]["_3"] = OTHER
        r = self.allocated(raw, data, allocation(), 1)
        self.assertEqual(r["coverage"]["200.06"]["compared"], 0)
        self.assertEqual(
            {x["reason"] for x in r["unsupported"]},
            {"unmatchedZupPerson", "unmatchedPayrollPerson"},
        )

    def test_half_paid_opening_gph_stays_separate_from_current_salary(self):
        from test_settlement import year_data, pay, result

        d = year_data(2026)
        d["forms"].append(dict(quarter="2026-Q4", confirmed=True))
        debt = dict(
            person="A",
            period="2025-12",
            net=23760000,
            ipn=2640000,
            opv=3000000,
            incomeType="contract",
        )
        d["opening"] = [debt]
        d["events"] = [pay()]
        first, annual = result(d)["forms"]
        self.assertEqual(first["lines"]["200.00.001"], [13200, 0, 0, 13200])
        self.assertEqual(first["lines"]["200.01.007"], [150000, 0, 0, 150000])
        self.assertEqual(annual["lines"]["200.00.001"], [0] * 4)
        resident = {p["category"]: p["columns"] for p in annual["persons"]}
        self.assertEqual(resident["1"]["Q"], 0)
        self.assertEqual(resident["2"], dict(Q=150000, R=13200, S=15000))
        debt["incomeType"] = "mixed"
        mixed = result(d)["forms"][1]
        self.assertIn("splitPaymentReview", mixed["warnings"])
        self.assertFalse(set("PQRS") & mixed["persons"][0]["columns"].keys())
        del debt["incomeType"]
        unknown = result(d)["forms"][1]
        self.assertIn("openingIncomeReview", unknown["warnings"])
        self.assertNotIn("Q", unknown["persons"][0]["columns"])

    def test_every_section_is_compared_and_an_independent_change_is_visible(self):
        directory = ROOT / "examples/synthetic-seven"
        args = [
            "--reconcile-payroll",
            directory / "ledger.json",
            "--allocations",
            directory / "allocations.json",
        ]
        raw = json.loads((directory / "declaration.json").read_text())
        r = cli(raw, *args, rc=1)
        self.assertTrue(r["hasComparedCellInEverySection"])
        self.assertFalse(r["filingVerified"])
        self.assertEqual(r["status"], "review")
        self.assertEqual(r["compared"], 134)
        self.assertTrue(
            all(not r[k] for k in ("differences", "missing", "unsupported", "sourceIssues"))
        )
        c = raw["fnoContent"]
        for n, (row, field) in enumerate(
            [
                (c["calculatedIndicators"]["_005"], "I"),
                (c["application_01"], "_004"),
                (c["application_02"][0], "O"),
                (c["application_03"][0]["_004"], "II"),
                (c["application_04"][0]["_003"], "III"),
                (c["application_05"][0], "H"),
                (c["application_06"][0]["table"][0], "M"),
            ]
        ):
            with self.subTest(annex=n):
                row[field] += 1
                change = cli(raw, *args, rc=1)
                self.assertEqual(change["coverage"][f"200.0{n}"]["different"], 1)
                self.assertEqual([d["delta"] for d in change["differences"]], [1])
                row[field] -= 1
        del c["commonInfo"]["_13"]
        del c["application_03"][0]["_004"]["total"]
        r = cli(raw, *args, rc=1)
        self.assertEqual(r["coverage"]["200.03"]["missing"], 1)
        self.assertIn("missingSourceField _13", r["sourceIssues"])
        self.assertEqual(r["status"], "review")

    def test_pure_difference_requires_review_and_bad_income_type_is_rejected(self):
        raw = cli(draft(), "--payroll", PAY, "--json")
        raw["fnoContent"]["application_01"]["_004"] += 1
        r = cli(raw, "--reconcile-payroll", PAY, rc=1)
        self.assertEqual(r["status"], "different")
        self.assertTrue(r["reviewRequired"])
        data = json.loads(PAY.read_text())
        data["opening"][0]["incomeType"] = "contrcat"
        self.assertIn("invalidOpening", self.allocated(raw, data, allocation(), 2)["errors"])

    def test_require_all_sections_cannot_pass_on_two_covered_sections(self):
        doc = cli(draft(), "--payroll", PAY, "--json")
        r = cli(doc, "--reconcile-payroll", PAY, "--require-all-sections", rc=1)
        self.assertEqual(r["status"], "review")
        self.assertIn("incompleteSectionCoverage", r["warnings"])
        self.assertEqual(r["sectionsWithoutEvidence"], [f"200.0{i}" for i in range(2, 7)])

    def test_branch_flag_and_detail_cannot_be_hidden_by_an_empty_section(self):
        doc = cli(draft(), "--payroll", PAY, "--json")
        doc["fnoContent"]["commonInfo"]["_11"] = True
        r = cli(doc, "--reconcile-payroll", PAY, rc=1)
        self.assertIn("missingBranchAllocation", r["sourceIssues"])

    def test_hidden_details_and_group_category_remain_unverified(self):
        directory = ROOT / "examples/synthetic-seven"
        raw = json.loads((directory / "declaration.json").read_text())
        c = raw["fnoContent"]
        c["application_05"][0].update(IJ=[dict(I="429-1", J=123)])
        c["application_06"][0]["table"][0]["D"] = "2"
        r = cli(
            raw,
            "--reconcile-payroll",
            directory / "ledger.json",
            "--allocations",
            directory / "allocations.json",
            rc=1,
        )
        self.assertEqual(
            {(e["line"], e["slot"]) for e in r["unsupported"]}, {("200.05", "IJ"), ("200.06", "D")}
        )

    def test_social_limit_restarts_in_second_month_of_mixed_income(self):
        from test_settlement import year_data, result

        data = year_data(2026, 3)
        data["forms"][0]["liquidation"] = 20260330
        month = json.loads((ROOT / "examples/review-limit.json").read_text())["months"][-1]
        data["register"]["employees"][0]["ledger"]["months"] = [
            dict(month, month=202600 + i, gross=wage)
            for i, wage in enumerate((70000000, 10000000, 70000000), 1)
        ]
        f = result(data)["forms"][0]
        # January and March exhaust the cap on salary. In February,
        # (333333 - 33333) * 5% = 15000 for services on top of 4500.
        self.assertEqual(f["lines"]["200.00.008"], [29750, 19500, 29750, 79000])
        self.assertEqual(
            {p["category"]: p["columns"]["W"] for p in f["persons"]}, {"1": 64000, "2": 15000}
        )

    def test_opening_ep_and_nonresident_stay_out_of_resident_payments(self):
        from test_settlement import year_data, pay, result

        data = year_data(2026, 3)
        data["events"] = [pay()]
        debt = dict(
            person="A",
            period="2025-12",
            net=23760000,
            ipn=2640000,
            opv=3000000,
            incomeType="single",
        )
        data["opening"] = [debt]
        f = result(data)["forms"][0]
        self.assertEqual(f["lines"]["200.00.001"], [0] * 4)
        self.assertEqual(f["lines"]["200.01.005"], 0)
        debt["incomeType"] = "nonresident"
        f = result(data)["forms"][0]
        self.assertEqual(f["persons"][0]["form"], "200.02")
        self.assertEqual(f["persons"][0]["columns"], dict(X=150000, Y=13200, Z=15000))
