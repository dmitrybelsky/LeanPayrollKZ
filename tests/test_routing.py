"""Exercises only public payroll, declaration and reconciliation commands."""

import json
import tempfile
import unittest
from pathlib import Path

from test_isna import BIN, IIN, cli, draft
from test_recognition import mixed


def scenario():
    data = mixed()
    data["register"]["organization"] = BIN
    data["register"]["employees"][0]["person"] = IIN
    data["events"][0]["person"] = IIN
    doc = draft()
    doc.update(currencyCode="KZT", periodType="QUARTER")
    doc["fnoContent"]["type"] = "fno200"
    doc["declarationTypes"] = ["LIQUIDATION"]
    doc["fnoContent"]["application_05"] = [
        dict(B="Test", C=IIN, D="12"),
        dict(B="Test", C=IIN, D="1"),
    ]
    return data, doc


def compare(data, doc, *, decision=None, plan=None, rc=1):
    with tempfile.TemporaryDirectory() as td:

        def write(name, value):
            p = Path(td) / name
            p.write_text(json.dumps(value))
            return p

        args = ["--reconcile-payroll", write("ledger", data)]
        if decision:
            args.extend(["--gph-decision", write("decision", decision)])
        if plan:
            args.extend(["--allocations", write("allocations", plan)])
        return cli(doc, *args, rc=rc)


def decision(doc, date=20260107):
    return dict(
        quarter="2026-Q1",
        revisionUid=doc["revisionUid"],
        organization=BIN,
        dictionaryDate=date,
        code="12",
        basis="protocol-17",
        source="dictionary",
    )


class Status(unittest.TestCase):
    def test_versioned_status_separates_wage_from_service(self):
        data, doc = scenario()
        r = compare(data, doc, decision=decision(doc))
        self.assertEqual(r["gphStatusAudit"]["code"], "12")
        self.assertEqual(r["gphStatusAudit"]["dictionaryCode"], "12")
        self.assertEqual(r["gphStatusAudit"]["rulesCode"], "2")
        self.assertIn("statusDictionaryReview", r["warnings"])
        self.assertFalse(
            any(x.get("reason") == "unmatchedPayrollPerson" for x in r["unsupported"])
        )
        self.assertNotIn(IIN, json.dumps(r))

    def test_prior_year_debt_tracks_payment_date_not_order_or_dictionary_date(self):
        data, doc = scenario()
        data["opening"] = [
            dict(
                person=IIN,
                period="2025-12",
                incomeType="contract",
                net=1600000,
                ipn=100000,
                opv=200000,
            )
        ]
        data["events"] = [
            dict(
                person=IIN,
                id="P",
                kind="payment",
                period="2025-12",
                amount=1600000,
                paidIncome=2000000,
                ipn=100000,
                opv=200000,
                orderDate=20251231,
                date=20260101,
            )
        ]
        for when, meaning in [
            (1, "gap"),
            (2, "immigrant"),
            (6, "immigrant"),
            (7, "services"),
        ]:
            data["events"][0]["date"] = 20260100 + when
            r = compare(data, doc, decision=decision(doc))
            self.assertEqual(
                r["gphStatusAudit"]["payments"],
                [
                    dict(
                        accrual="2025-12",
                        date=20260100 + when,
                        accrualCode="2",
                        dictionaryAtPayment=meaning,
                    )
                ],
            )
            self.assertIn("gphCarryReview", r["warnings"])
            if when < 7:
                self.assertIn("gphJanuaryGap", r["warnings"])
                self.assertIn(
                    "gphDecisionConflict",
                    compare(data, doc, decision=decision(doc, 20260100 + when), rc=2)[
                        "errors"
                    ],
                )
        self.assertIn(
            "gphDecisionScope",
            compare(data, doc, decision=dict(decision(doc), revisionUid="other"), rc=2)[
                "errors"
            ],
        )

    def test_manifest_decision_bound_to_revision_and_legacy_uses_prior_edition(self):
        from test_chain200 import example, report

        for year in (2023, 2024, 2025, 2026):
            p = example(year)
            pay = p["payments"]
            pay["opening"].append(
                dict(
                    person=IIN,
                    period=f"{year - 1}-12",
                    net=23760000,
                    opv=3000000,
                    ipn=2640000,
                    incomeType="contract",
                )
            )
            pay["events"].append(
                dict(pay["events"][0], id="prior", period=f"{year - 1}-12")
            )
            if year == 2026:
                doc = json.loads(p["declaration"])
                r = report(p, lambda m, _: m.update(gphStatus=decision(doc)))
            else:
                r = report(p)
            audit = r["declaration"]["gphStatusAudit"]
            self.assertEqual(audit["code"], "12" if year == 2026 else "2")
            self.assertEqual(audit["payments"][0]["accrual"], f"{year - 1}-12")


class Branches(unittest.TestCase):
    def test_branch_flag_without_any_branch_is_not_a_match(self):
        from test_settlement import year_data

        data, doc = scenario()
        data["events"] = []
        data["register"]["employees"][0]["ledger"] = year_data(2026, 3)["register"][
            "employees"
        ][0]["ledger"]
        doc["fnoContent"]["application_05"] = [dict(B="Test", C=IIN, D="1", G=True)]
        r = compare(data, doc)
        self.assertIn("branchFlagWithoutSection", r["sourceIssues"])

    def test_midmonth_transfer_has_one_tax_base_and_three_units(self):
        data, doc, plan = transfer()
        r = compare(data, doc, plan=plan)
        schedule = r["unitSchedule"]
        self.assertEqual(
            [x["gross"] for x in schedule],
            [[100000, 0, 0], [120000, 0, 0], [80000, 300000, 300000]],
        )
        self.assertEqual(
            [x["lines"]["200.00.005"][0] for x in schedule], [5280, 6336, 4224]
        )
        self.assertEqual(
            [x["lines"]["200.00.013"][0] for x in schedule], [3500, 4200, 2800]
        )
        self.assertIn("mixedBranchFlagReview", r["warnings"])
        self.assertTrue(
            any(x.get("reason") == "ambiguousBranchFlag" for x in r["unsupported"])
        )
        self.assertNotIn(BIN, json.dumps(r))


A = "990140000027"
B = "990140000037"


def transfer():
    from test_settlement import year_data

    data, doc = scenario()
    data["events"] = []
    emp = data["register"]["employees"][0]
    emp["ledger"] = year_data(2026, 3)["register"]["employees"][0]["ledger"]
    jan, feb, mar = emp["ledger"]["months"]
    del jan["gross"]
    jan["contracts"] = [
        dict(
            contract="CA",
            department=dept,
            gross=value,
            start=20260100 + i,
            stop=20260100 + j,
        )
        for dept, value, i, j in [
            ("D", 10000000, 1, 9),
            ("A", 12000000, 10, 19),
            ("B", 8000000, 20, 31),
        ]
    ]
    for m in (feb, mar):
        m["assignment"] = dict(department="B", contract="CA")
    c = doc["fnoContent"]
    c["application_05"] = [dict(B="Test", C=IIN, D="1", G=True)]
    c["application_03"] = [
        dict(_7=b, _3="6001", _5=["LIQUIDATION"], _8="Branch", _9="6002")
        for b in (B, A)
    ]
    c["commonInfo"]["_11"] = True
    plan = dict(
        organization=BIN,
        quarter="2026-Q1",
        contracts=[],
        routing=dict(
            basis="order-01",
            departments={"D": BIN, "A": A, "B": B},
            opening=[],
            payments={},
        ),
    )
    return data, doc, plan


def debt_case():
    data, doc, plan = transfer()
    data["opening"] = [
        dict(
            person=IIN,
            period="2025-12",
            net=23760000,
            ipn=2640000,
            opv=3000000,
            incomeType="wage",
        )
    ]
    plan["routing"]["opening"] = [dict(person=IIN, period="2025-12", department="D")]
    data["events"] = [
        dict(
            id="old",
            kind="payment",
            date=20260205,
            person=IIN,
            period="2025-12",
            amount=23760000,
            ipn=2640000,
            opv=3000000,
            paidIncome=30000000,
        ),
        dict(
            id="partial",
            kind="payment",
            date=20260206,
            person=IIN,
            period="2026-01",
            amount=7920000,
            ipn=880000,
            opv=1000000,
            paidIncome=10000000,
        ),
    ]
    plan["routing"]["payments"] = {"partial": "A"}
    return data, doc, plan


class Movements(unittest.TestCase):
    def test_old_debt_stays_with_origin_and_payment_needs_documented_split(self):
        data, doc, plan = debt_case()
        r = compare(data, doc, plan=plan)
        self.assertEqual(
            [x["lines"]["200.00.001"][1] for x in r["unitSchedule"]], [26400, 8800, 0]
        )
        self.assertEqual(
            [x["lines"]["200.00.002"][1] for x in r["unitSchedule"]], [30000, 10000, 0]
        )
        for payments, why in [
            ({}, "paymentBranchRequired"),
            ({"partial": "B"}, "paymentExceedsBranch"),
            ({"partial": "A", "old": "B"}, "wrongPaymentBranch"),
        ]:
            plan["routing"]["payments"] = payments
            self.assertIn(why, compare(data, doc, plan=plan, rc=2)["errors"])

    def test_return_follows_bank_part_and_its_corrected_tax_month(self):
        data, doc, plan = debt_case()
        data["events"].append(
            dict(
                id="R",
                kind="return",
                reference="partial",
                basis="bank",
                treatment="original",
                date=20260301,
                person=IIN,
                period="2026-01",
                amount=3960000,
                ipn=440000,
                opv=500000,
                paidIncome=5000000,
            )
        )
        r = compare(data, doc, plan=plan)
        self.assertEqual(
            r["unitSchedule"][1]["lines"]["200.00.001"], [0, 4400, 0, 4400]
        )
        self.assertEqual(r["unitSchedule"][1]["netMovement"], [0, 79200, -39600])
        data["events"][-1]["treatment"] = "current"
        self.assertEqual(
            compare(data, doc, plan=plan)["unitSchedule"][1]["lines"]["200.00.001"],
            [0, 8800, -4400, 4400],
        )

    def test_earlier_sono_and_isna_keep_epoch_and_single_payment(self):
        from test_chain200 import example, report

        for year, opvr, sn in [
            (2023, 0, 15630),
            (2024, 4500, 15630),
            (2025, 7500, 15540),
            (2026, 10500, 15840),
        ]:
            p = example(year)
            a = p["allocations"]
            del a["units"]
            employee = p["config"]["employees"][0]
            employee["department"] = "A"
            employee["refs"]["E1"]["department"] = "A"
            by_department = {
                e["department"]: A if e["person"] == IIN else BIN
                for e in p["config"]["employees"]
            }
            a["routing"] = dict(
                departments=by_department, payments={}, opening=[], basis="chart"
            )
            r = report(p)
            head, branch = r["declaration"]["unitSchedule"]
            self.assertEqual(branch["lines"]["200.00.005"][0], sn)
            self.assertEqual(branch["lines"].get("200.00.013", [0])[0], opvr)
            self.assertGreater(
                head["lines"]["200.00.015" if year >= 2026 else "200.00.014"][0], 0
            )
            self.assertEqual(r["declaration"]["differences"], [])


class ZupTransfers(unittest.TestCase):
    def test_one_contract_three_units_xml_and_json(self):
        from test_chain200 import example, report

        for year in (2023, 2024, 2025, 2026):
            p = example(year)
            c = p["config"]
            emp = c["employees"][0]
            contract = emp["contract"]
            emp["department"] = "A"
            emp["refs"]["E1"]["department"] = "A"
            emp["refs"]["EH"] = dict(contract=contract, department="D")
            emp["refs"]["EB"] = dict(contract=contract, department="B")
            month = emp["ledger"]["months"][0]
            first = month["month"] * 100
            month["transfers"] = [
                dict(contract=contract, department=k, start=first + i, stop=first + j)
                for k, i, j in [("D", 1, 9), ("B", 10, 19), ("A", 20, 30)]
            ]
            doc, reg = p["snapshot"].values()
            ids = ["EH", "EB", "E1"]
            doc["value"][0]["Начисления"] = [
                dict(LineNumber=i, Сотрудник_Key=ref, Результат="100000.00")
                for i, ref in enumerate(ids, 1)
            ]
            metrics = c["sources"][1]["metrics"].values()
            raw = reg["value"].pop(0)
            reg["value"][:0] = [
                dict(
                    raw,
                    LineNumber=i,
                    Сотрудник_Key=ref,
                    **{m: int(raw[m]) // 3 for m in metrics},
                )
                for i, ref in enumerate(ids, 1)
            ]
            c["sources"][0]["expectedLines"] += 1
            c["sources"][1]["expectedLines"] += 2
            c["sources"][1]["expectedRows"] += 2
            payment = p["payments"]["events"][0]
            period = payment.pop("period")
            payment.update(
                basis="bank",
                parts=[
                    dict(
                        id=ref,
                        period=period,
                        incomeType="wage",
                        amount=7920000,
                        paidIncome=10000000,
                        ipn=880000,
                        opv=1000000,
                    )
                    for ref in ids
                ],
            )
            plan = p["allocations"]
            del plan["units"]
            plan.update(
                routing=dict(
                    departments={"A": A, "D": BIN, "B": B},
                    opening=[],
                    basis="transfer",
                    payments={"EH": "D", "EB": "B", "E1": "A"},
                )
            )
            r = report(p)
            self.assertEqual(r["payroll"]["differences"], [])
            f = r["declaration"]
            self.assertEqual(
                [x["lines"]["200.00.001"][0] for x in f["unitSchedule"]],
                [8800, 8800, 8800],
            )
            self.assertEqual(f["status"], "different")
            self.assertTrue(
                any(
                    x["line"] == "200.03.001" and x["delta"] == 17600
                    for x in f["differences"]
                )
            )
            month["transfers"][1]["start"] = first + 9
            self.assertIn("error", report(p, rc=2))


class Controls(unittest.TestCase):
    def test_confirmed_flag_is_checked_and_cannot_replace_unambiguous_evidence(self):
        data, doc, plan = transfer()
        entry = dict(person=IIN, category="1", value=True, basis="decision-01")
        plan["routing"]["flags"] = [entry]
        doc["fnoContent"]["application_05"][0]["G"] = False
        r = compare(data, doc, plan=plan, rc=1)
        self.assertEqual(
            [
                (x["expected"], x["actual"])
                for x in r["differences"]
                if x["slot"] == "G"
            ],
            [(True, False)],
        )
        self.assertIn("confirmedBranchFlagReview", r["warnings"])
        data["register"]["employees"][0]["ledger"]["months"][0]["contracts"][0][
            "department"
        ] = "B"
        self.assertIn("unusedBranchFlag", compare(data, doc, plan=plan, rc=2)["errors"])

    def test_wage_at_head_and_service_at_branch_have_distinct_G(self):
        data, doc, plan = transfer()
        data, _ = scenario()
        plan["routing"]["services"] = [
            dict(person=IIN, period="2026-01", department="A")
        ]
        people = doc["fnoContent"]["application_05"]
        people[0]["G"] = False
        people.append(dict(B="Test", C=IIN, D="12", G=False))
        r = compare(data, doc, plan=plan, decision=decision(doc))
        self.assertEqual(
            [
                (x["status"], x["expected"])
                for x in r["differences"]
                if x["slot"] == "G"
            ],
            [("12", True)],
        )

    def test_a_later_dictionary_cannot_clear_an_early_january_export(self):
        data, doc = scenario()
        data["events"][0].update(date=20260105, orderDate=20260104)
        with tempfile.TemporaryDirectory() as td:
            file = Path(td) / "ledger.json"
            file.write_text(json.dumps(data))
            choice = Path(td) / "status.json"
            choice.write_text(json.dumps(decision(doc)))
            for args in (["--gph-decision", choice], ["--gph-status", "12"]):
                r = cli(doc, "--payroll", file, "--json", *args, rc=2)
                self.assertIn("gphJanuaryGap", r["errors"])
        policy = dict(decision(doc), code="2", source="rules")
        r = compare(data, doc, decision=policy)
        self.assertIn("gphJanuaryGap", r["warnings"])
        self.assertIn(
            "gphDecisionScope",
            compare(data, doc, decision=decision(doc, 20261201), rc=2)["errors"],
        )

    def test_paid_head_debt_not_silently_assigned_to_branch_G(self):
        data, doc, plan = debt_case()
        data["register"]["employees"][0]["ledger"]["months"][0]["contracts"][0][
            "department"
        ] = "B"
        r = compare(data, doc, plan=plan)
        self.assertIn("mixedBranchFlagReview", r["warnings"])
        self.assertTrue(
            any(x.get("reason") == "ambiguousBranchFlag" for x in r["unsupported"])
        )

    def test_three_unit_bundle_reconciles_all_seven_sections_with_private_bin_opt_in(
        self,
    ):
        from test_chain200 import EX
        import subprocess
        import sys

        path = EX / "chain200-transfer" / "manifest.json"
        run = subprocess.run(
            [sys.executable, EX.parent / "app/chain200.py", path, "--unit-bins"],
            capture_output=True,
            text=True,
        )
        self.assertEqual(run.returncode, 1, run.stderr)
        report = json.loads(run.stdout)
        self.assertTrue(report["computedCellsMatch"])
        self.assertFalse(report["endToEnd"])
        f = report["declaration"]
        self.assertEqual([u["bin"] for u in f["unitSchedule"]], [BIN, A, B])
        self.assertEqual(f["coverage"]["200.03"]["compared"], 64)
        self.assertIn("confirmedBranchFlagReview", f["warnings"])

    def test_static_owner_cannot_hide_multiple_departments(self):
        data, doc, plan = transfer()
        plan.pop("routing")
        plan["units"] = [dict(bin=BIN, people=[IIN])]
        r = compare(data, doc, plan=plan, rc=2)
        self.assertIn("departmentRoutingRequired", r["errors"])

    def test_opening_debt_in_two_units_cannot_be_rebalanced_implicitly(self):
        data, doc, plan = debt_case()
        data["events"] = data["events"][:1]
        data["events"][0].update(
            amount=11880000, paidIncome=15000000, ipn=1320000, opv=1500000
        )
        route = plan["routing"]
        route["payments"] = {"old": "B"}
        entries = [
            dict(department=k, amount=11880000, ipn=1320000, opv=1500000)
            for k in ("D", "B")
        ]
        route["opening"] = [dict(person=IIN, period="2025-12", components=entries)]
        r = compare(data, doc, plan=plan)
        self.assertEqual(
            [u["netMovement"][1] for u in r["unitSchedule"]], [0, 0, 118800]
        )
        entries[0]["ipn"] += 1
        self.assertIn(
            "openingBranchMismatch", compare(data, doc, plan=plan, rc=2)["errors"]
        )

    def test_internal_transfer_with_same_bin_does_not_create_branch(self):
        data, doc, plan = transfer()
        plan["routing"]["departments"] = {"A": BIN, "D": BIN, "B": BIN}
        doc["fnoContent"]["application_03"] = []
        doc["fnoContent"]["application_05"][0]["G"] = False
        doc["fnoContent"]["commonInfo"]["_11"] = False
        r = compare(data, doc, plan=plan)
        self.assertEqual(len(r["unitSchedule"]), 1)
        self.assertEqual(r["unitSchedule"][0]["gross"], [300000, 300000, 300000])
        self.assertNotIn("mixedBranchFlagReview", r["warnings"])

    def test_rounding_at_each_bin_is_explained(self):
        data, doc, plan = transfer()
        parts = data["register"]["employees"][0]["ledger"]["months"][0]["contracts"]
        parts[0]["gross"] += 2500
        parts[1]["gross"] += 2500
        parts[2]["gross"] -= 5000
        r = compare(data, doc, plan=plan)
        self.assertIn("branchRoundingReview", r["warnings"])
        self.assertIn(
            dict(line="200.00.011", slot="I", consolidated=6000, byUnit=6001),
            r["branchRounding"],
        )
