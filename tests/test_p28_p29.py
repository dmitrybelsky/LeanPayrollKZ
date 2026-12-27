"""TDD through the Lean JSON and organization report boundaries, amounts in tiyn."""

import json
import subprocess
import sys
import unittest
from copy import deepcopy
from test_payroll import compute, ROOT
from test_register import person


def inventory(y=2023):
    book = dict(
        mode="leaveBook",
        start=y * 10000 + 101,
        asOf=y * 10000 + 1231,
        annual=24,
        rounding="nearest",
        evidence="POL",
        absences=[],
        vacations=[],
    )
    item = dict(
        contract="CA",
        book=book,
        rate=1000000,
        countedDays=24,
        opening=0,
        openingCharges=0,
        used=0,
        usedCharges=0,
        bookBalance=0,
        document="ACT",
    )
    return dict(
        mode="inventory",
        person="A",
        asOf=book["asOf"],
        policy="IAS19",
        birthYear=1990,
        forecast=dict(month=(y + 1) * 100 + 1, otherGross=30000000, status="ordinary"),
        items=[item],
    )


class Inventory(unittest.TestCase):
    def test_exact_fraction_drives_liability_and_separate_inventory_variances(self):
        q = inventory()
        i = q["items"][0]
        i["book"].update(asOf=20230131)
        q.update(asOf=20230131)
        q["forecast"]["month"] = 202302
        i.update(
            countedDays=3, opening=1000000, openingCharges=100000, bookBalance=1050000
        )
        r = compute(q)
        self.assertIn("items", r)
        x = r["items"][0]
        self.assertEqual(
            (x["available"], x["daysDifference"], x["balanceDifference"]),
            (2, -1, 50000),
        )
        self.assertEqual(x["value"], 2038356)  # 24*31/365 days at 10,000 KZT
        self.assertEqual(r["status"], "review")

    def test_forecast_uses_payment_month_and_only_incremental_employer_cost(self):
        for y, opvr, so, sn in [
            (2024, 360000, 756000, 1250400),
            (2025, 600000, 1080000, 1243200),
            (2026, 840000, 1080000, 1267200),
            (2027, 1080000, 1080000, 1267200),
        ]:
            r = compute(inventory(y - 1))
            self.assertEqual(r.get("status"), "ready", r)
            self.assertEqual(
                r["charges"], dict(opvr=opvr, so=so, sn=sn, oosms=720000, oppv=0)
            )
            self.assertEqual(r["total"], 24000000 + opvr + so + sn + 720000)

    def test_two_contracts_share_caps_and_use_is_capped_by_opening_per_component(self):
        q = inventory(2025)
        q["forecast"]["otherGross"] = 338000000
        i = q["items"][0]
        i.update(
            opening=5000000,
            openingCharges=900000,
            used=6000000,
            usedCharges=700000,
            bookBalance=200000,
        )
        q["items"].append(dict(i, contract="CB", rate=500000, document="ACT2"))
        r = compute(q)
        self.assertEqual(
            r["charges"], dict(opvr=1260000, so=0, sn=1944000, oosms=60000, oppv=0)
        )
        self.assertEqual(r["status"], "ready")
        x, y = r["items"]
        self.assertEqual(
            (x["applied"], x["appliedCharges"], x["uncovered"]),
            (5000000, 700000, 1000000),
        )
        self.assertEqual((x["burden"], y["burden"]), (2176000, 1088000))
        self.assertEqual(x["change"], 25976000)
        self.assertEqual(r["change"], 38864000)
        self.assertEqual(compute(dict(q, items=q["items"][::-1])), r)

    def test_inventory_rejects_wrong_cutoff_duplicates_and_unpriced_long_term(self):
        for key, value in [
            ("person", ""),
            ("policy", " "),
            ("items", []),
            ("asOf", 20231230),
        ]:
            self.assertEqual(
                compute(dict(inventory(), **{key: value})).get("error"),
                "invalidInventory",
            )
        q = inventory()
        for m in (202312, 202413, 202501):
            self.assertEqual(
                compute(dict(q, forecast=dict(q["forecast"], month=m))).get("error"),
                "forecastHorizon",
            )
        self.assertEqual(
            compute(dict(q, items=q["items"] * 2)).get("error"), "duplicatePosition"
        )
        q["items"][0]["book"]["reserve"] = dict(
            rate=1000, opening=1, burdenBP=1, evidence="extra"
        )
        self.assertEqual(compute(q).get("error"), "inventorySourceConflict")

    def test_exact_lean_average_and_expected_workdays_replace_entered_rate(self):
        from test_benefits import request, row

        q = inventory(2025)
        i = q["items"][0]
        i["basis"] = dict(
            benefits=dict(
                request({"average": dict(id="estimate", date=q["asOf"])}),
                hired=202501,
                history=[row(202500 + m, 20000001, 20, 20) for m in range(1, 12)],
            ),
            units=16,
            days=24,
        )
        self.assertEqual(compute(q).get("error"), "inventorySourceConflict")
        del i["rate"]
        r = compute(q)
        self.assertEqual(r.get("value"), 16000001, r)
        self.assertEqual(r["items"][0]["average"]["denominator"], 20)
        i["basis"]["benefits"]["events"][0]["average"]["date"] = 20251230
        self.assertEqual(compute(q).get("error"), "inventoryBasis")

    def test_settled_exit_releases_only_surplus_and_no_negative_asset_for_advance(self):
        q = inventory()
        i = q["items"][0]
        i.update(
            exitDocument="FINAL",
            opening=25000000,
            openingCharges=3000000,
            used=24000000,
            usedCharges=2600000,
            bookBalance=1400000,
        )
        r = compute(q)
        self.assertEqual((r.get("total"), r.get("change")), (0, -1400000))
        self.assertEqual(r["items"][0]["settledDays"], 24)
        i["used"] = 0
        self.assertEqual(compute(q).get("error"), "exitInventoryReview")
        q = inventory()
        i = q["items"][0]
        q.update(asOf=20230131)
        q["forecast"]["month"] = 202302
        i["book"].update(
            asOf=q["asOf"], vacations=[dict(id="A", start=20230109, days=14)]
        )
        i.update(countedDays=0)
        r = compute(q)
        self.assertEqual((r["total"], r["items"][0]["book"]["advanced"]), (0, 12))


def data(ym=202601):
    emp = person("A", 30000000)
    emp["ledger"]["months"][0]["month"] = ym
    return dict(
        register=dict(organization="KZ", employees=[emp]),
        month=ym,
        document="PAY",
        rules=[
            dict(
                person="A",
                contract="CA",
                department="D",
                targets=[dict(project="P", cost="admin", bp=10000)],
            )
        ],
    )


def report(q, *args):
    p = subprocess.run(
        [sys.executable, ROOT / "app/accounting.py", *args],
        input=json.dumps(q),
        text=True,
        capture_output=True,
        timeout=20,
    )
    if "--html" in args or "--csv" in args:
        return p
    return json.loads(p.stdout) if p.stdout else {"failed": p.stderr[:250]}


def by_kind(r, key):
    return [
        (j["debit"], j["credit"], j["amount"]) for j in r["entries"] if j["kind"] == key
    ]


class Posting(unittest.TestCase):
    def test_account_editions_and_net_payable_not_paid_automatically(self):
        for y in range(2023, 2028):
            r = report(data(y * 100 + 1))
            self.assertIn("entries", r)
            expense = "7030" if y == 2027 else "7210"
            self.assertEqual(by_kind(r, "gross"), [(expense, "3350", 30000000)])
            self.assertEqual(by_kind(r, "opv"), [("3350", "3220", 3000000)])
            self.assertEqual(by_kind(r, "ipn"), [("3350", "3120", 2640000)])
            opvr = {2023: 0, 2024: 450000, 2025: 750000, 2026: 1050000, 2027: 1350000}[
                y
            ]
            self.assertEqual(
                by_kind(r, "opvr"),
                [] if not opvr else [(expense, "3220" if y == 2024 else "3250", opvr)],
            )
            self.assertEqual(r["accounts"]["3350"]["creditBalance"], 23760000)
            self.assertNotIn("1030", r["accounts"])
            self.assertEqual(
                sum(a["debit"] for a in r["accounts"].values()),
                sum(a["credit"] for a in r["accounts"].values()),
            )

    def test_split_costs_follow_lean_contracts_and_remainders_are_stable(self):
        q = data()
        emp = q["register"]["employees"][0]
        m = emp["ledger"]["months"][0]
        del m["gross"]
        m["contracts"] = [
            dict(contract="CA", department="D", gross=10000001),
            dict(contract="CB", department="F", gross=19999999),
        ]
        a = q["rules"][0]
        a["targets"] = [dict(project=p, cost="production", bp=5000) for p in ("Z", "B")]
        q["rules"].append(
            dict(
                person="A",
                contract="CB",
                department="F",
                targets=[dict(project="F1", cost="sales", bp=10000)],
            )
        )
        r = report(q)
        self.assertEqual(
            [
                (j["contract"], j["department"], j["project"], j["debit"], j["amount"])
                for j in r["entries"]
                if j["kind"] == "gross"
            ],
            [
                ("CA", "D", "B", "8110", 5000001),
                ("CA", "D", "Z", "8110", 5000000),
                ("CB", "F", "F1", "7110", 19999999),
            ],
        )
        self.assertEqual(sum(x["amount"] for x in r["costs"]), 34884000)
        self.assertEqual(
            sum(x["amount"] for x in r["entries"] if x["credit"] == "3350"), 30000000
        )
        a["targets"].reverse()
        q["rules"].reverse()
        self.assertEqual(report(q), r)
        a["targets"][0]["bp"] -= 1
        self.assertEqual(report(q), {"error": "invalidDistribution"})

    def test_partial_reserve_use_and_revaluation_reconcile_with_expenses(self):
        q = data(202512)
        inv = inventory(2025)
        i = inv["items"][0]
        i.update(
            opening=5000000,
            openingCharges=900000,
            used=6000000,
            usedCharges=700000,
            bookBalance=200000,
        )
        q.update(
            inventories=[inv],
            leaveAccruals=[
                dict(
                    person="A",
                    contract="CA",
                    department="D",
                    date=20251208,
                    document="L",
                    gross=6000000,
                    opvr=100000,
                    sn=200000,
                    so=250000,
                    oosms=150000,
                    oppv=0,
                )
            ],
        )
        r = report(q)
        self.assertIn("reserves", r)
        self.assertEqual(r["status"], "ready")
        self.assertEqual(by_kind(r, "leaveUse"), [("3430", "3350", 5000000)])
        self.assertEqual(by_kind(r, "gross"), [("7210", "3350", 25000000)])
        self.assertEqual(by_kind(r, "reservePay"), [("7210", "3430", 24000000)])
        self.assertEqual(by_kind(r, "reserveCharges"), [("7210", "3430", 3707200)])
        self.assertEqual(r["accounts"]["3430"]["creditBalance"], 27907200)
        self.assertEqual(r["accounts"]["3430"]["debit"], 5700000)
        self.assertEqual(
            r["costs"][0]["amount"],
            report(data(202512))["costs"][0]["amount"] + 22007200,
        )
        i["countedDays"] = 22
        pending = report(q)
        self.assertEqual((pending["entries"], pending["status"]), ([], "review"))
        self.assertEqual(pending["reserves"][0]["items"][0]["daysDifference"], 2)

    def test_withholdings_and_documented_partial_payments_only(self):
        q = data()
        q["register"]["employees"][0]["ledger"] = json.loads(
            (ROOT / "examples/collection.json").read_text()
        )
        r = report(q)
        self.assertEqual(by_kind(r, "collected"), [("3350", "3380", 2914900)])
        self.assertEqual(r["accounts"]["3350"]["creditBalance"], 5085100)
        self.assertIn("pendingTransfer", r["warnings"])
        q = data()
        q["payments"] = [
            dict(
                person="A",
                kind="salary",
                amount=10000000,
                date=20260120,
                document="BANK1",
                account="1030",
            ),
            dict(
                person="A",
                kind="opvr",
                amount=1050000,
                date=20260130,
                document="BANK2",
                account="1030",
            ),
        ]
        r = report(q)
        self.assertEqual(by_kind(r, "payment:salary"), [("3350", "1030", 10000000)])
        self.assertEqual(r["accounts"]["3350"]["creditBalance"], 13760000)
        self.assertEqual(r["accounts"]["3250"]["creditBalance"], 0)
        q["payments"].append(q["payments"][0])
        self.assertEqual(report(q), {"error": "duplicatePayment"})
        q["payments"][-1] = dict(q["payments"][0], document="BANK3", amount=13760001)
        self.assertEqual(report(q), {"error": "paymentExceedsDue"})

    def test_actual_charges_must_match_separate_leave_accrual_by_department(self):
        q = data(202512)
        q["inventories"] = [inventory(2025)]
        i = q["inventories"][0]["items"][0]
        i.update(
            opening=3000000,
            openingCharges=250000,
            used=2000000,
            usedCharges=300000,
            bookBalance=1000000,
        )
        self.assertEqual(report(q).get("error"), "leaveAccrualMismatch")
        fact = dict(
            person="A",
            contract="CA",
            department="D",
            date=20251205,
            document="L-1",
            gross=2000000,
            opvr=50000,
            so=90000,
            sn=100000,
            oosms=60000,
            oppv=0,
        )
        q["leaveAccruals"] = [fact]
        r = report(q)
        self.assertEqual(by_kind(r, "chargeUse:opvr"), [("3430", "3250", 41667)])
        self.assertEqual(r["reserves"][0]["items"][0]["uncoveredCharges"], 50000)
        self.assertEqual(r["reserves"][0]["items"][0]["uncovered"], 0)
        for patch in [
            dict(contract="CB"),
            dict(date=20251130),
            dict(gross=2000001),
            dict(sn=100001),
        ]:
            self.assertEqual(
                report(dict(q, leaveAccruals=[dict(fact, **patch)])).get("error"),
                "leaveAccrualMismatch",
            )

    def test_full_scope_and_month_end_required_before_accounting(self):
        q = data(202512)
        q["inventories"] = [inventory(2025)]
        inv = q["inventories"][0]
        self.assertEqual(report(dict(q, entries=[])).get("error"), "accountingInput")
        self.assertEqual(report(dict(q, month=202511)).get("error"), "accountingScope")
        inv.update(asOf=20251230)
        inv["items"][0]["book"]["asOf"] = inv["asOf"]
        self.assertEqual(report(q).get("error"), "inventoryScope")
        q = data()
        q["register"]["employees"][0]["ledger"] = json.loads(
            (ROOT / "examples/tax-single.json").read_text()
        )
        self.assertEqual(report(q).get("error"), "accountingProfile")
        q = data()
        q["register"]["employees"].append(person("B", 25000000))
        self.assertEqual(report(q).get("error"), "costScope")

    def test_carry_forward_is_recomputed_and_cannot_offset_between_components(self):
        q = data(202601)
        prior = inventory(2025)
        inv = deepcopy(prior)
        inv.update(asOf=20260131)
        inv["forecast"]["month"] = 202602
        i = inv["items"][0]
        i.update(
            opening=24000000,
            openingCharges=3907200,
            countedDays=26,
            bookBalance=27907200,
        )
        i["book"].update(asOf=inv["asOf"])
        q.update(inventories=[inv], priorInventories=[prior])
        r = report(q)
        self.assertEqual(r.get("status"), "ready", r)
        i.update(opening=24000001, openingCharges=3907199)
        self.assertEqual(report(q).get("error"), "reserveOpeningMismatch")
        i.update(opening=24000000, openingCharges=3907200)
        prior.update(asOf=20251230)
        self.assertEqual(report(q).get("error"), "reserveOpeningMismatch")

    def test_accounting_csv_and_html_keep_dimensions_and_review_gate(self):
        import csv
        import io

        q = data(202512)
        q["inventories"] = [inventory(2025)]
        q["rules"][0]["targets"][0]["project"] = "<Объект>"
        html = report(q, "--html")
        self.assertEqual(html.returncode, 0, html.stderr)
        for word in (
            "Инвентаризация",
            "Обороты",
            "3430",
            "&lt;Объект&gt;",
            "279 072",
            "2025-12",
        ):
            self.assertIn(word, html.stdout)
        self.assertNotIn("<Объект>", html.stdout)
        rows = list(csv.DictReader(io.StringIO(report(q, "--csv").stdout)))
        self.assertEqual(
            sum(int(r["tiyn"]) for r in rows if r["credit"] == "3430"), 27907200
        )
        self.assertEqual(rows[0]["project"], "<Объект>")
        q["inventories"][0]["items"][0]["bookBalance"] = 1
        p = report(q, "--csv")
        self.assertNotEqual(p.returncode, 0)
        self.assertFalse(p.stdout)
        self.assertIn("Требуется сверка", report(q, "--html").stdout)

    def test_release_excess_by_project_and_separate_turnover_from_opening(self):
        q = data(202512)
        inv = inventory(2025)
        i = inv["items"][0]
        i.update(opening=25000001, openingCharges=4000000, bookBalance=29000001)
        q["inventories"] = [inv]
        q["rules"][0]["targets"] = [
            dict(project="A", cost="production", bp=6000),
            dict(project="B", cost="sales", bp=4000),
        ]
        r = report(q)
        self.assertEqual(
            by_kind(r, "reservePay"),
            [("3430", "8110", 600001), ("3430", "7110", 400000)],
        )
        self.assertEqual(
            by_kind(r, "reserveCharges"),
            [("3430", "8110", 55680), ("3430", "7110", 37120)],
        )
        self.assertEqual(r["accounts"]["3430"]["creditMovement"], -1092801)
        self.assertEqual(sum(a["creditMovement"] for a in r["accounts"].values()), 0)
        self.assertEqual(r["reserves"][0]["netMovement"], -1092801)
        self.assertEqual(r["accounts"]["3430"]["creditBalance"], 27907200)

    def test_zero_pay_two_departments_need_explicit_reserve_weights(self):
        q = data(202512)
        m = q["register"]["employees"][0]["ledger"]["months"][0]
        del m["gross"]
        m["contracts"] = [
            dict(contract="CA", department="D", start=20251201, stop=20251214, gross=0),
            dict(contract="CA", department="E", start=20251215, stop=20251231, gross=0),
        ]
        q["rules"].append(dict(q["rules"][0], department="E"))
        q["inventories"] = [inventory(2025)]
        self.assertEqual(report(q).get("error"), "allocationBase")
        for rule, bp in zip(q["rules"], [2500, 7500]):
            rule["reserveBP"] = bp
        r = report(q)
        self.assertIn("costs", r)
        self.assertEqual(
            [(c["department"], c["amount"]) for c in r["costs"]],
            [("D", 6976800), ("E", 20930400)],
        )
        q["rules"][0]["reserveBP"] = 2501
        self.assertEqual(report(q).get("error"), "invalidReserveDistribution")

    def test_2023_reserve_and_confirmed_retirement_in_forecast(self):
        q = inventory()
        q.update(asOf=20230131)
        q["forecast"]["month"] = 202302
        i = q["items"][0]
        i.update(rate=3650000, countedDays=2)
        i["book"].update(asOf=q["asOf"])
        r = compute(q)
        self.assertEqual(
            r["charges"], dict(opvr=0, so=234400, sn=387584, oosms=223200, oppv=0)
        )
        q = inventory(2025)
        q.update(birthYear=1963)
        q["forecast"].update(status="retired", statusFrom=20260101, evidence="RET")
        self.assertEqual(
            compute(q).get("charges"), dict(opvr=0, so=0, sn=1440000, oosms=0, oppv=0)
        )
        del q["forecast"]["evidence"]
        self.assertEqual(compute(q).get("error"), "missingEvidence")

    def test_professional_charge_only_on_confirmed_contract(self):
        q = inventory(2025)
        a = q["items"][0]
        q["items"].append(dict(a, contract="CB", document="ACT-B"))
        a["professional"] = True
        self.assertEqual(compute(q).get("error"), "missingEvidence")
        q["forecast"]["evidence"] = "PROF"
        r = compute(q)
        self.assertEqual(r["charges"]["oppv"], 1200000)
        x, y = r["items"]
        self.assertEqual(x["burden"] - y["burden"], 1200000)
        q = data(202512)
        m = q["register"]["employees"][0]["ledger"]["months"][0]
        m.update(hazardous=10000000, evidence="ACT")
        q["inventories"] = [inventory(2025)]
        self.assertEqual(report(q).get("error"), "professionalReserveReview")
