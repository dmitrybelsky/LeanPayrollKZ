"""Contract payroll and single payment, through Lean JSON and the P32 CLI."""

import json
import unittest

from test_chain200 import EX, PERSON, ORG, example, report
from test_payroll import compute
from test_taxes import ledger, row


class SinglePayment(unittest.TestCase):
    def test_july_2023_distribution_rule_boundary(self):
        for month, needs_evidence in [(202306, True), (202307, False)]:
            m = compute(
                ledger(row(month, 77, regime="single", basic=False, evidence="S"))
            )["months"][0]
            self.assertEqual("singlePriorRulesReview" in m["warnings"], needs_evidence)

    def test_residual_belongs_to_ipn(self):
        # 77 tiyn x 24.8% gives 19. The five truncated social shares total 15.
        item = compute(
            ledger(row(202601, 77, regime="single", basic=False, evidence="S"))
        )["months"][0]
        s = item["slip"]
        self.assertEqual(
            [s[k] for k in ("ipn", "opv", "vosms", "opvr", "so", "oosms")],
            [4, 7, 1, 2, 3, 2],
        )


def scoped(year):
    p = example(year)
    plan = p["allocations"]
    staff = p["config"]["employees"][0]
    plan["contractScope"] = [
        dict(
            number="001",
            date="01.02.2020",
            kind="presidential",
            authority="act-01",
            basis="clause-04",
            stableSN=True,
            method="replace",
            workers=[
                dict(
                    person=PERSON,
                    period=f"{year}-{m['month'] % 100:02}",
                    department=staff["department"],
                    contract=staff["contract"],
                    base=25,
                    sn=2,
                )
                for m in staff["ledger"]["months"]
            ],
        )
    ]
    return p


class ContractTax(unittest.TestCase):
    def test_replaces_ordinary_tax_once_in_original_branch_and_person(self):
        for year, sn in [(2023, 15630), (2024, 15630), (2025, 15540), (2026, 15840)]:
            r = report(scoped(year))
            f = r["declaration"]
            a = f["contractAudit"][0]
            self.assertEqual(a["article"], 755 if year >= 2026 else 722)
            self.assertEqual(a["ordinarySN"], [sn, sn, sn])
            self.assertEqual(a["contractSN"], [2, 2, 2])
            self.assertEqual(a["workers"], [1, 1, 1])
            self.assertEqual(r["status"], "different")
            self.assertEqual(
                [x["delta"] for x in f["differences"] if x["line"] == "200.03.004"],
                [sn - 2] * 3 + [3 * (sn - 2)],
            )
            self.assertFalse(any(x["line"] == "200.00.005" for x in f["differences"]))
            self.assertEqual(
                [
                    x["delta"]
                    for x in f["differences"]
                    if x["line"] == "200.05"
                    and x["slot"] == ("X" if year >= 2026 else "AA")
                ],
                [3 * (sn - 2)],
            )

    def test_only_eligible_contract_workers_and_conserved_monthly_base(self):
        for field, value, reason in [
            ("kind", "procurement", "contractEligibility"),
            ("kind", "psa", "contractEligibility"),
            ("stableSN", False, "contractEligibility"),
            ("method", "add", "contractEligibility"),
        ]:
            p = scoped(2026)
            p["allocations"]["contractScope"][0][field] = value
            self.assertEqual(report(p, rc=2)["error"], reason)
        p = scoped(2026)
        rows = p["allocations"]["contractScope"][0]["workers"]
        rows.append(rows[0])
        self.assertEqual(report(p, rc=2)["error"], "contractWorkerKey")
        rows.pop()
        rows[1]["base"] = 26
        self.assertEqual(report(p, rc=2)["error"], "contractMonthlyMismatch")
        rows[1].update(person="850101400011", contract="ext-foreign", base=25)
        self.assertEqual(report(p, rc=2)["error"], "contractWorkerEligibility")

    def test_psa_cutoff_and_worker_rounding(self):
        p = scoped(2026)
        scope = p["allocations"]["contractScope"][0]
        scope["kind"] = "psa"
        for date in ["31.12.2008", "01.01.2009"]:
            scope["date"] = p["allocations"]["contracts"][0]["date"] = date
            if date == "31.12.2008":
                self.assertEqual(
                    report(p)["declaration"]["contractAudit"][0]["contractSN"], [2] * 3
                )
            else:
                self.assertEqual(report(p, rc=2)["error"], "contractEligibility")
        scope.update(kind="presidential")
        scope["workers"][0]["sn"] = 1
        self.assertEqual(report(p, rc=2)["error"], "contractRateMismatch")
        scope["workers"][0].update(base=0, sn=0)
        self.assertEqual(report(p, rc=2)["error"], "contractWorkerAmounts")

    def test_head_only_plan_replaces_tax_without_creating_a_branch(self):
        p = scoped(2026)
        plan = p["allocations"]
        plan["units"] = [
            dict(bin=ORG, people=[e["person"] for e in p["config"]["employees"]])
        ]
        r = report(p)["declaration"]
        self.assertEqual(
            [x["expected"] for x in r["differences"] if x["line"] == "200.00.005"],
            [18002] * 3 + [54006],
        )


EP = "870101300019"


def registered(year=2026):
    p = example(year)
    org = p["config"]["organization"]
    ep = p["config"]["employees"][2]
    # Independent worksheet, amounts in tiyn.
    gross, paid, ipn, opv, vosms, so, oosms, opvr = {
        2023: (30000000, 6000000, 540000, 3000000, 600000, 960000, 900000, 0),
        2024: (30000000, 6450000, 541800, 2999250, 599850, 961050, 899775, 448275),
        2025: (30000000, 7140000, 542640, 2998800, 599760, 1349460, 899640, 749700),
        2026: (
            100000000,
            24800000,
            1810400,
            9994400,
            2008800,
            2677500,
            3000800,
            3496800,
        ),
    }[year]
    p["singleRegister"] = dict(
        organization=org,
        quarter=p["allocations"]["quarter"],
        basis="payer-01",
        rows=[
            dict(
                person=EP,
                unit=org,
                independent=True,
                period=f"{year}-{m['month'] % 100:02}",
                receipt=f"R-{i}",
                categories=[],
                gross=gross,
                transferred=paid,
                returned=1811300 if year == 2026 else 0,
                ipn=ipn,
                opv=opv,
                vosms=vosms,
                so=so,
                oosms=oosms,
                opvr=opvr,
            )
            for i, m in enumerate(ep["ledger"]["months"])
        ],
    )
    return p


class Corporation(unittest.TestCase):
    def test_reconcile_excess_return_separately_from_due(self):
        r = report(registered())
        a = r["declaration"]["singleAudit"]
        self.assertEqual(a["status"], "matched")
        self.assertEqual(a["componentsCompared"], 18)
        self.assertEqual(
            a["months"][0],
            dict(
                period="2026-01",
                full=24800000,
                exempt=0,
                excess=1811300,
                due=22988700,
                transferred=24800000,
                returned=1811300,
                pending=0,
                unit=0,
                line="200.00.015",
            ),
        )
        self.assertTrue(r["computedCellsMatch"])
        self.assertNotIn(EP, str(r))

    def test_category_and_owner_checked_in_legacy_even_when_money_matches(self):
        for year in (2023, 2024, 2025):
            p = registered(year)
            r = report(p)
            a = r["declaration"]["singleAudit"]
            self.assertEqual(a["status"], "matched")
            self.assertEqual(a["months"][0]["line"], "200.00.014")
            self.assertEqual(r["status"], "different")
            diff = r["declaration"]["differences"][0]
            self.assertEqual(
                (diff["line"], diff["slot"], diff["actual"], diff["expected"]),
                ("200.06", "D", "1", ""),
            )
            p["declaration"] = p["declaration"].replace(
                b"<field_200_06_D>1</field_200_06_D>", b""
            )
            self.assertTrue(report(p)["computedCellsMatch"])

    def test_one_tiyn_shift_and_actual_refund_are_visible_when_total_matches(self):
        p = registered()
        rows = p["singleRegister"]["rows"]
        rows[1]["opv"] += 1
        rows[1]["ipn"] -= 1
        rows[2]["returned"] = 0
        r = report(p)
        a = r["declaration"]["singleAudit"]
        self.assertFalse(r["computedCellsMatch"])
        self.assertEqual(
            a["differences"],
            [
                dict(row=2, field="ipn", delta=-1),
                dict(row=2, field="opv", delta=1),
                dict(row=3, field="unsettled", delta=1811300),
            ],
        )
        rows[2]["transferred"] = 22988700
        self.assertEqual(
            report(p)["declaration"]["singleAudit"]["months"][2]["pending"], 0
        )
        rows[1]["categories"] = [1]
        self.assertEqual(report(p, rc=2)["error"], "singleCategoryConflict")

    def test_matching_annual_total_does_not_settle_monthly_differences(self):
        p = registered()
        for delta, record in zip([1, -1], p["singleRegister"]["rows"]):
            record["ipn"] += delta
            record["opv"] -= delta
        f = report(p)["declaration"]
        self.assertEqual(f["differences"], [])
        self.assertEqual(len(f["singleAudit"]["differences"]), 4)
        del p["singleRegister"]
        self.assertIn("singleRegisterReview", report(p)["declaration"]["warnings"])

    def test_register_row_identity_and_scope(self):
        for edit, reason in [
            (lambda r: r.pop(), "singleCoverage"),
            (lambda r: r.append(r[0]), "singleRow"),
            (lambda r: r[0].update(unit="990140000027"), "singleUnit"),
            (lambda r: r[1].update(receipt=r[0]["receipt"]), "singleRow"),
            (lambda r: r[0].update(ipn=True), "singleAmount"),
        ]:
            p = registered()
            edit(p["singleRegister"]["rows"])
            self.assertEqual(report(p, rc=2)["error"], reason)


def moved():

    p = registered()
    branch = "990140000027"
    emp, _, ep = p["config"]["employees"]
    emp["department"] = emp["refs"]["E1"]["department"] = "A"
    ep["refs"]["E4"] = dict(contract="tax-single", department="A")
    ep["ledger"]["months"][1]["assignment"] = ep["refs"]["E4"]
    doc, reg = p["snapshot"].values()
    reg["value"][7]["Сотрудник_Key"] = "E4"
    for part in doc["value"][7]["Начисления"]:
        part["Сотрудник_Key"] = "E4"
    plan = p["allocations"]
    del plan["units"]
    plan["routing"] = dict(
        departments={"D": ORG, "A": branch}, payments={}, opening=[], basis="orders"
    )
    p["singleRegister"]["rows"][1].update(unit=branch, independent=False)
    d = json.loads(p["declaration"])
    c = d["fnoContent"]
    c["calculatedIndicators"]["_015"].update(II=0, total=459774)
    c["calculatedIndicators"]["_003"].update(II=0, total=20000)
    c["application_03"][0]["_009"] = dict(I=0, II=229887, III=0, total=229887)
    c["application_03"][0]["_003"].update(II=10000, total=10000)
    c["commonInfo"]["_15"] = 2
    table = c["application_06"]
    person = table[0]["table"][0]
    other = person.copy()
    for k, v in zip(
        "EFGHIJKLM",
        [1000000, 248000, 18104, 99944, 20088, 26775, 30008, 34968, 229887],
        strict=True,
    ):
        person[k] = 2 * v
        other[k] = v
    table.append(dict(commonInfo={"_3": branch}, table=[other]))
    p["declaration"] = d
    return p


class Transfers(unittest.TestCase):
    def test_example_contract_and_distribution_together(self):
        folder = EX / "chain200-contract-ep"
        files = json.loads((folder / "manifest.json").read_text())["files"]
        parts = {
            k: json.loads((folder / v["file"]).read_text()) for k, v in files.items()
        }
        result = report(parts)
        self.assertTrue(result["applicableSectionsMatch"])
        self.assertTrue(result["computedCellsMatch"])
        self.assertFalse(result["endToEnd"])
        f = result["declaration"]
        self.assertEqual(sum(item["compared"] for item in f["coverage"].values()), 149)
        self.assertEqual(f["contractAudit"][0]["contractSN"], [13200] * 3)
        self.assertEqual(f["singleAudit"]["componentsCompared"], 18)
        parts["allocations"]["singleRegister"] = parts.pop("singleRegister")
        self.assertEqual(report(parts, rc=2)["error"], "independentRegisterRequired")

    def test_category_set_without_inferred_exemptions(self):
        p = moved()
        for record in p["singleRegister"]["rows"]:
            record["categories"] = [5, 4]
        for group in p["declaration"]["fnoContent"]["application_06"]:
            group["table"][0]["D"] = "4, 5"
        result = report(p)
        self.assertTrue(result["computedCellsMatch"])
        self.assertIn("singleCategoryReview", result["declaration"]["warnings"])
        group["table"][0]["D"] = "4,4"
        self.assertEqual(report(p, rc=2)["error"], "invalidSingleCategory")

    def test_independent_tax_agent_requires_separate_return(self):
        p = moved()
        p["singleRegister"]["rows"][1]["independent"] = True
        self.assertEqual(report(p, rc=2)["error"], "singleSeparatePayer")

    def test_single_worker_can_move_between_payers_between_months(self):
        p = moved()
        r = report(p)
        f = r["declaration"]
        self.assertEqual(f["sourceIssues"], [])
        self.assertEqual(f["differences"], [])
        self.assertEqual(f["coverage"]["200.06"]["compared"], 20)
        self.assertEqual(
            [m["line"] for m in f["singleAudit"]["months"]],
            ["200.00.015", "200.03.009", "200.00.015"],
        )
        self.assertTrue(r["computedCellsMatch"])
        p["declaration"]["fnoContent"]["application_06"][1]["table"][0]["M"] += 0.01
        r = report(p)
        self.assertEqual(r["declaration"]["differences"][0]["delta"], 0.01)
