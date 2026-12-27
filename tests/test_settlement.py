"""Settlement and filing reconciliation via public stdin/JSON and HTML."""

import json
import subprocess
import sys
import unittest

from test_register import ROOT, person


def sample(months=(202512, 202601)):
    a = person("A", 30000000)
    ledger = a["ledger"]
    ledger["months"] = [dict(ledger["months"][0], month=m) for m in months]
    return dict(
        register=dict(organization="KZ", employees=[a]),
        asOf=20261231,
        opening=[],
        events=[],
        corrections=[],
    )


def pay(**fields):
    return dict(
        dict(
            id="p1",
            kind="payment",
            person="A",
            period="2025-12",
            date=20260108,
            amount=11880000,
            ipn=1320000,
            opv=1500000,
            paidIncome=15000000,
        ),
        **fields,
    )


def invoke(data, *args):
    return subprocess.run(
        [sys.executable, ROOT / "app/settlement.py", *args],
        input=json.dumps(data),
        text=True,
        capture_output=True,
        timeout=25,
    )


def result(data):
    p = invoke(data)
    if p.returncode not in (0, 1):
        raise AssertionError((p.stderr, p.stdout))
    return json.loads(p.stdout)


class Settlement(unittest.TestCase):
    def test_T11_partial_january_payment_of_december(self):
        d = sample()
        d["events"] = [pay()]
        r = result(d)
        dec, jan = r["accounts"]
        self.assertEqual(
            (dec["period"], dec["net"], dec["paid"], dec["due"]),
            ("2025-12", 23760000, 11880000, 11880000),
        )
        self.assertEqual(jan["due"], 23760000)
        self.assertEqual(r["totals"]["due"], 35640000)
        self.assertEqual(r["cash"]["2026-01"]["ipn"], 1320000)
        self.assertEqual(r["cash"]["2026-01"]["remitted"], 0)
        self.assertEqual(r["cash"]["2026-01"]["nominalDeadline"], 20260225)

    def test_lean_keeps_credit_and_due_separate(self):
        from test_payroll import compute

        self.assertEqual(
            compute(
                dict(
                    mode="balances",
                    items=[
                        dict(net=100, paid=150, returned=10),
                        dict(net=100, paid=10, returned=0),
                    ],
                )
            ),
            dict(items=[dict(due=0, overpaid=40), dict(due=90, overpaid=0)], due=90, overpaid=40),
        )

    def test_refunds_duplicate_advances_and_no_offset(self):
        d = sample()
        p = pay(amount=24760000, ipn=2640000, opv=3000000, paidIncome=30000000)
        refund = dict(
            id="ret",
            kind="return",
            date=20260112,
            amount=400000,
            reference="p1",
            period="2025-12",
            person="A",
            ipn=0,
            opv=0,
            paidIncome=0,
        )
        d["events"] = [p, p, refund, refund]
        r = result(d)
        self.assertEqual(r["totals"]["overpaid"], 600000)
        self.assertEqual(r["totals"]["due"], 23760000)
        self.assertEqual(r["duplicates"], ["p1", "ret"])
        self.assertEqual(r["accounts"][0]["returned"], 400000)
        for bad in (
            dict(refund, amount=25000000),
            dict(refund, person="B"),
            dict(refund, reference="unknown"),
            dict(refund, date=20260107),
            dict(refund, date=20260230),
            dict(p, amount=True),
            dict(p, amount=1),
            dict(p, id="q", amount=-1),
        ):
            d["events"] = [p, bad]
            self.assertEqual(invoke(d).returncode, 2, bad)

    def test_carry_and_remittance(self):
        d = sample((202601,))
        d["opening"] = [dict(person="A", period="2025-12", net=23760000, ipn=2640000, opv=3000000)]
        d["events"] = [
            pay(),
            pay(id="p2", date=20260410),
            dict(id="tax", kind="remit", month="2026-01", amount=1000000, date=20260224),
        ]
        r = result(d)
        self.assertEqual(r["accounts"][0]["due"], 0)
        self.assertEqual(r["cash"]["2026-01"]["outstanding"], 320000)
        self.assertEqual(r["cash"]["2026-04"]["ipn"], 1320000)

    def test_unknown_shares_never_invent_tax(self):
        d = sample()
        p = pay()
        for k in ("ipn", "opv", "paidIncome"):
            del p[k]
        d["events"] = [p]
        r = result(d)
        self.assertIn("missingAllocation", r["warnings"])
        self.assertEqual(r["accounts"][0]["due"], 11880000)
        self.assertEqual(invoke(d).returncode, 1)

    def test_T12_posted_in_july_recalculates_april_without_repaying(self):
        d = sample((202603, 202604))
        m = d["register"]["employees"][0]["ledger"]["months"]
        m[0]["gross"] = 3690000000
        m[1]["gross"] = 30000000
        d["events"] = [pay(period="2026-04", date=20260505)]
        fix = dict(
            id="fix", date=20260710, person="A", reason="supplement", month=202603, amount=50000000
        )
        d["corrections"] = [fix, fix]
        r = result(d)
        self.assertEqual(r["duplicates"], ["fix"])
        (v,) = r["versions"]
        self.assertEqual(v["quarters"], ["2026-Q1", "2026-Q2"])
        self.assertEqual(v["changes"][0]["delta"]["gross"], 50000000)
        self.assertEqual(v["changes"][1]["delta"]["ipn"], 1320000)
        self.assertEqual(v["changes"][1]["delta"]["net"], -1320000)
        self.assertEqual(r["totals"]["paid"], 11880000)
        self.assertEqual(r["cash"]["2026-05"]["ipn"], 1320000)

    def test_reducing_closed_wage_creates_credit_without_offset(self):
        d = sample()
        d["events"] = [pay(amount=23760000, ipn=2640000, opv=3000000, paidIncome=30000000)]
        d["corrections"] = [
            dict(id="r", date=20260201, person="A", month=202512, reason="storno", amount=-10000000)
        ]
        r = result(d)
        self.assertEqual(r["totals"]["overpaid"], 7920000)
        self.assertEqual(r["totals"]["due"], 23760000)
        self.assertEqual(r["versions"][0]["quarters"], ["2025-Q4"])
        self.assertIn("withholdingReview", r["warnings"])


def year_data(year, through=12):
    d = sample(tuple(year * 100 + i for i in range(1, through + 1)))
    d["asOf"] = year * 10000 + 1231
    d["forms"] = [dict(quarter=f"{year}-Q1", confirmed=True)]
    return d


class Form200(unittest.TestCase):
    def test_accrual_and_disbursement_enter_different_quarters(self):
        d = year_data(2026, 3)
        d["opening"] = [dict(person="A", period="2025-12", net=23760000, ipn=2640000, opv=3000000)]
        d["events"] = [pay(), pay(id="later", date=20260409)]
        f = result(d)["forms"][0]
        self.assertEqual(f["lines"]["200.00.001"], [13200, 0, 0, 13200])
        self.assertEqual(f["lines"]["200.00.002"], [15000, 0, 0, 15000])
        self.assertEqual(f["lines"]["200.01.003"], [26400, 26400, 26400, 79200])
        self.assertEqual(f["lines"]["200.01.005"], 26400)
        self.assertEqual(f["lines"]["200.01.006"], 92400)
        self.assertEqual(f["lines"]["200.01.004"], 831600)
        self.assertEqual(f["lines"]["200.01.007"], [150000, 0, 0, 150000])
        self.assertEqual(f["lines"]["200.00.005"], [15840] * 3 + [47520])

    def test_historical_employer_lines(self):
        for year, opvr, sn in [
            (2023, None, 15630),
            (2024, 4500, 15630),
            (2025, 7500, 15540),
            (2026, 10500, 15840),
        ]:
            f = result(year_data(year, 3))["forms"][0]
            self.assertEqual(
                f["lines"].get("200.00.013"), None if opvr is None else [opvr] * 3 + [opvr * 3]
            )
            self.assertEqual(f["lines"]["200.00.005"][0], sn)

    def test_T17_year_and_liquidation_never_add_quarter_snapshots(self):
        d = year_data(2026)
        d["forms"] += [dict(quarter="2026-Q4", confirmed=True)]
        q1, q4 = result(d)["forms"]
        self.assertEqual(q1["persons"], [])
        self.assertEqual(q4["lines"]["200.01.001"][3], 900000)
        self.assertEqual(q4["persons"][0]["columns"]["H"], 3600000)
        self.assertEqual(q4["persons"][0]["columns"]["O"], 316800)
        d = year_data(2025, 5)
        d["forms"] = [dict(quarter="2025-Q2", confirmed=True, liquidation=20250528)]
        f = result(d)["forms"][0]
        self.assertEqual(f["persons"][0]["columns"]["H"], 1500000)
        self.assertEqual(f["persons"][0]["columns"]["Q"], 132000)
        self.assertEqual(f["lines"]["200.01.001"], [300000, 300000, 0, 600000])
        old = result(year_data(2024, 3))["forms"][0]
        self.assertEqual(old["persons"][0]["columns"]["H"], 900000)

    def test_incomplete_history_is_blocked(self):
        d = year_data(2026)
        d["forms"] = [dict(quarter="2026-Q4", confirmed=True)]
        d["register"]["employees"][0]["ledger"]["months"].pop(0)
        self.assertEqual(invoke(d).returncode, 2)
        d = year_data(2026)
        d["forms"][0]["confirmed"] = False
        self.assertEqual(invoke(d).returncode, 2)

    def test_control_uses_rounded_months_and_signed_additional_cells(self):
        import tempfile
        from pathlib import Path

        d = year_data(2023, 3)
        for m in d["register"]["employees"][0]["ledger"]["months"]:
            m["gross"] += 49
        template = invoke(d, "--template")
        self.assertEqual(template.returncode, 0, template.stderr)
        key = "KZ;2023-Q1;39;0;200.01.001;;;IV;"
        self.assertIn(key + "900000\n", template.stdout)
        with tempfile.TemporaryDirectory() as tmp:
            path = Path(tmp) / "file.csv"

            def check(csv):
                path.write_text(csv)
                return invoke(d, "--fno", path)

            bad = template.stdout.replace(key + "900000", key + "900002")
            p = check(bad)
            self.assertEqual(p.returncode, 1)
            report = json.loads(p.stdout)
            self.assertEqual(report["status"], "different")
            self.assertEqual(report["differences"][0]["delta"], -2)
            extra = key.replace(";0;", ";1;") + "-2\n"
            matched = check(bad + extra)
            self.assertEqual(matched.returncode, 0, matched.stdout)
            self.assertEqual(json.loads(matched.stdout)["status"], "matched")
            for invalid in (
                bad + extra + extra,
                bad + extra.replace(";1;", ";2;"),
                bad.replace(";39;", ";695;"),
                bad.replace(";KZ;", ";xxx;").replace("KZ;", "xxx;"),
                bad + extra.replace("-2", "-2.5"),
            ):
                self.assertEqual(check(invalid).returncode, 2)
            missing = check(template.stdout.replace("KZ;2023-Q1;39;0;200.00.001;;;I;0\n", ""))
            self.assertEqual(missing.returncode, 1)
            self.assertIsNone(json.loads(missing.stdout)["differences"][0]["declared"])
            html = invoke(d, "--fno", path, "--html")
            self.assertIn("200.00.001", html.stdout)
            self.assertIn("Задолженность", html.stdout)

    def test_02_nonresident_quarter_05_mixed_income_and_06_single(self):
        def profile(year, name):
            d = year_data(year, 3)
            m = json.loads((ROOT / f"examples/{name}.json").read_text())["months"][-1]
            d["register"]["employees"][0]["ledger"]["months"] = [
                dict(m, month=year * 100 + i) for i in range(1, 4)
            ]
            return d

        for y, col in ((2024, "P"), (2026, "O")):
            f = result(profile(y, "ext-foreign"))["forms"][0]
            (row,) = f["persons"]
            self.assertEqual(row["form"], "200.02")
            self.assertEqual(row["columns"][col], 900000)
        d = profile(2026, "ext-mixed")
        d["forms"][0]["liquidation"] = 20260330
        f = result(d)["forms"][0]
        a, b = f["persons"]
        self.assertEqual((a["category"], a["columns"]["H"]), ("1", 300000))
        self.assertEqual((b["category"], b["columns"]["H"]), ("2", 180000))
        self.assertEqual(f["lines"]["200.00.008"][3], 21600)
        for year, suffix in [(2024, "014"), (2026, "015")]:
            d = profile(year, "tax-single")
            d["forms"][0]["liquidation"] = year * 10000 + 330
            f = result(d)["forms"][0]
            (row,) = f["persons"]
            self.assertEqual(row["form"], "200.06")
            self.assertEqual(
                f["lines"]["200.00." + suffix][3], 583552.5 if year == 2024 else 689661
            )
            self.assertEqual(row["columns"]["M"], 583552.5 if year == 2024 else 689661)
            if year == 2024:
                self.assertNotIn("200.00.014", f["rounding"])
            self.assertGreater(row["columns"]["M"], 0)
            self.assertEqual(f["lines"]["200.00.008"][3], 0)
            self.assertGreater(f["lines"]["200.00.003"][3], 0)

    def test_restatement_identifies_later_opening_and_keeps_paid_cells(self):
        d = year_data(2026, 6)
        d["forms"].append(dict(quarter="2026-Q2", confirmed=True))
        d["events"] = [pay(period="2026-03", date=20260410)]
        d["corrections"] = [
            dict(id="R", date=20260722, month=202603, person="A", amount=1000000, reason="bonus")
        ]
        r = result(d)
        delta = {(v["quarter"], v["line"], v["slot"]): v["delta"] for v in r["adjustments"]}
        self.assertEqual(delta["2026-Q1", "200.01.006", "IV"], 880)
        self.assertEqual(delta["2026-Q2", "200.01.005", "IV"], 880)
        self.assertEqual(delta["2026-Q2", "200.01.004", "IV"], 7920)
        self.assertNotIn("200.00.001", [v["line"] for v in r["adjustments"]])
        d["register"]["employees"][0]["ledger"]["months"][2]["gross"] = 3637200000
        d["corrections"][0].update(date=20260331, amount=50000000)
        self.assertIn("2026-Q2", result(d)["versions"][0]["quarters"])
        d["corrections"][0]["date"] = 20260215
        self.assertEqual(invoke(d).returncode, 2)

    def test_advance_in_source_must_match_a_dated_document(self):
        d = sample((202612,))
        ledger = d["register"]["employees"][0]["ledger"]
        src = json.loads((ROOT / "examples/advances.json").read_text())
        ledger.update(openingSource="YTD-11", source=src, opening=src["account"]["opening"])
        del ledger["months"][0]["gross"]
        self.assertIn("advanceEvidence", invoke(d).stdout)
        d["events"] = [
            pay(
                period="2026-12",
                date=20261215,
                amount=10000000,
                id="PAY-001",
                ipn=0,
                opv=0,
                paidIncome=0,
            )
        ]
        self.assertEqual(result(d)["totals"]["paid"], 10000000)
        d["events"][0]["amount"] -= 1
        self.assertEqual(invoke(d).returncode, 2)

    def test_ambiguous_cash_never_clears_by_bank_date(self):
        d = sample()
        p = pay()
        d["events"] = [
            dict(
                p, kind="return", id="R", reference="p1", amount=20000, ipn=0, opv=0, paidIncome=0
            ),
            p,
            dict(id="tax", kind="remit", month="2026-01", amount=1320000, date=20260224),
        ]
        r = result(d)
        self.assertEqual(r["totals"]["returned"], 20000)
        self.assertEqual(r["cash"]["2026-01"]["outstanding"], 0)
        self.assertEqual(r["remittedByDate"], {"2026-02": 1320000})
        d["opening"] = [dict(person="B", period="2026-04", net=1, ipn=0, opv=0)]
        self.assertEqual(invoke(d).returncode, 2)

    def test_corrections_replace_then_apply_two_versions(self):
        d = year_data(2026, 3)
        ledger = json.loads(json.dumps(d["register"]["employees"][0]["ledger"]))
        ledger["months"][0]["gross"] -= 1000000
        d["corrections"] = [
            dict(id="a", date=20260212, person="A", reason="source", ledger=ledger),
            dict(id="b", date=20260316, person="A", reason="delta", month=202601, amount=3000000),
        ]
        r = result(d)
        self.assertEqual(r["versions"][0]["changes"][0]["after"]["gross"], 29000000)
        self.assertEqual(r["versions"][1]["changes"][0]["before"]["gross"], 29000000)
        self.assertEqual(r["accounts"][0]["gross"], 32000000)

    def test_xlsx_control_has_no_formula_fallback(self):
        import csv
        import io
        import tempfile
        from pathlib import Path

        from openpyxl import Workbook

        d = year_data(2024, 3)
        book = Workbook()
        for row in csv.reader(io.StringIO(invoke(d, "--template").stdout), delimiter=";"):
            book.active.append(row)
        with tempfile.TemporaryDirectory() as tmp:
            path = Path(tmp) / "file.xlsx"
            book.save(path)
            self.assertEqual(invoke(d, "--fno", path).returncode, 0)
            book.active["I2"] = "=0"
            book.save(path)
            self.assertEqual(invoke(d, "--fno", path).returncode, 2)

    def test_person_controls_include_explicit_zero_and_no_tax_overallocation(self):
        d = year_data(2023, 3)
        f = result(d)["forms"][0]
        self.assertEqual(f["persons"][0]["columns"]["T"], 0)
        self.assertEqual(f["persons"][0]["columns"]["U"], 0)
        d["events"] = [pay(period="2023-01", date=20230131, paidIncome=35000000)]
        self.assertIn("incomeAllocationReview", result(d)["warnings"])
        d["events"] = [pay(period="2023-01", date=20230131, paidIncome=0)]
        self.assertIn("incomeAllocationReview", result(d)["warnings"])

    def test_annual_snapshot_and_intervening_quarter_across_year_end(self):
        d = sample(tuple(202500 + i for i in range(1, 13)) + (202601, 202602, 202603))
        d["forms"] = [dict(quarter=q, confirmed=True) for q in ("2025-Q4", "2026-Q1")]
        d["corrections"] = [
            dict(
                id="R", date=20260310, person="A", reason="supplement", month=202512, amount=5000000
            )
        ]
        d["events"] = [pay()]
        r = result(d)
        q4, q1 = r["forms"]
        self.assertEqual(q4["lines"]["200.01.006"], q1["lines"]["200.01.005"])
        self.assertEqual(q4["persons"][0]["columns"]["H"], 3650000)
        self.assertEqual(q1["lines"]["200.00.001"], [13200, 0, 0, 13200])
        self.assertEqual(q1["lines"]["200.01.003"], [26400] * 3 + [79200])
        self.assertEqual(q4["lines"]["200.00.001"], [0] * 4)

    def test_four_quarter_reference_and_corrected_credit(self):
        d = json.loads((ROOT / "examples/settlement.json").read_text())
        p = invoke(d, "--fno", ROOT / "examples/fno-control.csv")
        r = json.loads(p.stdout)
        self.assertEqual((p.returncode, r["status"], r["controls"]), (0, "matched", 217))
        self.assertEqual(len(r["adjustments"]), 36)
        self.assertEqual(r["totals"]["due"], 27720000)
        self.assertEqual(r["cash"]["2026-12"]["outstanding"], 2640000)
        self.assertEqual(r["byPerson"]["A"], r["totals"])
        d["register"]["employees"].append(json.loads(json.dumps(d["register"]["employees"][0])))
        d["register"]["employees"][-1].update(person="B", contract="CB")
        d["events"].append(
            pay(
                id="B1",
                date=20260120,
                person="B",
                period="2026-01",
                amount=25000000,
                ipn=2640000,
                opv=3000000,
                paidIncome=30000000,
            )
        )
        r = result(d)
        self.assertEqual(r["byPerson"]["A"]["due"], 27720000)
        self.assertEqual(r["byPerson"]["B"]["overpaid"], 1240000)
        self.assertEqual(r["totals"]["due"], 27720000 + 11 * 23760000)
        self.assertEqual(r["totals"]["overpaid"], 1240000)
        self.assertEqual(r["forms"][0]["lines"]["200.01.004"], 396000 + 2 * 237600)
