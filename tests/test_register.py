"""Black-box tests for organisation payroll and independent control statements."""

import csv
import io
import json
import subprocess
import sys
import tempfile
import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[1]


def person(code, gross):
    return dict(
        person=code,
        department="D",
        contract="C" + code,
        ledger=dict(
            mode="taxes",
            birthYear=1990,
            opening=dict(tax=0, taxable=0, basic=0, unused=0),
            months=[
                dict(
                    month=202601,
                    gross=gross,
                    regime="company",
                    status="ordinary",
                    basic=False,
                    employmentChange=False,
                )
            ],
        ),
    )


def org():
    return dict(organization="KZ", employees=[person("A", 30000000), person("B", 40000000)])


def invoke(payload, control=None, *flags):
    with tempfile.TemporaryDirectory() as folder:
        cmd = [sys.executable, str(ROOT / "app/register.py"), *flags]
        if control is not None:
            path = Path(folder) / "zup.csv"
            path.write_text(control, encoding="utf-8-sig")
            cmd += ["--zup", str(path)]
        return subprocess.run(cmd, input=json.dumps(payload), text=True, capture_output=True)


HEADER = "Организация;Подразделение;Физлицо;Договор;Месяц;Начислено\n"
CONTROL = HEADER + "KZ;D;A;CA;2026-01;300000\nKZ;D;B;CB;2026-01;400000\n"


class Register(unittest.TestCase):
    def test_t13_offsetting_errors(self):
        p = invoke(org(), CONTROL.replace("300000", "301000").replace("400000", "399000"))
        self.assertEqual(p.returncode, 1, p.stderr)
        self.assertTrue(p.stdout, p.stderr)
        report = json.loads(p.stdout)
        self.assertEqual(report["totals"]["gross"], 70000000)
        self.assertEqual(
            [(x["person"], x["field"], x["delta"]) for x in report["differences"]],
            [("A", "gross", 100000), ("B", "gross", -100000)],
        )

    def test_full_statement_and_partial_scope(self):
        report = json.loads(invoke(org()).stdout)
        self.assertEqual(report["status"], "calculated")
        self.assertEqual(report["totals"]["net"], 55440000)
        self.assertEqual(report["byDepartment"]["D"]["ipn"], 6160000)
        self.assertEqual(report["byPeriod"]["2026-01"]["opv"], 7000000)
        self.assertEqual(report["totals"]["gross_plus_employer"], 81396000)
        report = json.loads(invoke(org(), CONTROL).stdout)
        self.assertEqual(report["status"], "partial")
        self.assertIn("ipn", report["unchecked"])

    def test_one_tiyn_and_missing_keys(self):
        text = CONTROL.replace("400000", "400 000,01").replace("A;CA", "X;CA")
        reply = invoke(org(), text)
        self.assertEqual(reply.returncode, 1)
        self.assertEqual(
            [
                (e["person"], e["field"], e.get("delta"))
                for e in json.loads(reply.stdout)["differences"]
            ],
            [("A", "missingZup", None), ("B", "gross", 1), ("X", "missingLean", None)],
        )

    def test_bad_import_never_matches(self):
        for csv_text in (
            "",
            CONTROL + CONTROL.splitlines(True)[1],
            CONTROL.replace("300000", ""),
            CONTROL.replace("400000", "4.0001"),
            CONTROL.replace("400000", "4e5"),
            CONTROL.replace("Начислено", "Другое"),
            CONTROL.replace("2026-01", "2026-13"),
        ):
            with self.subTest(text=csv_text):
                p = invoke(org(), csv_text)
                self.assertEqual(p.returncode, 2)
                self.assertIn("error", json.loads(p.stdout))

    def test_population_and_versions(self):
        a, b = org()["employees"]
        for employees in (
            [],
            [a, dict(b, person="A")],
            [a, dict(b, ledger=dict(b["ledger"], months=[]))],
        ):
            res = invoke(dict(organization="KZ", employees=employees))
            self.assertEqual(res.returncode, 2)
            self.assertNotIn("totals", json.loads(res.stdout))

    def test_contracts_share_one_person_limit(self):
        a = person("A", 200000000)
        m = a["ledger"]["months"][0]
        del m["gross"]
        m["contracts"] = [
            {"contract": "CA", "gross": 100000000},
            {"contract": "CB", "gross": 100000000},
        ]
        data = dict(organization="KZ", employees=[a])
        report = json.loads(invoke(data).stdout)
        self.assertEqual(report["totals"]["vosms"], 3400000)
        self.assertEqual(report["rows"][0]["contracts"], m["contracts"])
        m["contracts"][1]["contract"] = "CA"
        self.assertEqual(invoke(data).returncode, 2)

    def test_batch_and_review(self):
        a, b = org()["employees"]
        payload = dict(mode="batch", ledgers=[a["ledger"], b["ledger"]])
        p = subprocess.run(
            [ROOT / ".lake/build/bin/payroll"],
            input=json.dumps(payload),
            text=True,
            capture_output=True,
        )
        self.assertEqual(
            [x["months"][0]["slip"]["gross"] for x in json.loads(p.stdout)["results"]],
            [30000000, 40000000],
        )
        a["ledger"] = json.loads((ROOT / "examples/ext-mixed.json").read_text())
        reply = invoke(dict(organization="KZ", employees=[a, b]))
        self.assertEqual(reply.returncode, 1)
        self.assertEqual(json.loads(reply.stdout)["status"], "review")

    def test_rotation_time_is_independent_of_1c(self):
        from test_rotation import rotation

        a = person("A", 0)
        ledger = a["ledger"]
        ledger["source"] = rotation()
        del ledger["months"][0]["gross"]
        ledger["months"] = [dict(ledger["months"][0], month=m) for m in (202601, 202602, 202603)]
        data = dict(organization="KZ", employees=[a])
        csv_time = (
            HEADER.rstrip()
            + ";Факт мин;Путь мин\n"
            + (
                "KZ;D;A;CA;2026-01;22000;1020;360\nKZ;D;A;CA;2026-02;0;0;0\n"
                "KZ;D;A;CA;2026-03;0;0;0\n"
            )
        )
        result = json.loads(invoke(data, csv_time).stdout)
        self.assertEqual(
            [(d["field"], d["delta"]) for d in result["differences"]], [("worked_minutes", 360)]
        )
        self.assertEqual(result["rows"][1]["sn"], 0)
        ledger["source"]["rotation"]["eligible"] = False
        blocked = json.loads(invoke(data).stdout)
        self.assertEqual(blocked["status"], "review")
        self.assertEqual(blocked["totals"]["gross"], 2200000)
        self.assertIn("rotationEligibilityReview", blocked["rows"][0]["warnings"])

    def test_xlsx_flat_export_and_formula(self):
        try:
            import openpyxl
        except ImportError:
            self.skipTest("XLSX extra")
        book = openpyxl.Workbook()
        sheet = book.active
        sheet.append(HEADER.strip().split(";"))
        sheet.append(["KZ", "D", "A", "CA", "2026-01", 300000.01])
        sheet.append(["KZ", "D", "B", "CB", "2026-01", 400000])
        with tempfile.TemporaryDirectory() as folder:
            path = Path(folder) / "ZUP.xlsx"
            book.save(path)
            p = invoke(org(), None, "--zup", str(path))
            self.assertEqual(json.loads(p.stdout)["differences"][0]["delta"], 1)
            sheet["F2"] = "=300000"
            book.save(path)
            self.assertEqual(invoke(org(), None, "--zup", str(path)).returncode, 2)

    def test_html_and_full_money_control(self):
        data = org()
        data["employees"] = data["employees"][:1]
        full = (
            HEADER.rstrip()
            + ";ОПВ;ВОСМС;ИПН;На руки;ОПВР;ОППВ;ООСМС;СО;СН;Затраты\n"
            + ("KZ;D;A;CA;2026-01;300000;30000;6000;26400;237600;10500;0;9000;13500;15840;348840\n")
        )
        result = invoke(data, full)
        self.assertEqual(json.loads(result.stdout)["status"], "matched")
        self.assertEqual(result.returncode, 0)
        bad = full.replace("15840", "15839,99")
        page = invoke(data, bad, "--html")
        self.assertEqual(page.returncode, 1)
        for content in ("Ведомость", "СН", "−0,01", "348 840", "2026-01"):
            self.assertIn(content, page.stdout)
        data["organization"] = "<script>unsafe</script>"
        self.assertNotIn("<script>", invoke(data, None, "--html").stdout)

    def test_csv_export(self):
        p = invoke(org(), None, "--csv")
        self.assertEqual(p.returncode, 0)
        lines = list(csv.DictReader(io.StringIO(p.stdout.lstrip("\ufeff")), delimiter=";"))
        self.assertEqual(
            [(x["Физлицо"], x["На руки"]) for x in lines], [("A", "237600,00"), ("B", "316800,00")]
        )

    def test_release_bound_columns_and_import_count(self):
        labels = [
            "Месяц начисления",
            "Код компании",
            "Цех",
            "Код ФЛ",
            "Код договора",
            "Всего начислено",
        ]
        text = ";".join(labels) + "\n01.01.2026;KZ;D;A;CA;300000\n01.01.2026;KZ;D;B;CB;400000\n"
        with tempfile.TemporaryDirectory() as tmp:
            filename = Path(tmp) / "layout.json"
            layout = dict(
                release="3.1.38.1",
                snapshot="test-01",
                expectedRows=2,
                expectedGross="700000,00",
                columns=dict(
                    zip(
                        labels,
                        [
                            "Месяц",
                            "Организация",
                            "Подразделение",
                            "Физлицо",
                            "Договор",
                            "Начислено",
                        ],
                    )
                ),
            )
            filename.write_text(json.dumps(layout))
            res = invoke(org(), text, "--layout", str(filename))
            self.assertEqual(json.loads(res.stdout)["snapshot"], "test-01")
            self.assertEqual(json.loads(res.stdout)["compared"], 2)
            for change in ({"expectedRows": 1}, {"expectedGross": "700001"}):
                filename.write_text(json.dumps(dict(layout, **change)))
                self.assertEqual(invoke(org(), text, "--layout", str(filename)).returncode, 2)

    def test_missing_fact_never_zero_and_duplicate_input_keys(self):
        a = person("A", 30000000)
        r = invoke(
            dict(organization="KZ", employees=[a]),
            HEADER.strip() + ";Факт мин\nKZ;D;A;CA;2026-01;300000;0\n",
        )
        self.assertIsNone(json.loads(r.stdout)["differences"][0]["delta"])
        for x in [True, 1.0]:
            a["ledger"]["months"][0]["gross"] = x
            self.assertEqual(invoke(dict(organization="KZ", employees=[a])).returncode, 2)

    def test_2023_through_2027_years_and_zero_income(self):
        a = person("A", 0)
        a["ledger"]["months"] = [
            dict(a["ledger"]["months"][0], month=y * 100 + m)
            for y in range(2023, 2028)
            for m in range(1, 13)
        ]
        r = json.loads(invoke(dict(organization="KZ", employees=[a])).stdout)
        self.assertEqual(len(r["rows"]), 60)
        self.assertEqual(r["totals"]["sn"], 0)

    def test_department_transfer_preserves_tax_history_and_employee(self):
        a = person("A", 4000000000)
        a["ledger"]["months"].append(
            dict(
                a["ledger"]["months"][0],
                month=202602,
                gross=30000000,
                assignment=dict(department="E", contract="new"),
            )
        )
        result = json.loads(invoke(dict(organization="KZ", employees=[a])).stdout)
        self.assertEqual(result["byDepartment"]["E"]["ipn"], 3960000)
        self.assertEqual(result["rows"][1]["contract"], "new")
        self.assertEqual(result["rows"][0]["department"], "D")

    def test_conflicting_source_is_not_silently_reused(self):
        a = person("A", 0)
        a["ledger"]["source"] = json.loads((ROOT / "examples/shifts.json").read_text())
        a["ledger"]["months"][0]["month"] = 202612
        del a["ledger"]["months"][0]["gross"]
        result = invoke(dict(organization="KZ", employees=[a]))
        self.assertEqual(result.returncode, 2)
        self.assertIn("sourceOpeningConflict", result.stdout)
