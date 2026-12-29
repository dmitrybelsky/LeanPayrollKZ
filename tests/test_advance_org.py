"""Public ZUP period + settlement + organisation declaration."""

import json
from pathlib import Path
import unittest
from test_settlement import sample, invoke, pay

ROOT = Path(__file__).resolve().parents[1]
FOLDER = ROOT / "examples/zup-advance-tax"
PIN = json.loads((ROOT / "examples/zup-check/advance-tax-inventory.json").read_text())[
    "sha256"
]


def company():
    data = sample([y * 100 + m for y in (2025, 2026) for m in range(1, 13)])
    data["forms"] = [dict(quarter=f"{y}-Q2", confirmed=True) for y in (2025, 2026)]
    data["events"] = [
        pay(id=str(y) + "salary", period=f"{y}-06", date=y * 10000 + 625)
        for y in (2025, 2026)
    ]
    data["advanceFiling"] = dict(
        base="DEMO",
        snapshot="S1",
        revision=1,
        document="RECON",
        approvedBy="M",
        excludedFromPayroll=True,
        placements=[
            dict(
                advance=k,
                classification="obligation",
                cash="recognition",
                basis="guide-" + k,
            )
            for k in ("2023", "2024")
        ],
    )
    return data


def calculate(data, *args, folder=FOLDER, pin=PIN):
    reply = invoke(data, "--advance-period", str(folder), pin, *args)
    return json.loads(reply.stdout) if reply.stdout else {"error": reply.stderr[-190:]}


class Organization(unittest.TestCase):
    def test_one_return_combines_salary_and_code_1050_in_both_editions(self):
        data = company()
        baseline = dict(data)
        del baseline["advanceFiling"]
        old = json.loads(invoke(baseline).stdout)
        self.assertIn("forms", old, str(old)[:150])
        result = calculate(data)
        self.assertIn("forms", result, str(result)[:205])
        a, b = result["forms"]
        self.assertEqual([x["edition"] for x in (a, b)], ["39", "695"])
        self.assertEqual(a["lines"]["200.00.001"], [0, 0, 23600, 23600])
        self.assertEqual(a["lines"]["200.01.001"], [300000, 300000, 352000, 952000])
        self.assertEqual(a["lines"]["200.01.007"], [0, 0, 202000, 202000])
        self.assertEqual(a["lines"]["200.01.001.E"], 0)
        for new, prev in zip((a, b), old["forms"]):
            self.assertEqual(new["lines"]["200.01.004"], prev["lines"]["200.01.004"])
            self.assertEqual(new["lines"]["200.00.008"], prev["lines"]["200.00.008"])
            line = next(x for x in new["persons"] if x["form"] == "200.02")
            self.assertEqual(line["incomeCode"], "1050")
        self.assertEqual(b["lines"]["200.00.001"], [0, 0, 13200, 13200])
        self.assertEqual(result["accounts"], old["accounts"])

    def test_late_return_restates_original_quarter_without_repeating_earlier_payment(
        self,
    ):
        data = company()
        p = data["advanceFiling"]["placements"][1]
        p.update(classification="gph", cash="reported", paymentEvidence="2024-Q2-007")
        result = calculate(data)
        self.assertIn("forms", result, str(result)[:140])
        corrections = {
            (a["line"], a["slot"]): a["delta"]
            for a in result["adjustments"]
            if a["quarter"] == "2026-Q2"
        }
        self.assertEqual(corrections["200.01.001.E", "IV"], -31200)
        self.assertEqual(corrections["200.00.001", "IV"], -6240)
        self.assertEqual(corrections["200.02", "V"], -6240)
        self.assertNotIn(("200.01.007", "IV"), corrections)
        self.assertNotIn(("200.02", "X"), corrections)
        self.assertEqual(
            result["forms"][1]["lines"]["200.01.007"], [0, 0, 150000, 150000]
        )

    def test_weekend_extension_then_following_day_and_rate_delta(self):
        import tempfile
        from shutil import copytree
        from test_zup_v4 import edit
        from test_cash_profiles import rate

        with tempfile.TemporaryDirectory() as td:
            p = Path(td)
            copytree(FOLDER, p, dirs_exist_ok=True)

            def revise(s):
                u = s["unified"]
                u["fxRates"].append(rate("TUE", 20260609, "official", 535))
                u["advanceTax"][1].update(
                    timing="workingFollowingDay", rate="TUE", confirmedOn=20260609
                )

            edit(p, "scope", revise)
            result = calculate(company(), folder=p, pin=inventory(p))
            self.assertIn("advancePlan", result, str(result)[:150])
            entry = result["advancePlan"]["entries"][1]
            self.assertEqual(
                (entry["calendarExpiry"], entry["performanceThrough"], entry["date"]),
                (20260606, 20260608, 20260609),
            )
            self.assertEqual(
                (entry["book"], entry["income"], entry["valuationDelta"]),
                (3000000, 3210000, 210000),
            )
            self.assertEqual(
                result["initialForms"][1]["lines"]["200.00.001"][-1], 19620
            )


def inventory(path):
    import subprocess
    import sys

    return json.loads(
        subprocess.check_output(
            [sys.executable, str(ROOT / "app/zup_period.py"), str(path), "--inventory"]
        )
    )["sha256"]


class Safeguards(unittest.TestCase):
    def test_no_reuse_of_advance_transfer_in_payroll(self):
        data = company()
        data["events"][0]["id"] = "2023"
        self.assertEqual(calculate(data).get("error"), "advancePaymentDuplicate")

    def test_quarter_cannot_be_corrected_under_review(self):
        data = company()
        data["advanceFiling"]["restrictedQuarters"] = ["2026-Q2"]
        self.assertEqual(calculate(data).get("error"), "advanceCorrectionRestricted")

    def test_incomplete_approval_is_rejected(self):
        for patch, err in [
            (dict(base="elsewhere"), "advanceOrganizationScope"),
            (dict(revision=2), "advanceOrganizationScope"),
            (dict(excludedFromPayroll=False), "advanceAlreadyIncluded"),
            (dict(placements=[]), "missingAdvancePlacement"),
        ]:
            data = company()
            data["advanceFiling"].update(patch)
            self.assertEqual(calculate(data).get("error"), err)
        data = company()
        data["advanceFiling"]["placements"][1].update(cash="reported")
        self.assertEqual(calculate(data).get("error"), "advanceClassification")
        self.assertEqual(calculate(company(), pin="0" * 64).get("error"), "pinMismatch")


EX = ROOT / "examples/advance-org"
ARGS = ("--advance-period", str(EX / "period"), (EX / "pin.txt").read_text().strip())


class Native(unittest.TestCase):
    def test_xml(self):
        from test_sono import run
        from xml.etree import ElementTree as ET

        d = json.loads((EX / "sono-input.json").read_text())
        args = ("--payroll", EX / "company.json", *ARGS, "--draft", "--xml")
        p = run(d, *args)
        self.assertEqual(p.returncode, 1, p.stderr[:330])
        root = ET.fromstring(p.stdout)
        self.assertEqual(root.findtext(".//field_200_00_001_4"), "23600")
        self.assertIn(b">1050<", p.stdout)
        self.assertEqual(root.findtext(".//field_200_02_O"), "20")
        d["forms"]["02"][0]["rows"][0]["I"] = "1020"
        self.assertFalse(run(d, *args).stdout.startswith(b"<?xml"))

    def test_isna(self):
        from test_isna import cli

        d = json.loads((EX / "isna-input.json").read_text())
        args = ("--payroll", EX / "company.json", *ARGS, "--json")
        doc = cli(d, *args)
        c = doc["fnoContent"]
        self.assertEqual(c["application_01"]["_001"]["E"], 0)
        self.assertEqual(c["application_02"][0]["V"], 0)
        self.assertEqual(c["application_02"][0]["N"], 20)
        self.assertEqual(c["calculatedIndicators"]["_001"]["total"], 13200)
        d["fnoContent"]["application_02"][0]["H"] = "1020"
        self.assertIn("missingPayrollPerson", str(cli(d, *args, rc=2)))

        args = ("--reconcile-payroll", EX / "company.json", *ARGS)
        report = cli(doc, *args, rc=1)
        self.assertEqual(
            report["differences"] + report["missing"] + report["unsupported"], []
        )
        self.assertIn("advanceFilingReview", report["warnings"])
        c["application_01"]["_001"]["E"] = 1
        changed = cli(doc, *args, rc=1)
        self.assertEqual(changed["differences"][0]["line"], "200.01.001.E")


class Precision(unittest.TestCase):
    def test_round_only_combined_income(self):
        import tempfile
        from shutil import copytree
        from test_zup_v4 import edit

        data = company()
        data["register"]["employees"][0]["ledger"]["months"][5]["gross"] = 30000030
        with tempfile.TemporaryDirectory() as td:
            p = Path(td)
            copytree(FOLDER, p, dirs_exist_ok=True)

            def revise(s):
                u = s["unified"]
                next(x for x in u["fxRates"] if x["id"] == "2023").update(
                    numerator=500003, denominator=1000
                )
                u["advanceTax"][0].update(
                    valuation="issue", rate="2023", withheld=1000000
                )

            edit(p, "scope", revise)
            edit(
                p,
                "events",
                lambda v: next(x for x in v["fxAdvances"] if x["id"] == "2023").update(
                    amount=5000030
                ),
            )
            r = calculate(data, folder=p, pin=inventory(p))
            self.assertIn("forms", r, str(r)[:160])
            self.assertEqual(r["forms"][0]["lines"]["200.01.001"][-1], 950001)
            self.assertEqual(r["forms"][0]["persons"][0]["columns"]["P"], 50000)

    def test_unclassified_and_duplicate_placements(self):
        for key, err in [
            ("2023", "duplicateAdvancePlacement"),
            ("unknown", "unknownAdvancePlacement"),
        ]:
            d = company()
            d["advanceFiling"]["placements"].append(dict(advance=key))
            self.assertEqual(calculate(d)["error"], err)
        data = company()
        data["forms"].pop()
        self.assertEqual(calculate(data)["error"], "advanceQuarterMissing")
        data = company()
        data["advanceFiling"]["placements"][0]["classification"] = "automatic"
        self.assertEqual(calculate(data)["error"], "advanceClassification")

    def test_duplicate_return_bank_operation_despite_distinct_internal_id(self):
        from tempfile import TemporaryDirectory
        from shutil import copytree
        from test_zup_v4 import edit

        with TemporaryDirectory() as td:
            p = Path(td)
            copytree(FOLDER, p, dirs_exist_ok=True)
            edit(
                p,
                "events",
                lambda e: next(x for x in e["fxAdvances"] if x["id"] == "late").update(
                    operation="2026salary"
                ),
            )
            self.assertEqual(
                calculate(company(), folder=p, pin=inventory(p)).get("error"),
                "advancePaymentDuplicate",
            )


class Reconciliation(unittest.TestCase):
    def test_additional_round_trip(self):
        from hashlib import sha256

        data = json.loads((EX / "company.json").read_text())
        initial = EX / "initial.csv"
        diff = invoke(
            data,
            *ARGS,
            "--fno",
            initial,
            "--fno-pin",
            sha256(initial.read_bytes()).hexdigest(),
            "--additional",
        )
        self.assertEqual(diff.stdout, (EX / "additional.csv").read_text())
        self.assertEqual(len(diff.stdout.splitlines()), 15)
        history = EX / "history.csv"
        self.assertEqual(
            history.read_text(), initial.read_text() + diff.stdout.split("\n", 1)[1]
        )
        r = json.loads(
            invoke(
                data,
                *ARGS,
                "--fno",
                history,
                "--fno-pin",
                sha256(history.read_bytes()).hexdigest(),
            ).stdout
        )
        self.assertEqual(
            (r["controls"], r["differences"], r["additionalDraft"]), (450, [], [])
        )
        self.assertEqual(len(r["forms"]), 8)
        self.assertEqual(
            [x["lines"]["200.00.001"][3] for x in r["forms"]],
            [0, 23600, 0, 0, 0, 13200, 0, 0],
        )
        self.assertEqual({x["quarter"] for x in r["adjustments"]}, {"2026-Q2"})
        self.assertEqual(r["status"], "review")
        self.assertFalse(r["filingVerified"])

    def test_package_separates_mixed_scope_and_all_foreign(self):
        import os
        from test_sono import run

        if "SONO_200_PACKAGE" not in os.environ:
            self.skipTest("local SONO template")
        for suffix, count in [("", 8), ("-nr", 0)]:
            source = (EX / f"sono{suffix}-input.json").read_bytes()
            p = run(
                source,
                "--payroll",
                EX / f"company{suffix}.json",
                *ARGS,
                "--package",
                os.environ["SONO_200_PACKAGE"],
                "--typenp-u",
            )
            report = json.loads(p.stdout)
            self.assertEqual(len(report["errors"]), count)
            self.assertTrue(all(e["message"] == "263765" for e in report["errors"]))
            self.assertEqual(report["template"]["unresolved"], [])
            self.assertFalse(report["filingVerified"])

    def test_previously_filed_restricted_period_cannot_generate_draft(self):
        import tempfile

        data = json.loads((EX / "company.json").read_text())
        data["advanceFiling"]["restrictedQuarters"] = ["2025-Q2"]
        with tempfile.TemporaryDirectory() as td:
            f = Path(td) / "changed.csv"
            f.write_text(
                (EX / "effective.csv").read_text().replace(";23600\n", ";23601\n")
            )
            p = invoke(data, *ARGS, "--fno", f, "--additional")
            self.assertIn("incompleteControl", p.stderr)

    def test_retain_and_pending_are_not_a_tax_refund(self):
        from tempfile import TemporaryDirectory
        from shutil import copytree
        from test_zup_v4 import edit

        with TemporaryDirectory() as td:
            p = Path(td)
            copytree(FOLDER, p, dirs_exist_ok=True)
            edit(
                p,
                "scope",
                lambda s: s["unified"]["advanceCorrections"][0].update(action="retain"),
            )
            r = calculate(company(), folder=p, pin=inventory(p))
            self.assertEqual(r["forms"][1]["lines"]["200.00.001"][3], 19440)
            self.assertEqual(r["adjustments"], [])
            edit(p, "scope", lambda s: s["unified"].pop("advanceCorrections"))
            self.assertEqual(
                calculate(company(), folder=p, pin=inventory(p))["error"],
                "advanceDecisionRequired",
            )

    def test_sunday_return_falls_inside_extended_period(self):
        from tempfile import TemporaryDirectory
        from shutil import copytree
        from test_zup_v4 import edit
        from test_cash_profiles import rate

        with TemporaryDirectory() as td:
            p = Path(td)
            copytree(FOLDER, p, dirs_exist_ok=True)

            def move(s):
                u = s["unified"]
                u["fxRates"].append(rate("MON", 20260608, "official", 532))
                next(x for x in u["fxRates"] if x["id"] == "late").update(date=20260607)
                u.pop("advanceCorrections")
                decision = u["advanceTax"][1]
                decision.update(
                    timing="workingExpiry", confirmedOn=20260608, rate="MON", withheld=0
                )
                decision.pop("withholdingProof")

            edit(p, "scope", move)
            edit(
                p,
                "events",
                lambda e: next(x for x in e["fxAdvances"] if x["id"] == "late").update(
                    date=20260607
                ),
            )
            data = company()
            data["advanceFiling"]["placements"].pop()
            r = calculate(data, folder=p, pin=inventory(p))
            self.assertEqual(
                [x["advance"] for x in r["advancePlan"]["entries"]], ["2023"]
            )
            self.assertEqual(r["initialForms"][1]["lines"]["200.00.001"][3], 13200)
            self.assertEqual(r["adjustments"], [])
