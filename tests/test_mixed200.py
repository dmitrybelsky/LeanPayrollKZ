"""Public controls over original SONO r142 and ISNA returns."""

import json
import os
import unittest
from pathlib import Path
from xml.etree import ElementTree as ET
from tempfile import TemporaryDirectory
from test_advance_org import EX, ARGS, ROOT
from test_sono import run

PACKAGE = os.environ.get("SONO_200_PACKAGE")


@unittest.skipUnless(PACKAGE, "local r142")
class Mixed(unittest.TestCase):
    def test_reconcile_all_eight_without_modifying_package(self):
        p = run(
            (EX / "sono-input.json").read_bytes(),
            "--payroll",
            EX / "company.json",
            *ARGS,
            "--package",
            PACKAGE,
            "--typenp-u",
        )
        r = json.loads(p.stdout)
        self.assertEqual(p.returncode, 1)
        self.assertEqual(len(r["errors"]), 8)
        self.assertIn("scopeControl", r, str(r)[:80])
        c = r["scopeControl"]
        self.assertEqual(c["status"], "balanced")
        self.assertEqual(c["unexplained"], [])
        self.assertEqual(
            {
                a["id"]: (a["reported"], a["annex02"], a["outside02"])
                for a in c["checks"]
            },
            {
                128: (202000, 52000, 150000),
                168: (15000, 0, 15000),
                219: (18000, 0, 18000),
                244: (46620, 0, 46620),
                336: (23600, 10400, 13200),
                553: (952000, 52000, 900000),
                607: (40500, 0, 40500),
                652: (27000, 0, 27000),
            },
        )
        self.assertEqual(
            sorted(c["explained"]), [128, 168, 219, 244, 336, 553, 607, 652]
        )
        self.assertFalse(r["filingVerified"])

    def test_full_period_money_and_raw_package_separate(self):
        r = check(FILES)
        self.assertEqual(r.get("status"), "balanced", str(r)[:200])
        self.assertEqual(
            [x["quarter"] for x in r["quarters"]],
            [f"{y}-Q{q}" for y in (2025, 2026) for q in range(1, 5)],
        )
        self.assertEqual(r["unexplained"], 0)
        self.assertEqual(r["packageErrors"], 24)
        self.assertEqual(r["explained"], 24)
        self.assertEqual(r["compared"], 524)
        self.assertFalse(r["filingVerified"])
        self.assertFalse(r["packagePassed"])
        for qr in r["quarters"]:
            self.assertEqual(
                qr["cells"]["missing"]
                + qr["cells"]["unsupported"]
                + qr["cells"]["differences"],
                [],
            )
            self.assertEqual(qr["control"]["status"], "balanced")
        self.assertEqual(len(r["quarters"][3]["control"]["sources"]), 3)
        self.assertEqual(r["quarters"][5]["control"]["checks"][4]["reported"], 13200)


FILES = sorted((ROOT / "examples/mixed-200").glob("202?-Q*.*"))


def check(files, company=EX / "company.json", extra=(), period=ARGS):
    import sys
    import subprocess

    p = subprocess.run(
        [
            sys.executable,
            ROOT / "app/mixed200.py",
            "--payroll",
            company,
            *period,
            "--package",
            PACKAGE,
            "--typenp-u",
            *extra,
            *files,
        ],
        capture_output=True,
        text=True,
        timeout=40,
    )
    if not p.stdout:
        return {"error": p.stderr[:220]}
    return json.loads(p.stdout)


def changed(quarter, edit, *, payroll=EX / "company.json"):
    with TemporaryDirectory() as td:
        paths = FILES.copy()
        old = next(p for p in paths if p.stem == quarter)
        path = Path(td) / old.name
        if old.suffix == ".xml":
            src = ET.fromstring(old.read_bytes())
            edit(src)
            path.write_bytes(ET.tostring(src))
        else:
            src = json.loads(old.read_bytes())
            edit(src["fnoContent"])
            path.write_text(json.dumps(src))
        paths[paths.index(old)] = path
        return check(paths, payroll)


@unittest.skipUnless(PACKAGE, "local r142")
class Incorrect(unittest.TestCase):
    def test_nonresident_status_cannot_be_relabelled_as_resident(self):
        def flip(root):
            root.find(".//field_200_02_E").text = "1"

        r = changed("2025-Q2", flip)
        self.assertNotEqual(r.get("status"), "balanced")
        self.assertIn(
            "advanceStatus",
            str(r.get("quarters", [{}, {}])[1].get("control", {}).get("issues", [])),
        )

    def test_same_residual_cannot_conceal_one_tenge_in_both_sources(self):
        def edit(root):
            for name in ("00_001_3", "00_001_4", "02_AC", "02_AC_SUM"):
                node = root.find(".//field_200_" + name)
                node.text = str(int(node.text) + 1)

        r = changed("2025-Q2", edit)
        self.assertEqual(r["status"], "different")
        c = r["quarters"][1]["control"]
        line = next(x for x in c["checks"] if x["id"] == 336)
        self.assertEqual(line["residual"], 0)
        self.assertFalse(line["balanced"])
        self.assertNotIn(336, c["explained"])

    def test_shift_between_months_with_equal_total(self):
        def edit(c):
            c["calculatedIndicators"]["_001"].update(II=13200, III=0)

        r = changed("2026-Q2", edit)
        self.assertEqual(r["status"], "different")
        self.assertEqual(
            [x["slot"] for x in r["quarters"][5]["cells"]["differences"]], ["II", "III"]
        )

    def test_annual_detail_must_include_first_nine_months(self):
        def edit(c):
            c["application_05"][0]["H"] = 900000

        r = changed("2026-Q4", edit)
        self.assertEqual(r["status"], "different")
        self.assertEqual(
            r["quarters"][7]["cells"]["differences"][0]["expected"], 3600000
        )

    def test_no_missing_or_duplicate_quarters(self):
        self.assertEqual(check(FILES[:-1])["error"], "incompleteTwoYears")
        self.assertEqual(check(FILES + [FILES[0]])["error"], "duplicateQuarter")

    def test_no_zero_substitution_for_missing_isna(self):
        def edit(c):
            del c["application_02"][0]["X"]

        r = changed("2026-Q2", edit)
        self.assertEqual(r["status"], "review")
        self.assertEqual(r["quarters"][5]["cells"]["missing"][0]["slot"], "X")

    def test_missing_allocation_is_not_evidence_of_zero(self):
        with TemporaryDirectory() as td:
            p = Path(td) / "company.json"
            company = json.loads((EX / "company.json").read_bytes())
            for key in ("ipn", "opv", "paidIncome"):
                del company["events"][1][key]
            p.write_text(json.dumps(company))
            r = check(FILES, p)
            self.assertNotEqual(r.get("status"), "balanced")
            self.assertIn("missingAllocation", r["quarters"][5]["control"]["issues"])

    def test_matching_history_is_required_when_supplied(self):
        from hashlib import sha256

        history = EX / "history.csv"
        args = ("--history", history, sha256(history.read_bytes()).hexdigest())
        r = check(FILES, extra=args)
        self.assertEqual(r.get("history", {}).get("controls"), 450, str(r)[:178])
        self.assertEqual(r["history"]["changes"], 14)
        self.assertEqual(r["history"]["differences"], [])
        self.assertEqual(
            check(FILES, extra=("--history", history, "0" * 64))["error"],
            "changedFnoControl",
        )
        with TemporaryDirectory() as td:
            bad = Path(td) / "history.csv"
            bad.write_text(history.read_text().replace(";23600\n", ";23601\n"))
            r = check(
                FILES, extra=("--history", bad, sha256(bad.read_bytes()).hexdigest())
            )
            self.assertEqual(r["status"], "different")
            self.assertEqual(len(r["history"]["differences"]), 2)

    def test_nonzero_2026_income_when_tax_retained(self):
        from shutil import copytree
        from test_advance_org import inventory
        from test_zup_v4 import edit

        with TemporaryDirectory() as td:
            p = Path(td)
            folder = p / "period"
            copytree(EX / "period", folder)
            edit(
                folder,
                "scope",
                lambda s: s["unified"]["advanceCorrections"][0].update(action="retain"),
            )
            old = next(f for f in FILES if f.stem == "2026-Q2")
            d = json.loads(old.read_bytes())
            c = d["fnoContent"]
            c["calculatedIndicators"]["_001"].update(III=19440, total=19440)
            c["application_02"][0].update(O=31200, V=6240, X=31200, Y=6240)
            for k, last, total in [
                ("_001", 331200, 931200),
                ("_003", 32640, 85440),
                ("_007", 181200, 181200),
                ("_008", 295200, 823200),
            ]:
                c["application_01"][k].update(III=last, total=total)
            path = p / old.name
            path.write_text(json.dumps(d))
            r = check(
                [path if f == old else f for f in FILES],
                period=("--advance-period", folder, inventory(folder)),
            )
            self.assertEqual(r["status"], "balanced")
            self.assertEqual(r["quarters"][5]["control"]["checks"][4]["annex02"], 6240)

    def test_annual_social_tax_detail(self):
        def edit(root):
            for field in ("X", "X_SUM"):
                root.find(".//field_200_05_" + field).text = "792000"

        r = changed("2025-Q4", edit)
        self.assertEqual(r["status"], "different")
        self.assertEqual(
            r["quarters"][3]["cells"]["differences"][0]["expected"], 3168000
        )


class WorkedExample(unittest.TestCase):
    def test_eight_native_files_against_monthly_salary_case(self):
        # Separate arithmetic check; no production code or generated control CSV.
        # 300,000 salary, OPV 30,000, VOSMS 6,000, IPN 26,400.
        # One half salary paid each June. The 2026 advance has been fully reversed.
        seen = 0
        debt = tax_due = 0
        for path in FILES:
            old = path.suffix == ".xml"
            q = int(path.stem[-1])
            june = q == 2
            nr = 52000 if old and june else 0
            ipn = 10400 if old and june else 0
            prior_tax = tax_due
            debt += 3 * 237600 - (118800 if june else 0)
            tax_due += 3 * 26400 - (13200 if june else 0)
            main = {
                "001": [0, 0, (13200 if june else 0) + ipn],
                "002": [0, 0, 15000 if june else 0],
                "003": [0] * 3,
                "005": [15540 if old else 15840] * 3,
                "008": [13500] * 3,
                "010": [9000] * 3,
                "011": [6000] * 3,
                "013": [7500 if old else 10500] * 3,
            }
            app = {
                "001": [300000, 300000, 300000 + nr],
                "003": [26400, 26400, 26400 + ipn],
                "004": debt,
                "005": prior_tax,
                "006": tax_due,
                "007": [0, 0, (150000 if june else 0) + nr],
                "008": [264000, 264000, 264000 + nr],
            }
            if old:
                root = ET.fromstring(path.read_bytes())
                app.update({"009": [300000] * 3, "011": [300000] * 3})
                if q == 4:
                    app.update(
                        {
                            "010": [0] * 3,
                            "016": [264000] * 3,
                            "017": [300000] * 3,
                            "019": [300000] * 3,
                            "020": [300000] * 3,
                        }
                    )
            else:
                c = json.loads(path.read_bytes())["fnoContent"]
            for code, lines in (("00", main), ("01", app)):
                for line, values in lines.items():
                    monthly = isinstance(values, list)
                    amounts = values + [sum(values)] if monthly else [values]
                    for i, n in enumerate(amounts):
                        if old:
                            key = f"field_200_{code}_{line}" + (
                                f"_{i + 1}" if monthly else ""
                            )
                            value = int(root.findtext(".//" + key))
                        else:
                            value = c[
                                "calculatedIndicators"
                                if code == "00"
                                else "application_01"
                            ]["_" + line]
                            if monthly:
                                value = value[("I", "II", "III", "total")[i]]
                        self.assertEqual(value, n, (path.stem, code, line, i))
                        seen += 1
            for k, v in (
                dict(A=900000, B=0, C=0, D=0, E=0) if old else dict(E=0)
            ).items():
                self.assertEqual(
                    int(root.findtext(".//field_200_01_001_" + k))
                    if old
                    else c["application_01"]["_001"][k],
                    v,
                )
                seen += 1
            if q == 2:
                key = "02"
                person = (
                    dict(O=20, P=52000, Z=10400, AB=52000, AC=10400, AM=0)
                    if old
                    else dict(N=20, O=0, V=0, X=0, Y=0)
                )
            elif q == 4:
                key = "05"
                person = dict(H=3600000, K=360000, L=72000)
                if old:
                    person.update(
                        Q=316800,
                        R=2732400,
                        S=150000,
                        T=13200,
                        U=15000,
                        V=72000,
                        X=3168000,
                        Y=348480,
                        Z=162000,
                        AA=186480,
                        AB=0,
                        AC=108000,
                        AD=90000,
                    )
                else:
                    person.update(
                        O=316800,
                        P=2732400,
                        Q=150000,
                        R=13200,
                        S=15000,
                        W=162000,
                        X=190080,
                        Y=0,
                        Z=108000,
                        AA=126000,
                    )
            else:
                continue
            for k, v in person.items():
                self.assertEqual(
                    int(root.findtext(f".//field_200_{key}_{k}"))
                    if old
                    else c["application_" + key][0][k],
                    v,
                )
                seen += 1
        self.assertEqual(seen, 524)


@unittest.skipUnless(PACKAGE, "local r142")
class Precision(unittest.TestCase):
    def test_monthly_rounding_is_shown_separately(self):
        with TemporaryDirectory() as td:
            p = Path(td) / "company.json"
            data = json.loads((EX / "company.json").read_bytes())
            for m in data["register"]["employees"][0]["ledger"]["months"]:
                if m["month"] in (202504, 202505):
                    m["gross"] += 49
            p.write_text(json.dumps(data))
            r = json.loads(
                run(
                    (EX / "sono-input.json").read_bytes(),
                    "--payroll",
                    p,
                    *ARGS,
                    "--package",
                    PACKAGE,
                    "--typenp-u",
                ).stdout
            )
            line = next(x for x in r["scopeControl"]["checks"] if x["id"] == 553)
            self.assertEqual(line["monthsTiyn"], [30000049, 30000049, 35200000])
            self.assertEqual(
                [
                    line[k]
                    for k in (
                        "outside02",
                        "annex02",
                        "rounding",
                        "reported",
                        "residual",
                    )
                ],
                [900001, 52000, -1, 952000, 0],
            )

    def test_unresolved_taxpayer_directory_retains_review(self):
        p = run(
            (EX / "sono-input.json").read_bytes(),
            "--payroll",
            EX / "company.json",
            *ARGS,
            "--package",
            PACKAGE,
        )
        r = json.loads(p.stdout)
        self.assertEqual(r["scopeControl"]["status"], "review")
        self.assertIn("unresolvedRules", r["scopeControl"]["issues"])
        self.assertTrue(r["template"]["unresolved"])
