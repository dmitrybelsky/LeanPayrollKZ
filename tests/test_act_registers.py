"""Mixed acts and primary evidence through the local, pinned ZUP report."""

import json
import tempfile
import unittest
from copy import deepcopy
from pathlib import Path
from shutil import copytree
from test_p45_p57 import cli

EXAMPLE = Path(__file__).resolve().parents[1] / "examples" / "zup-unified"


def edit(root, name, change):
    p = root / (name + ".json")
    data = json.loads(p.read_text())
    change(data)
    p.write_text(json.dumps(data, ensure_ascii=False, indent=2) + "\n")


def split(root):
    for y in [2025, 2026]:

        def adjust(data):
            control = "unified" in data
            services = data.get("unified", data)["services"]
            a = next(x for x in services if x["contract"] == f"G{y}")
            b, c = deepcopy(a), deepcopy(a)
            if control:
                del b["opening"]
                b.update(document=f"B{y}")
                c.update(document=f"Z{y}")
            else:
                a["terms"]["fee"] = 6000000
                b["terms"]["fee"] = 4000000
                b["act"].update(document=f"B{y}", signedOn=y * 10000 + 612)
                c["act"].update(document=f"Z{y}", signedOn=y * 10000 + 615)
                c["terms"]["facts"]["signedOn"] = y * 10000 + 614
            c["contract"] = f"X{y}"
            services.extend([c, b])

        for src in ["scope", "flows"]:
            edit(root, src, adjust)

        def add_payment(data):
            a = next(x for x in data["payments"] if x["contract"] == f"G{y}")
            data["payments"].append(
                dict(a, contract=f"X{y}", id=f"Z{y}", operation=f"Z{y}")
            )

        edit(root, "events", add_payment)
        comp = root / "components.csv"
        line = f"KZ;D;P;G{y};{y}-06;"
        comp.write_text(
            comp.read_text().replace(
                line + f"ACT{y};1;service;100000",
                line
                + f"ACT{y};1;service;60000\n"
                + line
                + f"B{y};1;service;40000\n"
                + line.replace(f"G{y}", f"X{y}")
                + f"Z{y};1;service;100000",
            )
        )
        control = root / "control.csv"
        row = next(r for r in control.read_text().splitlines() if r.startswith(line))
        control.write_text(control.read_text() + row.replace(f"G{y}", f"X{y}") + "\n")


class Acts(unittest.TestCase):
    def setUp(self):
        tmp = tempfile.TemporaryDirectory()
        self.addCleanup(tmp.cleanup)
        self.root = Path(tmp.name)
        copytree(EXAMPLE, self.root, dirs_exist_ok=True)
        split(self.root)

    def check(self):
        cmd = ["app/zup_period.py", str(self.root)]
        pin = cli(cmd + ["--inventory"], {})["sha256"]
        return cli(cmd + ["--pin", pin, "--details"], {})

    def test_three_acts_two_contracts(self):
        r = self.check()
        self.assertEqual(r.get("status"), "matched", str(r)[:240])
        self.assertEqual(
            (r["compared"], r["componentsCompared"], r["totals"]["closing"]),
            (28, 18, 0),
        )
        for y in [2025, 2026]:
            g = next(x for x in r["rows"] if x["contract"] == f"G{y}")
            self.assertEqual(
                [(a["document"], a["net"], a["so"]) for a in g["acts"]],
                [(f"ACT{y}", 4509000, 270000), (f"B{y}", 3006000, 180000)],
            )

    def test_writ_and_hazard(self):
        add_orders(self.root)
        r = self.check()
        self.assertEqual(r.get("status"), "review", str(r)[:360])
        self.assertEqual(r["differences"], [])
        self.assertEqual(r["totals"]["closing"], 0)
        for year in [2025, 2026]:
            wages, g, x = [row for row in r["rows"] if row["period"] == f"{year}-06"]
            self.assertEqual([a["oppv"] for a in (wages, g, x)], [500000, 0, 0])
            self.assertEqual(
                [a["collected"] for a in (wages, g, x)], [2376000, 751500, 0]
            )
            self.assertEqual([a["collected"] for a in g["acts"]], [450900, 300600])
            self.assertEqual(x["acts"][0]["protected"], 7515000)
            self.assertEqual(
                [a["net"] for a in (wages, g, x)], [21384000, 6763500, 7515000]
            )


def add_orders(root):
    for y in (2025, 2026):
        ym = y * 100 + 6

        def profile(p):
            m = next(x for x in p[0]["ledger"]["months"] if x["month"] == ym)
            m.update(
                hazardous=10000000,
                evidence="HAZ",
                hazardBases=[dict(contract="C", amount=10000000, evidence=f"LIST{y}")],
                collection=dict(
                    evidence="DEC",
                    excluded=7515000,
                    protected=[
                        dict(
                            contract=f"X{y}",
                            document=f"Z{y}",
                            amount=7515000,
                            basis="BASIS",
                        )
                    ],
                    orders=[
                        dict(
                            id=f"WR{y}",
                            document=f"ORDER{y}",
                            kind="other",
                            bp=1000,
                            transferred=3127500,
                            transferRef=f"TR{y}",
                        )
                    ],
                ),
            )

        edit(root, "profiles", profile)

        def payments(data):
            for x in data["payments"]:
                if x["id"] == f"B{ym}":
                    x["amount"] -= 2376000
                if x["id"] == f"ACT{y}":
                    x["amount"] -= 751500

        edit(root, "events", payments)
        p = root / "control.csv"
        text = p.read_text()
        text = text.replace(
            f"C;{y}-06;300000;30000;6000;26400;237600;7500;0;9000;13500;15540;345540;0;264000;62400;45540;237600",
            f"C;{y}-06;300000;30000;6000;26400;213840;7500;5000;9000;13500;15540;350540;0;264000;86160;50540;213840",
        )
        text = text.replace(
            f"C;{y}-06;300000;30000;6000;26400;237600;10500;0;9000;13500;15840;348840;0;264000;62400;48840;237600",
            f"C;{y}-06;300000;30000;6000;26400;213840;10500;5000;9000;13500;15840;353840;0;264000;86160;53840;213840",
        )
        text = text.replace(
            f"G{y};{y}-06;100000;10000;2000;8350;75150;0;0;0;4500;0;100000;0;83500;24850;0;75150",
            f"G{y};{y}-06;100000;10000;2000;8350;67635;0;0;0;4500;0;100000;0;83500;32365;0;67635",
        )
        p.write_text(text)
        with (root / "components.csv").open("a") as out:
            out.write(
                f"KZ;D;P;C;{y}-06;WR{y};1;collection;23760\nKZ;D;P;G{y};{y}-06;WR{y};1;collection;7515\n"
            )


def evidence(root):
    # Separate manual export for the two reference years, never built from flows or the result.
    data = dict(
        organization="KZ",
        base="DEMO",
        release="synthetic",
        revision=1,
        snapshot="S1",
        movements=[],
    )

    def line(ym, source, day, **detail):
        data["movements"].append(
            dict(
                person="P",
                contract="C",
                month=ym,
                source=source,
                postedOn=day,
                document=f"{source}-{ym}-{day}",
                line=1,
                **detail,
            )
        )

    for y in (2025, 2026):
        months = (
            [202500 + i for i in range(1, 6)]
            if y == 2025
            else [202500 + i for i in range(6, 13)] + [202600 + i for i in range(1, 6)]
        )
        for ym in months:
            d = ym * 100 + 28
            special = ym == 202506
            line(
                ym,
                "ACCRUAL",
                d,
                gross=30000000,
                excluded=27600000 if special else 6000000,
            )
            line(
                ym,
                "ACCRUAL",
                y * 10000 + 701,
                gross=0,
                excluded=-600000 if special else -6000000,
            )
            line(
                ym,
                "TIME",
                d,
                worked=2 if special else 20,
                norm=2 if special else 20,
                unit="day",
            )
            line(ym, "TARIFF", d, salary=30000000)
    (root / "registers.json").write_text(json.dumps(data, indent=2) + "\n")
    edit(
        root,
        "scope",
        lambda x: x.update(
            averageRegisters=dict(
                accrual="ACCRUAL", time="TIME", tariff="TARIFF", bonus="BONUS", count=68
            )
        ),
    )


class Registers(unittest.TestCase):
    setUp = Acts.setUp
    check = Acts.check

    def test_independent_history_and_late_reversal(self):
        evidence(self.root)
        r = self.check()
        self.assertEqual(r.get("status"), "matched", str(r)[:190])
        status = r["averageCheck"]
        self.assertEqual(
            (status["movements"], status["months"], status["verified"]), (68, 34, True)
        )
        self.assertEqual(
            [
                (v["order"], v["version"], v["average"]["rate"])
                for v in status["versions"]
            ],
            [
                ("L2025", "v1", 1200000),
                ("L2025", "v2", 1500000),
                ("L2026", "v1", 1200000),
                ("L2026", "v2", 1500000),
            ],
        )
        edit(
            self.root,
            "registers",
            lambda r: r["movements"][1].update(excluded=-5999999),
        )
        bad = self.check()
        self.assertEqual(bad["status"], "different")
        self.assertFalse(bad["averageCheck"]["verified"])
        self.assertEqual(
            [
                (d["period"], d["version"], d["field"], d["delta"])
                for d in bad["differences"]
            ],
            [("2025-01", "v2", "history.excluded", 1)],
        )

    def test_cutoff_preserves_both_errors(self):
        evidence(self.root)
        edit(
            self.root,
            "registers",
            lambda data: data["movements"][1].update(postedOn=20250601),
        )
        r = self.check()
        self.assertEqual(
            [(a["version"], a["delta"]) for a in r["differences"]], [("v1", -6000000)]
        )
        edit(
            self.root, "registers", lambda data: data["movements"][2].update(worked=19)
        )
        self.assertEqual(
            [
                d["version"]
                for d in self.check()["differences"]
                if d["field"] == "history.worked"
            ],
            ["v1", "v2"],
        )

    def test_reused_primary_document(self):
        evidence(self.root)
        edit(
            self.root,
            "registers",
            lambda r: r["movements"].__setitem__(3, r["movements"][0]),
        )
        self.assertEqual(self.check()["error"], "duplicateMovement")

    def test_registers_required(self):
        evidence(self.root)
        (self.root / "registers.json").unlink()
        self.assertEqual(self.check()["error"], "missingRegisters")

    def test_missing_time_and_wrong_snapshot(self):
        evidence(self.root)
        edit(self.root, "registers", lambda r: r.update(snapshot="OTHER"))
        self.assertEqual(self.check()["error"], "registerScope")
        edit(self.root, "registers", lambda r: r.update(snapshot="S1"))
        edit(self.root, "registers", lambda r: r["movements"][2].update(unit="minute"))
        self.assertEqual(self.check()["error"], "historyUnit")
        edit(self.root, "registers", lambda r: r["movements"].pop(2))
        self.assertEqual(self.check()["error"], "registerInventory")

    def test_changed_register_identity_same_values(self):
        evidence(self.root)
        cmd = ["app/zup_period.py", str(self.root)]
        pin = cli(cmd + ["--inventory"], {})["sha256"]
        before = self.root / "prior"
        copytree(self.root, before, ignore=lambda *_: ["prior"])
        for key in ["scope", "registers", "flows"]:
            edit(self.root, key, lambda x: x.update(snapshot="S2", revision=2))
        edit(
            self.root,
            "registers",
            lambda r: r["movements"][0].update(document="FORGED"),
        )
        r = cli(
            cmd
            + [
                "--pin",
                cli(cmd + ["--inventory"], {})["sha256"],
                "--prior",
                str(before),
                "--prior-pin",
                pin,
            ],
            {},
        )
        self.assertEqual(r.get("error"), "changedMovement")


def details(root):
    edit(root, "scope", lambda x: x["unified"].update(actDetail=True))
    with (root / "components.csv").open("a") as out:
        for y in [2025, 2026]:
            for c, doc, values in [
                ("G", "ACT", [6000, 1200, 2700, 5010, 4509, 40581]),
                ("G", "B", [4000, 800, 1800, 3340, 3006, 27054]),
                ("X", "Z", [10000, 2000, 4500, 8350, 0, 75150]),
            ]:
                for field, value in zip(
                    ("opv", "vosms", "so", "ipn", "collected", "net"), values
                ):
                    out.write(f"KZ;D;P;{c}{y};{y}-06;{doc}{y};1;act.{field};{value}\n")


class Controls(unittest.TestCase):
    setUp = Acts.setUp
    check = Acts.check

    def test_concealed_tax_shift_between_acts(self):
        add_orders(self.root)
        details(self.root)
        r = self.check()
        self.assertEqual((r["status"], r["componentsCompared"]), ("review", 58))
        p = self.root / "components.csv"
        p.write_text(
            p.read_text()
            .replace("act.ipn;5010", "act.ipn;5010.01", 1)
            .replace("act.ipn;3340", "act.ipn;3339.99", 1)
        )
        r = self.check()
        self.assertEqual(r["status"], "different")
        self.assertEqual(
            [(x["document"], x["delta"]) for x in r["differences"]],
            [("ACT2025", 1), ("B2025", -1)],
        )

    def test_unknown_contract_for_protection(self):
        add_orders(self.root)
        edit(
            self.root,
            "profiles",
            lambda p: p[0]["ledger"]["months"][5]["collection"]["protected"][0].update(
                contract="OTHER"
            ),
        )
        self.assertEqual(self.check()["error"], "protectedSource")

    def test_hazard_only_employment(self):
        add_orders(self.root)
        edit(
            self.root,
            "profiles",
            lambda p: p[0]["ledger"]["months"][5]["hazardBases"][0].update(
                contract="G2025"
            ),
        )
        self.assertEqual(self.check()["error"], "hazardAllocationMismatch")

    def test_multiple_acts_must_be_compatible(self):
        edit(
            self.root,
            "flows",
            lambda f: f["services"][-1]["terms"].update(socialLimit="separate"),
        )
        self.assertEqual(self.check()["error"], "incompatibleActs")

    def test_review_every_act(self):
        edit(
            self.root,
            "flows",
            lambda f: f["services"][-1]["terms"]["facts"].update(wage=True),
        )
        self.assertEqual(self.check()["error"], "employmentRequired")

    def test_same_allocation_after_reorder(self):
        r = self.check()
        edit(self.root, "flows", lambda f: f["services"].reverse())
        self.assertEqual(
            [x["acts"] for x in r["rows"] if x.get("acts")],
            [x["acts"] for x in self.check()["rows"] if x.get("acts")],
        )


def table(root):
    import csv

    path = root / "registers.json"
    obj = json.loads(path.read_text())
    movements = obj.pop("movements")
    path.write_text(json.dumps(obj, indent=2) + "\n")
    with (root / "movements.csv").open("w", newline="") as stream:
        writer = csv.writer(stream, delimiter=";", lineterminator="\n")
        writer.writerow(
            [
                "Физлицо",
                "Договор",
                "Месяц",
                "Регистр",
                "Регистратор",
                "Строка",
                "Дата записи",
                "Начислено",
                "Исключено",
                "Отработано",
                "Норма",
                "Единица",
                "Оклад",
                "Премия JSON",
            ]
        )
        for m in movements:

            def cash(key):
                return str(m[key] // 100) if key in m else ""

            writer.writerow(
                [
                    m["person"],
                    m["contract"],
                    m["month"],
                    m["source"],
                    m["document"],
                    m["line"],
                    m["postedOn"],
                    cash("gross"),
                    cash("excluded"),
                    m.get("worked", ""),
                    m.get("norm", ""),
                    m.get("unit", ""),
                    cash("salary"),
                    "",
                ]
            )


class Tables(unittest.TestCase):
    setUp = Acts.setUp
    check = Acts.check

    def test_import_and_pin(self):
        evidence(self.root)
        table(self.root)
        cmd = ["app/zup_period.py", str(self.root)]
        inv = cli(cmd + ["--inventory"], {})
        self.assertIn("movements.csv", inv["files"])
        self.assertTrue(self.check()["averageCheck"]["verified"])
        p = self.root / "movements.csv"
        p.write_text(p.read_text().replace(";300000;60000;", ";300000,01;60000;", 1))
        self.assertEqual(
            cli(cmd + ["--pin", inv["sha256"]], {})["error"], "pinMismatch"
        )
        self.assertEqual([d["delta"] for d in self.check()["differences"]], [1, 1])

    def test_xlsx_formula(self):
        import csv

        try:
            from openpyxl import Workbook
        except ImportError:
            self.skipTest("openpyxl")
        evidence(self.root)
        table(self.root)
        p = self.root / "movements.csv"
        w = Workbook()
        for row in csv.reader(p.read_text().splitlines(), delimiter=";"):
            w.active.append(row)
        p.unlink()
        w.save(p.with_suffix(".xlsx"))
        self.assertTrue(self.check()["averageCheck"]["verified"])
        w.active["H2"] = "=1+1"
        w.save(p.with_suffix(".xlsx"))
        self.assertIn("invalidCell", self.check()["error"])


class Cash(unittest.TestCase):
    setUp = Acts.setUp
    check = Acts.check

    def test_partial_settlement_by_act_and_return(self):
        def move(data):
            a = next(x for x in data["payments"] if x["id"] == "ACT2026")
            a.update(amount=3000000, act="ACT2026")
            data["payments"].append(
                dict(
                    a,
                    id="REF",
                    operation="REF",
                    kind="return",
                    original="ACT2026",
                    amount=100000,
                    minute=715,
                )
            )

        edit(self.root, "events", move)
        r = self.check()
        g = next(x for x in r["rows"] if x["contract"] == "G2026")
        self.assertEqual(
            [(a["paid"], a["balance"]) for a in g["acts"]],
            [(2900000, 1609000), (0, 3006000)],
        )
        edit(self.root, "events", lambda e: e["payments"][-1].update(act="B2026"))
        self.assertEqual(self.check()["error"], "returnActMismatch")

    def test_partial_without_act_not_assumed(self):
        edit(
            self.root,
            "events",
            lambda e: next(x for x in e["payments"] if x["id"] == "ACT2026").update(
                amount=1
            ),
        )
        r = self.check()
        self.assertIn("unallocatedActPayment", [w["warning"] for w in r["warnings"]])

    def test_payment_before_last_act(self):
        edit(
            self.root,
            "events",
            lambda e: next(x for x in e["payments"] if x["id"] == "ACT2026").update(
                date=20260611
            ),
        )
        self.assertEqual(self.check()["error"], "receiptBeforeAct")

    def test_two_priorities_and_protected_wages(self):
        def orders(p):
            m = p[0]["ledger"]["months"][5]
            m.update(
                collection=dict(
                    excluded=23760000,
                    evidence="J",
                    protected=[dict(contract="C", amount=23760000, basis="P")],
                    orders=[
                        dict(
                            id="B",
                            kind="other",
                            document="J2",
                            amount=2000000,
                            transferred=2000000,
                            transferRef="R2",
                        ),
                        dict(
                            id="A",
                            kind="alimony",
                            children=1,
                            document="J1",
                            transferred=3757500,
                            transferRef="R1",
                        ),
                    ],
                )
            )

        edit(self.root, "profiles", orders)
        r = self.check()
        wage, g, x = [row for row in r["rows"] if row["period"] == "2025-06"]
        self.assertEqual(
            (wage["collected"], g["collected"], x["collected"]), (0, 2878750, 2878750)
        )
        self.assertEqual(g["orders"], {"A": 1878750, "B": 1000000})

    def test_one_tiyn_rounding_is_stable(self):
        def orders(p):
            p[0]["ledger"]["months"][5].update(
                collection=dict(
                    excluded=23760000,
                    evidence="J",
                    protected=[dict(contract="C", amount=23760000, basis="P")],
                    orders=[
                        dict(
                            id="B",
                            kind="other",
                            document="J2",
                            amount=1,
                            transferred=1,
                            transferRef="R2",
                        )
                    ],
                )
            )

        edit(self.root, "profiles", orders)
        g, x = [
            row
            for row in self.check()["rows"]
            if row["period"] == "2025-06" and row.get("acts")
        ]
        self.assertEqual((g["collected"], x["collected"]), (0, 1))

    def test_early_2025_multiple_contracts_review(self):
        def add_early(data):
            control = "unified" in data
            source = data.get("unified", data)["services"]
            for i in range(2):
                a = deepcopy(source[0])
                a.update(month=202502, contract=f"FEB{i}")
                if control:
                    a.update(document=f"EARLY{i}")
                else:
                    a["terms"]["facts"]["signedOn"] = 20250201
                    a["act"].update(document=f"EARLY{i}", signedOn=20250207 + i)
                source.append(a)

        for name in ["scope", "flows"]:
            edit(self.root, name, add_early)
        self.assertIn(
            "beforeClarification", [w["warning"] for w in self.check()["warnings"]]
        )

    def test_unapproved_field_on_secondary_act(self):
        edit(
            self.root,
            "flows",
            lambda f: f["services"][-1]["terms"].update(hazardous=5000),
        )
        self.assertEqual(self.check().get("error"), "serviceFields")

    def test_no_silent_downgrade(self):
        cmd = ["app/zup_period.py", str(self.root)]
        pin = cli(cmd + ["--inventory"], {})["sha256"]
        self.assertEqual(
            cli(cmd + ["--pin", pin, "--require-registers"], {}).get("error"),
            "missingRegisters",
        )


class PublishedExample(unittest.TestCase):
    def test_review_csv_and_archived_report(self):
        import subprocess
        import sys
        from hashlib import sha256

        folder = EXAMPLE.parent / "zup-registers"
        controls = EXAMPLE.parent / "zup-check"
        inv = json.loads((controls / "registers-inventory.json").read_text())
        cmd = [
            "app/zup_period.py",
            str(folder),
            "--pin",
            inv["sha256"],
            "--require-registers",
        ]
        expected = controls / "registers-expected.json"
        result = cli(
            cmd
            + [
                "--verify-report",
                str(expected),
                sha256(expected.read_bytes()).hexdigest(),
            ],
            {},
        )
        self.assertTrue(result["restored"])
        self.assertEqual(result["differences"], [])
        self.assertEqual(result["totals"]["paid"], 594045000)
        run = subprocess.run(
            [sys.executable, *cmd, "--csv"],
            cwd=EXAMPLE.parents[1],
            capture_output=True,
            text=True,
        )
        self.assertEqual(run.returncode, 1)
        self.assertIn("Движения регистров;68", run.stdout)
        self.assertEqual(run.stdout.count("transferEvidenceReview"), 2)
