"""Public CLI examples. Cash amounts in JSON are tiyn."""

import csv
import json
import tempfile
import unittest
from pathlib import Path
from shutil import copytree
from test_p45_p57 import cli
from test_act_registers import edit

SAMPLE = Path(__file__).resolve().parents[1] / "examples" / "zup-registers"


def write(path, data):
    path.write_text(json.dumps(data, ensure_ascii=False, indent=2) + "\n")


def bank(root):
    expected = []
    rows = []
    for y in [2025, 2026]:
        common = dict(
            person="P",
            month=y * 100 + 6,
            order=f"WR{y}",
            document=f"ORDER{y}",
            transferRef=f"TR{y}",
            recipient=f"R{y}",
            account=f"ACC{y}",
            currency="KZT",
        )
        expected.append(dict(common, issuedOn=y * 10000 + 628, minute=660))
        for i, n in enumerate([2000000, 1127500]):
            rows.append(
                dict(
                    common,
                    id=f"BANK-{y}-{i}",
                    date=y * 10000 + 628,
                    minute=700 + i,
                    amount=n,
                    status="executed",
                )
            )
    edit(root, "scope", lambda s: s.update(writBank=expected))
    write(
        root / "bank.json",
        dict(
            organization="KZ",
            base="DEMO",
            snapshot="S1",
            release="synthetic",
            revision=1,
            statement="ST-1",
            rows=rows,
        ),
    )


class Period(unittest.TestCase):
    def setUp(self):
        temp = tempfile.TemporaryDirectory()
        self.addCleanup(temp.cleanup)
        self.root = Path(temp.name)
        copytree(SAMPLE, self.root, dirs_exist_ok=True)

    def run_cli(self, *args):
        return cli(["app/zup_period.py", str(self.root), *args], {})

    def check(self, *args):
        return self.run_cli(
            "--pin", self.run_cli("--inventory")["sha256"], "--details", *args
        )


class Bank(Period):
    def test_two_split_transfers_per_writ(self):
        self.assertEqual(self.check()["status"], "review")
        bank(self.root)
        result = self.check()
        self.assertEqual(result.get("status"), "matched", str(result)[:180])
        self.assertEqual(result["warnings"], [])
        self.assertEqual(
            (
                result["bankCheck"]["verified"],
                result["bankCheck"]["executed"],
                result["bankCheck"]["confirmed"],
            ),
            (True, 4, 6255000),
        )
        self.assertEqual(result["totals"]["paid"], 594045000)

    def test_wrong_recipient_and_extra_pending(self):
        bank(self.root)
        edit(self.root, "bank", lambda b: b["rows"][0].update(recipient="Other"))
        r = self.check()
        self.assertEqual(r["status"], "different")
        self.assertIn(
            "wrongBeneficiaryOrWrit", [x["code"] for x in r["bankCheck"]["issues"]]
        )
        edit(self.root, "bank", lambda b: b["rows"][0].update(recipient="R2025"))
        edit(
            self.root,
            "bank",
            lambda b: b["rows"].append(
                dict(b["rows"][0], id="pending", status="pending")
            ),
        )
        self.assertEqual(self.check()["status"], "review")

    def test_incomplete_and_duplicate(self):
        bank(self.root)
        edit(self.root, "bank", lambda b: b["rows"][1].update(amount=1127499))
        r = self.check()
        self.assertEqual(r["status"], "different")
        self.assertEqual(r["bankCheck"]["transfers"][0]["delta"], -1)
        self.assertEqual([x["period"] for x in r["warnings"]], ["2025-06"])
        edit(self.root, "bank", lambda b: b["rows"].append(b["rows"][1]))
        self.assertEqual(self.check()["error"], "duplicateBankOperation")

    def test_return_after_month_and_reissue(self):
        bank(self.root)

        def refund(b):
            a = b["rows"][1]
            b["rows"].insert(
                0,
                dict(
                    a,
                    id="R",
                    status="returned",
                    amount=100000,
                    original=a["id"],
                    date=20250701,
                ),
            )

        edit(self.root, "bank", refund)
        r = self.check()
        self.assertEqual(
            (r["status"], r["bankCheck"]["confirmed"]), ("different", 6155000)
        )
        edit(
            self.root,
            "bank",
            lambda b: b["rows"].append(
                dict(b["rows"][1], id="RE", date=20250702, amount=100000)
            ),
        )
        self.assertEqual(self.check()["status"], "matched")
        edit(self.root, "bank", lambda b: b["rows"][0].update(amount=1200000))
        self.assertEqual(self.check()["error"], "bankReturn")

    def test_bank_pin_and_missing_data(self):
        bank(self.root)
        inv = self.run_cli("--inventory")
        self.assertEqual(inv["format"], "ZUP-period-v4")
        (self.root / "bank.json").unlink()
        self.assertEqual(self.run_cli("--pin", inv["sha256"])["error"], "pinMismatch")
        self.assertEqual(self.check()["error"], "missingBank")


def timed(root):
    edit(root, "scope", lambda s: s["averageRegisters"].update(intraday=True))

    def versions(f):
        for leave in f["leaves"]:
            a, b = leave["versions"]
            a.update(minute=660, sequence=1)
            b.update(date=a["date"], minute=660, sequence=50)

    edit(root, "flows", versions)
    f = root / "movements.csv"
    data = list(csv.reader(f.read_text().splitlines(), delimiter=";"))
    data[0].extend(["Минута", "Порядок"])
    for i, r in enumerate(data[1:], 2):
        late = r[6].endswith("0701")
        if late:
            r[6] = r[6][:4] + "0601"
        r.extend([660 if late else 600, i // 2 + 1 if late else i])
    with f.open("w", newline="") as out:
        csv.writer(out, delimiter=";", lineterminator="\n").writerows(data)


class Intraday(Period):
    def test_versions_in_one_minute(self):
        timed(self.root)
        r = self.check()
        self.assertIn("averageCheck", r, str(r)[:150])
        self.assertTrue(r["averageCheck"]["verified"])
        self.assertEqual(
            [
                (v["minute"], v["sequence"], v["average"]["rate"])
                for v in r["averageCheck"]["versions"]
            ],
            [(660, 1, 1200000), (660, 50, 1500000)] * 2,
        )


def heterogeneous(root):
    from test_extended import international, agreement
    from test_taxes import ledger
    from test_open_2026 import facts

    for y in (2025, 2026):
        person = f"N{y}"
        m = y * 100 + 6
        d = m * 100
        owner = dict(person=person, month=m, contract=f"H{y}")
        profile = dict(
            month=m,
            regime="contract",
            status="ordinary",
            basic=False,
            employmentChange=False,
            crossBorder=international(),
        )
        edit(
            root,
            "profiles",
            lambda p: p.append(dict(person=person, ledger=ledger(profile))),
        )
        cert = agreement(
            "UZ",
            end=d + 30,
            validFrom=y * 10000 + 101,
            validThrough=y * 10000 + 1231,
            received=d + 10,
            paidOn=d + 28,
            workDay=d + 11,
            stays=[[d + 1, d + 30]],
        )
        for code, fee, tax in [
            ("E", 100000, 0),
            ("F", 60000, 12000),
            ("U", 40000, 8000),
        ]:
            doc = f"{code}{y}"
            a = dict(owner, document=doc, department="D")
            if code == "E":
                a["opening"] = 0
            edit(root, "scope", lambda s: s["unified"]["services"].append(a))
            terms = dict(
                fee=fee * 100, review="qualified", independent=True, facts=facts(d + 1)
            )
            if code != "U":
                terms["treaty"] = dict(cert, fixedBase=code == "F")
            edit(
                root,
                "flows",
                lambda f: f["services"].append(
                    dict(owner, act=dict(document=doc, signedOn=d + 12), terms=terms)
                ),
            )
            with (root / "components.csv").open("a") as f:
                for kind, n in [
                    ("service", fee),
                    ("act.opv", 0),
                    ("act.vosms", 0),
                    ("act.so", 0),
                    ("act.ipn", tax),
                    ("act.collected", 0),
                    ("act.net", fee - tax),
                ]:
                    print(f"KZ;D;{person};H{y};{y}-06;{doc};1;{kind};{n}", file=f)
        edit(
            root,
            "events",
            lambda f: f["payments"].append(
                dict(
                    owner,
                    id=f"PAY{y}",
                    operation=f"PAY{y}",
                    date=d + 28,
                    minute=660,
                    kind="credit",
                    amount=18000000,
                )
            ),
        )
        with (root / "control.csv").open("a") as f:
            print(
                f"KZ;D;{person};H{y};{y}-06;200000;0;0;20000;180000;0;0;0;0;0;200000;0;100000;20000;0;180000;0;0;0",
                file=f,
            )


class Mixed(Period):
    def test_act_exemption_and_fixed_base(self):
        bank(self.root)
        timed(self.root)
        heterogeneous(self.root)
        r = self.check()
        self.assertEqual(r.get("status"), "matched", str(r)[:200])
        for y in (2025, 2026):
            a = next(x for x in r["rows"] if x["contract"] == f"H{y}")["acts"]
            self.assertEqual(
                [(x["taxable"], x["ipn"], x["net"]) for x in a],
                [
                    (0, 0, 10000000),
                    (6000000, 1200000, 4800000),
                    (4000000, 800000, 3200000),
                ],
            )
            self.assertTrue(a[0]["treaty"]["exempt"])
            self.assertFalse(a[1]["treaty"]["exempt"])


def movement(root, change):
    p = root / "movements.csv"
    data = list(csv.reader(p.read_text().splitlines(), delimiter=";"))
    change(data)
    with p.open("w", newline="") as f:
        csv.writer(f, delimiter=";", lineterminator="\n").writerows(data)


class Cutoffs(Period):
    def test_late_same_minute(self):
        timed(self.root)
        movement(self.root, lambda data: data[2].__setitem__(-1, "50"))
        self.assertTrue(self.check()["averageCheck"]["verified"])
        movement(self.root, lambda data: data[2].__setitem__(-1, "51"))
        r = self.check()
        self.assertEqual(r.get("status"), "different", str(r)[:100])
        self.assertEqual(r["averageCheck"]["deferred"], 1)
        self.assertEqual(
            [(x["version"], x["field"]) for x in r["differences"]],
            [("v2", "history.excluded")],
        )

    def test_ambiguous_stamp(self):
        timed(self.root)
        movement(self.root, lambda data: data[2].__setitem__(-1, data[6][-1]))
        self.assertEqual(self.check().get("error"), "ambiguousMovementTime")

    def test_unordered_versions(self):
        timed(self.root)
        edit(
            self.root,
            "flows",
            lambda f: f["leaves"][0]["versions"][1].update(sequence=1),
        )
        self.assertIn("brokenRevision", self.check()["error"])

    def test_invalid_clock(self):
        timed(self.root)
        movement(self.root, lambda data: data[2].__setitem__(-2, "1440"))
        self.assertEqual(self.check().get("error"), "invalidTimestamp")

    def test_missing_time(self):
        timed(self.root)
        movement(self.root, lambda data: data[2].__setitem__(-1, ""))
        self.assertEqual(self.check().get("error"), "incompleteTimestamp")


class Statement(Period):
    def test_wrong_account_even_if_fully_paid(self):
        bank(self.root)
        edit(
            self.root,
            "bank",
            lambda b: b["rows"].append(dict(b["rows"][0], id="WRONG", account="BAD")),
        )
        r = self.check()
        self.assertFalse(r["bankCheck"]["transfers"][0]["matched"])
        self.assertEqual([w["period"] for w in r["warnings"]], ["2025-06"])

    def test_prior_bank(self):
        bank(self.root)
        pin = self.run_cli("--inventory")["sha256"]
        before = self.root / "prior"
        copytree(self.root, before, ignore=lambda *_: ["prior"])
        for key in ("scope", "registers", "flows", "bank"):
            edit(self.root, key, lambda x: x.update(snapshot="S2", revision=2))
        args = ("--prior", str(before), "--prior-pin", pin)
        edit(self.root, "bank", lambda b: b["rows"].reverse())
        self.assertEqual(self.check(*args).get("status"), "matched")
        edit(self.root, "bank", lambda b: b["rows"][0].update(minute=801))
        self.assertEqual(self.check(*args).get("error"), "changedBankOperation")


def decision(root, y):
    def change(f):
        a = next(a for a in f["services"] if a["month"] == y * 100 + 6)
        a["terms"].update(
            socialLimit="separate" if y == 2025 else "shared",
            socialRounding=dict(method="sources", evidence="R-1"),
        )

    edit(root, "flows", change)

    def resolve(s):
        s["unified"].setdefault("serviceDecisions", []).append(
            dict(
                person="P",
                month=y * 100 + 6,
                date=y * 10000 + 620,
                document=f"DEC-{y}",
                approvedBy="TEST",
                socialLimit="shared",
                socialRounding=dict(method="combined", evidence="R-2"),
            )
        )

    edit(root, "scope", resolve)


def receipts(root):
    b = json.loads((root / "bank.json").read_text())
    with (root / "receipts.csv").open("w", newline="") as f:
        out = csv.writer(f, delimiter=";", lineterminator="\n")
        out.writerow(
            "Операция;Перевод;Физлицо;Месяц;Взыскание;Документ;Получатель;Счет;Валюта;Дата;Минута;Статус;Сумма;Исходная операция".split(
                ";"
            )
        )
        for r in b.pop("rows"):
            out.writerow(
                [
                    r[k]
                    for k in "id transferRef person month order document recipient account currency date minute status".split()
                ]
                + [
                    f"{r['amount'] // 100}.{r['amount'] % 100:02}",
                    r.get("original", ""),
                ]
            )
    write(root / "bank.json", b)


class Methods(Period):
    def test_conflict_with_monthly_decision(self):
        bank(self.root)
        for y in (2025, 2026):
            decision(self.root, y)
        r = self.check()
        self.assertEqual(r.get("status"), "matched", str(r)[:120])
        for x in r["rows"]:
            for a in x.get("acts", []):
                self.assertEqual(a["decision"]["document"], "DEC-" + x["period"][:4])

    def test_unapproved_separate(self):
        decision(self.root, 2026)
        edit(
            self.root,
            "scope",
            lambda s: s["unified"]["serviceDecisions"][0].update(
                socialLimit="separate"
            ),
        )
        self.assertIn("sharedLimitRequired", self.check()["error"])

    def test_csv_statement(self):
        bank(self.root)
        receipts(self.root)
        r = self.check("--require-bank")
        self.assertEqual(r.get("status"), "matched", str(r)[:120])
        import subprocess
        import sys

        report = subprocess.check_output(
            [
                sys.executable,
                "app/zup_period.py",
                str(self.root),
                "--pin",
                r["sha256"],
                "--csv",
            ],
            cwd=SAMPLE.parents[1],
            text=True,
        )
        self.assertIn("TR2025;WR2025", report)

    def test_paid_on_another_day(self):
        heterogeneous(self.root)
        edit(self.root, "events", lambda e: e["payments"][-1].update(date=20260629))
        self.assertEqual(self.check()["error"], "actPaymentDate")

    def test_late_certificate(self):
        heterogeneous(self.root)
        edit(
            self.root,
            "flows",
            lambda f: f["services"][-3]["terms"]["treaty"].update(received=20260702),
        )
        self.assertIn(
            "lateCertificateReview", [w["warning"] for w in self.check()["warnings"]]
        )

    def test_shuffle(self):
        heterogeneous(self.root)
        a = self.check()
        edit(self.root, "flows", lambda f: f["services"].reverse())
        self.assertEqual(a["rows"], self.check()["rows"])


def employment(root, y):
    person = f"N{y}"
    ym = y * 100 + 6

    def add(s):
        history = [
            dict(month=(y - 1 + i // 12) * 100 + 1 + i % 12, gross=30000000)
            for i in range(5, 17)
        ]
        s["assignments"].append(
            dict(
                person=person,
                department="D",
                contract="EMP",
                order=f"EMP-{y}",
                source=f"R-{y}",
                position="CLERK",
                first=ym,
                last=ym,
                opening=0,
                history=history,
            )
        )

    edit(root, "scope", add)
    edit(
        root,
        "profiles",
        lambda p: next(x for x in p if x["person"] == person)["ledger"]["months"][
            0
        ].update(regime="company"),
    )
    edit(
        root,
        "events",
        lambda e: e["payments"].append(
            dict(
                person=person,
                month=ym,
                contract="EMP",
                id=f"WAGE-{y}",
                operation=f"WAGE-{y}",
                date=ym * 100 + 28,
                minute=780,
                kind="credit",
                amount=27000000,
            )
        ),
    )
    sn = 33000 if y == 2025 else 18000
    for name, tail in [
        ("schedule", f"300000;9600;EMP-{y}"),
        ("t13", f"9600;EMP-T-{y}"),
        (
            "control",
            f"300000;0;0;30000;270000;0;0;0;0;{sn};{300000 + sn};0;300000;30000;{sn};270000;0;9600;9600",
        ),
    ]:
        with (root / (name + ".csv")).open("a") as f:
            print(f"KZ;D;{person};EMP;{y}-06;" + tail, file=f)


class Combined(Period):
    def test_mixed_employment_and_services(self):
        bank(self.root)
        heterogeneous(self.root)
        for y in [2025, 2026]:
            employment(self.root, y)
        r = self.check()
        self.assertEqual(r.get("status"), "matched", str(r.get("differences", r))[:240])
        for row in r["rows"]:
            if row["contract"] == "EMP":
                self.assertEqual(row["matrix"]["totals"]["ipn"], 40000000)
                self.assertEqual(row["ipn"], 3000000)

    def test_bank_audit_trail_and_balance(self):
        bank(self.root)
        edit(
            self.root,
            "bank",
            lambda b: b["rows"].append(
                dict(
                    b["rows"][0],
                    status="returned",
                    id="RT",
                    original=b["rows"][0]["id"],
                    amount=52500,
                    date=20250701,
                )
            ),
        )
        t = self.check()["bankCheck"]["transfers"][0]
        self.assertEqual(t["outstanding"], 52500)
        self.assertEqual(
            [x["id"] for x in t["operations"]], ["BANK-2025-0", "BANK-2025-1", "RT"]
        )
        self.assertEqual(t["operations"][-1]["original"], "BANK-2025-0")

    def test_mixed_history(self):
        heterogeneous(self.root)
        edit(
            self.root,
            "flows",
            lambda f: f["services"][-2]["terms"]["treaty"].update(
                stays=[[20260602, 20260630]]
            ),
        )
        self.assertIn("inconsistentTreatyHistory", self.check()["error"])

    def test_bank_future(self):
        bank(self.root)
        edit(self.root, "bank", lambda b: b["rows"][3].update(date=20270101))
        self.assertEqual(self.check()["error"], "bankDate")

    def test_bank_before_instruction(self):
        bank(self.root)
        edit(self.root, "bank", lambda b: b["rows"][3].update(minute=659))
        self.assertEqual(self.check()["error"], "bankBeforeInstruction")

    def test_xlsx_statement(self):
        from openpyxl import Workbook

        bank(self.root)
        receipts(self.root)
        p = self.root / "receipts.csv"
        w = Workbook()
        for row in csv.reader(p.read_text().splitlines(), delimiter=";"):
            w.active.append(row)
        w.save(p.with_suffix(".xlsx"))
        p.unlink()
        self.assertEqual(self.check().get("status"), "matched")


class Trace(Period):
    def test_decision_bound_to_selected_profile(self):
        decision(self.root, 2025)
        before = self.check()
        self.assertIn(
            "socialMethod",
            next(x for x in before["rows"] if x["contract"] == "G2025")["acts"][0],
        )
        edit(
            self.root,
            "scope",
            lambda s: s["unified"]["serviceDecisions"][0].update(person="unknown"),
        )
        self.assertEqual(self.check()["error"], "invalidServiceDecision")

    def test_inconsistent_statement(self):
        bank(self.root)
        edit(self.root, "bank", lambda b: b.update(base="DIFFERENT"))
        self.assertEqual(self.check()["error"], "bankScope")

    def test_approval_after_snapshot(self):
        decision(self.root, 2026)
        edit(
            self.root,
            "scope",
            lambda s: s["unified"]["serviceDecisions"][0].update(date=20270101),
        )
        self.assertEqual(self.check()["error"], "invalidServiceDecision")

    def test_same_day_without_timestamp(self):
        edit(
            self.root,
            "flows",
            lambda f: f["leaves"][0]["versions"][1].update(date=20250601),
        )
        self.assertEqual(self.check()["error"], "intradayRequired")

    def test_bank_overpayment(self):
        bank(self.root)
        edit(self.root, "bank", lambda b: b["rows"][1].update(amount=1127501))
        r = self.check()
        t = r["bankCheck"]["transfers"][0]
        self.assertEqual(
            (r["status"], t["delta"], t["outstanding"], t["excess"]),
            ("different", 1, 0, 1),
        )
