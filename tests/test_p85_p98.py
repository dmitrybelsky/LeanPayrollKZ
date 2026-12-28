import json
import tempfile
import unittest
from copy import deepcopy
from pathlib import Path

from test_p45_p57 import cli, rule
from test_p75_p76 import calculate, priced
from test_p77_p78 import control_month
from test_p81_p82 import quarter
from test_p83_p84 import workforce
from test_taxes import ledger, row

YEARS = range(2023, 2028)


class AuditRegressions(unittest.TestCase):
    def test_early_cost_transfer(self):
        for y in YEARS:
            months = [
                dict(
                    month=y * 100 + n,
                    rows=[
                        dict(person="P", kind="A", amount=v),
                        dict(person="P", kind="B", amount=100 - v),
                    ],
                )
                for n, v in enumerate([80, 60, 60, 60], 1)
            ]
            changes = rule("costHistory", month=y * 100 + 4, periods=months)["changes"]
            self.assertEqual(
                [(c["month"], c["change"]) for c in changes],
                [(y * 100 + 2, -20), (y * 100 + 2, 20)],
            )

    def test_vacant_tariff(self):
        for y in YEARS:
            for field in ["code", "order"]:
                with self.subTest(y=y, field=field):
                    x = workforce(y)
                    position = x["basis"]["positions"][1]
                    (position["charges"][0] if field == "code" else position["tariff"])[
                        field
                    ] = "other"
                    self.assertFalse(rule("workforce", **x)["basisVerified"])

    def test_norm_even_after_recalculation(self):
        for y in YEARS:
            x = priced(y)
            x["windows"][0]["norm"] -= 1
            calculate(x)
            self.assertFalse(rule("shiftAudit", **x)["matched"])

    def test_filing_inventory(self):
        for y in YEARS:
            for case in ["value", "code", "duplicate"]:
                with self.subTest(y=y, case=case):
                    x = quarter(y)
                    for side in ("bridge", "dossier"):
                        a = x[side]["cells"]["200.05"]
                        if case == "value":
                            a[0]["value"] = "1"
                        elif case == "code":
                            a[0]["line"] = "200.05XYZ"
                        else:
                            a.append(deepcopy(a[0]))
                    if case == "duplicate":
                        decl = x["report"]["declaration"]
                        decl["coverage"]["200.05"]["compared"] = 2
                        decl["compared"] = 8
                    self.assertFalse(rule("filingDossier", **x)["verified"])

    def test_p1_before_first_payment(self):
        from test_p59_p66 import authorize, review

        for y in YEARS:
            q = review(y)
            q["plan"]["checks"][0]["fact"]["money"]["gross"] = 11
            q["runs"][0]["result"] = "signal"
            authorize(q, rule("controlReview", **q)["signals"][0])
            for d in (q["decisions"][0], q["plan"]["approvals"][0]):
                d["minute"] = 600
            r = dict(
                kind="credit",
                date=q["asOf"],
                minute=601,
                allocations=[dict(person="P", contract="C")],
            )
            q["execution"] = dict(receipts=[r])
            self.assertTrue(rule("controlReview", **q)["matched"])
            for late in [
                dict(r, minute=540),
                dict(r, minute=600),
                dict(r, minute=1440),
                dict(r, minute=None),
            ]:
                q["execution"]["receipts"] = [r, late]
                self.assertFalse(rule("controlReview", **q)["matched"])


KEYS = "Организация;Подразделение;Физлицо;Договор;Месяц"


def fixture(path, start=2025, stop=2026):
    def write(name, data):
        (path / name).write_text(json.dumps(data, indent=2, ensure_ascii=False) + "\n")

    def flat(name, lines):
        (path / name).write_text("\n".join(lines) + "\n")

    months = [y * 100 + m for y in range(start, stop + 1) for m in range(1, 13)]
    a = dict(
        person="P",
        department="D",
        contract="C",
        order="HR1",
        source="R1",
        position="CLERK",
        first=months[0],
        last=months[-1],
        opening=0,
        history=[
            dict(month=(start - 1) * 100 + i, gross=30000000) for i in range(1, 13)
        ],
    )
    scope = dict(
        organization="KZ",
        base="DEMO",
        release="synthetic",
        snapshot="S1",
        asOf=stop * 10000 + 1231,
        revision=1,
        assignments=[a],
        codes=[
            dict(
                line="BONUS",
                first=months[0],
                last=months[-1],
                basis="Synthetic",
                approved=True,
                treatment="salary",
            )
        ],
        editions=[
            dict(year=y, version=f"kz-{y}-v2", basis=f"test-policy-{y}", approved=True)
            for y in range(start, stop + 1)
        ],
    )
    write("scope.json", scope)
    schedule = [KEYS + ";Оклад;Норма мин;Приказ"]
    tab = [KEYS + ";Факт мин;Документ"]
    control = [
        KEYS
        + ";Начислено;ОПВ;ВОСМС;ИПН;На руки;ОПВР;ОППВ;ООСМС;СО;СН;Затраты;Вычет;База ИПН;Удержано;За счет работодателя;Выплачено;Остаток;Норма мин;Факт мин"
    ]
    profile = []
    payments = []
    for ym in months:
        period = f"{ym // 100}-{ym % 100:02}"
        key = "KZ;D;P;C;" + period
        schedule.append(key + ";300000;9600;HR1")
        tab.append(key + f";9600;T-{ym}")
        m = row(ym, basic=False)
        del m["gross"]
        profile.append(m)
        t = control_month(ym)
        costs = sum(t[k] for k in ["opvr", "so", "sn", "oosms"]) // 100
        control.append(
            key
            + f";300000;30000;6000;26400;237600;{t['opvr'] // 100};0;9000;{t['so'] // 100};{t['sn'] // 100};{300000 + costs};0;264000;62400;{costs};237600;0;9600;9600"
        )
        payments.append(
            dict(
                id=f"B{ym}",
                operation=f"OP{ym}",
                kind="credit",
                person="P",
                contract="C",
                month=ym,
                date=ym * 100 + 28,
                minute=660,
                amount=23760000,
            )
        )
    write("profiles.json", [dict(person="P", ledger=ledger(*profile))])
    write("events.json", dict(payments=payments, adjustments=[]))
    flat("schedule.csv", schedule)
    flat("t13.csv", tab)
    flat("control.csv", control)


class Offline(unittest.TestCase):
    def setUp(self):
        folder = tempfile.TemporaryDirectory()
        self.addCleanup(folder.cleanup)
        self.path = Path(folder.name)
        fixture(self.path)

    def call(self, *args):
        return cli(["app/zup_period.py", str(self.path), *args], {})

    def check(self, *args):
        inventory = self.call("--inventory", *args)
        return self.call("--pin", inventory["sha256"], *args)

    def edit(self, file, change):
        f = self.path / file
        data = json.loads(f.read_text())
        change(data)
        f.write_text(json.dumps(data))

    def test_two_years(self):
        result = self.check()
        self.assertEqual(result["status"], "matched", result)
        self.assertEqual(
            (result["compared"], result["months"], result["totals"]["net"]),
            (24, 24, 570240000),
        )
        self.assertFalse(result["productionApproved"])
        self.assertFalse(result["endToEnd"])
        self.assertNotIn("rows", result)
        self.assertEqual(self.check(), result)

    def test_five_years_and_history(self):
        fixture(self.path, 2023, 2027)
        args = ["--first", "2023", "--last", "2027"]
        r = self.check(*args)
        self.assertEqual((r["compared"], r["months"]), (60, 60))
        self.edit("scope.json", lambda s: s["assignments"][0]["history"].pop())
        self.assertIn("history", self.check(*args)["error"])

    def test_file_pin_and_one_tiyn(self):
        pin = self.call("--inventory")["sha256"]
        p = self.path / "control.csv"
        p.write_text(p.read_text().replace(";26400;", ";26400,01;", 1))
        self.assertEqual(self.call("--pin", pin)["error"], "pinMismatch")
        r = self.check()
        self.assertEqual(r["status"], "different")
        self.assertEqual(
            [(d["period"], d["field"], d["delta"]) for d in r["differences"]],
            [("2025-01", "ipn", 1)],
        )

    def test_absence_and_blank_are_not_zero(self):
        p = self.path / "control.csv"
        raw = p.read_text()
        p.write_text(raw.split("\n", 1)[0] + "\n" + raw.split("\n", 2)[2])
        self.assertEqual(self.check()["differences"][0]["field"], "missingZup")
        p.write_text(raw.replace(";0;", ";;", 1))
        self.assertIn("invalidMoney", self.check()["error"])
        p.write_text(raw + raw.splitlines()[1] + "\n")
        self.assertIn("duplicateZup", self.check()["error"])

    def test_schedule_t13_and_edition(self):
        for file, key in [
            ("t13.csv", "worked_minutes"),
            ("schedule.csv", "scheduled_minutes"),
        ]:
            p = self.path / file
            raw = p.read_text()
            p.write_text(
                raw.replace(
                    ";9600;", ";9599;" if key == "worked_minutes" else ";9601;", 1
                )
            )
            r = self.check()
            self.assertTrue({"gross", key} <= {d["field"] for d in r["differences"]})
            p.write_text(raw)
        self.edit("scope.json", lambda s: s["editions"][1].update(version="kz-2025-v2"))
        self.assertIn("edition", self.check()["error"])

    def test_no_reuse_operation_with_different_id(self):
        self.edit(
            "events.json",
            lambda e: e["payments"].append(dict(e["payments"][0], id="other")),
        )
        self.assertIn("duplicateOperation", self.check()["error"])

    def test_partial_year_is_explicit(self):
        for name in ["t13.csv", "schedule.csv", "control.csv"]:
            p = self.path / name
            p.write_text("".join(p.read_text().splitlines(True)[:-1]))
        self.edit("events.json", lambda e: e["payments"].pop())
        self.edit("profiles.json", lambda p: p[0]["ledger"]["months"].pop())
        self.edit(
            "scope.json",
            lambda s: (
                s.update(asOf=20261130),
                s["assignments"][0].update(last=202611),
            ),
        )
        self.assertIn("error", self.check())
        self.assertEqual(self.check("--last-month", "11")["compared"], 23)

    def test_retro_after_payment_and_immutable_history(self):
        from shutil import copytree

        prior = self.path / "prior"
        copytree(self.path, prior)
        pin = self.call("--inventory")["sha256"]
        args = ["--prior", str(prior), "--prior-pin", pin]
        self.edit("scope.json", lambda s: s.update(snapshot="S2", revision=2))
        adj = dict(
            person="P",
            contract="C",
            line="BONUS",
            origin=202512,
            date=20260201,
            basis="Order",
        )
        self.edit(
            "events.json",
            lambda e: e.update(
                adjustments=[
                    dict(adj, id="a", revision=1, value=250000),
                    dict(adj, id="b", revision=2, value=100000),
                ]
            ),
        )
        report = self.check(*args)
        self.assertEqual(report["status"], "different")
        delta = report["changes"]
        self.assertEqual(
            [(r["period"], r["delta"]) for r in delta if r["field"] == "gross"],
            [("2025-12", 100000)],
        )
        self.assertEqual(
            [r["period"] for r in delta if r["field"] == "balance"][-1], "2026-12"
        )
        self.assertEqual(report, self.check(*args))
        self.edit("events.json", lambda e: e["payments"].pop())
        self.assertIn("paymentHistory", self.check(*args)["error"])

    def test_decision_and_first_payment_on_offline_path(self):
        d = dict(
            id="D1",
            person="P",
            contract="C",
            month=202501,
            revision=1,
            minute=600,
            date=20250128,
            owner="A",
            controller="B",
            reason="Approved",
        )
        self.edit("scope.json", lambda s: s.update(p1=[d]))
        self.assertEqual(self.check()["status"], "matched")
        self.edit("events.json", lambda e: e["payments"][0].update(minute=540))
        self.assertIn("lateDecision", self.check()["error"])
        self.edit("scope.json", lambda s: s.update(revision=2))
        self.assertIn("staleDecision", self.check()["error"])

    def test_zero_real_and_partial_payment_return(self):
        def update(e):
            a = e["payments"][0]
            a.update(amount=100)
            e["payments"].append(
                dict(
                    a,
                    id="R",
                    operation="R",
                    kind="return",
                    original=a["id"],
                    minute=670,
                    amount=100,
                )
            )

        self.edit("events.json", update)
        r = self.check("--details")
        self.assertEqual(r["rows"][0]["paid"], 0)
        self.assertEqual(r["totals"]["closing"], 23760000)
        self.edit("events.json", lambda e: e["payments"][-1].update(minute=650))
        self.assertIn("invalidReturn", self.check()["error"])

    def test_wrong_account_profile_and_partial_control(self):
        p = self.path / "control.csv"
        p.write_text(
            "\n".join(line.rsplit(";", 1)[0] for line in p.read_text().splitlines())
            + "\n"
        )
        self.assertEqual(self.check()["status"], "partial")
        self.edit(
            "profiles.json",
            lambda ps: ps[0]["ledger"]["months"][0].update(gross=30000000),
        )
        self.assertIn("unsupportedProfile", self.check()["error"])

    def test_recovery_of_exact_report_only(self):
        from hashlib import sha256
        from shutil import copytree

        original = self.check("--details")
        pdf = self.path / "protocol.json"
        pdf.write_text(json.dumps(original))
        args = [
            "--details",
            "--verify-report",
            str(pdf),
            sha256(pdf.read_bytes()).hexdigest(),
        ]
        self.path = copytree(self.path, self.path.parent / (self.path.name + "-copy"))
        import shutil

        self.addCleanup(shutil.rmtree, self.path)
        self.assertTrue(self.check(*args)["restored"])
        pdf.write_text("{}")
        self.assertEqual(self.check(*args)["error"], "reportPinMismatch")
        args[-1] = sha256(pdf.read_bytes()).hexdigest()
        self.assertEqual(self.check(*args)["error"], "reportMismatch")

    def test_quarter_cannot_cross_snapshot(self):
        from hashlib import sha256

        from test_payroll import ROOT

        manifest = ROOT / "examples/chain200/2026/manifest.json"
        args = ["--quarter", str(manifest), sha256(manifest.read_bytes()).hexdigest()]
        self.assertIn("quarterScope", self.check(*args)["error"])

    def test_two_contracts_cannot_cancel_each_other(self):
        a = json.loads((self.path / "scope.json").read_text())["assignments"][0]
        self.edit(
            "scope.json",
            lambda s: s["assignments"].append(dict(a, contract="C2", source="R2")),
        )
        self.edit("events.json", lambda e: e.update(payments=[]))
        for name in ["schedule.csv", "t13.csv", "control.csv"]:
            p = self.path / name
            raw = p.read_text()
            p.write_text(
                raw.replace(";237600;0;9600;", ";0;0;9600;")
                + raw.split("\n", 1)[1].replace(";C;", ";C2;")
            )
        r = self.check("--details")
        self.assertEqual(len(r["rows"]), 48)
        self.assertEqual(r["totals"]["gross"], 1440000000)
        self.assertEqual(r["totals"]["closing"], 1140480000)
        self.assertEqual({d["field"] for d in r["differences"]}, {"balance", "paid"})

    def test_local_csv_protocol_and_status(self):
        import subprocess
        import sys

        p = self.path / "control.csv"
        p.write_text(p.read_text().replace(";26400;", ";26400,01;", 1))
        pin = self.call("--inventory")["sha256"]
        from test_payroll import ROOT

        result = subprocess.run(
            [
                sys.executable,
                "app/zup_period.py",
                str(self.path),
                "--pin",
                pin,
                "--csv",
            ],
            cwd=ROOT,
            text=True,
            capture_output=True,
        )
        self.assertEqual(result.returncode, 1)
        self.assertIn("ИПН", result.stdout)
        self.assertIn("2025-01", result.stdout)
        self.assertIn(";0,01", result.stdout)

    def test_rule_is_effective_in_origin_month(self):
        delta = dict(
            id="r1",
            person="P",
            contract="C",
            line="BONUS",
            origin=202512,
            date=20260201,
            basis="Order",
            value=1,
            revision=1,
        )
        self.edit("events.json", lambda e: e.update(adjustments=[delta]))
        self.edit(
            "scope.json",
            lambda s: s.update(
                codes=[
                    dict(
                        line="BONUS",
                        basis="Policy",
                        approved=True,
                        first=202601,
                        last=202612,
                        treatment="salary",
                    )
                ]
            ),
        )
        self.assertIn("chargeEdition", self.check()["error"])
        self.edit("scope.json", lambda s: s["codes"][0].update(first=202512))
        self.assertEqual(self.check()["status"], "different")
        self.edit("scope.json", lambda s: s["codes"][0].update(approved=False))
        self.assertIn("chargeEdition", self.check()["error"])

    def test_xlsx_text_keys_and_untrusted_formulas(self):
        import csv

        try:
            from openpyxl import Workbook
        except ImportError:
            self.skipTest("openpyxl")
        sheet = None
        for role in ("control", "schedule", "t13"):
            xlsx = self.path / f"{role}.xlsx"
            raw = self.path / f"{role}.csv"
            book = Workbook()
            sheet = book.active
            for values in csv.reader(raw.read_text().splitlines(), delimiter=";"):
                sheet.append(values)
            book.save(xlsx)
            self.assertIn("expectedOneFile", self.call("--inventory")["error"])
            raw.unlink()
        self.assertEqual(self.check()["status"], "matched")
        sheet["F2"] = "=9600"
        book.save(xlsx)
        self.assertIn("invalidCell", self.check()["error"])

    def test_quarter_same_source_requires_contract_and_cash(self):
        import os
        import subprocess
        import sys

        from test_payroll import ROOT

        code = """from zup_period import load
from lean_bridge import rule
from pathlib import Path
import sys
p=Path(sys.argv[1])
data=load(p,2025,2026,load(p,2025,2026,None)["sha256"])
scope=dict(organization="KZ",base="DEMO",snapshot="S1",release="synthetic",quarter="2025-Q1",asOf=20250331)
cs=[dict(organization="KZ",department="D",person="P",contract="C",period=f"2025-0{n}",net=23760000,gross=30000000) for n in range(1,4)]
ac=[dict(person="P",net=r["net"],paid=r["net"],period=r["period"],returned=0,due=0,overpaid=0) for r in cs]
packet=dict(scope=scope,quarter=scope["quarter"],contracts=cs,accounts=ac,status="review")
data["quarters"]=[packet]
ok=rule("existingBase",data)
assert ok["status"]=="review" and ok["quarters"][0]["differences"]==[]
cs[0]["gross"]-=1
ac[1]["paid"]+=1
bad=rule("existingBase",data)
assert bad["status"]=="different" and len(bad["quarters"][0]["differences"])==2
"""
        subprocess.run(
            [sys.executable, "-c", code, str(self.path)],
            cwd=ROOT,
            env=dict(os.environ, PYTHONPATH="app"),
            check=True,
        )

    def test_population_and_manifest_controls(self):
        self.edit(
            "scope.json",
            lambda s: s["assignments"].append(deepcopy(s["assignments"][0])),
        )
        self.assertIn("assignmentScope", self.check()["error"])
        fixture(self.path)
        self.edit("events.json", lambda e: e.update(payment=[1]))
        self.assertIn("eventFields", self.check()["error"])

    def test_incomplete_last_year_and_missing_zero(self):
        q = self.path / "t13.csv"
        q.write_text(q.read_text().replace(";9600;", ";0;", 1))
        actual = self.check("--details")
        self.assertEqual(actual["rows"][0]["gross"], 0)
        q.write_text("\n".join(q.read_text().splitlines()[:-1]))
        self.assertIn("missingT13", self.check()["error"])


class FilingSource(unittest.TestCase):
    def test_actual_xml_and_json_cells_match_recomputed_values(self):
        import subprocess
        import sys

        code = """from pathlib import Path
from hashlib import sha256
from chain200 import audit
for y in range(2023,2028):
    manifest=Path(f'examples/chain200/{y}/manifest.json')
    b={}
    r,*_=audit(manifest,sha256(manifest.read_bytes()).hexdigest(),bridge=b)
    assert b['computedCells']==b['cells'],y
    assert not r['endToEnd']
"""
        import os

        from test_payroll import ROOT

        subprocess.run(
            [sys.executable, "-c", code],
            cwd=ROOT,
            env=dict(os.environ, PYTHONPATH="app"),
            check=True,
        )

    def test_cells_with_changed_count_or_type_in_all_streams(self):
        for value in ["abc", "NaN", "1e1", "1.005", ""]:
            x = quarter(2025)
            for group in (
                x["dossier"]["cells"],
                x["bridge"]["cells"],
                x["bridge"]["computedCells"],
            ):
                group["200.00"][0]["value"] = value
            self.assertFalse(rule("filingDossier", **x)["verified"])

    def test_twenty_synthetic_quarters(self):
        import calendar

        for y in YEARS:
            for q in range(1, 5):
                x = quarter(y)
                last = q * 3
                for target in [
                    x["report"]["scope"],
                    x["dossier"]["scope"],
                    x["bridge"]["request"],
                ]:
                    target["quarter"] = f"{y}-Q{q}"
                    if "asOf" in target:
                        target["asOf"] = (
                            y * 10000 + last * 100 + calendar.monthrange(y, last)[1]
                        )
                for n, m in enumerate(x["dossier"]["months"], last - 2):
                    m["month"] = y * 100 + n
                    for k in ["contracts", "accounts"]:
                        x["bridge"][k][n - last + 2]["period"] = f"{y}-{n:02}"
                r = rule("filingDossier", **x)
                self.assertTrue(r["verified"], (y, q, r))
                x["bridge"]["contracts"][1]["net"] += 1
                self.assertFalse(rule("filingDossier", **x)["verified"])

    def test_approved_order_link_has_scope(self):
        for y in YEARS:
            x = workforce(y)
            spec = x["basis"]["positions"][1]
            spec["tariff"]["order"] = "New"
            section = x["staffing"]["sections"][1]
            link = dict(
                position="staff",
                grade="G",
                order="HR",
                tariff="New",
                basis="Resolution",
                start=y * 10000 + 201,
                end=y * 10000 + 228 + (y == 2024),
            )
            section["tariffLinks"] = [link]
            r = rule("workforce", **x)
            self.assertTrue(r["basisVerified"], r.get("issues"))
            link["end"] -= 1
            self.assertFalse(rule("workforce", **x)["basisVerified"])

    def test_midmonth_vacancy_needs_complete_approved_daily_schedule(self):
        import calendar

        for y in YEARS:
            w = workforce(y)
            days = calendar.monthrange(y, 2)[1]
            v = w["basis"]["positions"][1]["vacancy"]
            v["start"] = y * 10000 + 215
            section = w["staffing"]["sections"][1]
            section["vacancySchedule"] = dict(
                document=v["document"],
                position="staff",
                grade="G",
                minutes=[240] * days,
            )
            r = rule("workforce", **w)
            b = next(row for row in r["breakdown"] if row["key"][1] == "B")
            self.assertEqual(
                b["vacancySaving"], (27500000 * (days - 14) + days // 2) // days
            )
            self.assertEqual(b["otherVariance"] - b["vacancySaving"], -27500000)
            section["vacancySchedule"]["minutes"].pop()
            with self.assertRaises(ValueError):
                rule("workforce", **w)


class Reserves(unittest.TestCase):
    def test_reserve_rebuilt_per_person_even_if_all_turnovers_agree(self):
        from test_p45_p57 import example
        from test_p83_p84 import posted

        q = posted(2025)
        i = example("inventory")
        i.update(person="P", asOf=20250228, items=i["items"][:1])
        it = i["items"][0]
        it.update(
            contract="C",
            document="V",
            opening=100,
            openingCharges=0,
            bookBalance=100,
            used=0,
            usedCharges=0,
            countedDays=4,
            rate=10000,
        )
        it["book"]["asOf"] = 20250228
        change = q["journal"]["changes"][0]
        change.update(inventories=[i], closing=43448)
        for rows in [
            q["actual"],
            q["expected"],
            q["draft"],
            q["trial"]["movements"],
            q["journal"]["documents"],
        ]:
            rows[0]["amount"] = 43348
        q["trial"]["balances"][0].update(debit=43348, closing=43348)
        q["trial"]["balances"][1].update(credit=43348, closing=43448)
        self.assertTrue(rule("postingCheck", **q)["journalVerified"])
        it["rate"] += 1
        with self.assertRaisesRegex(ValueError, "reserve"):
            rule("postingCheck", **q)
        it["rate"] -= 1
        i["person"] = "B"
        with self.assertRaisesRegex(ValueError, "reserve"):
            rule("postingCheck", **q)

    def test_invented_numeric_line_with_three_equal_copies(self):
        for year in YEARS:
            x = quarter(year)
            for c in [
                x["bridge"]["cells"],
                x["bridge"]["computedCells"],
                x["dossier"]["cells"],
            ]:
                c["200.00"][0]["line"] = "200.00.999"
            self.assertFalse(rule("filingDossier", **x)["verified"])
