"""Independent controls for the unified period CLI. All amounts in JSON are tiyn."""

import json
import unittest
import tempfile
from shutil import copytree
from pathlib import Path
from copy import deepcopy

from test_p45_p57 import cli
from test_p75_p76 import priced, confirmed


def write(path, obj):
    path.write_text(json.dumps(obj, ensure_ascii=False, indent=2) + "\n")


class Unified(unittest.TestCase):
    def setUp(self):
        temp = tempfile.TemporaryDirectory()
        self.addCleanup(temp.cleanup)
        self.root = Path(temp.name)
        copytree(
            Path(__file__).resolve().parents[1] / "examples" / "zup-unified",
            self.root,
            dirs_exist_ok=True,
        )

    def call(self, *args):
        return cli(["app/zup_period.py", str(self.root), *args], {})

    def check(self, *args):
        return self.call("--pin", self.call("--inventory")["sha256"], *args)

    def edit(self, name, change):
        p = self.root / (name + ".json")
        x = json.loads(p.read_text())
        change(x)
        write(p, x)

    def test_two_closes_one_ledger(self):
        r = self.check("--details")
        self.assertEqual(r.get("status"), "matched", str(r)[:480])
        self.assertEqual((r["compared"], r["componentsCompared"]), (26, 14))
        self.assertEqual(
            (r["totals"]["gross"], r["totals"]["net"], r["totals"]["closing"]),
            (740000000, 585270000, 0),
        )
        for year in (2025, 2026):
            wages, fee = sorted(
                [x for x in r["rows"] if x["period"] == f"{year}-06"],
                key=lambda x: x["contract"],
            )
            self.assertEqual(
                (wages["shift"], wages["overtime"], wages["leave"], wages["paid"]),
                (21600000, 900000, 7500000, 23760000),
            )
            self.assertEqual(
                (fee["gross"], fee["so"], fee["net"]), (10000000, 450000, 7515000)
            )
            self.assertEqual(
                (
                    wages["night_minutes"],
                    wages["special_minutes"],
                    wages["overlap_minutes"],
                    wages["overtime_minutes"],
                ),
                (480, 360, 360, 60),
            )
            self.assertEqual(
                [x["edition"] for x in wages["pieces"]],
                ["preJune", "postJune" if year == 2026 else "preJune"],
            )

    def replace(self, name, old, new):
        p = self.root / (name + ".csv")
        s = p.read_text()
        self.assertIn(old, s)
        p.write_text(s.replace(old, new, 1))

    def test_equal_total_wrong_kinds(self):
        self.replace("components", "night;45000", "night;45000,01")
        self.replace("components", "special;81000", "special;80999.99")
        r = self.check()
        self.assertEqual((r["status"], r["totals"]["closing"]), ("different", 0))
        self.assertEqual(
            sorted((d["kind"], d["delta"]) for d in r["differences"]),
            [("night", 1), ("special", -1)],
        )

    def test_norm_not_from_control(self):
        self.replace("schedule", ";420;HR1", ";421;HR1")
        self.replace("control", ";420;480", ";421;480")
        self.assertIn("shiftNorm", self.check().get("error", ""))

    def test_cross_snapshot_history(self):

        pin = self.call("--inventory")["sha256"]
        prior = self.root / "before"
        copytree(self.root, prior, ignore=lambda *_: ["before"])
        for name in ("scope", "flows"):
            self.edit(name, lambda x: x.update(revision=2, snapshot="S2"))
        previous = ("--prior", str(prior), "--prior-pin", pin)
        self.assertEqual(self.check(*previous)["changes"], [])
        self.edit(
            "flows", lambda f: f["leaves"][0]["versions"][0].update(date=20250602)
        )
        self.assertEqual(self.check(*previous).get("error"), "changedEvidence")

    def test_negative_retro(self):
        def reverse(f):
            versions = f["leaves"][0]["versions"]
            v = deepcopy(versions[-1])
            v.update(id="v3", parent="v2", date=20250801)
            for h in v["request"]["job"]["benefits"]["history"]:
                h["excluded"] = 12000000
            versions.append(v)

        self.edit("flows", reverse)
        self.edit("scope", lambda f: f["unified"]["leaves"][0].update(version="v3"))
        with (self.root / "components.csv").open("a") as stream:
            stream.write("KZ;D;P;C;2025-06;L2025;v3;leave;-30000\n")
        r = self.check("--details")
        w = next(
            x for x in r["rows"] if x["period"] == "2025-06" and x["contract"] == "C"
        )
        self.assertEqual(
            (w["gross"], w["paid"], w["leave"]), (27000000, 23760000, 4500000)
        )
        self.assertFalse(any(d["field"] == "component" for d in r["differences"]))
        self.assertTrue(any(x["warning"] == "overpaymentReview" for x in r["warnings"]))

    def test_bank_allocation(self):
        def move(e):
            values = {x["id"]: x for x in e["payments"]}
            values["ACT2026"]["amount"] -= 100
            values["B202606"]["amount"] += 100

        self.edit("events", move)
        r = self.check()
        self.assertEqual((r["status"], r["totals"]["closing"]), ("different", 0))
        self.assertEqual(
            {
                x["contract"]: x["delta"]
                for x in r["differences"]
                if x["field"] == "paid"
            },
            {"C": -100, "G2026": 100},
        )

    def test_service_only(self):
        from test_taxes import ledger

        month = dict(
            month=202506,
            regime="contract",
            status="ordinary",
            basic=False,
            employmentChange=False,
        )
        self.edit(
            "profiles", lambda p: p.append(dict(person="Z", ledger=ledger(month)))
        )
        self.edit("scope", lambda x: x["unified"]["services"][0].update(person="Z"))

        def contractor(x):
            a = x["services"][0]
            a["person"] = "Z"
            del a["terms"]["socialLimit"]

        self.edit("flows", contractor)
        self.edit(
            "events",
            lambda e: next(x for x in e["payments"] if x["id"] == "ACT2025").update(
                person="Z"
            ),
        )
        for file in ["components", "control"]:
            self.replace(file, ";P;G2025;", ";Z;G2025;")
        r = self.check()
        self.assertEqual(r.get("status"), "matched", str(r)[:490])

    def test_one_window_spanning_two_years(self):
        from test_p75_p76 import window

        q = priced(2025)
        for k in ["approved", "rotation", "actual", "t13"]:
            q[k][0].update(date=20251231)
        q["terms"][0].update(
            id="HR1", position="CLERK", date=20251231, through=20260101
        )
        q["periodEnds"] = q["approvedPeriodEnds"] = [20260101]
        q["windows"] = [window(20251231, 20260101, 420, monthlyNorms=[120, 300])]
        q["approvedNorms"] = deepcopy(q["windows"])
        q["confirmation"] = confirmed(q)
        self.edit("flows", lambda f: f["shifts"].append(dict(id="NY", request=q)))
        self.edit(
            "scope",
            lambda f: f["unified"]["shifts"].append(
                dict(id="NY", windows=q["windows"], version="V")
            ),
        )
        for period, norm, mins in [("2025-12", 120, 120), ("2026-01", 300, 360)]:
            self.replace("schedule", period + ";300000;9600", f"{period};300000;{norm}")
            self.replace(
                "t13",
                period + ";9600;T-" + period.replace("-", ""),
                f"{period};{mins};NY",
            )
        r = self.check("--details")
        self.assertIn("rows", r, str(r)[:220])
        a, b = [x for x in r["rows"] if x["document"] == "NY"]
        self.assertEqual(
            [(x["shift"], x["overtime"], x["worked_minutes"]) for x in (a, b)],
            [(18000, 0, 120), (108000, 3000, 360)],
        )

    def test_missing_control_and_pin(self):
        inv = self.call("--inventory")
        self.assertEqual((inv["format"], len(inv["files"])), ("ZUP-period-v2", 8))
        self.replace("components", ";45000", ";45000.00")
        self.assertEqual(self.call("--pin", inv["sha256"])["error"], "pinMismatch")
        (self.root / "components.csv").unlink()
        self.assertEqual(
            self.call("--inventory")["error"], "expectedOneFile components"
        )

    def test_absence_overlaps_work(self):
        self.edit(
            "flows",
            lambda f: f["leaves"][0]["versions"][-1]["request"]["job"]["benefits"][
                "events"
            ][0]["leave"].update(start=20250607),
        )
        self.assertEqual(self.check().get("error"), "workedDuringAbsence")

    def test_payment_not_twice(self):
        self.edit("flows", lambda f: f["leaves"][0]["payments"][0].update(amount=1))
        self.assertEqual(self.check().get("error"), "leavePaymentMismatch")

    def test_reopen_shift(self):

        pin = self.call("--inventory")["sha256"]
        prior = self.root / "before"
        copytree(self.root, prior, ignore=lambda *_: ["before"])

        def adjust(x):
            x.update(snapshot="S2", revision=2)
            if "unified" in x:
                a = x["unified"]["shifts"][0]
                a["version"] = "V2"
                a["windows"][0]["hour"] = 1200000
            else:
                entry = x["shifts"][0]
                q = entry["request"]
                entry["history"] = [deepcopy(q)]
                q.update(version="V2", approvedVersion="V2")
                q["windows"][0]["hour"] = 1200000
                q["approvedNorms"] = deepcopy(q["windows"])
                q["correction"] = dict(
                    document="REPRICE",
                    date=20250702,
                    author="time",
                    approvedBy="QA",
                    version="V2",
                )
                q["confirmation"] = confirmed(q)

        for name in ("scope", "flows"):
            self.edit(name, adjust)
        previous = ("--prior", str(prior), "--prior-pin", pin)
        r = self.check(*previous)
        self.assertIn("changes", r, str(r)[:190])
        self.assertEqual(
            [x["delta"] for x in r["changes"] if x["field"] == "gross"], [-2100000]
        )
        self.assertEqual(r["totals"]["paid"], 585270000)
        self.edit(
            "flows",
            lambda x: x["shifts"][0]["history"][0]["confirmation"].update(
                deadline=20250701
            ),
        )
        self.assertEqual(self.check(*previous).get("error"), "changedEvidence")

    def test_two_employments_and_one_act(self):
        def add(s):
            a = s["assignments"][0]
            s["assignments"].append(dict(a, source="R2", contract="C2", last=202506))

        self.edit("scope", add)
        for file in ["t13", "schedule", "control"]:
            p = self.root / (file + ".csv")
            lines = p.read_text().splitlines()
            rows = [
                line.replace(";C;", ";C2;")
                .replace("T-20", "X-20")
                .replace(";420;480", ";9600;9600")
                .replace(";420;HR1", ";9600;HR1")
                .replace(";480;X-", ";9600;X-")
                for line in lines[1:7]
            ]
            p.write_text("\n".join(lines + rows) + "\n")
        r = self.check("--details")
        self.assertIn("rows", r, str(r)[:180])
        month = [x for x in r["rows"] if x["period"] == "2025-06"]
        self.assertEqual([x["net"] for x in month], [23760000, 23760000, 7672500])
        # 595,000 - 2 x 270,000 = 55,000. SO 2,750. IPN 8,525.
        self.assertEqual((month[2]["so"], month[2]["ipn"]), (275000, 852500))
        self.assertEqual(r["totals"]["closing"], 142717500)

    def test_stale_act_and_reused_contract(self):
        self.edit("flows", lambda x: x["services"][0]["act"].update(signedOn=20250701))
        self.assertIn("invalidServiceAct", self.check()["error"])
        for name in ["scope", "flows"]:
            self.edit(
                name, lambda x: x.get("unified", x)["services"][0].update(contract="C")
            )
        self.assertEqual(self.check()["error"], "serviceContract")

    def test_unpinned_periods(self):
        self.edit(
            "flows", lambda x: x["shifts"][0]["request"].pop("approvedPeriodEnds")
        )
        self.assertIn("error", self.check())

    def test_changed_salary_in_shift_month(self):
        self.replace("schedule", "2025-06;300000", "2025-06;500000")
        self.assertIn("shiftTerms", self.check().get("error", ""))

    def test_revision_dates_and_balances(self):
        r = self.check("--details")
        w = next(
            x for x in r["rows"] if x["period"] == "2025-06" and x["contract"] == "C"
        )
        self.assertEqual(
            [
                (p["postedOn"], p["value"])
                for p in w["components"]
                if p["kind"] == "leave"
            ],
            [(20250601, 6000000), (20250701, 1500000)],
        )
        self.assertEqual(r["totals"]["opening"], 0)
        self.assertEqual(w["leaveBalances"][0]["balance"], 1500000)

    def test_duplicate_component(self):
        p = self.root / "components.csv"
        p.write_text(p.read_text() + p.read_text().splitlines()[1] + "\n")
        self.assertEqual(self.check().get("error"), "duplicateKey")

    def test_mixed_quarter(self):
        import sys
        from unittest.mock import patch

        with patch.object(
            sys, "path", [str(Path(__file__).resolve().parents[1] / "app"), *sys.path]
        ):
            from lean_bridge import rule
            from zup_period import load

            data = load(self.root, 2025, 2026, self.call("--inventory")["sha256"])
            data["quarters"] = []
            for year in (2025, 2026):
                for q, end in enumerate([331, 630, 930, 1231], 1):
                    scope = dict(
                        organization="KZ",
                        base="DEMO",
                        snapshot="S1",
                        release="synthetic",
                        quarter=f"{year}-Q{q}",
                        asOf=year * 10000 + end,
                    )
                    cs = [
                        dict(
                            organization="KZ",
                            department="D",
                            person="P",
                            contract="C",
                            period=f"{year}-{n:02d}",
                            net=23760000,
                            gross=30000000,
                        )
                        for n in range(3 * q - 2, 3 * q + 1)
                    ]
                    ac = [
                        dict(
                            person="P",
                            net=r["net"],
                            paid=r["net"],
                            period=r["period"],
                            returned=0,
                            due=0,
                            overpaid=0,
                        )
                        for r in cs
                    ]
                    if q == 2:
                        cs.append(
                            dict(
                                cs[-1], contract=f"G{year}", gross=10000000, net=7515000
                            )
                        )
                        ac[-1].update(net=31275000, paid=31275000)
                    data["quarters"].append(
                        dict(
                            scope=scope,
                            quarter=scope["quarter"],
                            contracts=cs,
                            accounts=ac,
                            status="review",
                        )
                    )
            ok = rule("existingBase", data)
            self.assertEqual(ok["status"], "review")
            self.assertEqual([q["differences"] for q in ok["quarters"]], [[]] * 8)
            for i in (1, 5):
                cs = data["quarters"][i]["contracts"]
                cs[-1]["net"] += 1
                cs[-2]["net"] -= 1
            bad = rule("existingBase", data)
            self.assertEqual(bad["status"], "different")
            self.assertEqual(
                [q["quarter"] for q in bad["quarters"] if q["differences"]],
                ["2025-Q2", "2026-Q2"],
            )

    def test_xlsx_doc_keys(self):
        import csv

        try:
            from openpyxl import Workbook
        except ImportError:
            self.skipTest("openpyxl")
        book = Workbook()
        sheet = book.active
        p = self.root / "components.csv"
        for values in csv.reader(p.read_text().splitlines(), delimiter=";"):
            sheet.append(values)
        p.unlink()
        target = p.with_suffix(".xlsx")
        book.save(target)
        self.assertEqual(self.check().get("status"), "matched")
        sheet["G2"] = 1
        book.save(target)
        self.assertIn("textKeysRequired", self.check().get("error", ""))

    def test_overlapping_attendance_different_documents(self):
        def duplicate(x):
            group = x.get("unified", x)["shifts"]
            second = json.loads(json.dumps(group[0]).replace('"C"', '"C2"'))
            second["id"] = "T-OTHER"
            group.append(second)
            if "request" in second:
                second["request"]["confirmation"]["attempts"][0]["receipt"] = (
                    "other-ack"
                )

        for name in ["scope", "flows"]:
            self.edit(name, duplicate)
        self.assertEqual(self.check().get("error"), "overlappingShiftDocuments")

    def test_other_report_formats_unchanged(self):
        from test_p85_p98 import fixture

        for p in self.root.iterdir():
            p.unlink()
        fixture(self.root)
        r = self.check("--details")
        self.assertNotIn("components", r["rows"][0])
        self.assertNotIn("leave", r["rows"][0])
