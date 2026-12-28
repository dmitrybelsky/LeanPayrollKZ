"""P43 and P44, public rule messages and local offline reports."""

import unittest
from test_payroll import compute, ROOT


def rule(op, **data):
    reply = compute(dict(mode="rules", op=op, data=data))
    if "error" in reply:
        raise ValueError(reply["error"])
    return reply["result"]


class Pilot(unittest.TestCase):
    def test_v037_v038(self):
        cases = [
            dict(
                id=f"A{i:02}",
                actual=200,
                history=[100, 100, 100],
                outcome="confirmed" if i < 5 else "explained" if i < 17 else "open",
                reason="order" if i < 17 else "",
            )
            for i in range(20)
        ]
        cases.append(dict(id="N", actual=200, history=[], outcome="open", reason=""))
        report = rule("anomalyPilot", month=202301, cases=cases)
        self.assertEqual(report["quality"], dict(confirmed=5, closed=17, open=3))
        self.assertEqual(report["insufficient"], ["N"])
        self.assertFalse(report["automaticDecision"])
        self.assertEqual(report["ranking"][0]["id"], "A00")

    def test_rates(self):
        def rate(date, profile, grade, since=20230101, **extra):
            return rule(
                "sectorRate",
                date=date,
                profile=profile,
                grade=grade,
                serviceFrom=since,
                **extra,
            )

        self.assertEqual(rate(20230301, "teacher", "B2-1")["coefficient"], 467)
        self.assertEqual(rate(20231231, "teacher", "B2-1")["salary"], 16528998)
        self.assertEqual(rate(20240101, "teacher", "B2-1")["coefficient"], 474)
        self.assertEqual(rate(20230831, "medical", "B2-1")["factor"], 273)
        self.assertEqual(rate(20230901, "medical", "B2-1")["factor"], 342)
        self.assertEqual(rate(20240123, "worker", "W1")["coefficient"], 277)
        self.assertEqual(rate(20240124, "worker", "W1")["coefficient"], 281)
        for date, article in [(20260630, 53), (20260701, 48)]:
            r = rate(date, "state", "A", approvedSalary=50000000, authority="order-1")
            self.assertEqual((r["article"], r["salary"]), (article, 50000000))
        with self.assertRaisesRegex(ValueError, "stateScale"):
            rate(20250102, "state", "A")

    def test_teaching(self):
        row = dict(
            id="t",
            org="S",
            person="P",
            contract="A",
            position="math",
            order="O",
            profile="teacher",
            grade="B2-1",
            serviceFrom=20230116,
            norm=960,
            days=[
                dict(date=20240115, plan=480, actual=480),
                dict(date=20240116, plan=480, actual=480),
            ],
            weekly=960,
            loadType="math",
            council="C",
            category="expert",
            pupils=14,
            band="secondary",
            classLead=True,
            notebooks="science",
            curriculum="P",
            cabinet=True,
        )
        out = rule("tariffSheet", month=202401, rows=[row])
        t = out["lines"][0]
        self.assertEqual([d["rate"]["coefficient"] for d in t["days"]], [467, 474])
        self.assertEqual(t["parts"]["classLead"], 530910)
        self.assertEqual(t["parts"]["notebooks"], 353940)
        self.assertEqual(t["parts"]["cabinet"], 353940)
        self.assertEqual(t["parts"]["base"], 16652877)
        self.assertEqual(t["parts"]["category"], 5828507)
        row["pupils"] = 15
        self.assertEqual(
            rule("tariffSheet", month=202401, rows=[row])["gross"], 24605024
        )
        row["days"][1]["actual"] = 0
        self.assertEqual(
            rule("tariffSheet", month=202401, rows=[row])["lines"][0]["actual"], 480
        )

    def test_replacement(self):
        sub = dict(
            start=20230101, through=20230228, averageMinutes=4800, order="R", main=True
        )
        r = dict(
            id="r",
            org="S",
            person="T",
            contract="A",
            position="math",
            order="P",
            grade="B2-1",
            profile="teacher",
            serviceFrom=20230101,
            council="C",
            weekly=480,
            loadType="replacement",
            norm=480,
            replacement=sub,
            days=[dict(date=20230110, plan=480, actual=480)],
        )

        def line():
            return rule("tariffSheet", month=202301, rows=[r])["lines"][0]

        self.assertEqual(line()["gross"], 1652900)
        r["days"][0]["vacation"] = True
        self.assertEqual(line()["gross"], 0)
        sub["through"] = 20230301
        self.assertEqual((line()["repriceFrom"], line()["gross"]), (20230101, 8264499))
        r.pop("replacement")
        r["days"][0]["absence"] = "sick"
        with self.assertRaisesRegex(ValueError, "absenceOverlap"):
            line()

    def test_hospital(self):
        a = dict(
            id="d",
            org="H",
            person="D",
            contract="1",
            position="head",
            order="J",
            profile="medical",
            grade="B2-1",
            serviceFrom=20230101,
            norm=480,
            days=[dict(date=20230303, plan=480, actual=480)],
            extras=[
                dict(code="night", document="shift", amount=1000),
                dict(code="risk", document="act", bdoBP=2000),
            ],
        )
        out = rule("tariffSheet", month=202303, rows=[a])
        self.assertEqual(out["lines"][0]["parts"]["risk"], 353940)
        self.assertEqual(out["gross"], 25767478)
        with self.assertRaisesRegex(ValueError, "duplicateAssignment"):
            rule("tariffSheet", month=202303, rows=[a, dict(a, id="d2")])
        with self.assertRaisesRegex(ValueError, "extraCode"):
            rule(
                "tariffSheet",
                month=202303,
                rows=[dict(a, extras=[dict(code="base", amount=1, document="C")])],
            )

    def test_workforce(self):
        def unit(org, source, person="P"):
            row = dict(
                id="L",
                org=org,
                contract="1",
                position="A",
                grade="R1",
                person=person,
                order="J",
                profile="state",
                serviceFrom=20230701,
                approvedSalary=50000000,
                authority="scale",
                fteBP=5000,
                norm=480,
                days=[dict(date=20260701, plan=480, actual=480)],
            )
            return dict(
                org=org,
                program="001",
                source=source,
                revision=1,
                plan=[
                    dict(
                        position="A",
                        grade="R1",
                        order="plan",
                        slotsBP=10000,
                        gross=50000000,
                        employer=1000000,
                    )
                ],
                actual=[row],
                control=[
                    dict(
                        id="L",
                        person=person,
                        contract="1",
                        gross=25000000,
                        employer=800000,
                    )
                ],
            )

        a, b = unit("N", "ZUP"), unit("S", "Fusion")
        data = dict(month=202607, parent="HQ", expected=["N", "S"], units=[a, b])
        result = rule("workforce", **data)
        self.assertTrue(result["grossMatched"])
        self.assertFalse(result["matched"])  # No cost ledgers
        self.assertEqual(
            (result["people"], result["cost"], result["planCost"], result["variance"]),
            (1, 51600000, 102000000, -50400000),
        )
        self.assertEqual(result["programs"]["001"]["gross"], 50000000)
        a["control"][0]["gross"] += 1
        b["control"][0]["gross"] -= 1
        problems = rule("workforce", **data)["issues"]
        self.assertEqual(sum(i["code"] == "grossMismatch" for i in problems), 2)
        with self.assertRaisesRegex(ValueError, "unitScope"):
            rule("workforce", **dict(data, units=[a]))

    def test_parallel(self):
        def period(m):
            r = dict(person="P", contract="T", kind="salary", amount=100)
            s = dict(r, person="Q", amount=200)
            return dict(
                month=m,
                source="ZUP",
                target="Lean",
                law="r1",
                targetLaw="r1",
                sourceDoc=f"A{m}",
                targetDoc=f"B{m}",
                legacy=[r, s],
                trial=[dict(s), dict(r)],
                critical=0,
            )

        a = dict(
            id="pay",
            owner="owner",
            training="test",
            decision="signed",
            periods=[period(202312), period(202401)],
        )

        def result():
            return rule("parallelRun", asOf=20240201, areas=[a])["areas"][0]

        self.assertTrue(result()["eligible"])
        a["periods"][-1]["trial"][0]["amount"] += 1
        a["periods"][-1]["trial"][1]["amount"] -= 1
        self.assertEqual(len(result()["differences"]), 2)
        self.assertFalse(result()["eligible"])
        a["periods"] = [period(202311), period(202401)]
        self.assertFalse(result()["eligible"])
        a["periods"] = [period(202312), period(202401)]
        a["periods"][0]["targetLaw"] = "r2"
        self.assertFalse(result()["eligible"])
        a["periods"][0]["target"] = "ZUP"
        with self.assertRaisesRegex(ValueError, "sameSource"):
            result()

    def test_trial(self):
        # January 2024 has 21 five-day workdays (1, 2 January off).
        data = dict(
            start=20240103,
            asOf=20240130,
            week=5,
            incidents=[],
            report="FG",
            exchange="X",
            act="signed",
        )
        self.assertTrue(rule("trialWindow", **data)["eligible"])
        data["asOf"] = 20240129
        self.assertEqual(rule("trialWindow", **data)["cleanDays"], 19)
        data.update(asOf=20240131, incidents=[dict(date=20240127, kind="critical")])
        self.assertEqual(rule("trialWindow", **data)["cleanDays"], 3)
        self.assertFalse(rule("trialWindow", **data)["eligible"])
        data.update(incidents=[], act="")
        self.assertFalse(rule("trialWindow", **data)["eligible"])

    def test_contract_controls(self):
        cfg = dict(
            projects=["B", "N", "I", "UPP", "SAP", "Oracle", "UST"],
            sourceVersion="2.0",
            targetVersion="3.0",
            survey="site",
            migration="site",
            remote=False,
            academicHours=16,
            warrantyDays=90,
            tickets=[
                dict(priority="critical", workingMinutes=120),
                dict(priority="other", workingMinutes=480),
            ],
            sources={"pay": "ZUP"},
            operations=[dict(kind="pay", id="A", origin="ZUP", channel="bus")],
            cycles=["test", "dry", "stage", "rehearsal", "production"],
            ust="05.02.45b11",
            interfaces=["Workday", "JDE EnterpriseOne", "DataLake"],
            closingHours=24,
        )
        self.assertEqual(rule("pilotPolicy", **cfg)["violations"], [])
        cfg.update(
            remote=True,
            academicHours=15,
            warrantyDays=89,
            closingHours=8,
            ust="05.02.45b9",
        )
        cfg["tickets"][0]["workingMinutes"] = 121
        cfg["operations"].append(dict(cfg["operations"][0], channel="manual"))
        cfg["interfaces"].pop()
        cfg["cycles"].pop()
        self.assertEqual(
            set(rule("pilotPolicy", **cfg)["violations"]),
            {"F147", "F063", "F148", "F167", "F151", "F058", "F184", "F185"},
        )
        cfg.update(
            projects=["C"], remote=False, targetVersion="3.1", openingDate=20250102
        )
        self.assertIn("F055", rule("pilotPolicy", **cfg)["violations"])

    def test_gate(self):
        cfg = dict(
            projects=["local"],
            survey="site",
            migration="site",
            remote=False,
            warrantyDays=90,
            tickets=[],
        )
        trial = dict(
            start=20240103, week=5, incidents=[], report="F", exchange="X", act="A"
        )
        row = dict(person="E", contract="A", kind="gross", amount=12)
        periods = [
            dict(
                month=m,
                source="ZUP",
                target="Lean",
                law="R",
                targetLaw="R",
                critical=0,
                sourceDoc=f"L{m}",
                targetDoc=f"T{m}",
                legacy=[row],
                trial=[row],
            )
            for m in [202312, 202401]
        ]
        a = dict(id="area", owner="O", training="test", decision="ok", periods=periods)
        data = dict(
            asOf=20240201,
            policy=cfg,
            window=trial,
            areas=[a],
            evidence={},
            expectedAreas=["area"],
        )
        p = rule("pilotAudit", **data)
        self.assertFalse(p["eligible"])
        self.assertIn("F146", p["missing"])
        self.assertIn("F186", p["missing"])
        data["expectedAreas"].append("unseen")
        with self.assertRaisesRegex(ValueError, "areaScope"):
            rule("pilotAudit", **data)

    def test_load_change(self):
        row = dict(
            id="T",
            org="S",
            person="P",
            contract="A",
            position="primary",
            order="O",
            profile="teacher",
            grade="B2-1",
            serviceFrom=20230101,
            norm=960,
            weekly=960,
            loadType="primary",
            council="C",
            pupils=15,
            band="primary",
            notebooks="primary",
            mainTeacher=True,
            curriculum="doc",
            days=[
                dict(date=20230110, plan=480, actual=480),
                dict(date=20230111, plan=480, actual=480),
            ],
            changes=[dict(date=20230111, weekly=480, order="second", council="K")],
        )

        def line():
            return rule("tariffSheet", month=202301, rows=[row])["lines"][0]

        self.assertEqual(line()["parts"]["base"], 12396749)
        self.assertEqual(line()["parts"]["notebooks"], 707880)
        self.assertEqual(line()["days"][1]["order"], "second")
        del row["changes"][0]["council"]
        with self.assertRaisesRegex(ValueError, "loadDecision"):
            line()

    def test_pilot_explanation(self):
        def item(key, outcome="open", value=110, reason=""):
            return dict(
                id=key,
                actual=value,
                history=[100, 100, 100],
                outcome=outcome,
                reason=reason,
            )

        for year in range(2023, 2028):
            with self.subTest(year=year):
                p = dict(month=year * 100 + 3, cases=[item("a"), item("a")])
                with self.assertRaisesRegex(ValueError, "duplicateSignal"):
                    rule("anomalyPilot", **p)
                p.update(cases=[item("A", "explained")])
                with self.assertRaisesRegex(ValueError, "reasonRequired"):
                    rule("anomalyPilot", **p)
                p.update(
                    cases=[item("A", "explained", 250, "order")]
                    + [item(f"r{i}") for i in range(20)]
                )
                out = rule("anomalyPilot", **p)
                self.assertEqual(out["quality"], dict(confirmed=0, closed=1, open=19))
                self.assertEqual(out["ranking"][0]["scoreBP"], 15000)
                self.assertEqual(out["ranking"][0]["reason"], "order")
                self.assertTrue(out["regularChecks"])

    def cli(self, args, payload, rc=0):
        import json
        import sys
        import subprocess

        raw = payload if isinstance(payload, bytes) else json.dumps(payload).encode()
        proc = subprocess.run(
            [sys.executable, ROOT / "app/rollout.py", *args],
            input=raw,
            capture_output=True,
            timeout=20,
        )
        self.assertEqual(proc.returncode, rc, (proc.stdout[:140], proc.stderr[:250]))
        return proc.stdout if args[0] == "dbf" and not rc else json.loads(proc.stdout)

    def test_dbf(self):
        import struct

        cols = [("PERSON", 6), ("NAME", 16), ("ACCOUNT", 20)]
        header = bytearray(32)
        header[0] = 3
        struct.pack_into("<IHH", header, 4, 2, 129, 43)
        for name, size in cols:
            desc = bytearray(32)
            desc[: len(name)] = name.encode()
            desc[11] = 67
            desc[16] = size
            header.extend(desc)
        header.append(13)
        row = "001   " + "Әлия Қ".ljust(16) + "00000012".ljust(20)

        def dbf(flag):
            return (
                header
                + b" "
                + row.encode("kz1048")
                + flag
                + row.encode("kz1048")
                + b"\x1a"
            )

        args = ["dbf", "--encoding", "kz1048"]
        out = self.cli(args, bytes(dbf(b"*")))
        self.assertEqual(
            out.decode("utf-8-sig").splitlines(),
            ["PERSON,NAME,ACCOUNT", "001,Әлия Қ,00000012"],
        )
        self.assertEqual(
            self.cli(args, bytes(dbf(b" ")), 2)["error"], "duplicateAccount"
        )
        self.assertEqual(self.cli(args, bytes(dbf(b"*")[:-8]), 2)["error"], "badDbf")

    def test_restore_and_rerun(self):
        import json
        import tempfile
        from pathlib import Path

        data = json.loads((ROOT / "examples/rollout-pilot.json").read_text())
        with tempfile.TemporaryDirectory() as folder:
            a, b = Path(folder) / "pilot.db", Path(folder) / "restored.db"
            r = self.cli(["run", "--archive", a], data)
            self.assertTrue(r["eligible"])
            self.assertFalse(r["productionApproved"])
            self.assertEqual(r["parallel"]["areas"][0]["clean"], 2)
            args = ["restore", "--archive", a, "--output", b, "--pin"]
            self.assertEqual(
                self.cli([*args, "bad"], {}, 2)["error"], "archiveMismatch"
            )
            self.assertFalse(b.exists())
            self.assertTrue(self.cli([*args, r["pin"]], {})["reproduced"])
            self.assertEqual(
                self.cli([*args, r["pin"]], {}, 2)["error"], "alreadyExists"
            )
            data["areas"][0]["periods"][1]["legacy"][0]["amount"] += 1
            self.assertFalse(self.cli(["run"], data, 1)["eligible"])

    def test_institution_file_and_csv(self):
        import json
        import csv
        import io
        import subprocess
        import sys

        path = ROOT / "examples/institutions.json"
        report = self.cli(["workforce"], json.loads(path.read_text()))
        self.assertTrue(report["matched"])
        self.assertEqual(report["people"], 3)
        out = subprocess.check_output(
            [sys.executable, ROOT / "app/rollout.py", "workforce", "--csv"],
            input=path.read_bytes(),
        )
        lines = list(csv.DictReader(io.StringIO(out.decode("utf-8-sig"))))
        self.assertEqual({r["org"] for r in lines}, {"School1", "School2", "Hospital"})
        self.assertEqual(
            {r["profile"] for r in lines}, {"teacher", "medical", "worker"}
        )
        self.assertEqual(sum(int(r["gross"]) for r in lines), report["gross"])

    def test_monthly_law_windows(self):
        # Independent amounts in tiyn for a new hire, not a copy of the rate tables.
        for year in range(2023, 2028):
            for month in range(1, 13):
                ym = year * 100 + month
                date = ym * 100 + 25
                with self.subTest(month=ym):

                    def salary(p, g):
                        return rule(
                            "sectorRate",
                            profile=p,
                            grade=g,
                            date=date,
                            serviceFrom=ym * 100 + 1,
                        )["salary"]

                    self.assertEqual(salary("teacher", "B2-1"), 16528998)
                    self.assertEqual(
                        salary("medical", "B2-1"), 25412538 if ym < 202309 else 31835487
                    )
                    self.assertEqual(
                        salary("preschool", "B2-1"),
                        16528998 if ym < 202309 else 21487697,
                    )
                    self.assertEqual(
                        salary("worker", "W1"),
                        {2023: 7108000, 2024: 8503585}.get(year, 9945714),
                    )
                    verdict = rule(
                        "trialWindow",
                        week=5,
                        start=ym * 100 + 1,
                        asOf=date,
                        incidents=[],
                        act="A",
                        report="R",
                        exchange="X",
                    )
                    self.assertFalse(verdict["eligible"])

    def test_approved_rural_and_primary(self):
        data = dict(
            date=20230901,
            profile="teacher",
            grade="B2-1",
            serviceFrom=20230101,
            ruralBP=2500,
        )
        with self.assertRaisesRegex(ValueError, "ruralBasis"):
            rule("sectorRate", **data)
        self.assertEqual(rule("sectorRate", localAct="R", **data)["salary"], 20661248)
        row = dict(
            id="T",
            person="P",
            org="X",
            contract="1",
            position="A",
            profile="teacher",
            grade="B2-1",
            order="1",
            weekly=480,
            loadType="primary",
            band="primary",
            mainTeacher=True,
            notebooks="primary",
            pupils=14,
            specialSchool=True,
            curriculum="K",
            council="A",
            serviceFrom=20230101,
            norm=480,
            days=[dict(date=20230901, plan=480, actual=480)],
        )
        self.assertEqual(
            rule("tariffSheet", month=202309, rows=[row])["lines"][0]["parts"][
                "notebooks"
            ],
            707880,
        )
        row["specialSchool"] = False
        self.assertEqual(
            rule("tariffSheet", month=202309, rows=[row])["lines"][0]["parts"][
                "notebooks"
            ],
            353940,
        )

    def test_policy_versions_and_unique_rows(self):
        import json

        pilot = json.loads((ROOT / "examples/rollout-pilot.json").read_text())
        cfg = pilot["policy"]
        for name, version in [("B", "3.0"), ("C", "3.1"), ("K", "3.1.2")]:
            p = dict(cfg, projects=[name], targetVersion=version, openingDate=20250101)
            self.assertEqual(rule("pilotPolicy", **p)["violations"], [])
        self.assertIn(
            "F063", rule("pilotPolicy", **dict(cfg, projects=["E"]))["violations"]
        )
        first = pilot["areas"][0]["periods"][0]
        first["legacy"].append(first["legacy"][0])
        self.assertEqual(self.cli(["run"], pilot, 2)["error"], "duplicateParallelRow")
        first["trial"] = []
        self.assertEqual(self.cli(["run"], pilot, 2)["error"], "derivedOnly")

    def test_missing_unit_and_over_capacity(self):
        import json

        data = json.loads((ROOT / "examples/institutions.json").read_text())
        data["units"][0]["plan"][0]["slotsBP"] = 4999
        self.assertEqual(self.cli(["workforce"], data, 2)["error"], "staffCapacity")
        data["units"][0]["plan"][0]["slotsBP"] = 5000
        data["units"][0]["control"][0]["person"] = "wrong"
        self.assertEqual(self.cli(["workforce"], data, 2)["error"], "employeeScope")
