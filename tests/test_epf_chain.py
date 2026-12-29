"""Pinned EPF evidence through the public CLI. No 1C installation needed."""

import json
import shutil
import subprocess
import sys
import tempfile
import unittest
from hashlib import sha256
from pathlib import Path

from epf_examples import CAT, EPF, EX, digest, fixture, flatten, read, seal, write
from test_payroll import ROOT


class Chain(unittest.TestCase):
    def setUp(self):
        temp = tempfile.TemporaryDirectory()
        self.addCleanup(temp.cleanup)
        self.folder = Path(temp.name)

    def report(self, folder, *extra, packet="packet.json", rc=1):
        path = folder / "manifest.json"
        result = subprocess.run(
            [
                sys.executable,
                "app/epf_chain.py",
                path,
                "--pin",
                digest(path),
                "--packet",
                folder / packet,
                "--catalog",
                CAT,
                *extra,
            ],
            cwd=ROOT,
            text=True,
            capture_output=True,
            timeout=60,
        )
        self.assertEqual(
            result.returncode, rc, (result.stdout[:350], result.stderr[-480:])
        )
        return json.loads(result.stdout)

    def test_pinned_epf_drives_payroll_cash_and_every_section_without_snapshot(self):
        for year, debt in [(2025, 158576400), (2026, 339559200)]:
            folder = self.folder / str(year)
            fixture(folder, year)
            r = self.report(folder)
            self.assertEqual(r["status"], "review")
            self.assertTrue(r["numericMatch"])
            self.assertFalse(r["endToEnd"])
            self.assertFalse(r["filingVerified"])
            self.assertEqual(r["payroll"]["compared"], 9)
            self.assertEqual(r["settlement"]["totals"]["balance"], debt)
            self.assertEqual(r["settlement"]["totals"]["paid"], 71280000)
            self.assertEqual(r["declaration"]["compared"], 134)
            self.assertEqual(
                set(r["declaration"]["coverage"]), {f"200.0{i}" for i in range(7)}
            )
            self.assertEqual(r["epf"]["sourceSHA256"], digest(folder / "packet.json"))
            self.assertIn("epfVisibilityUnverified", r["warnings"])

    def test_batch_replays_pinned_pages_and_detects_one_tiin_in_payroll(self):
        folder = self.folder
        fixture(folder, 2026)
        packet = read(folder / "packet.json")
        header = json.loads((EPF / "batch-2026.jsonl").read_bytes().splitlines()[0])
        header.update(start=packet["start"], stop=packet["stop"])
        objects = packet["objects"]
        frames = [header]
        totals = []
        for n, obj in enumerate(objects, 1):
            frames.append(
                dict(
                    mode="page",
                    exportId=header["exportId"],
                    source=n,
                    number=1,
                    count=obj["count"],
                    rows=obj["rows"],
                )
            )
            totals.append(dict(pages=1, count=obj["count"], status="ok"))
        frames.append(
            dict(mode="end", exportId=header["exportId"], totals=totals, count=21)
        )
        path = folder / "packet.jsonl"

        def save():
            path.write_text(
                "".join(json.dumps(f, ensure_ascii=False) + "\n" for f in frames)
            )

        def pin():
            write(
                folder / "epf.json",
                dict(
                    format=header["format"],
                    sourceSHA256=digest(path),
                    catalogSHA256=digest(CAT),
                ),
            )
            seal(folder)

        save()
        pin()
        r = self.report(folder, packet=path)
        self.assertTrue(r["numericMatch"])
        self.assertEqual(r["epf"]["rowCount"], 21)
        frames[2]["rows"][0]["ИПН"] = "26400.01"
        save()
        self.assertEqual(
            self.report(folder, packet=path, rc=2)["error"], "epfSourceChanged"
        )
        pin()
        r = self.report(folder, packet=path)
        self.assertEqual(r["differentStages"], ["payroll"])
        self.assertFalse(r["numericMatch"])
        self.assertEqual(r["status"], "different")

    def parts(self, folder, run, reader):
        import base64

        target = folder / run
        target.mkdir()
        cmd = [
            sys.executable,
            "app/zup_resume.py",
            target,
            "--config",
            folder / "config.json",
            "--catalog",
            CAT,
            "--run",
            run,
        ]

        def scan():
            result = subprocess.run(cmd, cwd=ROOT, text=True, capture_output=True)
            self.assertEqual(
                result.returncode, 1, (result.stdout[:130], result.stderr[:160])
            )
            return json.loads(result.stdout)

        task = scan()["task"]
        scope = task["scope"]
        packet = read(folder / "packet.json")
        for i, job in enumerate(task["jobs"]):
            obj = packet["objects"][scope["selectors"].index(job["selector"])]
            month = job["month"]
            rows = [
                r
                for r in obj["rows"]
                if r["МесяцНачисления"].startswith(f"{month // 100}-{month % 100:02}")
            ]
            page = {
                k: scope[k]
                for k in (
                    "scopeId",
                    "snapshot",
                    "configuration",
                    "release",
                    "platform",
                    "organization",
                    "pageSize",
                )
            }
            page.update(
                run=run,
                reader=reader,
                selector=job["selector"],
                month=month,
                number=1,
                fields=obj["fields"],
                rows=rows,
                more=False,
                status="ok",
                canRead=True,
            )
            payload = json.dumps(page, ensure_ascii=False)
            write(
                target / f"{i}.part.json",
                dict(
                    format="LeanPayrollKZ.EPF/3",
                    previous="",
                    payload=payload,
                    hash=base64.b64encode(sha256(payload.encode()).digest()).decode(),
                ),
            )
        return scan()

    def test_resume_reconciles_only_after_separate_coverage(self):
        from test_epf_resume import AUDITOR, CONTROL, RUN, USER

        folder = self.folder
        fixture(folder, 2025)
        normal = self.parts(folder, RUN, USER)
        ref = self.parts(folder, CONTROL, AUDITOR)
        control = folder / "reference.json"
        write(control, ref)
        spec = dict(
            format="LeanPayrollKZ.EPF/3",
            sourceSHA256=normal["sourceSHA256"],
            referenceSHA256=digest(control),
            catalogSHA256=digest(CAT),
            run=RUN,
            pageSize=5000,
        )

        def pin():
            write(folder / "epf.json", spec)
            seal(folder)

        pin()
        r = self.report(folder, "--reference", control, packet=RUN)
        self.assertTrue(r["epf"]["coverageMatched"])
        self.assertEqual(r["epf"]["rowCount"], 21)
        self.assertTrue(r["numericMatch"])
        self.assertFalse(r["endToEnd"])
        self.assertIn("synthetic", r["warnings"])
        write(control, normal)
        self.assertEqual(
            self.report(folder, "--reference", control, packet=RUN, rc=2)["error"],
            "epfReferencePin",
        )
        spec["referenceSHA256"] = digest(control)
        pin()
        self.assertEqual(
            self.report(folder, "--reference", control, packet=RUN, rc=2)["error"],
            "epfSelfControl",
        )
        write(control, ref)
        spec["referenceSHA256"] = digest(control)
        pin()
        (folder / RUN / "1.part.json").unlink()
        self.assertEqual(
            self.report(folder, "--reference", control, packet=RUN, rc=2)["error"],
            "epfIncomplete",
        )

    def test_account_month_is_distinct_from_cash_month_and_one_tiyn_is_visible(self):
        f = self.folder
        fixture(f, 2025)
        pay = read(f / "payments.json")
        pay["events"][0]["date"] = 20250203
        write(f / "payments.json", pay)
        controls = read(f / "balances.json")
        controls["accounts"][0]["balance"] = 1
        write(f / "balances.json", controls)
        seal(f)
        r = self.report(f)
        self.assertIn("settlement", r["differentStages"])
        self.assertFalse(r["numericMatch"])
        jan, feb, mar = r["months"]
        self.assertEqual(
            (jan["period"], jan["gross"], jan["net"], jan["ipn"]),
            ("2025-01", 90000000, 76618800, 6182640),
        )
        self.assertEqual(
            (jan["paidForPeriod"], jan["paidByDate"], jan["balance"]),
            (23760000, 0, 52858800),
        )
        self.assertEqual(
            (feb["paidForPeriod"], feb["paidByDate"]), (23760000, 47520000)
        )
        self.assertEqual(mar["paidByDate"], 23760000)
        diffs = r["settlement"]["differences"]
        self.assertTrue(any(d["field"] == "balance" and d["delta"] == 1 for d in diffs))
        self.assertTrue(
            any(d["section"] == "movements" and d["field"] == "date" for d in diffs)
        )
        self.assertNotIn("900101300017", json.dumps(r))

    def test_independent_xml_and_json_changes_are_localised(self):
        for year in (2025, 2026):
            f = self.folder / str(year)
            fixture(f, year)
            if year == 2025:
                path = f / "declaration.xml"
                path.write_bytes(path.read_bytes().replace(b"_05_G>1<", b"_05_G>0<"))
            else:
                path = f / "declaration.json"
                doc = read(path)
                line = doc["fnoContent"]["calculatedIndicators"]["_003"]
                line["I"] += 1
                line["total"] += 1
                write(path, doc)
            self.assertEqual(self.report(f, rc=2)["error"], "changedArtifact")
            seal(f)
            r = self.report(f)
            self.assertEqual(r["differentStages"], ["declaration"])
            self.assertFalse(r["numericMatch"])
            self.assertEqual(
                r["payroll"]["status"], "matched" if year == 2025 else "review"
            )
            self.assertEqual(r["payroll"]["differences"], [])
            self.assertEqual(r["settlement"]["status"], "matched")
            self.assertTrue(r["declaration"]["differences"])

    def series(self, entries, rc=1):
        path = self.folder / "series.json"
        write(path, dict(quarters=entries))
        p = subprocess.run(
            [
                sys.executable,
                "app/epf_chain.py",
                path,
                "--series",
                "--pin",
                digest(path),
            ],
            cwd=ROOT,
            capture_output=True,
            text=True,
            timeout=60,
        )
        self.assertEqual(p.returncode, rc, (p.stderr[-330:], p.stdout[:250]))
        return json.loads(p.stdout)

    def period(self, year, q, parts):
        from test_chain200 import bundle

        folder = self.folder / f"{year}-Q{q}"
        folder.mkdir()
        write(folder / "manifest.json", bundle(folder, parts))
        flatten(folder, year)
        shutil.copy(CAT, folder / "catalog.json")
        return dict(
            manifest=f"{folder.name}/manifest.json",
            pin=digest(folder / "manifest.json"),
            packet=f"{folder.name}/packet.json",
            catalog=f"{folder.name}/catalog.json",
        )

    def test_eight_cumulative_quarters_must_not_duplicate_turnover_or_prove_missing_annexes(
        self,
    ):
        from test_chain200 import through

        entries = []
        for year in [2025, 2026]:
            for q in range(1, 5):
                entries.append(self.period(year, q, through(year, q)))
        r = self.series(entries)
        self.assertEqual(r["status"], "review")
        self.assertFalse(r["endToEnd"])
        self.assertFalse(r["numericMatch"])
        self.assertEqual(len(r["quarters"]), 8)
        self.assertEqual(r["monthCount"], 24)
        self.assertEqual(r["gross"], 720000000)
        self.assertEqual(
            [q["carry"]["status"] for q in r["quarters"]],
            ["noEvidence"] + ["matched"] * 7,
        )
        self.assertEqual(r["quarters"][-1]["months"][0]["period"], "2026-10")
        self.assertEqual(r["quarters"][-1]["epf"]["rowCount"], 36)
        self.assertIn(
            "200.06", r["quarters"][-1]["declaration"]["sectionsWithoutEvidence"]
        )
        self.assertEqual(
            self.series(entries[:1] + entries[2:3], 2)["error"], "wrongPriorScope"
        )
        self.assertEqual(self.series(entries[:1] * 2, 2)["error"], "wrongPriorScope")

    def test_december_debt_paid_in_january_is_not_a_second_accrual(self):
        from test_chain200 import PERSON, through

        old = through(2025, 4)
        old["payments"]["events"].pop()
        control = old["balances"]
        control["movements"].pop()
        control["accounts"][-1].update(
            paid=0, due=23760000, balance=23760000, ipnPaid=0, opvPaid=0, paidIncome=0
        )
        del control["cash"]["2025-12"]
        now = through(2026, 1)
        debt = dict(
            person=PERSON,
            period="2025-12",
            net=23760000,
            opv=3000000,
            ipn=2640000,
            incomeType="wage",
        )
        now["payments"]["opening"] = [debt]
        pay = dict(
            now["payments"]["events"][0], date=20260105, id="debt", period="2025-12"
        )
        now["payments"]["events"].append(pay)
        now["balances"]["movements"].append(pay)
        now["balances"]["accounts"].append(
            dict(now["balances"]["accounts"][0], period="2025-12")
        )
        now["balances"]["cash"]["2026-01"].update(
            paid=47520000, ipn=5280000, opv=6000000, paidIncome=60000000
        )
        now["declaration"]["fnoContent"]["calculatedIndicators"]["_001"] = dict(
            I=52800, II=26400, III=26400, total=105600
        )

        a = self.period(2025, 4, old)
        b = self.period(2026, 1, now)
        r = self.series([a, b])
        jan = r["quarters"][1]
        self.assertEqual(jan["carry"]["status"], "matched")
        self.assertEqual(jan["carry"]["compared"], 1)
        self.assertEqual(jan["settlement"]["status"], "matched")
        self.assertEqual(jan["months"][0]["net"], 23760000)
        self.assertEqual(jan["months"][0]["paidByDate"], 47520000)
        self.assertEqual(jan["months"][0]["priorPaidByDate"], 23760000)
        self.assertEqual(jan["declaration"]["differences"], [])
        folder = self.folder / "2026-Q1"
        pay = read(folder / "payments.json")
        pay["opening"][0]["net"] += 1
        write(folder / "payments.json", pay)
        seal(folder)
        b["pin"] = digest(folder / "manifest.json")
        r = self.series([a, b])
        self.assertEqual(r["status"], "different")
        self.assertIn("carry", r["quarters"][1]["differentStages"])

    def test_cumulative_export_does_not_hide_a_prior_date_change(self):
        from test_chain200 import through

        a = self.period(2026, 1, through(2026, 1))
        nxt = through(2026, 2)
        for doc in (nxt["payments"]["events"], nxt["balances"]["movements"]):
            doc[0]["date"] = 20260121
        b = self.period(2026, 2, nxt)
        r = self.series([a, b])
        self.assertEqual(r["status"], "different")
        self.assertEqual(
            r["quarters"][1]["carry"]["differences"],
            [dict(field="events", period=202603)],
        )

    def test_lean_compares_accounts_and_movement_ids_before_aggregation(self):
        from test_payroll import compute

        control = read(EX / "chain200/2025/balances.json")
        actual = read(EX / "chain200/2025/balances.json")
        actual["journal"] = actual.pop("movements")
        control["accounts"][0]["net"] += 1
        control["accounts"][1]["net"] -= 1
        control["accounts"].reverse()
        control["movements"][0]["date"] += 1
        control["movements"].reverse()
        control["cash"]["2025-01"]["returned"] = False
        data = dict(actual=actual, control=control)
        report = compute(dict(mode="rules", op="chainBalances", data=data))["result"]
        self.assertEqual(report["status"], "different")
        self.assertEqual(report["compared"], 98)
        self.assertEqual(report["movementRows"], 3)
        self.assertEqual(
            [d["delta"] for d in report["differences"] if d["field"] == "net"], [1, -1]
        )
        self.assertEqual(report["differences"][-2]["reason"], "missingOrInvalid")
        self.assertEqual(
            report["differences"][-1], dict(section="movements", row=1, field="date")
        )
        self.assertNotIn("900101300017", json.dumps(report))

    def test_partial_refund_belongs_to_original_account_but_later_bank_month(self):
        f = self.folder
        fixture(f, 2025)
        pay = read(f / "payments.json")
        pay["events"].append(
            dict(
                id="R1",
                kind="return",
                date=20250205,
                reference="P1",
                amount=100000,
                period="2025-01",
                person="900101300017",
                paidIncome=0,
                ipn=0,
                opv=0,
            )
        )
        write(f / "payments.json", pay)
        seal(f)
        result = self.report(f)
        jan, feb, _ = result["months"]
        self.assertEqual(jan["returnedForPeriod"], 100000)
        self.assertEqual(jan["balance"], 52958800)
        self.assertEqual(feb["priorReturnedByDate"], 100000)
        self.assertEqual(feb["returnedByDate"], 100000)
        self.assertEqual(result["differentStages"], ["settlement", "declaration"])
        self.assertEqual(
            {
                (d["line"], d["slot"], d["delta"])
                for d in result["declaration"]["differences"]
            },
            {("200.01.004", "value", -1000), ("200.05", "R", -1000)},
        )
        self.assertIn(
            "missingMovement", [d["field"] for d in result["settlement"]["differences"]]
        )

    def test_mixed_sources_scope_and_missing_movements_cannot_confirm(self):
        f = self.folder
        fixture(f, 2025)
        path = f / "manifest.json"
        m = read(path)
        m["files"]["snapshot"] = m["files"]["epf"]
        write(path, m)
        self.assertEqual(self.report(f, rc=2)["error"], "invalidRoles")
        del m["files"]["snapshot"]
        write(path, m)
        control = read(f / "balances.json")
        del control["movements"]
        write(f / "balances.json", control)
        seal(f)
        report = self.report(f)
        self.assertIn("missingPaymentControls", report["warnings"])
        self.assertFalse(report["numericMatch"])
        spec = read(f / "epf.json")
        spec["catalogSHA256"] = "0" * 64
        write(f / "epf.json", spec)
        seal(f)
        self.assertEqual(self.report(f, rc=2)["error"], "epfCatalogChanged")

    def test_posted_accrual_propagates_to_net_debt_and_the_branch_return(self):
        f = self.folder
        fixture(f, 2025)
        packet = read(f / "packet.json")
        packet["objects"][0]["rows"][0]["Результат"] = "251000.00"
        write(f / "packet.json", packet)
        spec = read(f / "epf.json")
        spec["sourceSHA256"] = digest(f / "packet.json")
        write(f / "epf.json", spec)
        seal(f)
        r = self.report(f)
        self.assertEqual(r["differentStages"], ["payroll", "settlement", "declaration"])
        self.assertFalse(r["numericMatch"])
        # Extra 1,000 KZT less 100 OPV, 20 VOSMS and 88 IPN leaves 792.
        self.assertEqual(r["months"][0]["net"], 76618800 + 79200)
        self.assertEqual(r["settlement"]["totals"]["balance"], 158576400 + 79200)
        self.assertTrue(
            any(
                d["line"] == "200.03.004" and d["slot"] == "I" and d["delta"] == -52
                for d in r["declaration"]["differences"]
            )
        )
