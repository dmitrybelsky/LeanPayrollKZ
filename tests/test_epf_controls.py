"""Black-box EPF/4 -> pinned P105 bundle -> Lean reconciliation."""

import base64
import json
import subprocess
import sys
import tempfile
import unittest
from pathlib import Path
from uuid import UUID

from epf_examples import CAT, ROOT, digest, fixture, read, write

DOC = "Document_ВедомостьВБанк.Зарплата"
REG = "AccumulationRegister_ВзаиморасчетыССотрудниками"
FORM = "Document_РегламентированныйОтчет"


def uid(n):
    return str(UUID(int=n))


def cli(*args, rc=0):
    p = subprocess.run(
        [sys.executable, *args], capture_output=True, text=True, cwd=ROOT, timeout=40
    )
    if p.returncode != rc or p.stderr:
        raise AssertionError((p.returncode, p.stdout[:350], p.stderr[-350:]))
    return json.loads(p.stdout)


class Controls(unittest.TestCase):
    def setUp(self):
        tmp = tempfile.TemporaryDirectory()
        self.addCleanup(tmp.cleanup)
        self.root = Path(tmp.name)

    def sample(self, year, quarter=None):
        if quarter:
            from test_chain200 import bundle, through
            from epf_examples import flatten

            f = self.root / f"{year}-Q{quarter}"
            f.mkdir()
            write(f / "manifest.json", bundle(f, through(year, quarter)))
            flatten(f, year)
        else:
            f = self.root / str(year)
            fixture(f, year)
        config = read(f / "config.json")
        profile = dict(
            base="DEMO",
            evidence="synthetic",
            config=config,
            epf=read(f / "epf.json"),
            asOf=read(f / "payments.json")["asOf"],
            liquidation=quarter is None,
        )
        if (f / "allocations.json").exists():
            profile["allocations"] = read(f / "allocations.json")
        write(f / "profile.json", profile)
        task = cli("app/epf_controls.py", f / "profile.json", "--task")
        rows = []
        for m in range(1, config["stop"] % 100 + 1):
            a = dict(
                ref=uid(100 + m),
                line=1,
                employee=uid(10),
                month=year * 100 + m,
                date=year * 10000 + 100 * m + 20,
                amount="237600.00",
                ipn="26400",
                opv="30000",
                paidIncome="300000",
                kind="payment",
            )
            rows.extend(
                [dict(a, role="bank", source=DOC), dict(a, role="ledger", source=REG)]
            )
            for k, v in enumerate(
                ["237600"]
                if quarter
                else ["237600", "270000", "258588" if year == 2025 else "861864"]
            ):
                base = dict(
                    source=REG, employee=uid(10 + k), month=year * 100 + m, amount=v
                )
                rows.append(
                    dict(
                        base,
                        role="ledger",
                        kind="accrual",
                        ref=uid(200 + 10 * m + k),
                        line=1,
                        date=year * 10000 + 100 * m + 1,
                    )
                )
                if k:
                    rows.append(dict(base, role="closing"))
        raw = (
            f / ("declaration.xml" if year == 2025 else "declaration.json")
        ).read_bytes()
        rows.append(
            dict(
                role="form",
                source=FORM,
                ref=uid(55),
                body=base64.b64encode(raw).decode(),
            )
        )
        sources = [
            dict(role=r, source=s, status="ok", count=sum(x["role"] == r for x in rows))
            for r, s in [
                ("bank", DOC),
                ("ledger", REG),
                ("opening", REG),
                ("closing", REG),
                ("form", FORM),
            ]
        ]
        return f, [
            dict(
                format="LeanPayrollKZ.EPF/4",
                task=task,
                run=uid(67),
                reader=uid(68),
                mode="begin",
            ),
            *rows,
            dict(mode="end", sources=sources, run=uid(67), count=len(rows)),
        ]

    def collect(self, f, frames, rc=0):
        src = f / "export.jsonl"
        src.write_text(
            "".join(json.dumps(x, ensure_ascii=False) + "\n" for x in frames),
            encoding="utf-8-sig",
        )
        return cli(
            "app/epf_controls.py",
            f / "profile.json",
            "--packet",
            src,
            "--pin",
            digest(src),
            "--out",
            f / "out",
            rc=rc,
        )

    def test_export_into_actual_epf_chain(self):
        for year in (2025, 2026):
            f, frames = self.sample(year)
            doc = "declaration.xml" if year == 2025 else "declaration.json"
            original = (f / doc).read_bytes()
            for name in ["manifest.json", "balances.json", "payments.json", doc]:
                (f / name).unlink()
            audit = self.collect(f, frames)
            out = f / "out"
            self.assertEqual(audit["sections"], [f"200.0{i}" for i in range(7)])
            self.assertEqual((out / doc).read_bytes(), original)
            self.assertEqual(audit["manifestSHA256"], digest(out / "manifest.json"))
            self.assertEqual(len(read(out / "balances.json")["accounts"]), 9)
            self.assertEqual(len(read(out / "payments.json")["events"]), 3)
            report = cli(
                "app/epf_chain.py",
                out / "manifest.json",
                "--pin",
                audit["manifestSHA256"],
                "--packet",
                f / "packet.json",
                "--catalog",
                CAT,
                rc=1,
            )
            self.assertTrue(report["numericMatch"])
            self.assertEqual(report["settlement"]["differences"], [])
            self.assertEqual(report["declaration"]["compared"], 134)
            self.assertFalse(report["endToEnd"])
            self.assertIn("epfControlsVisibilityUnverified", report["warnings"])

    @staticmethod
    def extend(frames, *items):
        for item in items:
            frames.insert(-1, item)
            frames[-1]["count"] += 1
            next(s for s in frames[-1]["sources"] if s["role"] == item["role"])[
                "count"
            ] += 1

    def test_opening_after_payment_and_month_boundary(self):
        f, frames = self.sample(2026)
        a = dict(employee=uid(10), month=202512)
        paid = dict(
            a,
            kind="payment",
            ref=uid(600),
            date=20260101,
            line=1,
            amount="8.19",
            ipn="0",
            opv="0",
            paidIncome="8.19",
        )
        self.extend(
            frames,
            dict(paid, role="bank", source=DOC),
            dict(paid, role="ledger", source=REG),
            dict(a, role="closing", source=REG, amount="-0.18"),
            dict(a, role="opening", source=REG, amount="8.01", ipn="0", opv="0"),
        )
        self.collect(f, frames)
        account = next(
            a
            for a in read(f / "out/balances.json")["accounts"]
            if a["period"] == "2025-12"
        )
        self.assertEqual(
            [account[k] for k in ("net", "paid", "balance", "overpaid")],
            [801, 819, -18, 18],
        )
        self.assertEqual(read(f / "out/payments.json")["opening"][0]["net"], 801)

    def test_report_selection_and_control_scope(self):
        from copy import deepcopy

        f, src = self.sample(2026)
        for change, code in [
            (lambda x: x[-1]["sources"][0].update(status="denied"), "epfControlAccess"),
            (lambda x: x[-1]["sources"].pop(2), "epfMissingControl"),
            (lambda x: x[-1]["sources"][1].update(count=0), "epfControlCount"),
            (
                lambda x: x[-1]["sources"][2].update(source=REG + "2"),
                "epfBalanceSource",
            ),
            (lambda x: x[0]["task"].update(start=202501), "epfControlScope"),
            (lambda x: x[1].update(date=20260401), "epfControlDate"),
            (lambda x: x[1].update(amount="12.001"), "epfAmount"),
            (lambda x: x[1].update(employee=uid(999)), "invalidControlExport"),
            (lambda x: self.extend(x, x[1]), "epfDuplicateMovement"),
            (lambda x: self.extend(x, x[-2]), "epfReportSelection"),
            (lambda x: x.pop(), "epfControlEnd"),
        ]:
            with self.subTest(code=code):
                a = deepcopy(src)
                change(a)
                self.assertEqual(self.collect(f, a, 2)["error"], code)
                self.assertFalse((f / "out").exists())

    def test_register_selection_bound_to_packet(self):
        f, a = self.sample(2025)
        p = read(f / "profile.json")
        p["register"] = "ЗарплатаКВыплате"
        write(f / "profile.json", p)
        a[0]["task"] = cli("app/epf_controls.py", f / "profile.json", "--task")
        self.assertEqual(self.collect(f, a, 2)["error"], "epfBalanceSource")

    def test_one_tiyn_and_document_date_fallback(self):
        f, a = self.sample(2025)
        a[-1]["sources"][0]["dateField"] = "Д.Ссылка.Дата"
        next(r for r in a if r.get("role") == "closing")["amount"] = "270000.01"
        export = self.collect(f, a)
        report = cli(
            "app/epf_chain.py",
            f / "out/manifest.json",
            "--pin",
            export["manifestSHA256"],
            "--packet",
            f / "packet.json",
            "--catalog",
            CAT,
            rc=1,
        )
        self.assertFalse(report["numericMatch"])
        self.assertTrue(report["settlement"]["differences"])
        self.assertIn("documentDateOnly", report["warnings"])
        self.assertEqual(
            report["epf"]["controls"]["sha256"], digest(f / "export.jsonl")
        )

    def test_omitted_annex_and_foreign_quarter(self):
        f, a = self.sample(2026)
        doc = read(f / "declaration.json")

        def replace():
            a[-2]["body"] = base64.b64encode(json.dumps(doc).encode()).decode()

        doc["periodValue"] = 2
        replace()
        self.assertEqual(self.collect(f, a, 2)["error"], "epfReportScope")
        doc["periodValue"] = read(f / "declaration.json")["periodValue"]
        doc["fnoContent"]["application_05"] = []
        replace()
        self.assertEqual(self.collect(f, a)["missingSections"], ["200.05"])
        self.assertEqual(read(f / "out/declaration.json"), doc)

    def test_two_readers_no_self_control(self):
        f, a = self.sample(2025)
        packet = f / "reader.jsonl"
        packet.write_text("".join(json.dumps(x) + "\n" for x in a))
        peer = f / "peer.jsonl"

        def check(rc):
            peer.write_text("".join(json.dumps(x) + "\n" for x in a))
            return cli(
                "app/epf_controls.py",
                f / "profile.json",
                "--packet",
                packet,
                "--pin",
                digest(packet),
                "--control",
                peer,
                "--control-pin",
                digest(peer),
                "--out",
                f / "out",
                rc=rc,
            )

        a[0]["run"] = a[-1]["run"] = uid(12345)
        self.assertEqual(check(2)["error"], "epfSelfControl")
        a[0]["reader"] = uid(12346)
        a[1]["line"] = 2
        self.assertEqual(check(2)["error"], "epfCoverageMismatch")
        a[1]["line"] = 1
        a[1:-1] = reversed(a[1:-1])
        self.assertTrue(check(0)["coverageMatched"])

    def test_split_payment_then_partial_return(self):
        f, a = self.sample(2026)
        for i in [1, 2]:
            e = a[i]
            e.update(amount="118800.00", ipn="13200", opv="15000", paidIncome="150000")
            self.extend(
                a,
                dict(e, line=2),
                dict(e, ref=uid(501), kind="return", reference=e["ref"], date=20260201),
            )
        self.extend(
            a,
            dict(
                role="closing",
                source=REG,
                employee=uid(10),
                month=202601,
                amount="118800",
            ),
        )
        self.collect(f, a)
        events = read(f / "out/payments.json")["events"]
        self.assertEqual(len(events), 4)
        refund = next(e for e in events if e["kind"] == "return")
        self.assertEqual(refund["period"], "2026-01")
        self.assertEqual(
            next(e["amount"] for e in events if e["id"] == refund["reference"]),
            23760000,
        )
        account = next(
            r
            for r in read(f / "out/balances.json")["accounts"]
            if r["paid"] and r["period"] == "2026-01"
        )
        self.assertEqual((account["returned"], account["due"]), (11880000, 11880000))

    def test_missing_tax_components_and_bad_precision(self):
        f, a = self.sample(2025)
        a[1].pop("ipn")
        a[1]["opv"] = "1.333"
        self.assertEqual(self.collect(f, a, 2)["error"], "epfAmount")
        a[1]["opv"] = "1.33"
        audit = self.collect(f, a)
        self.assertIn("missingAllocation", audit["issues"])
        self.assertNotIn("ipn", read(f / "out/payments.json")["events"][0])

    def test_pin_and_no_overwrite(self):
        f, a = self.sample(2026)
        audit = self.collect(f, a)
        self.assertEqual(self.collect(f, a, 2)["error"], "epfOutputExists")
        res = cli(
            "app/epf_controls.py",
            f / "profile.json",
            "--packet",
            f / "export.jsonl",
            "--pin",
            "0" * 64,
            "--out",
            f / "new",
            rc=2,
        )
        self.assertEqual(res["error"], "epfControlPin")
        self.assertEqual(audit["manifestSHA256"], digest(f / "out/manifest.json"))
        self.assertFalse((f / "new").exists())

    def test_unsupported_report_and_access_diagnosis(self):
        f, a = self.sample(2025)
        a[-1]["sources"][-1]["status"] = "unsupportedStorage"
        result = self.collect(f, a, 2)
        self.assertEqual(result["error"], "epfControlAccess")
        self.assertEqual(
            result["blocked"], [dict(role="form", status="unsupportedStorage")]
        )
        self.assertNotIn(a[-2]["ref"], str(result))

    def test_all_quarter_cutoffs_and_liquidation(self):
        f, _ = self.sample(2026)
        p = read(f / "profile.json")
        p["liquidation"] = False
        for year in [2025, 2026]:
            for q, day in enumerate((31, 30, 30, 31), 1):
                stop = year * 100 + q * 3
                p["config"].update(start=stop - 2, stop=stop)
                p["asOf"] = stop * 100 + day
                write(f / "profile.json", p)
                self.assertEqual(
                    cli("app/epf_controls.py", f / "profile.json", "--task")["quarter"],
                    f"{year}-Q{q}",
                )
        p["asOf"] -= 1
        write(f / "profile.json", p)
        self.assertEqual(
            cli("app/epf_controls.py", f / "profile.json", "--task", rc=2)["error"],
            "epfQuarter",
        )

    def test_eight_year_to_date_exports(self):
        for year in (2025, 2026):
            for q in range(1, 5):
                with self.subTest(year=year, quarter=q):
                    f, a = self.sample(year, q)
                    result = self.collect(f, a)
                    self.assertEqual(result["events"], 3 * q)
                    self.assertIn("200.06", result["missingSections"])
                    r = cli(
                        "app/epf_chain.py",
                        f / "out/manifest.json",
                        "--pin",
                        result["manifestSHA256"],
                        "--packet",
                        f / "packet.json",
                        "--catalog",
                        CAT,
                        rc=1,
                    )
                    self.assertEqual(r["quarter"], f"{year}-Q{q}")
                    self.assertEqual(r["settlement"]["differences"], [])
                    self.assertFalse(r["endToEnd"])
