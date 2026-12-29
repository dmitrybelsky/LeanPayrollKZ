"""Public EPF recovery and visibility report contract."""

import base64
import hashlib
import json
import subprocess
import sys
import tempfile
import unittest
from pathlib import Path

from test_epf import ROOT
from test_epf_batch import DIR, load_example

RUN = "11111111-1111-4111-8111-111111111111"
USER = "22222222-2222-4222-8222-222222222222"
CONTROL = "33333333-3333-4333-8333-333333333333"
AUDITOR = "44444444-4444-4444-8444-444444444444"
DOC = "Document_НачислениеЗарплатыИВзносов.Начисления"
REG = "AccumulationRegister_Расчеты"


class Recovery(unittest.TestCase):
    def setUp(self):
        self.temp = tempfile.TemporaryDirectory()
        self.addCleanup(self.temp.cleanup)
        self.root = Path(self.temp.name)
        self.folder = self.root / "parts"
        self.folder.mkdir()
        self.blank = self.root / "blank"
        self.blank.mkdir()
        self.scopes = {}

    def report(self, *args, year=2025, run=RUN, folder=None, rc=1):
        p = subprocess.run(
            [
                sys.executable,
                "app/zup_resume.py",
                folder or self.folder,
                "--run",
                run,
                "--catalog",
                DIR / "catalog.json",
                "--config",
                DIR / f"auto-{year}.json",
                "--page-size",
                "1",
                *args,
            ],
            cwd=ROOT,
            text=True,
            capture_output=True,
        )
        self.assertEqual(p.returncode, rc, (p.stdout[:230], p.stderr[-260:]))
        return json.loads(p.stdout)

    def test_empty_folder_produces_scope_bound_tasks(self):
        for year, m in [(2025, 202501), (2026, 202612)]:
            result = self.report(year=year)
            self.assertEqual(result["status"], "incomplete")
            self.assertEqual(result["task"]["run"], RUN)
            self.assertEqual(result["task"]["snapshot"], f"synthetic-{year}")
            self.assertEqual(
                result["task"]["jobs"],
                [dict(month=m, selector=k, number=1, previous="") for k in (DOC, REG)],
            )
            self.assertNotIn("comparison", result)

    def put(
        self,
        source,
        n,
        *,
        year=2025,
        folder=None,
        run=RUN,
        reader=USER,
        prev="",
        filename=None,
        status="ok",
        patch=None,
        rowpatch=None,
    ):
        if year not in self.scopes:
            self.scopes[year] = self.report(year=year, folder=self.blank)["task"][
                "scope"
            ]
        data = load_example(f"data-{year}")
        src = data["objects"][source]
        rows = [src["rows"][n - 1] | (rowpatch or {})] if status == "ok" else []
        page = dict(
            run=run,
            scopeId=self.scopes[year]["scopeId"],
            snapshot=f"synthetic-{year}",
            configuration=data["configuration"],
            release=data["release"],
            platform=data["platform"],
            organization=data["organization"],
            reader=reader,
            selector=[DOC, REG][source],
            month=data["start"],
            number=n,
            pageSize=1,
            fields=src["fields"],
            rows=rows,
            more=status == "ok" and n < src["count"],
            status=status,
            canRead=status != "denied",
        ) | (patch or {})
        raw = json.dumps(page, ensure_ascii=False, separators=(",", ":"))
        digest = base64.b64encode(
            hashlib.sha256((prev + raw).encode()).digest()
        ).decode()
        f = (folder or self.folder) / (filename or f"{source}-{n}.part.json")
        f.write_text(
            json.dumps(
                dict(
                    format="LeanPayrollKZ.EPF/3",
                    previous=prev,
                    hash=digest,
                    payload=raw,
                ),
                ensure_ascii=False,
            )
        )
        return digest

    def test_restart_inside_a_document_and_idempotent_redelivery(self):
        first = self.put(0, 1)
        self.put(0, 1, filename="again.part.json")
        self.put(1, 1)
        r = self.report()
        self.assertEqual(
            r["task"]["jobs"],
            [dict(month=202501, selector=DOC, number=2, previous=first)],
        )
        self.assertEqual(r["task"]["reader"], USER)
        self.put(0, 2, prev=first)
        r = self.report()
        self.assertEqual((r["status"], r["rowCount"]), ("unverified", 3))
        self.assertEqual(r["duplicateParts"], 1)
        self.assertFalse(r["payrollVerified"])

    def complete(self, **kw):
        h = self.put(0, 1, **kw)
        self.put(0, 2, prev=h, **kw)
        self.put(1, 1, **kw)

    def test_mixed_reader_changed_scope_and_corruption(self):
        first = self.put(0, 1)
        for kwargs, reason in [
            (dict(reader=AUDITOR), "epfReaderChanged"),
            (dict(run=CONTROL), "epfMixedExport"),
            (dict(patch={"snapshot": "different"}), "epfResumeScope"),
            (dict(prev="bad"), "epfPartChain"),
            (dict(rowpatch={"LineNumber": 1}), "epfDuplicateRow"),
        ]:
            with self.subTest(reason=reason):
                self.put(0, 2, **(dict(prev=first) | kwargs))
                self.assertEqual(self.report(rc=2)["error"], reason)
        f = self.folder / "0-2.part.json"
        f.write_text(f.read_text().replace("114999.99", "114999.98"))
        self.assertEqual(self.report(rc=2)["error"], "epfPartHash")

    def test_right_denied_query_error_and_visible_zero_are_different(self):
        first = self.put(0, 1)
        self.put(0, 2, prev=first)
        for state in ("denied", "query", "empty"):
            self.put(
                1,
                1,
                status=state,
                patch={"status": "ok" if state == "empty" else state},
            )
            result = self.report()
            self.assertEqual(
                result["status"], "unverified" if state == "empty" else "blocked"
            )
            self.assertEqual(result["coverage"][1]["access"], state)
            self.assertNotIn("comparison", result)
        self.put(1, 1, patch={"canRead": False})
        self.assertEqual(self.report(rc=2)["error"], "epfRightsConflict")

    def reference(self, year=2025, reader=AUDITOR):
        refdir = self.root / "audit"
        refdir.mkdir(exist_ok=True)
        self.complete(folder=refdir, year=year, run=CONTROL, reader=reader)
        r = self.report(folder=refdir, run=CONTROL, year=year)
        ref = self.root / "reference.json"
        ref.write_text(json.dumps(r))
        return [
            "--reference",
            ref,
            "--pin",
            hashlib.sha256(ref.read_bytes()).hexdigest(),
        ]

    def test_independent_control_precedes_calculation(self):
        for year in (2025, 2026):
            args = self.reference(year)
            self.complete(year=year)
            r = self.report(*args, year=year, rc=0)
            self.assertEqual(r["status"], "matched")
            self.assertTrue(r["coverageMatched"])
            self.assertFalse(r["payrollVerified"])
            self.assertEqual(r["comparison"]["totals"]["gross"], 30000000)
            for patch, issue in [
                (dict(Recorder=RUN), "keyMismatch"),
                (dict(ИПН="26401"), "contentMismatch"),
            ]:
                self.put(1, 1, year=year, rowpatch=patch)
                r = self.report(*args, year=year)
                self.assertIn(issue, r["coverage"][1]["issues"])
                self.assertNotIn("comparison", r)
            self.put(1, 1, year=year, status="empty", patch={"status": "ok"})
            self.assertIn(
                "rowCountMismatch",
                self.report(*args, year=year)["coverage"][1]["issues"],
            )

    def test_self_control_and_unpinned_reference_refused(self):
        self.complete()
        args = self.reference(reader=USER)
        self.assertEqual(self.report(*args, rc=2)["error"], "epfSelfControl")
        self.assertEqual(self.report(*args[:2], rc=2)["error"], "epfReferencePin")
        self.assertEqual(
            self.report(*args[:-1], "a" * 64, rc=2)["error"], "epfReferencePin"
        )

    def test_truncated_last_download_offers_the_missing_page(self):
        first = self.put(0, 1)
        self.put(1, 1)
        (self.folder / "0-2.part.json").write_bytes(b'{"format":"LeanPayroll')
        r = self.report()
        self.assertEqual(r["damaged"], ["0-2.part.json"])
        self.assertEqual(
            r["task"]["jobs"],
            [dict(selector=DOC, number=2, month=202501, previous=first)],
        )
        self.assertNotIn("comparison", r)

    def test_plan_is_pinned_even_if_the_same_month_is_still_requested(self):
        self.put(0, 1)
        changed = load_example("auto-2025")
        changed["stop"] = 202602
        f = self.root / "wider.json"
        f.write_text(json.dumps(changed))
        self.assertEqual(self.report("--config", f, rc=2)["error"], "epfResumeScope")
        (self.folder / "0-1.part.json").unlink()
        r = self.report("--config", f)
        self.assertEqual(len(r["task"]["jobs"]), 28)
        self.assertEqual(r["task"]["jobs"][-1]["month"], 202602)
