"""Exercise the public adapter with synthetic, independently specified controls."""

import json
import os
import subprocess
import sys
import tempfile
import unittest
from contextlib import contextmanager
from http.server import BaseHTTPRequestHandler, HTTPServer
from pathlib import Path
from threading import Thread
from urllib.parse import unquote, urlsplit

from test_payroll import ROOT

DOC = "Document_НачислениеЗарплаты"
REG = "AccumulationRegister_Расчеты"
EX = ROOT / "examples" / "zup-adapter"


def run(config, source=None, *args, url=None):
    with tempfile.TemporaryDirectory() as tmp:
        path = Path(tmp) / "snapshot.json"
        env = {k: v for k, v in os.environ.items() if not k.startswith("ZUP_ODATA_")}
        if url:
            env["ZUP_ODATA_URL"] = url
            mode = ["--live"]
        else:
            path.write_text(json.dumps(source))
            mode = ["--snapshot", path]
        proc = subprocess.run(
            [sys.executable, ROOT / "app/zup_adapter.py", *mode, *args],
            env=env,
            input=json.dumps(config),
            text=True,
            capture_output=True,
            timeout=15,
        )
        if not proc.stdout or proc.stderr:
            raise AssertionError(proc.stderr[:450])
        return json.loads(proc.stdout)


class Adapter(unittest.TestCase):
    def setUp(self):
        self.config = json.loads((EX / "config.json").read_text())
        self.data = json.loads((EX / "snapshot.json").read_text())
        self.doc = self.data[DOC]["value"][0]
        self.control = self.data[REG]["value"][0]

    def test_record_set_and_completeness(self):
        spec = self.config["sources"][1]
        spec.update(
            table="RecordSet",
            order=["Recorder"],
            scope="lines",
            expectedRows=1,
            expectedLines=2,
            signs={"Receipt": 1, "Expense": -1},
        )
        receipt = dict(self.control, RecordType="Receipt", ИПН="26400.01")
        expense = dict(
            self.control,
            RecordType="Expense",
            LineNumber=2,
            **{v: 0 for v in spec["metrics"].values()},
        )
        expense["ИПН"] = "0.01"
        self.data[REG]["value"] = [dict(Recorder="D1", RecordSet=[receipt, expense])]
        result = run(self.config, self.data)
        self.assertEqual(result["status"], "matched")
        self.assertEqual(result["audit"][REG]["sourceLines"], 2)
        self.config["requiredMetrics"] = ["taxable", "basic_deduction"]
        self.assertEqual(run(self.config, self.data)["status"], "partial")
        receipt["ИПН"] = 26400
        self.data[REG]["value"][0]["RecordSet"].pop()
        self.assertEqual(run(self.config, self.data)["error"], "sourceLineMismatch")

    def test_60_months_control(self):
        self.config["stop"] = 202712
        months = self.config["employees"][0]["ledger"]["months"]
        template = months.pop()
        docs, regs = [], []
        for y, opvr, sn, so in [
            (2023, 0, 15630, 9450),
            (2024, 4500, 15630, 9450),
            (2025, 7500, 15540, 13500),
            (2026, 10500, 15840, 13500),
            (2027, 13500, 15840, 13500),
        ]:
            for m in range(1, 13):
                ym = f"{y}-{m:02}"
                months.append(dict(template, month=y * 100 + m))
                docs.append(dict(self.doc, Ref_Key=ym, МесяцНачисления=ym + "-01"))
                regs.append(
                    dict(
                        self.control,
                        Recorder=ym,
                        МесяцНачисления=ym + "-01",
                        ОПВР=opvr,
                        СН=sn,
                        СО=so,
                        Затраты=309000 + opvr + sn + so,
                    )
                )
        self.data[DOC]["value"] = docs[::-1]
        self.data[REG]["value"] = regs
        result = run(self.config, self.data)
        self.assertEqual((result["status"], result["compared"]), ("matched", 60))
        self.assertEqual(result["totals"]["gross"], 1800000000)

    def test_multiple_registers_missing_metric_is_explicit(self):
        extra = "CalculationRegister_ИПН"
        spec = self.config["sources"][1]
        self.config["sources"].append(
            dict(spec, entity=extra, metrics={"ipn": spec["metrics"].pop("ipn")})
        )
        self.data[extra] = {"value": []}
        result = run(self.config, self.data)
        self.assertEqual(result["status"], "different")
        self.assertEqual(result["differences"][0]["field"], "ipn")
        self.assertIsNone(result["differences"][0]["zup"])
        self.data[extra]["value"].append(self.control)
        self.assertEqual(run(self.config, self.data)["status"], "matched")

    def test_malformed_count_and_inconsistent_document_version(self):
        self.data[REG]["odata.count"] = True
        self.assertIn("error", run(self.config, self.data))
        del self.data[REG]["odata.count"]
        self.config["sources"][0]["order"].append("DataVersion")
        self.doc["DataVersion"] = "1"
        self.data[DOC]["value"].append(dict(self.doc, DataVersion="2", Posted=False))
        self.assertEqual(run(self.config, self.data)["error"], "duplicateSourceKey")

    def test_document_to_lean_and_independent_register(self):
        result = run(self.config, self.data)
        self.assertEqual(result["status"], "matched")
        self.assertEqual(result["rows"][0]["gross"], 30000000)
        self.assertEqual(result["rows"][0]["net"], 23760000)
        self.assertEqual(result["rows"][0]["sn"], 1563000)
        self.control["ИПН"] = "26400.01"
        result = run(self.config, self.data)
        self.assertEqual(result["status"], "different")
        self.assertEqual(result["rows"][0]["ipn"], 2640000)
        self.assertEqual(
            [(d["field"], d["delta"]) for d in result["differences"]], [("ipn", 1)]
        )

    def test_exclusions_reversals_and_duplicate(self):
        docs = self.data[DOC]["value"]
        docs += [
            dict(self.doc, Ref_Key="D2", Posted=False),
            dict(self.doc, Ref_Key="D3", DeletionMark=True),
            dict(self.doc, Ref_Key="D4", Организация_Key="O2"),
            dict(self.doc, Ref_Key="D5", МесяцНачисления="2022-12-01"),
        ]
        docs.append(
            dict(
                self.doc,
                Ref_Key="D6",
                Начисления=[dict(LineNumber=1, Сотрудник_Key="E1", Результат="-0.01")],
            )
        )
        self.data[REG]["value"].append(dict(self.control, Active=False, LineNumber=2))
        out = run(self.config, self.data)
        self.assertEqual(out["rows"][0]["gross"], 29999999)
        self.assertEqual(out["audit"][DOC]["accepted"], 3)
        self.assertEqual(out["audit"][REG]["accepted"], 1)
        docs.append(docs[-1])
        self.assertEqual(run(self.config, self.data)["error"], "duplicateSourceKey")

    def test_incomplete_or_invalid_source_never_matches(self):
        del self.config["sources"][1]["metrics"]["sn"]
        self.assertEqual(run(self.config, self.data)["status"], "partial")
        self.data[REG]["value"] = []
        result = run(self.config, self.data)
        self.assertEqual(result["differences"][0]["field"], "missingZup")
        self.doc["Posted"] = False
        self.assertEqual(run(self.config, self.data)["error"], "missingAccrual")
        self.doc["Posted"] = "false"
        self.assertIn("error", run(self.config, self.data))

    def test_two_contracts_one_month_and_export(self):
        emp = self.config["employees"][0]
        emp["refs"]["E2"] = {"department": "B", "contract": "C2"}
        self.doc["Начисления"][1]["Сотрудник_Key"] = "E2"
        self.control["Начислено"] = 250000
        self.data[REG]["value"].append(
            dict(self.control, LineNumber=2, Сотрудник_Key="E2", Начислено=50000)
        )
        self.config["sources"][1]["metrics"] = {"gross": "Начислено"}
        result = run(self.config, self.data)
        self.assertEqual((result["status"], result["compared"]), ("partial", 2))
        self.assertEqual(result["rows"][0]["gross"], 30000000)
        self.assertEqual(result["byContract"]["C2"]["gross"], 5000000)
        data = run(self.config, self.data, "--register")
        self.assertEqual(set(data), {"organization", "employees"})
        month = data["employees"][0]["ledger"]["months"][0]
        self.assertEqual(sum(x["gross"] for x in month["contracts"]), 30000000)
        self.assertNotIn("gross", month)

    def test_unsafe_snapshot_and_input_rejected(self):
        for case in (
            "unknown",
            "duplicate",
            "scope",
            "manual",
            "precision",
            "next",
            "period",
            "truncation",
            "direction",
        ):
            self.setUp()
            if case == "unknown":
                self.doc["Начисления"][0]["Сотрудник_Key"] = "E4"
            if case == "duplicate":
                self.config["sources"].append(self.config["sources"][1])
            if case == "scope":
                self.config["sources"][1]["entity"] = "Document_Other"
            if case == "manual":
                self.config["employees"][0]["ledger"]["months"][0]["gross"] = 100
            if case == "precision":
                self.doc["Начисления"][0]["Результат"] = "250000.001"
            if case == "next":
                self.data[REG]["odata.nextLink"] = "?next"
            if case == "period":
                self.config["start"] = 202212
            if case == "truncation":
                self.config["sources"][0]["expectedRows"] = 2
            if case == "direction":
                self.control["RecordType"] = "Expense"
            self.assertIn("error", run(self.config, self.data), case)

    def test_live_pagination_same_result_and_metadata(self):
        with publication(self.data) as (url, requests):
            result = run(self.config, None, url=url)
            self.assertEqual(result["status"], "review")
            self.config["expectedSHA256"] = result["sourceSHA256"]
            self.assertEqual(run(self.config, None, url=url)["status"], "matched")
            self.data[DOC]["value"][0]["DataVersion"] = "next"
            self.assertEqual(
                run(self.config, None, url=url)["error"], "snapshotChanged"
            )
            del self.config["expectedSHA256"]
            self.assertEqual(result["rows"], run(self.config, self.data)["rows"])
            self.assertTrue(any("cursor=1" in q for q in requests))
            self.assertTrue(any("$skip=1" in q for q in requests))
            self.assertTrue(any("$orderby=Ref_Key" in q for q in requests))
            details = run({}, None, "--discover", url=url)
            self.assertEqual(set(details["entities"]), {DOC, REG})
            self.assertIn("Ref_Key", details["entities"][DOC])

    def test_foreign_cursor_and_missing_entity_refused(self):
        with publication(self.data, "foreign") as (url, requests):
            self.assertEqual(run(self.config, None, url=url)["error"], "unsafeCursor")
            self.assertEqual(len(requests), 2)
        with publication(self.data, "missing") as (url, requests):
            self.assertEqual(run(self.config, None, url=url)["error"], "missingEntity")
            self.assertEqual(len(requests), 1)
        self.assertIn(
            "error", run({}, None, "--discover", url="http://login:pass@localhost")
        )


@contextmanager
def publication(data, mode=None):
    requests = []

    class Handler(BaseHTTPRequestHandler):
        def log_message(self, *args):
            pass

        def do_GET(self):
            path = unquote(self.path)
            requests.append(path)
            entity = urlsplit(path).path.split("/")[-1]
            if entity == "$metadata":
                names = [DOC] if mode == "missing" else [DOC, REG]
                payload = (
                    '<Schema xmlns="http://schemas.microsoft.com/ado/2009/11/edm"><EntityType Name="Type"><Property Name="Ref_Key" Type="Edm.Guid"/></EntityType><EntityContainer>'
                    + "".join(
                        f'<EntitySet Name="{name}" EntityType="StandardODATA.Type"/>'
                        for name in names
                    )
                    + "</EntityContainer></Schema>"
                )
            elif entity == DOC:
                if "cursor=1" in path:
                    page = {"results": data[DOC]["value"]}
                else:
                    page = {
                        "results": [
                            dict(data[DOC]["value"][0], Posted=False, Ref_Key="D0")
                        ],
                        "__next": "https://else.invalid/"
                        if mode == "foreign"
                        else "?cursor=1",
                    }
                payload = json.dumps({"d": page})
            elif entity == REG:
                payload = (
                    json.dumps({"value": []})
                    if "$skip=1" in path
                    else json.dumps(data[REG])
                )
            else:
                return self.send_error(404)
            self.send_response(200)
            self.end_headers()
            self.wfile.write(payload.encode())

    with HTTPServer(("127.0.0.1", 0), Handler) as server:
        thread = Thread(target=server.serve_forever, args=(0.02,), daemon=True)
        thread.start()
        try:
            yield (
                f"http://127.0.0.1:{server.server_port}/odata/standard.odata",
                requests,
            )
        finally:
            server.shutdown()
            thread.join()
