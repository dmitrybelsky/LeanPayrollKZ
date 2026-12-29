"""P99/P100. Public EPF JSON -> local report and payroll bridge."""

import json
import subprocess
import sys
import tempfile
import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[1]
ORG = "00000000-0000-4000-8000-000000000001"
EMP = "00000000-0000-4000-8000-000000000002"
DOC = "00000000-0000-4000-8000-000000000003"


def catalog():
    return dict(
        format="LeanPayrollKZ.EPF/1",
        mode="catalog",
        configuration="ЗарплатаИУправлениеПерсоналомДляКазахстана",
        release="3.1.2.23",
        platform="8.3.25.1445",
        start=202501,
        stop=202612,
        organization="",
        objects=[
            dict(
                entity="Document_НачислениеЗарплатыИВзносов",
                table="Начисления",
                fields={
                    "Организация": "СправочникСсылка.Организации",
                    "МесяцНачисления": "Дата",
                    "Сотрудник": "СправочникСсылка.Сотрудники",
                    "Результат": "Число",
                    "Ref_Key": "UUID",
                    "LineNumber": "Число",
                    "Posted": "Булево",
                    "DeletionMark": "Булево",
                },
                status="catalog",
                rows=[],
                count=0,
            )
        ],
    )


def call(obj, *args, rc=0):
    with tempfile.TemporaryDirectory() as folder:
        f = Path(folder) / "packet.json"
        f.write_bytes(json.dumps(obj, ensure_ascii=False).encode("utf-8-sig"))
        p = subprocess.run(
            [sys.executable, "app/zup_epf.py", f, *args], cwd=ROOT, capture_output=True
        )
        if p.returncode != rc:
            raise AssertionError((p.returncode, p.stdout[:440], p.stderr[:440]))
        return json.loads(p.stdout)


class Export(unittest.TestCase):
    def test_release_and_actual_table_are_discovered_without_employee_data(self):
        result = call(catalog())
        self.assertEqual(result["status"], "catalog")
        self.assertEqual(result["release"], "3.1.2.23")
        self.assertEqual(result["months"], 24)
        self.assertFalse(result["payrollVerified"])
        src = result["sources"][0]
        self.assertEqual(src["table"], "Начисления")
        self.assertEqual(
            src["fields"],
            dict(
                org="Организация",
                month="МесяцНачисления",
                employee="Сотрудник",
                amount="Результат",
            ),
        )
        self.assertEqual(len(result["schemaSHA256"]), 64)

    def test_catalog_rejects_ambiguous_or_impossible_metadata(self):
        for patch, code in [
            ({"start": 202412}, "epfPeriod"),
            ({"stop": 202701}, "epfPeriod"),
            ({"start": 202513}, "epfPeriod"),
            ({"release": "3.1.x"}, "epfRelease"),
            ({"stop": 202501, "start": 202502}, "epfPeriod"),
            ({"objects": []}, "epfEmpty"),
        ]:
            with self.subTest(code=code):
                self.assertEqual(call(catalog() | patch, rc=2)["error"], code)
        a = catalog()
        a["objects"] *= 2
        self.assertEqual(call(a, rc=2)["error"], "epfDuplicateObject")

    def test_foreign_configuration_or_release_is_not_silently_certified(self):
        for patch in [
            dict(configuration="ЗарплатаИУправлениеПерсоналом"),
            dict(release="4.1.2.23"),
        ]:
            self.assertIn(
                "configurationReview", call(catalog() | patch, rc=1)["issues"]
            )
        newer = catalog()
        newer["release"] = "3.1.44.5"
        newer["configuration"] = "ЗарплатаИУправлениеПерсоналомКОРПДляКазахстана"
        newer["objects"][0]["fields"]["Месяц"] = newer["objects"][0]["fields"].pop(
            "МесяцНачисления"
        )
        result = call(newer)
        self.assertEqual(result["sources"][0]["fields"]["month"], "Месяц")
        self.assertNotEqual(result["schemaSHA256"], call(catalog())["schemaSHA256"])


def packet():
    j = catalog() | dict(mode="data", organization=ORG)
    j["objects"][0].update(
        count=1,
        status="ok",
        rows=[
            dict(
                Организация=ORG,
                Сотрудник=EMP,
                МесяцНачисления="2025-01-01T00:00:00",
                Результат="300000.00",
                Ref_Key=DOC,
                Posted=True,
                DeletionMark=False,
                LineNumber=1,
            )
        ],
    )
    return j


class Data(unittest.TestCase):
    def test_scope_count_and_identity(self):
        p = packet()
        self.assertEqual(call(p)["status"], "extracted")
        o = p["objects"][0]
        r = o["rows"][0]
        for k, v, code in [
            ("МесяцНачисления", "2027-01-01T00:00:00", "epfRowPeriod"),
            ("МесяцНачисления", "2025-02-29T00:00:00", "epfRowPeriod"),
            ("Организация", EMP, "epfRowOrganization"),
            ("Ref_Key", "x", "epfReference"),
            ("ФИО", "test", "epfColumn"),
        ]:
            with self.subTest(k=k):
                self.assertEqual(
                    call(p | dict(objects=[o | dict(rows=[r | {k: v}])]), rc=2)[
                        "error"
                    ],
                    code,
                )
        self.assertEqual(
            call(p | dict(organization=""), rc=2)["error"], "epfOrganization"
        )
        o.update(count=2)
        self.assertEqual(call(p, rc=2)["error"], "epfCount")
        o["rows"] *= 2
        self.assertEqual(call(p, rc=2)["error"], "epfDuplicateRow")

    def test_failed_source_never_means_zero(self):
        p = packet()
        o = p["objects"][0]
        o.update(rows=[], count=0)
        for status in ("limit", "denied", "scope", "query", "unsupported", "ok"):
            o["status"] = status
            result = call(p, rc=1)
            self.assertFalse(result["payrollVerified"])
            self.assertEqual(
                result["sources"][0]["status"], status if status != "ok" else "empty"
            )
        o["status"] = "catalog"
        self.assertEqual(call(p, rc=2)["error"], "epfStatus")

    def test_metadata_comparison(self):
        with tempfile.TemporaryDirectory() as td:
            f = Path(td) / "schema.json"
            f.write_text(json.dumps(catalog()))
            p = packet()
            self.assertTrue(call(p, "--catalog", f)["schemaChecked"])
            p["objects"][0]["fields"]["Результат"] = "Строка"
            self.assertEqual(call(p, "--catalog", f, rc=2)["error"], "epfSchemaChanged")
            self.assertEqual(call(p, rc=1)["sources"][0]["status"], "typeReview")
            self.assertEqual(
                call(packet() | dict(release="3.1.3.1"), "--catalog", f, rc=2)["error"],
                "epfReleaseChanged",
            )


def example():
    p = packet()
    p["stop"] = 202501
    doc = p["objects"][0]
    p["objects"].append(
        dict(
            entity="AccumulationRegister_Расчеты",
            table="",
            fields={
                "Организация": "СправочникСсылка.Организации",
                "МесяцНачисления": "Дата",
                "Сотрудник": "СправочникСсылка.Сотрудники",
                "Начислено": "Число",
                "Active": "Булево",
                "Recorder": "UUID",
                "LineNumber": "Число",
            },
            status="ok",
            count=1,
            rows=[
                dict(
                    Организация=ORG,
                    Сотрудник=EMP,
                    МесяцНачисления="2025-01-01T00:00:00",
                    Начислено="300000.00",
                    Active=True,
                    Recorder=DOC,
                    LineNumber=1,
                )
            ],
        )
    )
    c = json.loads((ROOT / "examples/zup-adapter/config.json").read_text())
    c.update(
        start=202501,
        stop=202501,
        release=p["release"],
        organizationRef=ORG,
        requiredMetrics=["gross", "ipn"],
    )
    emp = c["employees"][0]
    emp["refs"][EMP] = emp["refs"].pop("E1")
    emp["ledger"]["months"][0]["month"] = 202501
    a, b = c["sources"]
    for source in [a, b]:
        source["fields"].update(org="Организация", employee="Сотрудник")
    a["entity"] = doc["entity"]
    b["metrics"] = {"gross": "Начислено"}
    cat = catalog() | dict(
        objects=[obj | dict(status="catalog", count=0, rows=[]) for obj in p["objects"]]
    )
    return p, c, cat


class Bridge(unittest.TestCase):
    def test_document_and_control_are_independent(self):
        p, c, cat = example()
        with tempfile.TemporaryDirectory() as td:
            conf, baseline = Path(td) / "config.json", Path(td) / "catalog.json"
            conf.write_text(json.dumps(c))
            baseline.write_text(json.dumps(cat))
            args = ["--catalog", baseline, "--config", conf]
            result = call(p, *args, rc=1)
            self.assertEqual(result["comparison"]["status"], "partial")
            self.assertFalse(result["payrollVerified"])
            p["objects"][1]["rows"][0]["Начислено"] = "300001"
            self.assertEqual(call(p, *args, rc=1)["comparison"]["status"], "different")
            c["organizationRef"] = EMP
            conf.write_text(json.dumps(c))
            self.assertEqual(call(p, *args, rc=2)["error"], "epfConfigScope")

    def test_both_years_all_core_metrics(self):
        d = ROOT / "examples/zup-epf"
        for year, opvr in [(2025, 750000), (2026, 1050000)]:
            p = json.loads((d / f"data-{year}.json").read_text())
            result = call(
                p,
                "--catalog",
                d / "catalog.json",
                "--config",
                d / f"config-{year}.json",
            )
            self.assertEqual(result["status"], "matched")
            self.assertEqual(result["comparison"]["totals"]["opvr"], opvr)
            self.assertEqual(result["comparison"]["totals"]["gross"], 30000000)
            self.assertFalse(result["payrollVerified"])

    def test_cannot_downgrade_through_empty_requirements(self):
        p, c, cat = example()
        c["requiredMetrics"] = []
        with tempfile.TemporaryDirectory() as td:
            conf, baseline = Path(td) / "config.json", Path(td) / "catalog.json"
            conf.write_text(json.dumps(c))
            baseline.write_text(json.dumps(cat))
            self.assertEqual(
                call(p, "--catalog", baseline, "--config", conf, rc=1)["comparison"][
                    "status"
                ],
                "partial",
            )

    def test_rows_must_have_expected_types_and_flags(self):
        for key, v in [
            ("Posted", 1),
            ("LineNumber", 0),
            ("Сотрудник", "name"),
            ("Результат", "3,001"),
            ("Результат", 4.5),
        ]:
            p = packet()
            p["objects"][0]["rows"][0][key] = v
            with self.subTest(key=key):
                self.assertEqual(call(p, rc=2)["error"], "epfValue")


class Discovery(unittest.TestCase):
    def test_registers_and_source_selection(self):
        p = catalog()
        for kind, key in [
            ("CalculationRegister", "ПериодРегистрации"),
            ("InformationRegister", "Период"),
        ]:
            p["objects"].append(
                dict(
                    entity=kind + "_Контроль",
                    table="",
                    status="catalog",
                    count=0,
                    rows=[],
                    fields={
                        key: "Дата",
                        "Организация": "СправочникСсылка.Организации",
                        "ФизическоеЛицо": "СправочникСсылка.ФизическиеЛица",
                    },
                )
            )
        p["objects"].append(
            dict(
                entity="InformationRegister_БезОтбора",
                table="",
                status="catalog",
                count=0,
                rows=[],
                fields={"Сумма": "Число"},
            )
        )
        doc, calc, info, other = call(p)["sources"]
        self.assertEqual(doc["selector"], doc["entity"] + ".Начисления")
        self.assertEqual(calc["fields"]["month"], "ПериодРегистрации")
        self.assertEqual(info["fields"]["employee"], "ФизическоеЛицо")
        self.assertEqual(info["selector"], info["entity"])
        self.assertTrue(info["scoped"])
        self.assertFalse(other["scoped"])

    def test_partial_data_never_downgrades_to_a_catalog(self):
        p = packet()
        self.assertEqual(
            call(p | dict(mode="catalog", organization=""), rc=2)["error"], "epfStatus"
        )
        self.assertEqual(call(p | dict(platform=""), rc=2)["error"], "epfPlatform")
        p["objects"][0]["rows"][0]["Результат"] = "-23.40"
        self.assertEqual(call(p)["status"], "extracted")
