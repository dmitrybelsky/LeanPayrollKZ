"""End-to-end checks through the local report CLI and its Lean rules."""

import json
import subprocess
import sys
import tempfile
import unittest
from pathlib import Path

from test_epf import ROOT, call

DIR = ROOT / "examples/zup-epf"


def load_example(name):
    return json.loads((DIR / f"{name}.json").read_text())


class Mapping(unittest.TestCase):
    def test_catalog_generates_importable_sources(self):
        mapping = call(load_example("catalog"))["mapping"]
        self.assertEqual(mapping["status"], "ready")
        self.assertEqual(mapping["sources"], load_example("config-2025")["sources"])
        self.assertEqual(
            mapping["selectors"],
            [
                "Document_НачислениеЗарплатыИВзносов.Начисления",
                "AccumulationRegister_Расчеты",
            ],
        )

    def test_automatic_import_and_conflicts(self):
        p = load_example("data-2026")
        cat = load_example("catalog")
        c = load_example("config-2026")
        del c["sources"]
        with tempfile.TemporaryDirectory() as td:
            f, g = Path(td) / "config.json", Path(td) / "catalog.json"
            f.write_text(json.dumps(c))
            g.write_text(json.dumps(cat))
            self.assertEqual(
                call(p, "--catalog", g, "--config", f)["status"], "matched"
            )
            other = cat["objects"][1].copy()
            other["entity"] = "CalculationRegister_Второй"
            cat["objects"].append(other)
            g.write_text(json.dumps(cat))
            result = call(p, "--catalog", g, "--config", f, rc=1)
            self.assertIn("ambiguous:ipn", result["mapping"]["issues"])
            self.assertEqual(result["mapping"]["sources"], [])
            self.assertNotIn("comparison", result)

    def test_split_registers_aliases_and_unsafe_columns(self):
        cat = load_example("catalog")
        r = cat["objects"][1]
        keys = ["ОПВ", "ОПВР", "ОППВ"]
        fields = {
            k: v
            for k, v in r["fields"].items()
            if k
            in (
                "Организация",
                "Сотрудник",
                "МесяцНачисления",
                "Active",
                "LineNumber",
                "Recorder",
            )
        }
        for k in keys:
            fields["Сумма" + k] = r["fields"].pop(k)
        other = r | dict(fields=fields, entity="CalculationRegister_Взносы")
        cat["objects"].append(other)
        result = call(cat)["mapping"]
        self.assertEqual(
            result["sources"][2]["metrics"],
            dict(opv="СуммаОПВ", opvr="СуммаОПВР", oppv="СуммаОППВ"),
        )
        for patch, issue in [
            ({"ОПВ": "Число"}, "ambiguous:opv"),
            ({"СуммаОПВ": "Строка"}, "missing:opv"),
            ({"Сотрудник": "СправочникСсылка.ФизическиеЛица"}, "missing:opv"),
            ({"RecordType": "ВидДвижения"}, "direction:CalculationRegister_Взносы"),
            ({"Месяц": "Дата"}, "period:CalculationRegister_Взносы"),
        ]:
            other["fields"] = fields | patch
            with self.subTest(patch=patch):
                self.assertIn(issue, call(cat)["mapping"]["issues"])


ID = "10100000-0000-4000-8000-000000000001"


def batches(year=2025, size=1):
    p = load_example(f"data-{year}")
    head = p | dict(
        format="LeanPayrollKZ.EPF/2",
        mode="batch",
        objects=load_example("catalog")["objects"],
        exportId=ID,
        pageSize=size,
    )
    frames = [head]
    totals = []
    for source, o in enumerate(p["objects"], 1):
        pages = 0
        for i in range(0, o["count"], size):
            rows = o["rows"][i : i + size]
            pages += 1
            frames.append(
                dict(
                    mode="page",
                    exportId=ID,
                    source=source,
                    number=pages,
                    count=len(rows),
                    rows=rows,
                )
            )
        totals.append(dict(pages=pages, count=o["count"], status="ok"))
    return frames + [dict(mode="end", exportId=ID, totals=totals, count=3)]


def batch_call(frames, year=2025, rc=0, autoconfig=True):
    with tempfile.TemporaryDirectory() as td:
        f, g = Path(td) / "data.jsonl", Path(td) / "config.json"
        with f.open("w", encoding="utf-8-sig") as out:
            for frame in frames:
                print(json.dumps(frame, ensure_ascii=False), file=out)
        c = load_example(f"config-{year}")
        del c["sources"]
        g.write_text(json.dumps(c))
        cmd = [sys.executable, "app/zup_epf.py", f, "--catalog", DIR / "catalog.json"]
        if autoconfig:
            cmd += ["--config", g]
        result = subprocess.run(cmd, cwd=ROOT, capture_output=True, text=True)
        if result.returncode != rc:
            raise AssertionError(
                (result.returncode, result.stdout[:230], result.stderr[-230:])
            )
        return json.loads(result.stdout)


class Batch(unittest.TestCase):
    def test_one_document_crosses_pages(self):
        for year in [2025, 2026]:
            r = batch_call(batches(year), year)
            self.assertEqual(
                (r["status"], r["pages"], r["rowCount"]), ("matched", 3, 3)
            )
            self.assertEqual(r["comparison"]["totals"]["gross"], 30000000)
            self.assertEqual(
                r["comparison"]["audit"]["Document_НачислениеЗарплатыИВзносов"][
                    "records"
                ],
                1,
            )

    def test_broken_streams_are_never_compared(self):
        h, a, b, c, z = batches()
        for frames, code in [
            ([h, b, c, z], "epfPageOrder"),
            ([h, a, a, b, c, z], "epfPageOrder"),
            ([h, a, b, c], "epfMissingEnd"),
            ([h, a, b, c, z, z], "epfTrailingFrame"),
            ([h, a, b | dict(exportId="other"), c, z], "epfMixedExport"),
            ([h, a, b | dict(rows=a["rows"]), c, z], "epfDuplicateRow"),
            (
                [h, a, b | dict(rows=[b["rows"][0] | dict(Posted=False)]), c, z],
                "epfHeaderConflict",
            ),
            ([h, a, c, b, z], "epfSourceOrder"),
            ([h, a, c, z], "epfTotals"),
            ([h, a, b, c, z | dict(count=0)], "epfTotals"),
            (
                [
                    h,
                    a,
                    b,
                    c
                    | dict(
                        rows=[
                            c["rows"][0] | dict(МесяцНачисления="2026-01-01T00:00:00")
                        ]
                    ),
                    z,
                ],
                "epfRowPeriod",
            ),
            ([h | dict(pageSize=0), a, b, c, z], "epfPageSize"),
        ]:
            with self.subTest(code=code):
                self.assertEqual(batch_call(frames, rc=2)["error"], code)
        z["totals"][1].update(status="denied", pages=0, count=0)
        r = batch_call([h, a, b, z | dict(count=2)], rc=1)
        self.assertIn("denied", r["issues"])
        self.assertNotIn("comparison", r)

    def test_more_than_fifty_thousand_lines_do_not_truncate(self):
        r = batch_call(large_batch(2026), 2026)
        self.assertEqual(
            (r["status"], r["pages"], r["rowCount"]), ("matched", 12, 50002)
        )
        self.assertEqual(r["comparison"]["totals"]["gross"], 30000000)
        self.assertEqual(r["sources"][0]["count"], 50001)


def large_batch(year):
    h, a, c, z = batches(year, 5000)
    yield h
    for i in range(10):
        yield a | dict(
            number=i + 1,
            count=5000,
            rows=[
                a["rows"][0] | dict(LineNumber=i * 5000 + j + 1, Результат="6.01")
                for j in range(5000)
            ],
        )
    yield a | dict(
        number=11,
        count=1,
        rows=[a["rows"][0] | dict(LineNumber=50001, Результат="-500")],
    )
    yield c
    z["totals"][0].update(pages=11, count=50001)
    yield z | dict(count=50002)


class SingleResource(unittest.TestCase):
    def test_sum_requires_an_exact_register_identity(self):
        cat = load_example("catalog")
        reg = cat["objects"][1]
        del reg["fields"]["ИПН"]
        fields = {
            k: v
            for k, v in reg["fields"].items()
            if k
            in (
                "Организация",
                "Сотрудник",
                "МесяцНачисления",
                "Active",
                "LineNumber",
                "Recorder",
            )
        }
        other = reg | dict(
            entity="AccumulationRegister_ИПН", fields=fields | {"Сумма": "Число"}
        )
        cat["objects"].append(other)
        self.assertEqual(
            call(cat)["mapping"]["sources"][2]["metrics"], {"ipn": "Сумма"}
        )
        other["entity"] = "AccumulationRegister_БазаИПН"
        self.assertIn("missing:ipn", call(cat)["mapping"]["issues"])


class ExportSelection(unittest.TestCase):
    def test_ready_mapping_has_form_input_only_when_unambiguous(self):
        cat = load_example("catalog")
        form = call(cat)["mapping"]
        self.assertEqual(
            form["selection"],
            "Document_НачислениеЗарплатыИВзносов.Начисления,AccumulationRegister_Расчеты",
        )
        cat["objects"][1]["fields"]["СуммаИПН"] = "Число"
        mapping = call(cat)["mapping"]
        self.assertEqual(mapping["selection"], "")
        self.assertIn("ambiguous:ipn", mapping["issues"])
        self.assertEqual(
            mapping["candidates"]["ipn"],
            [
                "AccumulationRegister_Расчеты.ИПН",
                "AccumulationRegister_Расчеты.СуммаИПН",
            ],
        )


class BothYears(unittest.TestCase):
    def test_months_and_schema_are_preserved_across_years(self):
        h, a, b, c, z = batches()
        h["stop"] = 202612
        b["rows"][0].update(
            МесяцНачисления="2026-12-31T23:59:59",
            Ref_Key="01234567-0000-4000-8000-000000000006",
        )
        result = batch_call([h, a, b, c, z], autoconfig=False)
        self.assertEqual(result["status"], "extracted")
        self.assertEqual(result["months"], 24)
        self.assertEqual(
            result["schemaSHA256"], call(load_example("catalog"))["schemaSHA256"]
        )
        self.assertFalse(result["payrollVerified"])
