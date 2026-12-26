"""Exercise the public report and wire, including file-to-file reconciliation."""

import json
import os
import subprocess
import sys
import tempfile
import unittest
from pathlib import Path
from test_sono import document, run

ROOT = Path(__file__).resolve().parents[1]
BIN = "990140000017"
IIN = "900101300017"


def draft(year=2026, q=1):
    return dict(
        taxpayerCode=BIN,
        taxpayerNameRu="ТОО Пример",
        taxpayerType="UL",
        creatorCode=BIN,
        creatorType="UL",
        creatorNameRu="ТОО Пример",
        headTaxpayerCode=IIN,
        ogdCodeByLocation="6001",
        ogdCodeByResidence="6001",
        revisionUid="00000000-0000-4000-8000-000000000001",
        declarationTypes=["NEXT_PRIORITY"],
        periodValue=q,
        fnoYear=year,
        fnoContent=dict(
            commonInfo={"_9": "A", "_11": False, "_10": {"_1": 1, "_2": 1, "_3": 1}},
            taxpayerResponsibility=dict(isResponsible=True, fullNameOfHead="Тест"),
            application_01={},
            calculatedIndicators={},
        ),
    )


def cli(d, *args, rc=0):
    p = subprocess.run(
        [sys.executable, ROOT / "app/isna.py", *args],
        input=d if isinstance(d, bytes) else json.dumps(d).encode(),
        capture_output=True,
        timeout=30,
    )
    if "--json" in args and rc:
        assert not p.stdout
        assert p.returncode == rc, p.stderr
        return json.loads(p.stderr)
    if p.returncode != rc or (
        p.stderr and ("--json" not in args or not json.loads(p.stderr)["warnings"])
    ):
        raise AssertionError((p.returncode, p.stderr[:320], p.stdout[:500]))
    return json.loads(p.stdout)


class Isna(unittest.TestCase):
    def test_lean_to_wire(self):
        with tempfile.TemporaryDirectory() as td:
            pay = Path(td) / "payroll.json"
            pay.write_text(
                (ROOT / "examples/settlement.json")
                .read_text()
                .replace('"KZ"', json.dumps(BIN))
                .replace('"A"', json.dumps(IIN))
            )
            result = cli(draft(), "--payroll", pay, "--json")
            self.assertEqual(result["periodType"], "QUARTER")
            content = result["fnoContent"]
            self.assertEqual(content["type"], "fno200")
            self.assertEqual(content["application_01"]["_005"], 26400)
            self.assertEqual(content["application_01"]["_001"]["total"], 950000)
            self.assertEqual(content["commonInfo"]["selectedApplications"], ["application_01"])
            self.assertEqual(cli(result, "--json"), result)

    def test_six_applications(self):
        d = all_apps()
        j = cli(d, "--json")
        c = j["fnoContent"]
        self.assertEqual(len(c["commonInfo"]["selectedApplications"]), 6)
        self.assertEqual([c["commonInfo"][k] for k in ("_13", "_14", "_15")], [1, 1, 1])
        self.assertEqual(c["application_05"][0]["N"], 500)
        self.assertEqual(c["application_06"][0]["table"][0]["A"], "000001")
        self.assertEqual(c["application_03"][0]["_009"]["total"], 12.34)
        self.assertEqual(c["application_04"][0]["_003"]["total"], 6)
        self.assertEqual(c["calculatedIndicators"]["_015"]["total"], 12.34)
        self.assertEqual(cli(j, "--json"), j)

    def test_wrong_scope_and_inconsistent_values(self):
        for mutate, err in [
            (lambda c: c["application_05"][0].update(N=0), "conflict"),
            (lambda c: c["application_04"][0]["_002"].update(I=100.1), "number"),
            (lambda c: c["application_03"][0]["_009"].update(total=12), "conflict"),
            (lambda c: c["commonInfo"].update(_13=2), "conflict"),
            (lambda c: c["application_02"][0].update(ZZ=1), "unknown"),
            (lambda c: c["application_06"][0]["table"][0].update(G=0.001), "number"),
        ]:
            d = all_apps()
            mutate(d["fnoContent"])
            self.assertIn(err, cli(d, "--json", rc=2)["errors"][0])
        d = all_apps()
        d["periodValue"] = 3
        self.assertIn("annual", cli(d, rc=2)["errors"][0])
        d["declarationTypes"] = ["LIQUIDATION"]
        self.assertFalse(cli(d)["filingVerified"])
        d["fnoYear"] = 2027
        self.assertIn("Transitional", cli(d, rc=2)["errors"][0])
        self.assertIn("transitional2027Using2026Layout", cli(d, "--transitional")["warnings"])

    @unittest.skipUnless(os.getenv("KGD_200_JSON"), "local KGD example")
    def test_public_layout(self):
        source = Path(os.environ["KGD_200_JSON"]).read_bytes()
        self.assertEqual(cli(source, "--layout-only")["scope"], "layout")

        def paths(x, p=""):
            if isinstance(x, list):
                return set().union(*(paths(v, p + "[]") for v in x))
            if isinstance(x, dict):
                return set().union(*(paths(v, p + "." + k) for k, v in x.items()))
            return {p}

        self.assertEqual(paths(cli(all_apps(), "--json")), paths(json.loads(source)))


def all_apps():
    d = draft(q=4)
    d["taxpayerCategories"] = ["F"]
    c = d["fnoContent"]
    c["commonInfo"]["_11"] = True
    c["calculatedIndicators"]["_015"] = dict(I=12.34, II=0, III=0)
    c["application_01"]["_001"] = dict(I=100, II=0, III=0)
    c["application_02"] = [
        dict(
            B="Тест 2",
            C="850101400011",
            D="DE",
            E="A",
            F="001",
            G=dict(G1="01", G2="42", G3="01.01.2026"),
            H="1030",
            N=10,
            O=100,
        )
    ]
    c["application_03"] = [
        dict(
            _3="6001",
            _5=["NEXT_PRIORITY"],
            _7="850101400011",
            _8="Филиал",
            _9="6002",
            _009=dict(I=12.34, II=0, III=0),
        )
    ]
    c["application_04"] = [
        dict(_4=dict(A="001", B="01.01.2023"), _001=dict(I=100), _002=dict(I=6), _003=dict(I=6))
    ]
    c["application_05"] = [
        dict(
            B="Тест 1",
            C=IIN,
            D="1",
            E=["2"],
            H=1000,
            IJ=[dict(I="429-1", J=100)],
            MN=[dict(M="1", N=500)],
            OP=[dict(O=40, P=0)],
        )
    ]
    c["application_05"].append(dict(B="Тест 1", C=IIN, D="2", E="", H=100))
    c["application_06"] = [
        dict(
            commonInfo=dict(_3="850101400011"),
            table=[dict(B="Тест 3", C=IIN, D="4", E=50, F=12.34, M=12.34)],
        )
    ]
    return d


class Payroll(unittest.TestCase):
    def test_people_and_precision(self):
        from test_settlement import year_data

        for year, example, app in [
            (2026, "tax-single", "06"),
            (2027, "tax-single", "06"),
            (2026, "ext-foreign", "02"),
            (2026, "ext-mixed", "05"),
        ]:
            payroll = year_data(year, 3)
            payroll["register"]["organization"] = BIN
            employee = payroll["register"]["employees"][0]
            employee["person"] = IIN
            m = json.loads((ROOT / f"examples/{example}.json").read_text())["months"][-1]
            if app == "06":
                m.update(gross=30000000, hazardous=10000000)
            employee["ledger"]["months"] = [dict(m, month=year * 100 + n) for n in (1, 2, 3)]
            payroll["forms"][0]["liquidation"] = year * 10000 + 330
            d = draft(year)
            d["declarationTypes"] = ["LIQUIDATION"]
            rows = [dict(B="Тест", C=IIN, D="1")]
            if app == "05":
                rows.append(dict(B="Тест", C=IIN, D="2"))
            if app == "06":
                rows = [dict(commonInfo=dict(_3=BIN), table=rows)]
            if app == "02":
                rows[0].update(D="DE", E="DE", H="1030", F="001")
            d["fnoContent"]["application_" + app] = rows
            with tempfile.TemporaryDirectory() as td:
                path = Path(td) / "pay"
                path.write_text(json.dumps(payroll))
                flag = []
                if app == "05":
                    self.assertIn("gphStatus", cli(d, "--payroll", path, rc=2)["errors"][0])
                    flag = ["--gph-status", "2"]
                r = cli(d, "--payroll", path, "--transitional", "--json", *flag)["fnoContent"]
                if app == "06":
                    row = r["application_06"][0]["table"][0]
                    self.assertEqual(row["H"], 89949.6 if year == 2026 else 90093.6)
                    self.assertEqual(row["M"], r["calculatedIndicators"]["_015"]["total"])
                if app == "05":
                    self.assertEqual([v["H"] for v in r["application_05"]], [300000, 180000])
                if app == "02":
                    self.assertEqual(r["application_02"][0]["O"], 900000)


class Zup(unittest.TestCase):
    def test_compare_all_rows_without_position(self):
        d = all_apps()
        right = cli(d, "--json")
        c = right["fnoContent"]
        rows = c["application_05"]
        rows.reverse()
        for i, row in enumerate(rows):
            row.update(index=i, A=f"{i + 1:06}")
        with tempfile.TemporaryDirectory() as td:
            control = Path(td) / "1c.json"

            def compare(rc):
                control.write_text(json.dumps(right))
                return cli(d, "--zup", control, rc=rc)

            self.assertTrue(compare(0)["zup"]["matched"])
            rows[0]["H"] += 1
            rows[1]["H"] -= 1
            c["application_04"][0]["_4"]["A"] = "1"
            del c["application_03"][0]["_009"]["III"]
            diffs = compare(1)["zup"]["differences"]
            self.assertEqual(sum(x["path"].endswith(".H") for x in diffs), 2)
            self.assertTrue(any(x["path"].endswith("._009.III") for x in diffs))
            self.assertTrue(any("application_04" in x["path"] for x in diffs))
            right["fnoYear"] = 2027
            self.assertIn("wrongZupScope", compare(2)["errors"][0])

    def test_control_not_repaired(self):
        d = all_apps()
        with tempfile.TemporaryDirectory() as td:
            path = Path(td) / "zup.json"
            for key in ["total", "II"]:
                right = cli(d, "--json")
                del right["fnoContent"]["calculatedIndicators"]["_015"][key]
                path.write_text(json.dumps(right))
                self.assertFalse(cli(d, "--zup", path, rc=1)["zup"]["matched"])
            right = cli(d, "--json")
            right["fnoContent"]["application_05"][1]["D"] = "1"
            path.write_text(json.dumps(right))
            self.assertIn("duplicate", cli(d, "--zup", path, rc=2)["errors"][0])


def xml(year=2025, q=4, opening=0, closing=26400, revision=142):
    d = document(year, q)
    d["revision"] = revision
    d["forms"]["01"][0]["fields"].update(field_200_01_005=opening, field_200_01_006=closing)
    p = run(d, "--xml")
    if p.returncode:
        raise AssertionError(p.stderr[:420])
    return p.stdout


class History(unittest.TestCase):
    def test_multi_revision_bridge_and_zup_xml(self):
        d = draft()
        d["fnoContent"]["application_01"]["_005"] = 26400
        with tempfile.TemporaryDirectory() as td:
            paths = []
            for y in (2023, 2024, 2025):
                for q in range(1, 5):
                    path = Path(td) / f"{y}-{q}.xml"
                    path.write_bytes(xml(y, q, 26400, 26400, 141 if y == 2023 else 142))
                    paths.extend(["--sono", path])
            zup = Path(td) / "1c.xml"
            zup.write_bytes(xml(2024, 2, 26400, 26400))
            report = cli(d, *paths, "--zup-xml", zup)
            self.assertEqual(len(report["history"]["links"]), 12)
            self.assertEqual(report["history"]["links"][-1]["delta"], 0)
            self.assertEqual(report["history"]["zup"]["2024-Q2"]["status"], "matched")
            zup.write_bytes(xml(2024, 2, 26400, 26401))
            self.assertIn("historyDifferences", cli(d, *paths, "--zup-xml", zup, rc=1)["errors"])
            d["fnoContent"]["application_01"]["_005"] = 26401
            self.assertEqual(cli(d, *paths, rc=1)["history"]["links"][-1]["delta"], 1)
            self.assertEqual(cli(d, *paths[:2], rc=1)["history"]["links"][0]["status"], "gap")
            d["declarationTypes"] = ["ADDITIONAL"]
            self.assertEqual(
                cli(d, *paths[-2:], rc=1)["history"]["links"][0]["status"], "requiresConsolidation"
            )

    def test_2027_chain_and_invalid_xml(self):
        with tempfile.TemporaryDirectory() as td:
            path = Path(td) / "last.json"
            d = draft(2027)
            d["fnoContent"]["application_01"]["_005"] = 0
            prev = draft(2026, 4)
            prev["fnoContent"]["application_01"]["_006"] = 0
            path.write_text(json.dumps(cli(prev, "--json")))
            report = cli(d, "--transitional", "--previous", path)
            self.assertEqual(report["history"]["links"][0]["status"], "equal")
            path.write_bytes(b"<bad")
            self.assertTrue(cli(d, "--transitional", "--sono", path, rc=2)["errors"])


class Boundaries(unittest.TestCase):
    def test_no_silent_repair(self):
        for change, code in [
            (lambda c: c["application_05"][1].update(D="1"), "duplicate"),
            (lambda c: c["application_05"][1].update(C=""), "invalidPerson"),
            (lambda c: c["application_05"][1].update(D=""), "status"),
            (lambda c: c["application_05"][1].update(H=True), "number"),
            (lambda c: c["application_04"][0]["_003"].update(I=7), "conflict"),
            (lambda c: c["application_05"][0].update(P=10), "conflict"),
            (
                lambda c: c["application_05"][0].update(MN=[dict(M="1", N=20), dict(M="1", N=40)]),
                "duplicate",
            ),
            (lambda c: c["commonInfo"]["_10"].update(_4=2), "headcount"),
        ]:
            d = all_apps()
            change(d["fnoContent"])
            self.assertIn(code, cli(d, rc=2)["errors"][0])
        self.assertIn("duplicate", cli(b'{"a":1,"a":2}', rc=2)["errors"][0])
        self.assertIn("statusDictionaryReview", cli(all_apps())["warnings"])
        self.assertIn(
            "layout",
            cli(b'{"fnoYear":2026,"fnoContent":{"type":"fno200"}}', "--layout-only", rc=2)[
                "errors"
            ][0],
        )

    def test_empty_pair_and_explicit_flat_values(self):
        d = all_apps()
        row = d["fnoContent"]["application_05"][0]
        row.update(OP=[], O=100, P=50)
        with tempfile.TemporaryDirectory() as td:
            right = cli(d, "--json")
            control = Path(td) / "zup"
            control.write_text(json.dumps(right))
            row.update(O=0, P=0)
            diff = cli(d, "--zup", control, rc=1)["zup"]["differences"]
            self.assertEqual([p["path"][-1] for p in diff], ["O", "P"])


class PreviousPayroll(unittest.TestCase):
    def test_historical_xml_against_independent_payroll(self):
        from test_settlement import year_data

        with tempfile.TemporaryDirectory() as td:
            register = year_data(2025, 12)
            register["register"]["organization"] = BIN
            register["register"]["employees"][0]["person"] = IIN
            register["forms"][0]["quarter"] = "2025-Q4"
            pay = Path(td) / "prior.json"
            pay.write_text(json.dumps(register))
            old = document(2025, 4)
            old["forms"]["00"][0]["fields"] = {
                k: v
                for k, v in old["forms"]["00"][0]["fields"].items()
                if not k.startswith("field_")
            }
            old["forms"]["01"][0]["fields"].clear()
            old["forms"]["05"] = [dict(fields={}, rows=[dict(C=IIN, B="Тест", D="1")])]
            path = Path(td) / "prior.xml"
            p = run(old, "--payroll", pay, "--xml")
            self.assertEqual(p.returncode, 0, p.stderr)
            path.write_bytes(p.stdout)
            d = draft()
            d["fnoContent"]["application_01"]["_005"] = 316800
            args = ["--sono", path, "--past-payroll", pay]
            prior = cli(d, *args)["history"]["payroll"]["2025-Q4"]
            self.assertGreater(prior["compared"], 50)
            register["register"]["employees"][0]["ledger"]["months"][-1]["gross"] += 100000
            pay.write_text(json.dumps(register))
            result = cli(d, *args, rc=1)["history"]["payroll"]["2025-Q4"]
            self.assertTrue(
                any(x["line"] == "200.05" and x["slot"] == "H" for x in result["differences"])
            )


class Integrity(unittest.TestCase):
    def test_missing_ordinals_and_changed_revision(self):
        d = all_apps()
        d["fnoYear"] = 2027
        with tempfile.TemporaryDirectory() as td:
            path = Path(td) / "control.json"
            j = cli(d, "--transitional", "--json")
            self.assertEqual(len(j["fnoContent"]["commonInfo"]["selectedApplications"]), 6)
            path.write_text(json.dumps(j))
            self.assertTrue(cli(d, "--transitional", "--zup", path)["zup"]["matched"])
            rows = j["fnoContent"]["application_05"]
            del rows[0]["index"]
            path.write_text(json.dumps(j))
            self.assertIn(
                "missingRowIndex", cli(d, "--transitional", "--zup", path, rc=2)["errors"][0]
            )
            j["revisionUid"] = "00000000-0000-4000-8000-000000000002"
            path.write_text(json.dumps(j))
            self.assertIn(
                "wrongZupScope", cli(d, "--transitional", "--zup", path, rc=2)["errors"][0]
            )

    def test_contract_half_up_and_no_total_for_rate(self):
        d = all_apps()
        row = d["fnoContent"]["application_04"][0]
        row.update(_001=dict(I=150), _002=dict(I=5))
        del row["_003"]
        actual = cli(d, "--json")["fnoContent"]["application_04"][0]
        self.assertEqual(actual["_003"]["total"], 8)
        self.assertNotIn("total", actual["_002"])
