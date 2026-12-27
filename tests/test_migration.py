"""P35 public CLI. The receiving system is a separate input."""

import json
import subprocess
import sys
import tempfile
import unittest
from copy import deepcopy
from pathlib import Path

ROOT = Path(__file__).resolve().parents[1]


def atom(person="A", section="balance", kind="debt", amount=100):
    return dict(
        organization="ORG",
        person=person,
        contract="T",
        month=202301,
        section=section,
        kind=kind,
        analytics="D",
        document="DOC",
        line="1",
        value=amount,
    )


class Migration(unittest.TestCase):
    def setUp(self):
        folder = tempfile.TemporaryDirectory()
        self.addCleanup(folder.cleanup)
        self.db = Path(folder.name) / "staging.sqlite"
        self.scope = dict(
            organization="ORG",
            snapshot="S1",
            base="B",
            release="3.1",
            quarter="2023-Q1",
            asOf=20230331,
        )
        self.data = dict(
            scope=self.scope,
            owner="operator",
            version=1,
            source="ZUP",
            target="NEW",
            sent=[atom()],
            received=[atom()],
        )

    def call(self, *args):
        r = subprocess.run(
            [sys.executable, ROOT / "app/migration.py", "--db", self.db, *args],
            input=json.dumps(self.data),
            capture_output=True,
            text=True,
        )
        self.assertTrue(r.stdout, r.stderr)
        report = json.loads(r.stdout)
        self.assertEqual(
            r.returncode, 2 if "error" in report else 0 if report.get("endToEnd") else 1
        )
        return report

    def test_v003_v004_equal_counts_do_not_prove_acceptance(self):
        self.data.update(
            sent=[atom(k) for k in "ABC"], received=[atom(k) for k in "AAD"]
        )
        r = self.call("--apply")
        self.assertEqual(
            {(i["code"], i["person"]) for i in r["issues"]},
            {
                ("duplicate", "A"),
                ("missing", "B"),
                ("missing", "C"),
                ("unexpected", "D"),
            },
        )
        self.assertFalse(r["applied"])
        self.data["sent"][1].pop("organization")
        self.assertIn(
            ("V003", 2),
            [(i["rule"], i["row"]) for i in self.call()["issues"] if "row" in i],
        )

        for year in range(2023, 2028):
            with self.subTest(year=year):
                self.scope.update(asOf=year * 10000 + 331, quarter=f"{year}-Q1")
                rows = [dict(atom(f"P{i}"), month=year * 100 + 1) for i in range(150)]
                self.data.update(sent=rows, received=deepcopy(rows))
                del rows[126]["organization"]
                out = self.call("--apply")
                self.assertFalse(out["applied"])
                self.assertEqual(
                    [(i["rule"], i.get("row")) for i in out["issues"]],
                    [("V003", 127), ("V004", None)],
                )
                rows[126]["organization"] = "ORG"
                self.assertEqual(self.call("--apply")["delta"]["inserted"], 150)
                self.assertTrue(self.call("--apply")["replay"])

    def test_signed_differences_and_rejection_are_never_netted(self):
        self.data.update(
            sent=[atom(), atom("B", amount=-100)],
            received=[atom(amount=-100), atom("B")],
        )
        r = self.call("--apply")
        self.assertEqual([i["delta"] for i in r["issues"]], [-200, 200])
        self.assertFalse(r["applied"])
        self.data["received"] = deepcopy(self.data["sent"])
        self.data["received"][0]["status"] = "rejected"
        self.assertEqual(self.call()["issues"][0]["code"], "rejected")
        self.data.update(source="NEW")
        self.assertIn("error", self.call())

    def test_immutable_stages_replay_changes_and_deletions(self):
        self.data["sent"] = [atom(), atom("B"), dict(atom(), contract="T2")]
        self.data["received"] = self.data["sent"][::-1]
        r = self.call("--apply")
        self.assertTrue(r["applied"])
        self.assertFalse(r["endToEnd"])
        self.assertEqual(r["delta"]["inserted"], 3)
        self.assertEqual(r["totals"]["balance"]["net"], 300)
        self.data["sent"].reverse()
        again = self.call("--apply")
        self.assertTrue(again["replay"])
        self.assertEqual(again["delta"], dict(inserted=0, updated=0, deleted=0))
        self.data.update(sent=[atom(amount=80)], received=[atom(amount=80)])
        self.assertEqual(self.call("--apply")["issues"][0]["code"], "versionConflict")
        self.data.update(version=2)
        self.scope["snapshot"] = "S2"
        self.assertEqual(
            self.call("--apply")["delta"], dict(inserted=0, updated=1, deleted=2)
        )
        self.assertEqual(self.call("--read", "1")["rows"][0]["value"], 100)
        self.assertEqual(len(self.call("--read", "2")["rows"]), 1)
        self.data["version"] = 1
        self.assertEqual(self.call("--apply")["issues"][0]["code"], "staleVersion")
        self.assertFalse(self.call("--apply")["applied"])

    def test_directory_collisions_metadata_and_average_window(self):
        items = [
            dict(
                atom(section="person", kind="employee"),
                attrs=dict(ref="E1", status="active"),
            ),
            dict(
                atom("B", section="person", kind="employee"),
                attrs=dict(ref="E1", status="inactive"),
            ),
        ]
        self.data.update(
            sent=items,
            received=deepcopy(items),
            averageFrom=[dict(person="A", contract="T", month=202301)],
        )
        self.data["received"][0]["attrs"]["status"] = "inactive"
        r = self.call("--apply")
        self.assertTrue(
            {"duplicateReference", "attributes", "missingAverageMonth"}
            <= {i["code"] for i in r["issues"]}
        )
        items[1]["attrs"]["ref"] = "E2"
        items.extend(atom(section="average", kind=k) for k in ["earnings", "minutes"])
        self.data["received"] = deepcopy(items)
        self.data["averageFrom"][0]["month"] = 202303
        items[-1]["month"] = items[-2]["month"] = 202303
        self.data["received"] = deepcopy(items)
        r = self.call("--apply")
        self.assertEqual(r["issues"], [])
        self.assertEqual(self.call("--read", "1")["rows"][-1]["attrs"]["ref"], "E2")
        self.assertIn("reserve", r["missingSections"])
        self.data["sent"] = self.data["received"] = []
        self.assertIn("error", self.call("--apply"))

    def test_one_pinned_chain_each_year_and_same_error_in_both_copies(self):
        from hashlib import sha256
        from decimal import Decimal

        for y in range(2023, 2028):
            folder = ROOT / "examples" / "chain200" / str(y)
            path = folder / "manifest.json"
            scope = json.loads(path.read_text())["files"]["config"]["scope"]
            args = ("--manifest", path, "--pin", sha256(path.read_bytes()).hexdigest())
            config = json.loads((folder / "config.json").read_text())
            raw = json.loads(
                (folder / "snapshot.json").read_text(), parse_float=Decimal
            )
            refs = {
                k: (emp["person"], v)
                for emp in config["employees"]
                for k, v in emp["refs"].items()
            }
            spec = config["sources"][-1]
            rows = []
            for row in raw[spec["entity"]]["value"]:
                person, placement = refs[row["Сотрудник_Key"]]
                for metric, label in spec["metrics"].items():
                    rows.append(
                        dict(
                            atom(
                                person,
                                "payroll",
                                metric,
                                int(100 * Decimal(row[label])),
                            ),
                            organization=scope["organization"],
                            contract=placement["contract"],
                            month=int(row["МесяцНачисления"][:7].replace("-", "")),
                            document=row["Recorder"],
                            line=str(row["LineNumber"]),
                            analytics=placement["department"],
                        )
                    )
            self.data.update(sent=rows, received=deepcopy(rows), scope=scope)
            r = self.call(*args)
            self.assertEqual(r["chain"]["metrics"], 99)
            self.assertEqual(r["chain"]["cells"], 123 if y == 2023 else 134)
            self.assertFalse(r["endToEnd"])
            self.assertEqual(r["issues"], [])
        self.data["sent"][0]["value"] += 1
        self.data["received"][0]["value"] += 1
        self.assertEqual(self.call(*args)["issues"][0]["code"], "registerDifference")
        scope["base"] = "OTHER"
        self.assertIn("error", self.call(*args))

    def test_staged_people_orders_positions_and_leave_feed_the_hr_cutoff(self):
        rows = [
            dict(
                atom(section="person", kind="employee", amount=1),
                attrs={"ref": "P1", "birth": 19800501},
            ),
            dict(
                atom(section="position", kind="unit", amount=10000),
                attrs={"ref": "X", "salary": 30000000, "start": 20230101},
            ),
            dict(
                atom(section="history", kind="hire", amount=10000),
                attrs=dict(
                    date=20230101,
                    position="X",
                    group="A",
                    salary=30000000,
                    payFte=10000,
                    grade="1",
                    cost="K",
                ),
            ),
            dict(
                atom(section="leave", kind="annual", amount=7),
                attrs=dict(year=20230101),
            ),
        ]
        self.data.update(sent=rows, received=deepcopy(rows))
        self.assertTrue(self.call("--apply")["applied"])
        self.data.pop("sent")
        self.data.pop("received")
        r = self.call("--read", "1", "--personnel")
        self.assertEqual(r["personnel"]["staff"][0]["vacant"], 0)
        self.assertEqual(r["personnel"]["active"][0]["contract"], "T")
        self.assertEqual(r["personnel"]["balances"][0]["remaining"], 7)

    def test_excel_opening_and_reserve_exact_tiyn_no_formulas(self):
        import openpyxl

        path = self.db.parent / "balances.xlsx"
        book = openpyxl.Workbook()
        fields = list(atom())
        sheet = book.active
        sheet.append(fields)
        row = atom(section="reserve", kind="vacation", amount=1245001)
        sheet.append(list(row.values()))
        book.save(path)
        self.data["received"].append(row)
        r = self.call("--openings", path, "--apply")
        self.assertEqual(r["issues"], [])
        self.assertEqual(r["totals"]["reserve"]["net"], 1245001)
        sheet.cell(2, len(fields)).value = "=100+1"
        book.save(path)
        self.assertIn("error", self.call("--openings", path))

    def test_source_controls_weekly_close_and_replay_attestation(self):
        self.data["control"] = dict(
            expected={"balance": dict(count=1, positive=99, negative=0)},
            lastReview=20230320,
            closed=True,
            closeAct="ACT1",
        )
        r = self.call("--apply")
        self.assertEqual(
            {i["code"] for i in r["issues"]},
            {"sourceTotals", "weeklyReviewDue", "closeReviewDue"},
        )
        self.assertFalse(r["applied"])
        self.data["control"].update(lastReview=20230331)
        self.data["control"]["expected"]["balance"]["positive"] = 100
        r = self.call("--apply")
        self.assertTrue(r["applied"])
        self.assertTrue(r["controlsMatch"])
        self.assertFalse(r["endToEnd"])
        self.assertEqual(self.call("--read", "1")["control"]["closeAct"], "ACT1")

    def test_review_pin_binds_all_source_rows_and_stale_dates_fail(self):
        approved = self.call()["checksum"]
        self.assertTrue(self.call("--source-pin", approved, "--apply")["applied"])
        self.data.update(
            version=2, sent=[atom(amount=101)], received=[atom(amount=101)]
        )
        self.scope["snapshot"] = "S2"
        r = self.call("--source-pin", approved, "--apply")
        self.assertEqual(r["issues"][0]["code"], "sourcePinMismatch")
        self.assertFalse(r["applied"])
        self.scope["asOf"] = 20230330
        self.assertEqual(self.call("--apply")["issues"][0]["code"], "staleCutoff")

    def test_empty_sections_need_a_basis_and_review_after_month_end(self):
        self.data["control"] = dict(
            expected={"balance": dict(count=1, positive=100, negative=0)},
            closed=True,
            closeAct="C",
            lastReview=20230330,
            empty={"reserve": "A"},
        )
        r = self.call("--apply")
        self.assertNotIn("reserve", r["missingSections"])
        self.assertIn("closeReviewDue", [i["code"] for i in r["issues"]])
        self.data["control"].update(lastReview=20230331, empty={"balance": "F"})
        self.assertIn("falseEmpty", [i["code"] for i in self.call()["issues"]])
        self.data["control"]["empty"] = {"reserve": "D"}
        self.assertTrue(self.call("--apply")["applied"])
