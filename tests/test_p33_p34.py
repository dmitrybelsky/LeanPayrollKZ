"""Public JSON/HTML reports for operator-controlled payroll snapshots."""

import hashlib
import json
import secrets
import subprocess
import sys
import tempfile
import unittest
from pathlib import Path

from test_register import ROOT, person


def assignment(name="A", **extra):
    return dict(
        organization="KZ",
        month=202601,
        department="D",
        person=name,
        contract="C" + name,
        group="G",
        **extra,
    )


def amount_row(name="A"):
    return assignment(
        name,
        state="done",
        document="PAY",
        version="kz-2026-v2",
        revision=1,
        money=dict(
            gross=30000000,
            opv=3000000,
            vosms=600000,
            basic_deduction=0,
            taxable=26400000,
            ipn=2640000,
            net=23760000,
            opvr=1050000,
            oppv=0,
            oosms=900000,
            so=1350000,
            sn=1584000,
            gross_plus_employer=34884000,
            paid=0,
            balance=23760000,
            withheld=6240000,
            employer=4884000,
        ),
        bases=dict(
            ipn=30000000,
            opv=30000000,
            oppv=0,
            opvr=30000000,
            so=30000000,
            sn=30000000,
            vosms=30000000,
            oosms=30000000,
        ),
        closing=dict(unused=0, taxable=26400000, tax=2640000, basic=0),
    )


class ControlCase(unittest.TestCase):
    def setUp(self):
        tmp = tempfile.TemporaryDirectory()
        self.addCleanup(tmp.cleanup)
        self.root = Path(tmp.name)
        self.access = {}
        for user, role in [
            ("a", "payroll"),
            ("b", "approver"),
            ("h", "hr"),
            ("s", "support"),
        ]:
            key = secrets.token_hex(32)
            (self.root / user).write_text(key)
            self.access[user] = dict(
                digest=hashlib.sha256(key.encode()).hexdigest(),
                role=role,
                scope={"KZ": ["*"]},
            )
        self.emp = person("A", 30000000)
        self.plan = dict(
            run="JAN",
            timesheet="T1",
            orders="O1",
            policy="P1",
            source="HR",
            organizations=[dict(organization="KZ", employees=[self.emp])],
            roster=[assignment(revision=1)],
            groups=[
                dict(
                    organization="KZ",
                    group="G",
                    owner="a",
                    deputy="b",
                    close="2026-01-30",
                    lead=2,
                )
            ],
        )
        self.actual = dict(source="EXT", rows=[amount_row()])

    def call(self, user="a", fmt="json", **request):
        for name, obj in [
            ("access", self.access),
            ("plan", self.plan),
            ("actual", self.actual),
        ]:
            (self.root / (name + ".json")).write_text(json.dumps(obj))
        r = subprocess.run(
            [
                sys.executable,
                str(ROOT / "app/control.py"),
                "--root",
                str(self.root),
                "--credential",
                str(self.root / user),
                "--format",
                fmt,
            ],
            text=True,
            capture_output=True,
            input=json.dumps(request),
        )
        self.assertIn(r.returncode, (0, 1, 2), r.stderr)
        self.assertTrue(r.stdout, r.stderr)
        return json.loads(r.stdout) if fmt == "json" else r.stdout


class Control(ControlCase):
    def test_equal_totals_cannot_hide_duplicate_and_missing_assignment(self):
        self.plan["roster"].append(assignment("B", revision=1))
        self.plan["organizations"][0]["employees"].append(person("B", 30000000))
        self.actual["rows"].append(amount_row())
        r = self.call()
        self.assertFalse(r["ready"])
        self.assertEqual(
            {(x["person"], x["kind"]) for x in r["issues"]},
            {("A", "duplicate"), ("B", "missing")},
        )

    def test_hidden_department_no_salary_or_identity_and_no_self_grant(self):
        self.actual["rows"] = []
        self.access["a"]["scope"]["KZ"] = ["other"]
        for u in ["a", "h"]:
            r = self.call(u)
            self.assertFalse(r["ready"])
            self.assertNotIn('"person"', json.dumps(r))
            self.assertNotIn("gross", json.dumps(r))
        self.assertEqual(self.call()["coverage"], "unknown")
        self.assertEqual(self.call("s"), {"error": "denied"})
        self.assertEqual(self.call("a", role="approver"), {"error": "denied"})
        self.access["a"]["scope"] = {"other": ["*"]}
        self.assertEqual(self.call(), {"error": "denied"})

    def test_lean_cross_check_errors_cannot_cancel_and_unreported_zero_is_missing(self):
        self.plan["roster"].append(assignment("B", revision=1))
        self.plan["organizations"][0]["employees"].append(person("B", 30000000))
        self.actual["rows"].append(amount_row("B"))
        for i, x in enumerate(self.actual["rows"]):
            x["money"]["so"] += 1 if i == 0 else -1
        del self.actual["rows"][0]["money"]["oppv"]
        r = self.call()
        self.assertEqual(
            [(x["person"], x["delta"]) for x in r["issues"] if x["rule"] == "KZ08"],
            [("A", 1), ("B", -1)],
        )
        missing = next(x for x in r["issues"] if x["rule"] == "KZ07")
        self.assertEqual(
            (missing["expected"], missing["actual"], missing["document"]),
            (0, None, "PAY"),
        )
        self.assertEqual(r["totals"][0]["expected"]["so"], 2700000)

    def test_historical_norms_and_separate_night_and_holiday_pay(self):
        from test_payroll import compute

        q = dict(
            mode="controlNorms",
            month=202606,
            week=5,
            hours=40,
            regular=480,
            norm=960,
            rate=200000,
            overtime=120,
            night=120,
            special=120,
            exit=20260605,
        )
        for year, minimum in [
            (2023, 3500000),
            (2024, 4250000),
            (2025, 4250000),
            (2026, 4250000),
            (2027, 5500000),
        ]:
            q.update(month=year * 100 + 6, exit=year * 10000 + 605)
            r = compute(q)
            self.assertEqual(r.get("minimum"), minimum)
            self.assertEqual(
                [r["overtimePay"], r["nightPay"], r["specialPay"]], [600000] * 3
            )
        q.update(month=202606, exit=20260605)
        self.assertEqual(compute(q)["due"], 20260610)
        q.update(norm=0)
        self.assertEqual(compute(q), {"error": "invalidControlNorms"})

    def test_disabling_a_control_is_not_a_valid_zero_or_a_successful_retry(self):
        self.plan["groups"][0]["disabled"] = ["KZ07"]
        r = self.call()
        self.assertIn("V001", {x["rule"] for x in r["issues"]})
        del self.plan["groups"][0]["disabled"]
        row = self.actual["rows"][0]
        row.update(version="kz-2025-v2", revision=2)
        row["closing"]["tax"] = -1
        r = self.call()
        self.assertTrue(
            {"KZ01", "KZ24", "V013", "V042"} <= {x["rule"] for x in r["issues"]}
        )
        for state in [
            "blocked",
            "pending",
            "failed",
            "retry",
            "notStarted",
            "deferred",
        ]:
            row.update(state=state, reason="S1")
            issue = self.call()["issues"][0]
            self.assertEqual(
                (issue["kind"], issue["owner"], issue["due"]),
                (state, "a", "2026-01-28"),
            )

    def test_person_years_and_employer_separated_levies(self):
        x = self.actual["rows"][0]
        for year, opvr, so, sn in [
            (2023, 0, 630000, 1042000),
            (2024, 300000, 630000, 1042000),
            (2025, 500000, 900000, 1036000),
            (2026, 700000, 900000, 1056000),
            (2027, 900000, 900000, 1056000),
        ]:
            month = year * 100 + 1
            self.emp["ledger"]["months"][0].update(month=month, gross=20000000)
            x.update(month=month, version=f"kz-{year}-v2", bases=dict(so=123))
            self.plan["roster"][0]["month"] = month
            r = self.call()
            t = r["totals"][0]["expected"]
            self.assertEqual((t["opvr"], t["so"], t["sn"]), (opvr, so, sn))
            self.assertIn("bases.so", [i.get("field") for i in r["issues"]])
        x.pop("bases")
        self.assertIn("missingBases", [i["kind"] for i in self.call()["issues"]])

    def test_snapshot_double_approval_lock_and_invalidation_even_on_equal_money(self):
        r = self.call()
        self.assertEqual(r["issues"], [])
        token = r["snapshot"]
        self.assertEqual(
            self.call(action="approve", snapshot=token), {"error": "denied"}
        )
        self.assertEqual(
            self.call("b", action="approve", snapshot=token), {"error": "sequence"}
        )
        s = self.call(action="submit", snapshot=token)
        self.assertFalse(s["ready"])
        self.assertTrue(s["locked"])
        self.assertTrue(self.call("b", action="approve", snapshot=token)["ready"])
        self.assertTrue(self.call()["ready"])
        self.plan["orders"] = "O2"
        self.assertEqual(
            self.call("b", action="approve", snapshot=token), {"error": "stale"}
        )
        self.plan["orders"] = "O1"
        fresh = self.call()
        self.assertNotEqual(fresh["snapshot"], token)
        self.assertFalse(fresh["ready"])
        self.assertEqual(self.call()["snapshot"], fresh["snapshot"])
        self.assertTrue(
            any(
                x["action"] == "approve" for x in self.call(action="history")["history"]
            )
        )

    def test_threshold_versions_zero_base_and_grouping_with_deadline(self):
        g = self.plan["groups"][0]
        g["required"] = ["C026", "C030", "C043"]
        self.plan["roster"][0]["prior"] = dict(net=0, gross=0)
        r = self.call()
        self.assertIn("V014", {i["rule"] for i in r["issues"]})
        g["thresholds"] = [
            dict(
                start=202601,
                end=202601,
                version="a",
                limits=dict(C026=29000000, C030=23000000, C043=1000),
            ),
            dict(
                start=202602,
                end=202612,
                version="b",
                limits=dict(C026=32000000, C030=25000000, C043=1000),
            ),
        ]
        r = self.call()
        self.assertEqual({i["rule"] for i in r["issues"]}, {"C026", "C030", "C043"})
        self.assertIn("zeroBase", {i["kind"] for i in r["issues"]})
        self.assertEqual(len(r["tasks"]), 2)
        self.assertTrue(all(i["policy"] == "a" for i in r["issues"]))
        self.assertEqual(self.call()["snapshot"], r["snapshot"])
        g["close"] = "2026-01-29"
        self.assertEqual(self.call()["tasks"][0]["due"], "2026-01-27")

    def test_next_employer_exact_boundary_and_no_silent_policy_change(self):
        g = self.plan["groups"][0]
        g["thresholds"] = [
            dict(
                start=202601,
                end=202601,
                version="a",
                limits=dict(V010=1000, V011=2500, V012=1000000, V032={"mgr": 12000000}),
            )
        ]
        self.plan["roster"][0].update(
            position="mgr",
            prior=dict(
                gross=50000000,
                bonuses=[8000000, 10000000, 12000000],
                supplement=6000000,
            ),
        )
        row = self.actual["rows"][0]
        row.update(metrics=dict(bonus=12500000, supplement=5000000))
        row["money"]["gross"] = 55000000

        def hits():
            return {
                i["rule"] for i in self.call()["issues"] if i["kind"] == "threshold"
            }

        self.assertEqual(hits(), {"V012", "V032"})
        row["money"]["gross"] += 1
        row["metrics"].update(supplement=6100000, bonus=12500001)
        self.assertEqual(hits(), {"V010", "V011", "V032"})
        row["money"]["gross"] = 30000000
        g["thresholds"][0]["limits"]["V010"] = 5000
        self.assertIn("V036", {i["rule"] for i in self.call()["issues"]})

    def test_documented_exception_is_specific_to_task_snapshot_and_date(self):
        self.plan["groups"][0]["thresholds"] = [
            dict(start=202601, end=202601, version="A", limits={"C026": 29000000})
        ]
        r = self.call()
        sign = dict(action="submit", snapshot=r["snapshot"])
        self.assertEqual(self.call(**sign), {"error": "blocked"})
        req = {
            **sign,
            "action": "exception",
            "task": r["tasks"][0]["id"],
            "reason": "Approved bonus",
            "document": "X",
            "until": "2000-01-01",
        }
        self.assertEqual(self.call("b", **req), {"error": "expired"})
        req["until"] = "2099-01-01"
        self.assertEqual(self.call("a", **req), {"error": "denied"})
        self.assertEqual(self.call("b", **req)["tasks"][0]["resolution"], "exception")
        self.call(**sign)
        self.assertTrue(
            self.call("b", action="approve", snapshot=r["snapshot"])["ready"]
        )
        self.plan["timesheet"] = "new"
        r = self.call()
        self.assertFalse(r["ready"])
        self.assertEqual(r["tasks"][0]["resolution"], "open")
        self.actual["rows"][0]["money"]["gross"] += 1
        r = self.call()
        req.update(
            snapshot=r["snapshot"],
            task=next(x["id"] for x in r["tasks"] if x["priority"] == "P1"),
        )
        self.assertEqual(self.call("b", **req), {"error": "nonWaivable"})

    def test_labour_controls_distinct_cumulative_and_no_masking_by_one_time_bonus(self):
        self.plan["roster"][0].update(
            work=dict(
                week=5,
                hours=40,
                regular=960,
                norm=960,
                rate=200000,
                overtime=120,
                night=120,
                special=120,
                exit=20260105,
            ),
            compensation=5000000,
            collection=dict(base=20000000, capBP=5000, documents=["W1", "W2"]),
            intervals=[[20260101, 1200, 1920]],
            average=dict(months=8, rate=1800000),
        )
        self.actual["rows"][0].update(
            work=dict(
                base=8000000,
                overtimePay=400000,
                nightPay=0,
                specialPay=600000,
                paidOn=20260112,
                compensation=0,
            ),
            deductions=[["W1", 6000000], ["W2", 5000000]],
            intervals=[
                [20260101, 1200, 1920],
                [20260101, 1200, 1440],
                [20260102, 0, 480],
            ],
            average=dict(months=12, rate=1200000),
        )
        issues = self.call()["issues"]
        self.assertTrue(
            {"KZ12", "KZ13", "KZ14", "KZ15", "KZ17", "KZ18", "KZ23"}
            <= {i["rule"] for i in issues}
        )
        for field, delta in [
            ("base", -500000),
            ("overtimePay", -200000),
            ("nightPay", -600000),
            ("deductions", 1000000),
            ("duplicateMinutes", 720),
        ]:
            self.assertIn(
                (field, delta), [(i.get("field"), i.get("delta")) for i in issues]
            )
        self.assertEqual(sum(i["rule"] == "KZ17" for i in issues), 2)

    def test_evidence_dates_paid_leave_and_changes_covered_by_month(self):
        e = self.plan["roster"][0]
        e.update(
            proofs=[
                dict(
                    kind="relief",
                    payment="vosms",
                    document="R",
                    start=20250101,
                    end=20251231,
                    date=20260101,
                )
            ],
            changes=[
                dict(id="X", first=202511, old=1, new=2),
                dict(id="Y", first=202601, old=1, new=1),
                dict(id="Z", first=202601, old=0, new=1),
            ],
            leave=[dict(id="A", date=20260203, amount=1450000)],
        )
        a = self.actual["rows"][0]
        a.update(
            proofs=["R"],
            effects=[
                dict(id="X", months=[202511, 202601], delta=-1),
                dict(id="Y", months=[202601], delta=0),
            ],
            leave=[
                dict(id="A", date=20260203, amount=1450000),
                dict(id="B", date=20260203, amount=1450000),
            ],
        )
        issues = self.call()["issues"]
        self.assertTrue({"KZ04", "KZ16", "V008", "V009"} <= {x["rule"] for x in issues})
        self.assertIn([202512], [x.get("missing") for x in issues])
        self.assertEqual(
            [x["kind"] for x in issues if x["rule"] == "V009"],
            ["zeroWithoutReason", "lostChange"],
        )
        self.assertTrue(
            any(x["rule"] == "KZ16" and x.get("delta") == 1450000 for x in issues)
        )
        e["proofs"][0]["end"] = 20260131
        a["effects"][0]["months"].insert(1, 202512)
        a["effects"][1]["reason"] = "unchanged"
        a["effects"].append(dict(id="Z", months=[202601], delta=1))
        a["leave"].pop()
        self.assertEqual(self.call()["issues"], [])

    def test_perimeter_three_assignments_multiple_groups_and_organizations(self):
        m = self.emp["ledger"]["months"][0]
        del m["gross"]
        m["contracts"] = [
            dict(contract="CA", gross=30000000),
            dict(contract="X", gross=12000000),
        ]
        self.plan["roster"].extend(
            [
                dict(assignment(revision=1), contract="X", group="other"),
                assignment("B", revision=1),
            ]
        )
        self.plan["groups"].append(dict(self.plan["groups"][0], group="other"))
        self.plan["organizations"][0]["employees"].append(person("B", 12000000))
        self.actual["rows"] += [dict(amount_row(), contract="X", group="other")] * 2
        r = self.call()
        self.assertEqual(
            r["population"], dict(expected=3, people=2, received=3, distinct=2)
        )
        self.assertEqual(
            {i["kind"] for i in r["issues"] if i["rule"] == "V034"},
            {"missing", "duplicate"},
        )
        self.assertEqual(r["byPerson"][0]["expected"]["gross"], 42000000)
        self.assertEqual(r["byPerson"][0]["expected"]["opv"], 4200000)
        self.plan["organizations"].append(
            dict(organization="K2", employees=[person("A", 30000000)])
        )
        self.plan["roster"].append(dict(assignment(revision=1), organization="K2"))
        self.plan["groups"].append(dict(self.plan["groups"][0], organization="K2"))
        self.actual["rows"].append(dict(amount_row(), organization="K2"))
        self.assertEqual(self.call()["coverage"], "unknown")
        self.access["a"]["scope"]["K2"] = ["*"]
        r = self.call()
        self.assertEqual(r["population"]["people"], 3)
        self.assertEqual(
            next(
                t["expected"]["gross"] for t in r["totals"] if t["organization"] == "K2"
            ),
            30000000,
        )

    def test_explain_same_run_correction_preserves_previous_issue_and_delta_once(self):
        a = self.actual["rows"][0]
        a["money"]["gross"] += 1000000
        old = self.call()
        a["money"]["gross"] -= 1000000
        r = self.call()
        self.assertEqual(r["issues"], [])
        self.assertEqual(r["changes"][0]["delta"], -1000000)
        self.assertEqual(self.call()["changes"], [])
        self.assertEqual(
            self.call(action="submit", snapshot=r["snapshot"]),
            {"error": "explanationRequired"},
        )
        req = dict(
            action="explain",
            snapshot=r["snapshot"],
            reason="Исправлена загрузка",
            document="PAY-2",
        )
        self.assertTrue(self.call(**req)["explained"])
        self.assertTrue(self.call(action="submit", snapshot=r["snapshot"])["locked"])
        h = self.call(action="history")["history"]
        self.assertTrue(any(x["action"] == "explain" for x in h))
        self.assertTrue(
            any(
                x["action"] == "recheck"
                and x["detail"].get("resolved") == [old["tasks"][0]["id"]]
                for x in h
            )
        )

    def test_mandatory_inputs_messages_and_no_false_zero_on_missing_coverage(self):
        g = self.plan["groups"][0]
        g.update(checks=["KZ12", "KZ13", "KZ14", "KZ15", "KZ23"], messages=["PAY-1"])
        self.actual["rows"][0]["messages"] = ["PAY-1", "PAY-1", "PAY-3"]
        r = self.call()
        self.assertEqual(
            {i["field"] for i in r["issues"] if i["rule"] == "V001"}, set(g["checks"])
        )
        self.assertEqual(sum(i["rule"] == "C045" for i in r["issues"]), 1)
        self.assertEqual(r["assignments"][0]["checks"]["KZ12"], "missing")
        self.assertEqual(r["assignments"][0]["checks"]["KZ08"], "passed")
        self.assertEqual(
            self.call(action="submit", snapshot=r["snapshot"]), {"error": "blocked"}
        )

    def test_visible_report_is_escaped_and_hidden_department_has_no_detail(self):
        row = self.actual["rows"][0]
        row["document"] = "<pay>"
        row["money"]["so"] += 1
        page = self.call(fmt="html")
        for t in [
            "KZ08",
            "&lt;pay&gt;",
            "13 500",
            "13 500,01",
            "0,01",
            "2026-01-28",
            "Заблокировано",
        ]:
            self.assertIn(t, page)
        self.assertNotIn("<pay>", page)
        self.access["a"]["scope"]["KZ"] = ["other"]
        page = self.call(fmt="html")
        self.assertIn("Неполный охват", page)
        self.assertNotIn("pay&gt;", page)
        self.assertNotIn("13 500", page)

    def test_order_lock_during_approval_requires_logged_reopen(self):
        r = self.call()
        self.call(action="submit", snapshot=r["snapshot"])
        change = dict(action="registerOrder", run="JAN", document="leave/2")
        self.assertEqual(self.call("h", **change), {"error": "locked"})
        self.assertFalse(
            self.call(
                "b", action="reopen", snapshot=r["snapshot"], reason="Отзыв из отпуска"
            )["locked"]
        )
        self.assertEqual(self.call("h", **change), {"recorded": True})
        self.assertNotEqual(self.call()["snapshot"], r["snapshot"])
        self.assertTrue(any(i["kind"] == "pendingOrder" for i in self.call()["issues"]))
        self.plan["orders"] = "leave/2"
        self.assertFalse(self.call()["issues"])

    def test_transfer_group_uses_dated_grade_position_and_cost_centre(self):
        g = self.plan["groups"][0]
        g.update(
            matches=[
                dict(start=202601, end=202612, grade="2", position="mgr", cost="A")
            ]
        )
        self.plan["roster"][0].update(grade="2", position="mgr", cost="A")
        self.assertEqual(self.call()["issues"], [])
        self.plan["roster"][0]["cost"] = "B"
        self.assertIn("F152", {i["rule"] for i in self.call()["issues"]})
        self.plan["groups"].append(
            dict(
                g,
                group="G2",
                matches=[
                    dict(start=202601, end=202612, grade="2", position="mgr", cost="B")
                ],
            )
        )
        r = self.call()
        self.assertEqual(
            next(i["expected"] for i in r["issues"] if i["rule"] == "F152"), "G2"
        )

    def test_prior_context_and_negative_carry_after_normalizing_sign(self):
        self.plan["groups"][0]["previous"] = dict(people=2, gross=50000000)
        self.plan["roster"][0]["accumulators"] = [
            dict(payment="opv", amount=4000000, sign=-1)
        ]
        self.actual["rows"][0]["accumulators"] = [
            dict(payment="opv", month=202601, amount=1500000, document="REV")
        ]
        r = self.call()
        self.assertEqual(r["totals"][0]["movement"], dict(people=-1, gross=-20000000))
        self.assertEqual(
            next(i["actual"] for i in r["issues"] if i["rule"] == "V042"), -1500000
        )
        self.actual["rows"][0]["accumulators"][0].update(month=202512)
        self.assertEqual(
            [i["kind"] for i in self.call()["issues"]], ["incompatiblePeriod"]
        )

    def test_no_silent_acceptance_of_unexecuted_downstream_rule_and_unmapped_amount(
        self,
    ):
        a = self.actual["rows"][0]
        a["money"]["otherTax"] = 123
        a["executed"] = {"KZ08": "skipped"}
        self.plan["groups"][0]["receipts"] = ["KZ08", "KZ06"]
        r = self.call()
        self.assertTrue(
            {"KZ06", "KZ08", "otherTax"}
            <= {x["field"] for x in r["issues"] if x["rule"] == "V001"}
        )
        a["executed"] = {"KZ08": "ok", "KZ06": "ok"}
        del a["money"]["otherTax"]
        self.assertFalse(self.call()["issues"])

    def test_no_silent_rounding_of_2026_health_or_pension_limits(self):
        self.emp["ledger"]["months"][0]["gross"] = 500000000
        r = self.call()
        t = r["byPerson"][0]["expected"]
        self.assertEqual(
            [t[f] for f in ["vosms", "oosms", "opv", "opvr", "so"]],
            [3400000, 10200000, 42500000, 14875000, 2975000],
        )
        self.assertEqual(
            next(i["delta"] for i in r["issues"] if i.get("field") == "oosms"), -9300000
        )

    def test_invalid_snapshot_must_revoke_before_reverting_to_old_input(self):
        s = self.call()["snapshot"]
        self.call(action="submit", snapshot=s)
        self.assertTrue(self.call("b", action="approve", snapshot=s)["ready"])
        self.plan["roster"] *= 2
        self.assertEqual(self.call(), dict(error="invalidControl"))
        self.plan["roster"].pop()
        self.assertFalse(self.call()["ready"])

    def test_deferred_queue_follows_individual_deadline_and_stays_visible(self):
        e = self.plan["roster"][0]
        e["changes"] = [
            dict(
                id="RAISE",
                first=202601,
                old=11,
                new=12,
                deferUntil="2099-01-01",
                reason="Waiting for evidence",
            )
        ]
        t = self.call()["tasks"][0]
        self.assertEqual(t["due"], "2099-01-01")
        self.assertFalse(t["overdue"])
        e["changes"][0]["deferUntil"] = "2026-02-01"
        self.assertEqual(self.call()["tasks"][0]["due"], "2026-02-01")

    def test_deferred_queue_metrics_currency_and_exact_percent_limits(self):
        self.plan["groups"][0]["thresholds"] = [
            dict(
                start=202601,
                end=202612,
                version="x",
                limits={
                    "C027": 10,
                    "C035": 1000,
                    "C039": 24000000,
                    "C041": 3000000,
                    "C042": 10,
                    "C043": 100,
                    "C044": 15,
                    "C048O": 500,
                    "C049": 3000,
                },
            )
        ]
        self.plan["roster"][0].update(
            offCycleBase=1000000, annual=3000000, prior=dict(net=22000000)
        )
        self.actual["rows"][0].update(
            metrics=dict(
                overtimePay=3000001, retro=-11, retroFrom="2026-01-01", offCycle=1050001
            )
        )
        self.assertEqual(
            {i["rule"] for i in self.call()["issues"]},
            set(self.plan["groups"][0]["thresholds"][0]["limits"]),
        )

    def test_cross_agent_duplicate_basic_even_with_two_signed_confirmations(self):
        from copy import deepcopy

        self.emp["ledger"]["months"][0]["basic"] = True
        self.plan["roster"][0].update(
            personRef="P101",
            soleAgentConfirmed=True,
            proofs=[
                dict(
                    kind="basic",
                    payment="ipn",
                    document="P",
                    date=20260101,
                    start=20260101,
                    end=20261231,
                )
            ],
        )
        self.actual["rows"][0]["proofs"] = ["P"]
        for rows in [
            self.plan["organizations"],
            self.plan["groups"],
            self.plan["roster"],
            self.actual["rows"],
        ]:
            rows.append(dict(deepcopy(rows[0]), organization="Z"))
        self.access["a"]["scope"]["Z"] = ["*"]
        issues = self.call()["issues"]
        self.assertEqual(sum(x["kind"] == "duplicateBasicAgent" for x in issues), 2)

    def test_net_outcomes_distinguish_zero_advance_and_missing(self):
        f = self.actual["rows"][0]
        for gross, net, paid, kind in [
            (0, 0, 0, "zeroGross"),
            (100, 0, 0, "withheld"),
            (100, 80, 80, "settledByAdvance"),
            (100, None, 0, "missingNet"),
        ]:
            f["money"].update(gross=gross, net=net, paid=paid)
            f["advanceApplied"] = paid
            if net is None:
                del f["money"]["net"]
            self.assertEqual(self.call()["assignments"][0]["netState"], kind)
