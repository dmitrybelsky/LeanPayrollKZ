"""RFP v6 through the local payroll control CLI. Amounts in tiyn."""

from test_p33_p34 import ControlCase


class Evidence(ControlCase):
    def test_v009_zero_requires_text_before_submission(self):
        self.plan["roster"][0]["changes"] = [dict(id="X", first=202601, old=1, new=1)]
        effect = dict(id="X", months=[202601], delta=0)
        self.actual["rows"][0]["effects"] = [effect]
        for reason in (None, False, True, 0, 12, [], {}, "  \t\u00a0"):
            with self.subTest(reason=reason):
                effect["reason"] = reason
                r = self.call()
                self.assertEqual(
                    [(i["rule"], i["kind"]) for i in r["issues"]],
                    [("V009", "zeroWithoutReason")],
                )
                self.assertEqual(
                    self.call(action="submit", snapshot=r["snapshot"]),
                    {"error": "blocked"},
                )
        effect["reason"] = "Сумма не изменилась"
        self.assertEqual(self.call()["issues"], [])

    def test_v009_invisible_reason_and_non_integer_delta(self):
        self.plan["roster"][0]["changes"] = [dict(id="X", first=202601, old=2, new=1)]
        effect = dict(id="X", months=[202601], delta=0, reason="\u200b\ufeff\x00")
        self.actual["rows"][0]["effects"] = [effect]
        self.assertEqual(
            [i["kind"] for i in self.call()["issues"]], ["zeroWithoutReason"]
        )
        effect["reason"] = "Документ №1"
        for delta in [False, 0.0, "0"]:
            effect["delta"] = delta
            self.assertEqual(self.call(), {"error": "invalidControl"})

    def test_kz23_same_wrong_month_blocks_both_sources(self):
        e = self.plan["roster"][0]
        a = self.actual["rows"][0]
        for foreign in ([[20251201, 1200, 1920]], [[20260201, 0, 120]]):
            e["intervals"] = a["intervals"] = foreign
            r = self.call()
            self.assertEqual(
                {(i["rule"], i["kind"], i["field"]) for i in r["issues"]},
                {("KZ23", "outsidePeriod", f) for f in ("plan", "actual")},
            )
            self.assertEqual(
                self.call(action="submit", snapshot=r["snapshot"]), {"error": "blocked"}
            )

    def test_kz23_split_shift_and_only_its_contiguous_tail(self):
        e = self.plan["roster"][0]
        a = self.actual["rows"][0]
        e["intervals"] = [[20260131, 1200, 1920]]
        a["intervals"] = [[20260201, 0, 480], [20260131, 1200, 1440]]
        self.assertEqual(self.call()["issues"], [])
        for tail in ([20260201, 1, 480], [20260201, 0, 1201], [20260202, 0, 480]):
            a["intervals"][0] = tail
            self.assertIn("outsidePeriod", [i["kind"] for i in self.call()["issues"]])

    def test_kz23_cross_month_minutes_count_once_per_contract(self):
        months = self.emp["ledger"]["months"]
        months.append(dict(months[0], month=202602))
        for rows in (self.plan["roster"], self.actual["rows"]):
            rows[0]["intervals"] = [[20260131, 1200, 1920]]
            rows.append(dict(rows[0], month=202602, intervals=[[20260201, 0, 540]]))

        def repeats():
            return [
                (i["month"], i["field"], i["actual"])
                for i in self.call()["issues"]
                if i["rule"] == "KZ23"
            ]

        self.assertEqual(repeats(), [(202602, "plan", 480), (202602, "actual", 480)])
        for rows in (self.plan["roster"], self.actual["rows"]):
            rows[1]["intervals"][0][1] = 480
        self.assertEqual(repeats(), [])

    def test_kz23_june_transition_same_duration_different_dates(self):
        e = self.plan["roster"][0]
        a = self.actual["rows"][0]
        for row in (self.emp["ledger"]["months"][0], e, a):
            row["month"] = 202606
        e["intervals"] = [[20260607, 1320, 1800]]
        a["intervals"] = [[20260607, 1320, 1440], [20260608, 0, 360]]
        self.assertEqual(self.call()["issues"], [])
        a["intervals"][1][0] = 20260609
        (issue,) = self.call()["issues"]
        self.assertEqual((issue["rule"], issue["field"]), ("KZ23", "intervals"))

    def test_report_shows_missing_rule_and_coverage_to_approver(self):
        self.plan["groups"][0].update(checks=["KZ06", "KZ07"], disabled=["KZ07"])
        html = self.call("b", fmt="html").split("<details>")[0]
        self.assertIn("Выполнено правил", html)
        self.assertIn("1 из 2", html)
        self.assertIn("Видимость назначений", html)


# Monthly fixtures for an ordinary contract at 300,000 KZT, no deductions.
# Columns: OPVR, social contributions, social tax, employer total, full minimum.
ANNUAL = {
    2023: (0, 945000, 1563000, 3408000, 7000000),
    2024: (450000, 945000, 1563000, 3858000, 8500000),
    2025: (750000, 1350000, 1554000, 4554000, 8500000),
    2026: (1050000, 1350000, 1584000, 4884000, 8500000),
    2027: (1350000, 1350000, 1584000, 5184000, 11000000),
}


class Scenarios:
    def setUp(self):
        super().setUp()
        self.month = self.year * 100 + 1
        self.plan["run"] = str(self.month)
        self.emp["ledger"]["months"][0]["month"] = self.month
        self.e = self.plan["roster"][0]
        self.a = self.actual["rows"][0]
        self.g = self.plan["groups"][0]
        self.g.update(close=f"{self.year}-01-30")
        self.e.update(month=self.month)
        self.a.update(month=self.month, version=f"kz-{self.year}-v2")
        opvr, so, sn, employer, self.minimum = ANNUAL[self.year]
        self.a["money"].update(
            opvr=opvr,
            so=so,
            sn=sn,
            employer=employer,
            gross_plus_employer=30000000 + employer,
        )
        if self.year == 2023:
            self.a["bases"]["opvr"] = 0

    def policy(self, **limits):
        self.g.update(
            required=list(limits),
            thresholds=[
                dict(start=self.month, end=self.month, version="v1", limits=limits)
            ],
        )

    def test_v001_disabled_rule_not_counted_as_executed(self):
        self.g["checks"] = [f"KZ{n:02}" for n in range(1, 12)] + ["KZ24"]
        self.g["disabled"] = ["KZ07"]
        report = self.call()
        row = report["assignments"][0]
        self.assertEqual(
            row["ruleCoverage"], dict(required=12, executed=11, missing=["KZ07"])
        )
        self.assertEqual(row["checks"]["KZ07"], "missing")
        self.assertEqual(
            self.call(action="submit", snapshot=report["snapshot"]),
            {"error": "blocked"},
        )
        self.g["disabled"] = []
        self.assertEqual(self.call()["assignments"][0]["ruleCoverage"]["executed"], 12)

    def test_v002_pcc04_reviewer_sees_owner_gap_without_self_grant(self):
        from copy import deepcopy

        employee = deepcopy(self.emp)
        employee.update(person="B", contract="CB", department="HIDDEN")
        self.plan["organizations"][0]["employees"].append(employee)
        for rows in (self.plan["roster"], self.actual["rows"]):
            rows.append(dict(rows[0], person="B", contract="CB", department="HIDDEN"))
        self.access["a"]["scope"] = {"KZ": ["D"]}
        self.assertEqual(self.call(), {"ready": False, "coverage": "unknown"})
        r = self.call("b")
        self.assertEqual(
            r["ownerCoverage"],
            [
                dict(
                    organization="KZ",
                    month=self.month,
                    group="G",
                    owner="a",
                    expected=2,
                    visible=1,
                    missing=1,
                )
            ],
        )
        self.assertEqual(
            [(i["rule"], i["kind"], i["deputy"], i["due"]) for i in r["issues"]],
            [("V002", "scopeGap", "b", f"{self.year}-01-28")],
        )
        self.access["a"]["scope"] = {"KZ": ["*"]}
        self.assertEqual(self.call()["issues"], [])

    def test_v035_distinct_revisions_and_grouped_causes(self):
        self.policy(C030=23000000, C043=500)
        self.e["prior"] = dict(net=20000000)
        r = self.call()
        self.assertEqual([t["rules"] for t in r["tasks"]], [["C030", "C043"]])
        tid = r["tasks"][0]["id"]
        self.assertEqual(self.call()["tasks"][0]["id"], tid)
        self.a["revision"] = self.e["revision"] = 2
        self.assertNotEqual(self.call()["tasks"][0]["id"], tid)

    def test_v036_changing_the_limit_is_not_a_payroll_correction(self):
        self.policy(C041=5000000)
        self.a["metrics"] = dict(overtimePay=6000000)
        old = self.call()
        self.assertEqual(old["issues"][0]["delta"], 1000000)
        self.g["thresholds"][0].update(version="v2", limits=dict(C041=8000000))
        now = self.call()
        self.assertEqual(now["issues"], [])
        self.assertFalse(now["explained"])
        self.assertEqual(now["changes"], [])
        self.assertEqual(
            now["policyChanges"],
            [
                dict(
                    organization="KZ",
                    month=self.month,
                    group="G",
                    before="v1",
                    after="v2",
                )
            ],
        )
        self.assertEqual(self.call()["policyChanges"], now["policyChanges"])
        self.g["thresholds"][0]["version"] = "v1"
        self.assertIn("redefinedPolicy", [i["kind"] for i in self.call()["issues"]])

    def test_v013_v042_period_and_normalized_reversal(self):
        self.e["accumulators"] = [
            dict(payment="opv", amount=40000000, sign=-1, month=self.month)
        ]
        acc = dict(payment="opv", amount=-39000000, month=self.month, document="REV")
        self.a["accumulators"] = [acc]
        (issue,) = self.call()["issues"]
        self.assertEqual((issue["rule"], issue["delta"]), ("V013", -1000000))
        acc.update(amount=1500000)
        negative = next(i for i in self.call()["issues"] if i["rule"] == "V042")
        self.assertEqual((negative["actual"], negative["basis"]), (-1500000, "REV"))
        self.e["accumulators"][0]["month"] += 1
        self.assertEqual(
            [i["kind"] for i in self.call()["issues"]], ["incompatiblePeriod"]
        )

    def test_v011_v012_v032_bonus_average_and_supplement(self):
        self.policy(V011=2500, V012=1000000, V032={"mgr": 12000000, "dir": 20000000})
        self.e.update(
            position="mgr",
            prior=dict(bonuses=[8000000, 10000000, 12000000], supplement=6000000),
        )
        self.a["metrics"] = dict(bonus=13000000, supplement=5000000)
        self.assertEqual(
            {i["rule"] for i in self.call()["issues"]}, {"V011", "V012", "V032"}
        )
        self.a["metrics"].update(bonus=12500000, supplement=7000000)
        self.e["position"] = "dir"
        self.assertEqual([i["rule"] for i in self.call()["issues"]], ["V012"])
        self.a["metrics"]["supplement"] = 6100000
        self.assertEqual(self.call()["issues"], [])
        self.e["prior"]["bonuses"].pop()
        del self.a["metrics"]["supplement"]
        self.assertEqual(
            {i["kind"] for i in self.call()["issues"]}, {"shortHistory", "missingLine"}
        )
        self.a["metrics"]["bonus"] = 15000000
        self.e["position"] = "mgr"
        hit = next(i for i in self.call()["issues"] if i["rule"] == "V032")
        self.assertEqual(hit["delta"], 3000000)

    def test_c026_c030_c039_c031_absolute_money_boundaries(self):
        self.policy(C026=30000000, C030=23760000, C039=23760000)
        self.assertEqual(self.call()["issues"], [])
        self.a["money"].update(gross=30000001, net=23760001)

        def hits():
            return {
                (i["rule"], i["delta"])
                for i in self.call()["issues"]
                if i["kind"] == "threshold"
            }

        self.assertEqual(hits(), {("C026", 1), ("C030", 1)})
        self.a["money"].update(net=23759999, gross=-1)
        self.assertEqual(hits(), {("C039", -1)})
        self.assertIn(
            ("C031", "negativeGross"),
            {(i["rule"], i["kind"]) for i in self.call()["issues"]},
        )

    def test_c035_c041_c043_c048o_c049_rates_and_zero_denominators(self):
        self.policy(C035=2500, C041=7500000, C043=500, C048O=500, C049=3000)
        self.e.update(prior=dict(net=24000000), offCycleBase=1000000, annual=3500000)
        self.a["metrics"] = dict(overtimePay=7500000, offCycle=1050000)
        self.assertEqual(self.call()["issues"], [])
        self.a["money"]["net"] = 25200000

        def hits(kind):
            return {i["rule"] for i in self.call()["issues"] if i["kind"] == kind}

        self.assertEqual(hits("threshold"), set())
        self.a["money"]["net"] += 1
        self.a["metrics"].update(overtimePay=7500001, offCycle=1050001)
        self.assertEqual(hits("threshold"), {"C035", "C041", "C043", "C048O", "C049"})
        self.e.update(prior=dict(net=0), offCycleBase=0, annual=0)
        self.a["money"]["gross"] = 0
        self.assertEqual(hits("zeroBase"), {"C035", "C043", "C048O", "C049"})

    def test_pcc03_movement_retry_and_rejection(self):
        self.g["previous"] = dict(people=3, gross=90000000)
        self.assertEqual(
            self.call()["totals"][0]["movement"], dict(people=-2, gross=-60000000)
        )
        for status in ("failed", "blocked", "retry"):
            self.a.update(state=status, reason="R")
            report = self.call()
            self.assertFalse(report["totals"][0]["complete"])
            self.assertEqual(report["assignments"][0]["state"], status)
            self.assertTrue(report["issues"][0]["justified"])

    def test_kz12_minimum_excludes_bonus(self):
        self.e["work"] = dict(
            week=5,
            hours=40,
            regular=960,
            norm=960,
            rate=200000,
            overtime=0,
            night=0,
            special=0,
            exit=0,
        )
        self.a["work"] = dict(base=self.minimum - 500000)
        self.a["metrics"] = dict(bonus=2000000)
        (issue,) = self.call()["issues"]
        self.assertEqual((issue["rule"], issue["delta"]), ("KZ12", -500000))
        self.a["work"]["base"] = self.minimum
        self.assertEqual(self.call()["issues"], [])

    def test_v014_limits_by_group_and_v035_independent_assignments(self):
        from copy import deepcopy

        self.policy(C041=5000000)
        self.a["metrics"] = dict(overtimePay=7500000)
        for name, limit in (("B", 10000000), ("C", None)):
            employee = deepcopy(self.emp)
            employee.update(person=name, contract="C" + name)
            self.plan["organizations"][0]["employees"].append(employee)
            for rows in (self.plan["roster"], self.actual["rows"]):
                rows.append(dict(rows[0], person=name, contract="C" + name, group=name))
            group = deepcopy(self.g)
            group.update(group=name)
            group["thresholds"][0]["limits"] = {} if limit is None else {"C041": limit}
            self.plan["groups"].append(group)
        r = self.call()
        self.assertEqual(
            [(i["person"], i["rule"], i["policy"]) for i in r["issues"]],
            [("A", "C041", "v1"), ("C", "V014", "v1")],
        )
        self.assertEqual(len(r["tasks"]), 2)
        self.g["thresholds"].append(dict(self.g["thresholds"][0], version="overlap"))
        self.assertEqual(self.call()["issues"][0]["kind"], "missingOrAmbiguousPolicy")

    def test_v009_three_events_known_result_zero_and_lost(self):
        self.e["changes"] = [dict(id=k, first=self.month, old=0, new=1) for k in "XYZ"]
        self.a["effects"] = [
            dict(id="X", months=[self.month], delta=-1),
            dict(id="Y", months=[self.month], delta=0, reason=None),
        ]

        def problems():
            return [(i["field"], i["kind"]) for i in self.call()["issues"]]

        self.assertEqual(problems(), [("Y", "zeroWithoutReason"), ("Z", "lostChange")])
        self.a["effects"][1]["reason"] = "Изменение без влияния на сумму"
        self.assertEqual(problems(), [("Z", "lostChange")])

    def test_kz23_year_boundary_split_duplicate_and_correction(self):
        dec = self.year * 100 + 12
        for row in (self.emp["ledger"]["months"][0], self.e, self.a):
            row["month"] = dec
        self.e["revision"] = self.a["revision"] = 2
        self.e["intervals"] = [[dec * 100 + 31, 1200, 1920]]
        self.a["intervals"] = [
            [dec * 100 + 31, 1200, 1440],
            [(self.year + 1) * 10000 + 101, 0, 480],
        ]
        self.assertEqual(self.call()["issues"], [])
        self.a["intervals"] += self.e["intervals"]
        (issue,) = self.call()["issues"]
        self.assertEqual(
            (issue["rule"], issue["field"], issue["delta"]),
            ("KZ23", "duplicateMinutes", 720),
        )
        self.e["intervals"] = self.a["intervals"] = [[dec * 100 - 99, 0, 100]]
        self.assertEqual(
            [i["kind"] for i in self.call()["issues"]], ["outsidePeriod"] * 2
        )

    def test_v001_invalid_work_norms_cannot_confirm_execution(self):
        self.g["checks"] = ["KZ12", "KZ13", "KZ14"]
        self.e["work"] = dict(
            week=5,
            hours=40,
            regular=480,
            norm=0,
            rate=200000,
            overtime=0,
            night=0,
            special=0,
            exit=0,
        )
        r = self.call()
        self.assertEqual(r["assignments"][0]["ruleCoverage"]["executed"], 0)
        self.assertEqual(r["assignments"][0]["checks"]["KZ12"], "missing")


class Y2023(Scenarios, ControlCase):
    year = 2023


class Y2024(Scenarios, ControlCase):
    year = 2024


class Y2025(Scenarios, ControlCase):
    year = 2025


class Y2026(Scenarios, ControlCase):
    year = 2026


class Y2027(Scenarios, ControlCase):
    year = 2027
