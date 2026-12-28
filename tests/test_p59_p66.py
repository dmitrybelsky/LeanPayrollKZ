"""RFP v6. Synthetic export manifests and independent control plans."""

from copy import deepcopy
import unittest
from test_p45_p57 import rule
from test_p45_p57 import example

YEARS = range(2023, 2028)


def scope(y):
    return dict(
        organization="KZ", snapshot="S1", release="3.1", revision=1, month=y * 100 + 2
    )


class Snapshot(unittest.TestCase):
    def test_empty_journal_needs_independent_reason(self):
        for y in YEARS:
            s = scope(y)
            people = [dict(person="P", contract="C", department="D")]
            q = dict(
                source=dict(s, documents=[]),
                target=s,
                actual=people,
                external=people,
                control=dict(s, roster=people),
            )
            self.assertFalse(rule("snapshotCheck", **q)["matched"])
            q["control"].update(documents=[], emptyReason="no movements per act")
            self.assertTrue(rule("snapshotCheck", **q)["matched"])
            q["control"]["documents"] = [
                dict(id="D", month=s["month"], posted=True, deleted=False)
            ]
            self.assertFalse(rule("snapshotCheck", **q)["matched"])

    def test_every_section_has_independent_membership_and_repeat(self):
        for y in YEARS:
            data = inventory(y)
            out = rule("inventoryCheck", **data)
            self.assertTrue(out["matched"])
            self.assertEqual(out["counts"]["staff"], 3)
            for section in SECTIONS:
                q = deepcopy(data)
                for side in ("source", "target", "repeat"):
                    q[side][section].pop()
                with self.subTest(year=y, section=section):
                    self.assertFalse(rule("inventoryCheck", **q)["matched"])
            data["repeat"]["staff"].reverse()
            self.assertTrue(rule("inventoryCheck", **data)["matched"])
            data["repeat"]["staff"][0]["department"] = "X"
            self.assertFalse(rule("inventoryCheck", **data)["matched"])


SECTIONS = (
    "staff",
    "t13",
    "documents",
    "registers",
    "movements",
    "balances",
    "payroll",
)


def carry(inv):
    return [{k: v for k, v in row.items() if k != "closing"} for row in inv["balances"]]


def inventory(y):
    s = dict(scope(y), base="B")
    key = dict(person="P", contract="C", department="D")
    a = dict(key, id="1", status="active")
    b = dict(a, contract="C2", id="2", status="zero", reason="unpaid leave")
    c = dict(a, id="3", department="D2", status="exit", reason="transfer order")
    doc = dict(id="M", month=s["month"], posted=True, deleted=False)
    inv = dict(
        s,
        staff=[a, b, c],
        documents=[doc],
        t13=[dict(key, shift="N", date=y * 10000 + 210, start=60, stop=120)],
        registers=[dict(key, id="R", document="M", value=10)],
        movements=[dict(key, id="L", document="M", balance="B", value=-1)],
        balances=[dict(key, id="B", account="3350", value=-12, closing=-13)],
        payroll=[dict(key, gross=10), dict(key, contract="C2", gross=0)],
    )
    q = {k: deepcopy(inv) for k in ("control", "source", "target", "repeat")}
    q["control"]["previous"] = dict(
        s, month=y * 100 + 1, snapshot="prior", balances=carry(inv)
    )
    return q


class Membership(unittest.TestCase):
    def test_shared_errors_are_not_evidence(self):
        for y in YEARS:
            for section, change in [
                ("staff", dict(base="other")),
                ("t13", dict(release="4")),
                ("documents", dict(month=y * 100 + 1)),
                ("registers", dict(document="gone")),
                ("payroll", dict(person="unknown")),
                ("movements", dict(revision=2)),
                ("balances", dict(organization="other")),
                ("staff", dict(status="exit")),
            ]:
                q = inventory(y)
                for x in q.values():
                    x[section][0].update(change)
                with self.subTest(y=y, section=section, change=change):
                    with self.assertRaises(ValueError):
                        rule("inventoryCheck", **q)
            q = inventory(y)
            for x in q.values():
                x["payroll"][1]["gross"] = 1
            with self.assertRaises(ValueError):
                rule("inventoryCheck", **q)
            q = inventory(y)
            for x in q.values():
                x["documents"][0]["posted"] = False
            self.assertFalse(rule("inventoryCheck", **q)["matched"])

    def test_carry_including_exit_and_offsetting_differences(self):
        for y in YEARS:
            q = inventory(y)
            c = q["control"]
            for side in q.values():
                side["balances"].append(
                    dict(
                        side["balances"][0],
                        id="exit",
                        department="D2",
                        value=12,
                        closing=12,
                    )
                )
            prev = c["previous"]
            prev.update(month=y * 100 + 1, balances=carry(c))
            self.assertTrue(rule("inventoryCheck", **q)["matched"])
            prev["balances"][0]["value"] -= 1
            prev["balances"][1]["value"] += 1
            self.assertFalse(rule("inventoryCheck", **q)["matched"])
            prev["balances"] = carry(c)
            prev["release"] = "2.0"
            with self.assertRaises(ValueError):
                rule("inventoryCheck", **q)
            prev["mapping"] = "approved conversion 2.0"
            with self.assertRaises(ValueError):
                rule("inventoryCheck", **q)
            prev["month"] -= 1
            with self.assertRaises(ValueError):
                rule("inventoryCheck", **q)


class Review(unittest.TestCase):
    def test_orphan_decision_and_changed_assignment(self):
        for y in YEARS:
            issue = dict(
                id="I",
                owner="A",
                priority="P1",
                group="G",
                document="D",
                threshold=10,
                actual=11,
                revision=1,
                lead=1,
                person="P",
                contract="C",
                line="L",
                date=y * 10000 + 201,
            )
            close = y * 10000 + 205
            q = dict(
                asOf=close,
                groups=[dict(id="G", close=close)],
                signals=[issue],
                decisions=[
                    dict(issue, author="B", action="waive", reason="act", close=close)
                ],
            )
            self.assertTrue(rule("signalReview", **q)["matched"])
            q["signals"] = []
            with self.assertRaises(ValueError):
                rule("signalReview", **q)
            for k, v in dict(contract="C2", date=close, line="new", person="X").items():
                q["signals"] = [dict(issue, **{k: v})]
                self.assertFalse(rule("signalReview", **q)["matched"])

    def test_mandatory_run_has_one_recomputed_result_for_each_check(self):
        for y in YEARS:
            q = review(y)
            self.assertTrue(rule("controlReview", **q)["matched"])
            run = q["runs"][0]
            for runs in (
                [],
                [run, run],
                [dict(run, status="retry")],
                [dict(run, status="error")],
                [dict(run, status="notStarted")],
                [dict(run, id="other")],
                [dict(run, revision=2)],
                [dict(run, result="signal")],
            ):
                self.assertFalse(rule("controlReview", **dict(q, runs=runs))["matched"])
            q["plan"]["checks"][0]["fact"]["money"]["gross"] += 1
            out = rule("controlReview", **q)
            self.assertFalse(out["matched"])
            self.assertEqual(out["signals"][0]["finding"]["delta"], 1)
            self.assertEqual(out["open"][0]["due"], y * 10000 + 226)
            self.assertTrue(out["open"][0]["overdue"])


def review(y):
    date = y * 10000 + 227
    s = scope(y)
    check = dict(
        id="I",
        person="P",
        contract="C",
        department="D",
        line="L",
        owner="A",
        priority="P1",
        group="G",
        document="M",
        rule="C026",
        version="v1",
        date=date,
        start=y * 10000 + 101,
        end=y * 10000 + 1231,
        lead=2,
        threshold=10,
        fact=dict(money=dict(gross=10)),
    )
    plan = dict(
        s,
        checks=[check],
        groups=[dict(id="G", close=date + 1)],
        previous=[],
        approvals=[],
        access=[],
    )
    return dict(
        s,
        plan=plan,
        runs=[
            dict(
                id="I",
                owner="A",
                version="v1",
                revision=1,
                status="executed",
                result="clear",
            )
        ],
        asOf=date,
        decisions=[],
    )


def authorize(q, signal, action="waive"):
    d = dict(
        id=signal["id"],
        author="B",
        action=action,
        reason="Act 1",
        date=q["asOf"],
        until=q["asOf"],
        signal=deepcopy(signal),
    )
    if action != "waive":
        d["recheck"] = deepcopy(q["plan"]["checks"][0])
    q["decisions"] = [d]
    q["plan"]["approvals"] = [deepcopy(d)]
    q["plan"]["access"] = [
        dict(
            subject="B",
            role="controller",
            group="G",
            department="D",
            start=q["asOf"],
            end=q["asOf"],
        )
    ]


class Decisions(unittest.TestCase):
    def test_authorized_exact_p1_only(self):
        for y in YEARS:
            q = review(y)
            q["plan"]["checks"][0]["fact"]["money"]["gross"] = 11
            q["runs"][0]["result"] = "signal"
            out = rule("controlReview", **q)
            self.assertFalse(out["matched"])
            authorize(q, out["signals"][0])
            self.assertTrue(rule("controlReview", **q)["matched"])
            for mutate in [
                lambda p: p["plan"].update(approvals=[]),
                lambda p: p["plan"]["access"][0].update(revokedOn=p["asOf"]),
                lambda p: p["plan"]["access"][0].update(group="X"),
                lambda p: p["plan"]["access"].extend(p["plan"]["access"][:]),
                lambda p: p["plan"]["checks"][0]["fact"]["money"].update(gross=12),
                lambda p: p["plan"]["checks"][0].update(date=p["asOf"] - 1),
                lambda p: p["plan"]["groups"][0].update(close=p["asOf"]),
                lambda p: p.update(asOf=p["asOf"] + 1),
            ]:
                bad = deepcopy(q)
                mutate(bad)
                self.assertFalse(rule("controlReview", **bad)["matched"])
            q["plan"]["checks"][0]["priority"] = "P0"
            authorize(q, rule("controlReview", **q)["signals"][0])
            self.assertFalse(rule("controlReview", **q)["matched"])

    def test_disappearance_requires_verified_recheck_and_unchanged_rule(self):
        for y in YEARS:
            q = review(y)
            item = q["plan"]["checks"][0]
            item["fact"]["money"]["gross"] = 11
            old = rule("controlReview", **q)["signals"][0]
            q["plan"]["previous"] = [old]
            item["fact"]["money"]["gross"] = 10
            self.assertFalse(rule("controlReview", **q)["matched"])
            authorize(q, old, action="corrected")
            self.assertTrue(rule("controlReview", **q)["matched"])
            q["runs"][0]["status"] = "retry"
            self.assertFalse(rule("controlReview", **q)["matched"])
            q["runs"][0]["status"] = "executed"
            item["threshold"] = 12
            self.assertFalse(rule("controlReview", **q)["matched"])
            authorize(q, old, action="changedPolicy")
            self.assertTrue(rule("controlReview", **q)["matched"])
            q["decisions"] *= 2
            with self.assertRaises(ValueError):
                rule("controlReview", **q)


class Boundaries(unittest.TestCase):
    def test_depth_uses_real_days_and_quality_never_waives(self):
        for y in YEARS:
            q = review(y)
            item = q["plan"]["checks"][0]
            item.update(
                rule="C044", threshold=2, retroFrom=y * 10000 + 227, priority="P0"
            )
            q["plan"]["groups"][0]["close"] = y * 10000 + 301
            q["asOf"] = y * 10000 + 301
            q["qualityCases"] = [
                dict(
                    id="a",
                    history=[10] * 3,
                    actual=20,
                    outcome="confirmed",
                    reason="done",
                ),
                dict(id="b", history=[10] * 3, actual=20, outcome="open", reason=""),
            ]
            if y == 2024:
                q["runs"][0]["result"] = "signal"
            out = rule("controlReview", **q)
            self.assertEqual(out["matched"], y != 2024)
            self.assertEqual(out["quality"]["closed"], 1)
            self.assertEqual(out["quality"]["confirmedBP"], 10000)
            self.assertFalse(out["automaticDecision"])

    def test_before_filtering_multiple_register_months(self):

        src = example("assurance/source")
        ctrl = example("assurance/roster")
        actual = dict(
            src["payroll"][0], organization="KZ", warnings=[], period="2026-01"
        )
        other = dict(actual, period="2025-12", organization="other")
        with self.assertRaises(ValueError):
            rule(
                "ledgerCheck",
                source=src,
                target=ctrl,
                control=ctrl,
                actual=[actual, other],
            )


def attach_controls(gate, y, shift, snap):
    source = snap["source"]
    who = gate.policy["roster"][0]
    inv = dict(
        gate.s,
        base="B",
        staff=[dict(who, status="active")],
        t13=shift,
        documents=source["documents"],
        payroll=source["payroll"],
        registers=[
            dict(
                who,
                id="R",
                document="ACCRUE",
                value=30000000,
                kind="shift",
                periodEnd=y * 10000 + 228,
            )
        ],
        movements=[dict(who, id="L", document="ACCRUE", balance="Z", value=0)],
        balances=[dict(who, id="Z", account="3350", value=0, closing=0)],
    )
    gate.policy["inventory"] = dict(
        inv,
        previous=dict(
            gate.s, base="B", month=y * 100 + 1, snapshot="S0", balances=carry(inv)
        ),
    )
    snap["inventory"] = {side: deepcopy(inv) for side in ("source", "target", "repeat")}
    q = review(y)
    q["asOf"] = gate.day + 1
    q["plan"]["checks"][0].update(
        who,
        threshold=30000000,
        document="ACCRUE",
        fact=dict(money=dict(gross=30000000)),
    )
    gate.policy["reviewPlan"] = deepcopy(q["plan"])
    gate.stage("P57", q, rule("controlReview", **q))
    check = dict(
        version="v1",
        code="C026",
        stage="P57",
        thresholdKZT=300000,
        owner="A",
        source="ZUP",
    )
    gate.policy["required"].append(check)
    gate.m["controls"]["executions"].append(
        dict(check, status="executed", enabled=True, input=gate.m["inputs"]["P57"])
    )


class Continuity(unittest.TestCase):
    def test_overnight_transfer_and_balances(self):
        for y in YEARS:
            q = inventory(y)
            for x in q.values():
                x["t13"][0].update(start=1320, stop=1800)
                x["staff"][2].update(
                    status="transfer",
                    toDepartment="D",
                    date=y * 10000 + 210,
                    document="M",
                )
            self.assertTrue(rule("inventoryCheck", **q)["matched"])
            for x in q.values():
                x["staff"][2]["toDepartment"] = "absent"
            with self.assertRaises(ValueError):
                rule("inventoryCheck", **q)
            q = inventory(y)
            for x in q.values():
                x["balances"][0]["closing"] += 1
            self.assertFalse(rule("inventoryCheck", **q)["matched"])

    def test_january_opening(self):
        for y in YEARS:
            q = inventory(y)
            for x in q.values():
                x["month"] = y * 100 + 1
                x["documents"][0]["month"] = x["month"]
                x["t13"][0]["date"] = y * 10000 + 110
            q["control"]["previous"]["month"] = (y - 1) * 100 + 12
            self.assertTrue(rule("inventoryCheck", **q)["matched"])

    def test_non_threshold_checks_keep_zero_and_missing_separate(self):
        checks = [
            ("C010", dict(blocked=True), dict(blocked=False)),
            (
                "C028",
                dict(money={}),
                dict(
                    money=dict(
                        net=0, gross=0, withheld=0, advance=0, reason="noAccrual"
                    )
                ),
            ),
            ("C031", dict(money=dict(gross=-1)), dict(money=dict(gross=0))),
            ("C045", dict(messages=["W7", "W7"]), dict(messages=[])),
            ("C047", dict(state="rejected"), dict(state="calculated")),
            (
                "V007",
                dict(deferred=True, reason="HR", due=20230225),
                dict(deferred=False),
            ),
            (
                "V009",
                dict(delta=0),
                dict(
                    delta=0,
                    effects=[
                        dict(
                            month=202302,
                            change="L",
                            document="M",
                            result="R",
                            before=1,
                            after=1,
                            expectedDelta=0,
                            reason="not applicable",
                        )
                    ],
                ),
            ),
            ("V015", dict(state="retry"), dict(state="calculated")),
            (
                "ZU24",
                dict(recalculate=True, fromMonth=202301, reason="order"),
                dict(recalculate=False),
            ),
        ]
        for code, hit, clear in checks:
            with self.subTest(rule=code):
                q = review(2023)
                x = q["plan"]["checks"][0]
                x.update(rule=code, fact=clear)
                if code == "V009":
                    x.update(
                        entry=dict(
                            first=202302,
                            results=[
                                dict(
                                    id="R",
                                    person="P",
                                    contract="C",
                                    department="D",
                                    **clear["effects"][0],
                                )
                            ],
                        )
                    )
                self.assertTrue(rule("controlReview", **q)["matched"])
                x.update(fact=hit)
                q["runs"][0]["result"] = "signal"
                out = rule("controlReview", **q)
                self.assertFalse(out["matched"])
                self.assertEqual(out["signals"][0]["finding"]["rule"], code)
                self.assertEqual(out["failedRuns"], [])

    def test_review_scope_and_duplicate_line_under_an_alias(self):
        for y in YEARS:
            for change in [
                dict(organization="X"),
                dict(month=y * 100 + 1),
                dict(revision=5),
                dict(date=y * 10000 + 228),
                dict(release="X"),
            ]:
                q = review(y)
                q["plan"]["checks"][0].update(change)
                with self.subTest(y=y, change=change):
                    with self.assertRaises(ValueError):
                        rule("controlReview", **q)
            q = review(y)
            q["plan"]["checks"].append(dict(q["plan"]["checks"][0], id="other"))
            q["runs"].append(dict(q["runs"][0], id="other"))
            with self.assertRaises(ValueError):
                rule("controlReview", **q)

    def test_review_in_january_after_year_end(self):
        q = review(2027)
        q.update(month=202712, asOf=20280102)
        q["plan"].update(month=202712, groups=[dict(id="G", close=20280102)])
        q["plan"]["checks"][0].update(date=20271231, fact=dict(money=dict(gross=11)))
        q["runs"][0]["result"] = "signal"
        out = rule("controlReview", **q)
        self.assertEqual(out["open"][0]["due"], 20271231)
        self.assertFalse(out["matched"])

    def test_bonus_needs_eligible_position_and_effective_plan(self):
        for y in YEARS:
            q = review(y)
            x = q["plan"]["checks"][0]
            x.update(
                rule="V032",
                entry=dict(position="operator"),
                eligible=["operator"],
                fact=dict(metrics=dict(bonus=10)),
            )
            self.assertTrue(rule("controlReview", **q)["matched"])
            x["entry"]["position"] = "director"
            self.assertFalse(rule("controlReview", **q)["matched"])
            x["end"] = x["date"] - 1
            with self.assertRaises(ValueError):
                rule("controlReview", **q)

    def test_ambiguous_approval_or_duplicate_recheck_fails(self):
        q = review(2025)
        q["plan"]["checks"][0]["fact"]["money"]["gross"] = 11
        q["runs"][0]["result"] = "signal"
        authorize(q, rule("controlReview", **q)["signals"][0])
        approval = q["plan"]["approvals"][0]
        q["plan"]["approvals"].append(dict(approval, reason="different"))
        self.assertFalse(rule("controlReview", **q)["matched"])
