"""Public JSON controls for summed time, in minutes and tiyn."""

import unittest

from test_disputes import historical, leave, leave_2023, shift, sick, summed, term
from test_payroll import compute


def two_events():
    q = leave_2023()
    days = q.pop("historical")["rosters"][0][1]
    q["events"].append(term(20230217, 7))
    q["eventPolicies"] = [
        dict(
            id="L",
            start=20230201,
            method="balance",
            document="LEAVE",
            roster=days,
            amount=15654545,
        ),
        dict(
            id="T",
            start=20230217,
            method="week",
            document="COMP",
            roster=[[20230220 + i, 720 if i < 4 else 0] for i in range(7)],
            amount=8000000,
        ),
    ]
    return q


class EventPolicy(unittest.TestCase):
    def test_per_event_basis_and_missing_decision(self):
        q = two_events()
        r = compute(q)
        a, b = r["events"]
        self.assertEqual((a["gross"], b["unusedPay"]), (15654545, 8000000))
        self.assertEqual(
            (a["comparison"]["document"], b["comparison"]["document"]),
            ("LEAVE", "COMP"),
        )
        self.assertEqual(b["comparison"]["roster"], 9600000)
        self.assertNotIn("historicalBenefitReview", r.get("warnings", []))
        q["eventPolicies"][0].update(method="week", amount=16000000)
        self.assertEqual(compute(q)["events"][0]["gross"], 16000000)
        for patch in [
            dict(id="L"),
            dict(document=" "),
            dict(start=20230216),
            dict(amount=8000001),
            dict(method="cheapest"),
        ]:
            x = two_events()
            x["eventPolicies"][1].update(patch)
            self.assertEqual(compute(x)["error"], "invalidEventPolicy")
        q["eventPolicies"].pop()
        self.assertIn("historicalBenefitReview", compute(q)["warnings"])
        q["historical"] = leave_2023()["historical"]
        self.assertEqual(compute(q)["error"], "invalidEventPolicy")

    def test_minutes_preserve_fractional_balance_and_real_week(self):
        a, b = compute(two_events())["events"]
        t = a["hourBasis"]
        self.assertEqual(
            (t["selected"], t["annualMinutes"], t["annualDays"]),
            ("balance", 118080, 352),
        )
        self.assertEqual((t["weekMinutes"], t["weekAmount"]), (4800, 16000000))
        self.assertEqual((t["rosterMinutes"], t["balanceAmount"]), (4620, 15654545))
        self.assertEqual(
            (b["hourBasis"]["selected"], b["hourBasis"]["weekMinutes"]), ("week", 2400)
        )
        q = leave_2023()
        q["week"] = 6
        q["events"][0]["leave"]["days"] = 4
        q["historical"]["rosters"][0][1] = q["historical"]["rosters"][0][1][:4]
        t = compute(q)["events"][0]["hourBasis"]
        self.assertEqual((t["weekMinutes"], t["weekAmount"]), (1560, 5200000))
        for year in range(2024, 2028):
            q = summed(year * 100 + 1, leave(year * 10000 + 201, 7))
            e = compute(q)["events"][0]
            self.assertEqual(e["hourBasis"]["selected"], "balance")
            self.assertEqual(e["gross"], e["hourBasis"]["balanceAmount"])
            self.assertNotIn("rosterMinutes", e["hourBasis"])
            q["eventPolicies"] = two_events()["eventPolicies"][:1]
            self.assertEqual(compute(q)["error"], "invalidEventPolicy")

    def test_illness_crosses_cap_change_and_uses_actual_missed_shifts(self):
        ds = [20230628, 20230629, 20230630, 20230701, 20230702, 20230703]
        missed = [[d, 720] for d in ds]
        q = summed(202305, sick(ds[0], 6, missed=missed))
        q["sickReviews"] = [
            dict(
                id="S",
                certificate="doc-S",
                start=ds[0],
                last=ds[-1],
                minutes=4320,
                amount=12375000,
                document="HR",
                roster=missed,
            )
        ]
        e = compute(q)["events"][0]
        a, b = e["sickBasis"]
        self.assertEqual([x["amount"] for x in e["lines"]], [5175000, 7200000])
        self.assertEqual(
            (a["rosterMinutes"], a["weekMinutes"], a["limit"]), (2160, 960, 5175000)
        )
        self.assertEqual(
            (b["rosterMinutes"], b["weekMinutes"], b["limit"]), (2160, 960, 8625000)
        )
        self.assertEqual([x["weekAmount"] for x in (a, b)], [3200000, 3200000])
        q["sickReviews"][0]["roster"] = [[d, 720] for d in ds]
        missed[0][1] += 1
        missed[1][1] -= 1
        self.assertEqual(compute(q)["error"], "invalidSickReview")


class EarlyExit(unittest.TestCase):
    def test_individual_minutes_and_termination_are_not_full_month_or_attendance(self):
        for first, early in [(20230630, True), (20230701, False)]:
            p = historical(
                first, 20230731, [shift(first, 480, 780, [])], [first // 100]
            )
            p.update(
                termination=first,
                close=False,
                individualNorm=dict(document="HALF", days=[[first, 240]]),
            )
            x = compute(p)
            a = x["exitAudit"]
            self.assertEqual(
                (
                    a["calendar"],
                    a["individual"],
                    a["relief"],
                    a["actual"],
                    a["overtime"],
                ),
                (480, 240, 0, 300, 60),
            )
            self.assertEqual((a["through"], a["plannedEnd"]), (first, 20230731))
            self.assertEqual(x["norm"], 240)
            self.assertEqual(x["months"][0]["norm"], 240)
            self.assertEqual(a["document"], "HALF")
            self.assertEqual(a["requiresApproval"], early)
            self.assertEqual("earlyTerminationReview" in x["warnings"], early)
            if early:
                p["overtimeApproval"] = dict(
                    document="EXIT",
                    first=first,
                    through=first,
                    actual=300,
                    norm=240,
                    before=0,
                    after=0,
                    overtime=60,
                    premium=x["months"][0]["overtimePremium"],
                )
                self.assertFalse(compute(p)["exitAudit"]["requiresApproval"])
                p["individualNorm"]["days"][0][1] += 1
                self.assertEqual(compute(p)["error"], "invalidTransitionApproval")
            else:
                p["months"][0]["relief"] = 60
                self.assertEqual(compute(p)["exitAudit"]["overtime"], 120)
                for ds in [
                    [],
                    [[first, 481]],
                    [[first, 240], [first, 0]],
                    [[first + 1, 240]],
                ]:
                    p["individualNorm"]["days"] = ds
                    self.assertEqual(compute(p)["error"], "invalidIndividualNorm")


def rotation_exit():
    from test_rotation import work

    p = historical(
        20230201,
        20230430,
        [work(20230202), shift(20230203, 480, 690, [[600, 630]])],
        [202302],
    )
    p.update(schedule="roster", termination=20230203, close=False)
    p["months"][0]["relief"] = 660
    p["rotation"] = dict(
        document="P",
        basis="quarter",
        eligible=True,
        blocks=[dict(first=20230201, last=20230214, kind="ordinary")],
        travel=[],
        plan=[work(20230201), *p["shifts"], work(20230206)],
        absences=[20230201],
    )
    b = summed(202301, sick(20230201, 1, missed=[[20230201, 660]]), term(20230203, 0))
    b["sickReviews"] = [
        dict(
            id="S",
            start=20230201,
            last=20230201,
            minutes=660,
            amount=2200000,
            certificate="doc-S",
            document="SICK",
        )
    ]
    return dict(mode="close", period=p, benefits=b, advances=[])


class RotationEvidence(unittest.TestCase):
    def test_only_plan_is_clipped_and_the_sick_hours_match_each_date(self):
        q = rotation_exit()
        p = q["period"]
        r = compute(q)
        t = r["time"]
        a = t["exitAudit"]
        self.assertEqual(
            (a["calendar"], a["relief"], a["norm"], a["actual"], a["overtime"]),
            (1440, 660, 780, 840, 60),
        )
        self.assertEqual((a["planned"], a["outsidePlan"]), (1500, 660))
        self.assertEqual(r["settlements"], [])
        self.assertEqual(r["previews"][0]["benefits"], 2200000)
        p["overtimeApproval"] = dict(
            document="A",
            first=20230201,
            through=20230203,
            actual=840,
            norm=780,
            before=0,
            after=0,
            overtime=60,
            premium=93750,
        )
        self.assertEqual(compute(q)["settlements"][0]["benefits"], 2200000)
        p["shifts"].append(p["rotation"]["plan"][-1])
        self.assertEqual(compute(q)["error"], "invalidShift")
        p["shifts"].pop()
        q["benefits"]["events"][0]["sick"]["missed"][0][1] = 600
        q["benefits"]["sickReviews"][0].update(minutes=600, amount=2000000)
        self.assertEqual(compute(q)["error"], "rotationEventMismatch")


class Output(unittest.TestCase):
    def test_print_explains_the_decision_and_reconciliation(self):
        import json

        from test_extended import report

        q = two_events()
        q["eventPolicies"][1]["document"] = "<D>"
        for request, phrases in [
            (q, ["По рабочим дням недели", "&lt;D&gt;", "4 800", "1 968"]),
            (
                rotation_exit(),
                [
                    "Индивидуальная норма",
                    "Вне периода",
                    "Пропущено по графику",
                    "Согласование требуется",
                    "937,50",
                ],
            ),
        ]:
            h = report(json.dumps(request))
            self.assertEqual(h.returncode, 0, h.stderr)
            for text in phrases:
                self.assertIn(text, h.stdout)


class EffectiveDates(unittest.TestCase):
    def test_order_78_does_not_count_days_twice(self):
        for date, rule in [(20240411, "504"), (20240412, "78")]:
            q = summed(202403, leave(date, 7))
            e = compute(q)["events"][0]
            self.assertEqual(e["hourBasis"]["edition"], rule)
            self.assertEqual(e["gross"], round(200000 * 1992 * 7 / 353))

    def test_july_letter_compares_two_working_time_limits(self):
        shifts = [[20260701 + i, 720 if i % 2 == 0 else 0] for i in range(5)]
        q = summed(202606, sick(20260701, 5, missed=shifts))
        e = compute(q)["events"][0]
        t = e["sickBasis"][0]
        self.assertEqual((t["minutes"], t["weekMinutes"]), (2160, 1440))
        self.assertEqual((e["gross"], t["eventCapAmount"]), (7200000, 4800000))
        self.assertEqual(t["windowDelta"], 2400000)
        q["events"][0]["sick"]["missed"][0][1] = 0
        q["events"][0]["sick"]["missed"][2][1] = 0
        t = compute(q)["events"][0]["sickBasis"][0]
        self.assertEqual((t["eventCapAmount"], t["windowDelta"]), (2400000, 0))


class PlanControl(unittest.TestCase):
    def test_full_individual_calendar_and_unapproved_rotation_variance(self):
        from test_period import calendar

        q = rotation_exit()
        p = q["period"]
        ds = [
            [d["date"], d["minutes"]]
            for d in calendar(2023)["days"]
            if 20230201 <= d["date"] <= 20230430
        ]
        p["individualNorm"] = dict(document="ORIGINAL", days=ds)
        p["overtimeApproval"] = dict(
            document="A",
            first=20230201,
            through=20230203,
            actual=840,
            norm=780,
            before=0,
            after=0,
            overtime=60,
            premium=93750,
        )
        r = compute(q)
        self.assertEqual(r["time"]["exitAudit"]["individual"], 1440)
        self.assertEqual(
            r["time"]["exitAudit"]["outsideNorm"], (20 + 19 + 20 - 3) * 480
        )
        p["rotation"]["plan"][1] = dict(p["rotation"]["plan"][1], stop=1199)
        r = compute(q)
        self.assertIn("rotationDeviation", r["time"]["warnings"])
        self.assertEqual(r["settlements"], [])
        self.assertEqual(r["previews"][0]["benefits"], 2200000)
