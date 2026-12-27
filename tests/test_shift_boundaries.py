"""One employee, a continuous clock and separate accounting periods. Money in tiyn."""

import unittest

from test_history import historical
from test_payroll import compute
from test_period import shift


def june():
    q = historical(
        20260607, 20260608, [shift(20260607, 1320, 1800, [[1430, 1450]])], [202606]
    )
    q["periodEnds"] = [20260607]
    q["months"][0]["salary"] = 35200000
    return q


class NightBoundaries(unittest.TestCase):
    def test_two_periods_one_salary_and_no_offset_against_shortfall(self):
        r = compute(june())
        self.assertIn("windows", r)
        a, b = r["windows"]
        self.assertEqual(
            (a["norm"], a["actual"], a["night"], a["overlap"], a["overtime"]),
            (0, 110, 110, 110, 110),
        )
        self.assertEqual(
            (b["norm"], b["actual"], b["night"], b["overlap"], b["overtime"]),
            (480, 350, 350, 0, 0),
        )
        self.assertNotIn("transition", r)
        self.assertEqual(r["warnings"], [])
        self.assertEqual(r["overtime"], 110)
        (m,) = r["months"]
        # 110 * 3 + 350 * 1.5 + 110 * 0.5, times 2,000/60.
        self.assertEqual((m["slip"]["gross"], m["overtimePremium"]), (3033333, 183333))
        self.assertEqual(m["slip"]["opvr"], 297500)

    def test_one_shift_local_calendar_and_review_are_visible_in_final_report(self):
        from test_disputes import closing
        from test_report import report
        import json

        p = june()
        p.update(schedule="roster", offDays=[20260608])
        r = compute(closing(p))
        time = r["time"]
        a, b = time["windows"]
        self.assertEqual(
            (a["special"], b["special"], a["excluded"], b["excluded"]), (0, 350, 0, 350)
        )
        (x,) = time["boundaryShifts"]
        self.assertEqual((x["left"]["night"], x["right"]["night"]), (110, 350))
        self.assertEqual((x["leftBreak"], x["rightBreak"]), (10, 10))
        self.assertTrue(x["periodEnd"] and x["amendment"])
        page = report(json.dumps(closing(p))).stdout
        for text in [
            "Смена через полночь",
            "22:00",
            "06:00",
            "Учётные периоды",
            "110",
            "350",
        ]:
            self.assertIn(text, page)
        del p["periodEnds"]
        one = compute(p)
        self.assertFalse(one["boundaryShifts"][0]["periodEnd"])
        self.assertEqual(one["overtime"], 0)
        self.assertEqual([one["transition"][k] for k in ("before", "after")], [0, 350])

    def test_each_month_receives_only_its_own_closing_minutes(self):
        from test_taxes import ledger, row

        p = historical(
            20231231, 20240101, [shift(20231231, 1320, 1800, [])], [202312, 202401]
        )
        p.update(periodEnds=[20231231], priorOvertime=7080)
        a, b = compute(p)["windows"]
        self.assertEqual(
            (a["overtime"], b["overtime"], b["priorOvertime"]), (120, 360, 0)
        )
        p["shifts"][0]["stop"] = 1500
        months = [row(ym, basic=False) for ym in (202312, 202401)]
        for m in months:
            del m["gross"]
        tax = compute(ledger(*months, source=p))
        self.assertEqual([m["time"]["overtime"] for m in tax["months"]], [120, 60])
        self.assertEqual(tax["months"][1]["time"]["holiday"], 60)
        self.assertEqual(
            [m["time"]["windows"][0]["through"] for m in tax["months"]],
            [20231231, 20240101],
        )

    def test_same_month_relief_must_be_assigned_to_the_correct_window(self):
        p = june()
        terms = p["months"][0]
        terms["relief"] = 240
        self.assertEqual(compute(p), {"error": "reliefAllocationRequired"})
        terms["reliefDays"] = [[20260608, 240]]
        a, b = compute(p)["windows"]
        self.assertEqual(
            (a["norm"], b["norm"], a["overtime"], b["overtime"]), (0, 240, 110, 110)
        )
        for invalid in (
            [[20260608, 220]],
            [[20260607, 240]],
            [[20260609, 240]],
            [[20260608, 100], [20260608, 140]],
        ):
            terms["reliefDays"] = invalid
            self.assertEqual(compute(p), {"error": "invalidRelief"})

    def test_open_tail_never_erases_the_first_close_or_resets_annual_limit(self):
        p = june()
        p.update(close=False, priorOvertime=7090)
        r = compute(p)
        self.assertIsNone(r["overtime"])
        self.assertEqual([w["overtime"] for w in r["windows"]], [110, None])
        self.assertEqual(r["months"][0]["overtimePremium"], 183333)
        self.assertEqual(r["windows"][1]["priorOvertime"], 7200)
        p["shifts"].append(shift(20260608, 1080, 1211, []))
        self.assertNotIn("shortRest", compute(p)["warnings"])
        p["shifts"][1]["start"] = 1079
        self.assertIn("shortRest", compute(p)["warnings"])
        p["close"] = True
        self.assertEqual(compute(p), {"error": "annualOvertimeLimit"})
        p["shifts"][1]["start"] = 359
        self.assertEqual(compute(p), {"error": "overlap"})

    def test_individual_norm_and_calendar_never_move_a_fully_unpaid_side(self):
        p = june()
        p["individualNorm"] = dict(document="PT", days=[[20260607, 0], [20260608, 240]])
        for pause, actual, extra in [
            ([[1320, 1440]], [0, 360], [0, 120]),
            ([[1440, 1800]], [120, 0], [120, 0]),
        ]:
            p["shifts"][0]["breaks"] = pause
            r = compute(p)
            self.assertEqual([w["actual"] for w in r["windows"]], actual)
            self.assertEqual([w["overtime"] for w in r["windows"]], extra)
            self.assertEqual(
                sum(w["premium"] for w in r["windows"]),
                r["months"][0]["overtimePremium"],
            )

    def test_period_end_dates_and_final_shift_are_checked(self):
        p = june()
        p["first"] = 20260605
        for ends in (
            [],
            [20260604],
            [20260606, 20260606],
            [20260607, 20260606],
            [20260608],
            [20260609],
            [20260532],
        ):
            self.assertEqual(
                compute(dict(p, periodEnds=ends)), {"error": "invalidPeriodEnds"}
            )
        p["termination"] = 20260607
        del p["periodEnds"]
        self.assertEqual(compute(p), {"error": "invalidShift"})

    def test_repeated_hour_belongs_to_february_only(self):
        p = historical(
            20240229, 20240301, [shift(20240229, 1200, 1920, [])], [202402, 202403]
        )
        p["periodEnds"] = [20240229]
        self.assertEqual(compute(p), {"error": "clockChangeRequired"})
        p["shifts"][0]["rollbackMinutes"] = 60
        r = compute(p)
        self.assertEqual(
            [(w["actual"], w["night"], w["overtime"]) for w in r["windows"]],
            [(300, 180, 60), (480, 360, 0)],
        )
        self.assertEqual(r["boundaryShifts"][0]["repeated"], 60)
        self.assertEqual(
            [w["premium"] for w in r["windows"]],
            [m["overtimePremium"] for m in r["months"]],
        )

    def test_only_the_middle_window_crosses_the_amendment(self):
        p = june()
        p.update(
            first=20260606,
            last=20260609,
            periodEnds=[20260606, 20260608],
            shifts=[
                shift(20260606, 480, 540, []),
                shift(20260607, 1200, 1920, [[1425, 1455]]),
            ],
        )
        t = compute(p)["transition"]
        self.assertEqual(
            [t[k] for k in ("before", "after", "old", "byDate", "atClose")],
            [225, 0, 210, 210, 0],
        )
        p["overtimeApproval"] = dict(
            document="ORDER",
            method="atClose",
            basis="LEGAL",
            snapshot=t["snapshot"],
            first=20260607,
            through=20260608,
            actual=690,
            norm=480,
            before=225,
            after=0,
            overtime=0,
            premium=0,
        )
        r = compute(p)
        self.assertEqual([x["overtime"] for x in r["windows"]], [60, 0, 0])
        self.assertNotIn("overtimeTransitionReview", r["warnings"])
        p["periodEnds"] = [20260606, 20260607, 20260608]
        self.assertEqual(compute(p), {"error": "invalidTransitionApproval"})

    def test_rotation_period_length_checked_at_each_close(self):
        from test_rotation import rotation

        p = rotation()
        p["periodEnds"] = [20260131]
        self.assertEqual(compute(p), {"error": "shortRotationPeriod"})

    def test_rotation_night_has_one_meal_and_a_plan_in_both_windows(self):
        from test_rotation import rotation

        p = june()
        q = rotation()["rotation"]
        p.update(rotation=q, schedule="roster")
        p["shifts"][0]["breaks"] = [[1425, 1455]]
        q.update(
            basis="project",
            blocks=[dict(first=p["first"], last=p["last"], kind="ordinary")],
            plan=p["shifts"],
            travel=[],
        )
        r = compute(p)
        self.assertNotIn("rotationMealReview", r["warnings"])
        self.assertNotIn("rotationDeviation", r["warnings"])
        # First window has 105 scheduled minutes at a zero norm despite a surplus in the second.
        self.assertIn("rotationPlanExcess", r["warnings"])
        self.assertEqual([x["planned"] for x in r["windows"]], [105, 345])
        q["travel"] = [dict(date=20260608, start=0, stop=5)]
        self.assertEqual(compute(p), {"error": "travelOverlap"})

    def test_termination_closes_only_the_final_window(self):
        p = june()
        p.update(last=20260630, termination=20260608, close=False)
        r = compute(p)
        self.assertEqual(
            [
                r["exitAudit"][k]
                for k in ("first", "through", "actual", "norm", "overtime", "premium")
            ],
            [20260608, 20260608, 350, 480, 0, 0],
        )
        self.assertEqual(r["months"][0]["overtimePremium"], 183333)

    def test_pre_july_2023_monthly_alert_includes_all_closes_despite_later_shortfall(
        self,
    ):
        p = historical(
            20230101,
            20230107,
            [shift(20230101, 480, 900, []), shift(20230102, 480, 781, [])],
            [202301],
        )
        p["periodEnds"] = [20230101, 20230102]
        r = compute(p)
        self.assertEqual(r["overtime"], 721)
        self.assertIn("monthlyOvertimeReview", r["warnings"])
        p["shifts"][1]["stop"] -= 1
        self.assertNotIn("monthlyOvertimeReview", compute(p)["warnings"])

    def test_register_comparison_detects_misallocated_overnight_minutes(self):
        import json
        from test_payroll import facts
        from test_register import invoke, person

        emp = person("A", 0)
        emp["ledger"]["source"] = facts("methodology/Q17-night-split")
        (m,) = emp["ledger"]["months"]
        del m["gross"]
        m["month"] = 202606
        q = dict(organization="KZ", employees=[emp])
        control = (
            "Организация;Подразделение;Физлицо;Договор;Месяц;Факт мин;Ночь мин;"
            "Ночные особые мин;Сверхурочно мин;Начислено;На руки\n"
            "KZ;D;A;CA;2026-06;4860;450;105;105;176500;139788\n"
        )
        r = json.loads(invoke(q, control).stdout)
        self.assertEqual(r["differences"], [])
        self.assertEqual(r["status"], "partial")
        wrong = control.replace(";105;105;", ";105;60;")
        (difference,) = json.loads(invoke(q, wrong).stdout)["differences"]
        self.assertEqual((difference["field"], difference["delta"]), ("overtime", -45))
