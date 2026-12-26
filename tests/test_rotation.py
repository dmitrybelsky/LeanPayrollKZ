"""Public Lean JSON for rotation work. No production calendar used as test oracle."""

import copy
import unittest

from test_payroll import compute


def work(day, start=480, stop=1200, breaks=None):
    return dict(date=day, start=start, stop=stop, breaks=[[720, 780]] if breaks is None else breaks)


def rotation(year=2026):
    first = year * 10000 + 101
    shifts = [work(first + 2)]
    return dict(
        mode="period",
        first=first,
        last=first + 230,
        termination=0,
        week=5,
        hours=40,
        schedule="roster",
        offDays=[first + 3],
        confirmed=True,
        close=True,
        priorOvertime=0,
        birthYear=1990,
        profile="ordinary-resident",
        disputes=[],
        opening=dict(tax=0, taxable=0, basic=0, unused=0),
        shifts=shifts,
        months=[
            dict(
                month=year * 100 + m,
                version=f"kz-{year}-v2",
                salary=30400000,
                deduction="no",
                adjustment=0,
                relief=0,
            )
            for m in (1, 2, 3)
        ],
        rotation=dict(
            document="G-1",
            basis="quarter",
            eligible=True,
            blocks=[dict(first=first, last=first + 14, kind="ordinary")],
            travel=[dict(date=first + 1, start=600, stop=960)],
            plan=copy.deepcopy(shifts),
            absences=[],
        ),
    )


class Rotation(unittest.TestCase):
    def test_road_separate_saturday_on_personal_roster(self):
        result = compute(rotation())
        self.assertNotIn("error", result)
        self.assertEqual(result["rotation"]["travel"], 360)
        self.assertEqual((result["actual"], result["special"], result["norm"]), (660, 0, 27360))
        self.assertEqual(result["months"][0]["slip"]["gross"], 2200000)
        self.assertEqual(result["warnings"], [])

    def test_rotation_length_and_paperwork_do_not_erase_actual_pay(self):
        data = rotation()
        block = data["rotation"]["blocks"][0]
        block["last"] = 20260116
        r = compute(data)
        self.assertIn("rotationExtensionReview", r["warnings"])
        self.assertEqual(r["actual"], 660)
        block.update(consent="signed", agreement="contract", last=20260130)
        self.assertEqual(compute(data)["warnings"], [])
        block["last"] = 20260131
        self.assertIn("rotationExtensionReview", compute(data)["warnings"])
        block.update(kind="sea")
        self.assertEqual(compute(data)["warnings"], [])
        block.update(kind="emergency", act="A-7")
        self.assertIn("emergencyReview", compute(data)["warnings"])
        block.update(kind="replacement")
        self.assertIn("replacementRestReview", compute(data)["warnings"])

    def test_period_not_shift_and_no_fictitious_split(self):
        p = rotation()
        p.update(last=20260131, months=p["months"][:1])
        self.assertEqual(compute(p)["error"], "shortRotationPeriod")
        p["rotation"]["basis"] = "project"
        self.assertEqual(compute(p)["norm"], 9120)
        p["rotation"]["blocks"].append(dict(kind="ordinary", first=20260116, last=20260117))
        self.assertEqual(compute(p)["error"], "invalidRotationBlock")

    def test_travel_overlaps_and_breaks(self):
        p = rotation()
        p["rotation"]["travel"][0]["date"] = 20260103
        self.assertEqual(compute(p)["error"], "travelOverlap")
        p["rotation"]["travel"] = []
        p["shifts"][0]["breaks"] = [[720, 779]]
        self.assertIn("rotationMealReview", compute(p)["warnings"])
        p["shifts"][0] = work(20260103, 480, 990, [[720, 750]])
        self.assertNotIn("rotationMealReview", compute(p)["warnings"])

    def test_absent_planned_shift_not_calendar_day(self):
        p = rotation(2023)
        p["rotation"]["absences"] = [20230103, 20230104]
        p["shifts"] = []
        self.assertEqual(compute(p)["error"], "rotationReliefMismatch")
        p["months"][0]["relief"] = 660
        r = compute(p)
        self.assertEqual(r["norm"], 59 * 480 - 660)
        self.assertEqual(r["rotation"]["missed"], 660)

    def test_midnight_must_be_on_site_and_premiums_in_work_month(self):
        p = rotation()
        shift = work(20260106, 1320, 1800, [[1440, 1470]])
        p["shifts"] = [shift]
        p["rotation"]["plan"] = [shift]
        p["close"] = False
        r = compute(p)
        self.assertIsNone(r["overtime"])
        self.assertEqual((r["night"], r["special"], r["overlap"]), (450, 330, 330))
        self.assertEqual(r["months"][0]["slip"]["gross"], 3900000)
        p["rotation"]["blocks"][0]["last"] = 20260106
        self.assertEqual(compute(p)["error"], "outsideRotation")

    def test_sea_120_and_121_days(self):
        p = rotation()
        p.update(last=20270531, first=20270101, birthYear=1990)
        p["months"] = [
            dict(p["months"][0], month=202700 + i, version="kz-2027-v2") for i in range(1, 6)
        ]
        p.update(shifts=[work(20270103)], offDays=[])
        block = dict(kind="sea", first=20270101, last=20270430, consent="S")
        p["rotation"].update(blocks=[block], travel=[], plan=p["shifts"])
        self.assertEqual(compute(p)["warnings"], [])
        block["last"] = 20270501
        self.assertIn("seaConsentReview", compute(p)["warnings"])

    def test_quarter_pay_not_monthly_overtime(self):
        p = rotation(2025)
        p["rotation"].update(
            travel=[], blocks=[dict(kind="ordinary", first=20250101, last=20250115)]
        )
        p["offDays"] = []
        p["shifts"] = [work(20250101 + i) for i in range(15)]
        p["rotation"]["plan"] = p["shifts"]
        r = compute(p)
        self.assertEqual((r["months"][0]["actual"], r["months"][0]["norm"]), (9900, 9600))
        self.assertEqual(r["overtime"], 0)
        self.assertEqual(r["months"][0]["overtimePremium"], 0)

    def test_empty_plan_not_a_confirmed_roster_and_outside_shift_flagged(self):
        p = rotation()
        p["rotation"]["plan"] = []
        self.assertEqual(compute(p)["error"], "missingRotationPlan")
        p = rotation()
        p["shifts"] = [work(20260105)]
        r = compute(p)
        self.assertIn("rotationDeviation", r["warnings"])
        self.assertEqual(r["actual"], 660)

    def test_settled_absence_does_not_erase_midnight_work(self):
        p = rotation()
        p["rotation"]["absences"] = [20260103]
        self.assertEqual(compute(p)["error"], "invalidRotationAbsence")

    def test_seven_work_dates_trigger_rest_review_without_dropping_hours(self):
        p = rotation()
        p["offDays"] = []
        p["shifts"] = [work(20260103 + i) for i in range(7)]
        p["rotation"]["plan"] = p["shifts"]
        result = compute(p)
        self.assertIn("weeklyRestReview", result["warnings"])
        self.assertEqual(result["actual"], 4620)

    def test_rotation_report_separates_travel_from_attendance(self):
        import json
        from test_report import report

        page = report(json.dumps(rotation()))
        self.assertIn("Вахта", page.stdout)
        self.assertIn("06:00", page.stdout)
