"""After a completed night shift, compare the certificate with the timetable."""

import copy
import unittest

from test_disputes import historical, shift, sick, summed
from test_payroll import compute


def night_case():
    night = shift(20260607, 1320, 1890, [[1425, 1455]])
    p = historical(20260607, 20260611, [night], [202606])
    p["periodEnds"] = [20260607]
    p["months"][0].update(salary=35200000, relief=450, reliefDays=[[20260609, 450]])
    b = summed(202605, sick(20260609, 2, missed=[[20260609, 450], [20260610, 0]]))
    visit = dict(
        id="S", certificate="doc-S", shiftDate=20260607, date=20260608, minute=540
    )
    plan = [copy.deepcopy(night), shift(20260609, 540, 1020, [[780, 810]])]
    return dict(
        mode="close",
        period=p,
        benefits=b,
        advances=[],
        afterNight=dict(visits=[visit], plan=plan),
    )


class AfterNight(unittest.TestCase):
    def test_next_day_preserves_both_windows_and_only_pays_missed_time(self):
        r = compute(night_case())
        self.assertIn("time", r)
        t = r["time"]
        a, b = t["windows"]
        self.assertEqual(
            (a["actual"], b["actual"], a["night"], b["night"]), (105, 435, 105, 345)
        )
        (x,) = t["afterNight"]
        self.assertEqual(
            (x["finish"], x["expected"], x["start"], x["worked"], x["missed"]),
            (450, 20260609, 20260609, 435, 450),
        )
        (pay,) = r["settlements"]
        self.assertEqual(
            (pay["slip"]["worked_minutes"], pay["benefits"]), (540, 1500000)
        )
        self.assertEqual(pay["slip"]["gross"], t["months"][0]["gross"] + 1500000)

    def test_same_date_never_erases_the_shift_or_pays_it_twice(self):
        q = night_case()
        q["benefits"]["events"] = [
            sick(20260608, 2, missed=[[20260608, 0], [20260609, 450]])
        ]
        r = compute(q)
        self.assertIn("time", r)
        self.assertEqual(r["settlements"], [])
        self.assertIn("nightCertificateReview", r["time"]["warnings"])
        self.assertEqual(r["events"][0]["start"], 20260608)
        self.assertEqual(r["previews"][0]["slip"]["worked_minutes"], 540)
        self.assertEqual(r["previews"][0]["benefits"], 1500000)
        q["benefits"]["events"][0]["sick"]["missed"][0][1] = 435
        self.assertEqual(compute(q), {"error": "nightRosterMismatch"})
        del q["afterNight"]
        self.assertEqual(compute(q), {"error": "workedDuringAbsence"})

    def test_evening_before_release_needs_separate_grounds(self):
        q = night_case()
        q["afterNight"]["plan"][1] = shift(20260608, 1320, 1800, [[1425, 1455]])
        q["benefits"]["events"][0]["sick"]["missed"][0][1] = 345
        q["period"]["months"][0].update(relief=345, reliefDays=[[20260609, 345]])
        r = compute(q)
        self.assertEqual(r["settlements"], [])
        self.assertIn("nightGapReview", r["time"]["warnings"])
        self.assertEqual(r["time"]["afterNight"][0]["uncovered"], 105)
        self.assertEqual(r["previews"][0]["benefits"], 1150000)
        # Worked until exactly midnight, so only 23:00-23:45 remains unexplained.
        q["period"]["shifts"].append(shift(20260608, 1320, 1440, [[1380, 1440]]))
        self.assertEqual(compute(q)["time"]["afterNight"][0]["uncovered"], 45)

    def test_rotation_counts_only_the_unworked_part_of_the_first_day(self):
        from test_rotation import rotation

        q = night_case()
        p = q["period"]
        p.update(first=20260601, schedule="roster", rotation=rotation()["rotation"])
        for night in [p["shifts"][0], q["afterNight"]["plan"][0]]:
            night["breaks"] = [[1410, 1470]]
        start = shift(20260608, 1320, 1800, [[1560, 1590]])
        p["rotation"].update(
            basis="project",
            blocks=[dict(first=p["first"], last=p["last"], kind="ordinary")],
            travel=[],
            plan=[q["afterNight"].pop("plan")[0], start],
            absences=[20260608, 20260609],
        )
        p["months"][0].update(relief=450, reliefDays=[[20260608, 120], [20260609, 330]])
        q["benefits"]["events"] = [
            sick(20260608, 2, missed=[[20260608, 120], [20260609, 330]])
        ]
        r = compute(q)
        self.assertIn("time", r)
        self.assertEqual(r["time"]["warnings"], ["nightCertificateReview"])
        self.assertEqual(r["settlements"], [])
        self.assertEqual(r["previews"][0]["benefits"], 1500000)
        self.assertEqual(r["time"]["windows"][1]["relief"], 450)
        self.assertEqual(compute(p), {"error": "invalidRotationAbsence"})
        p["months"][0]["reliefDays"] = [[20260608, 450]]
        self.assertEqual(compute(q), {"error": "rotationReliefMismatch"})

    def test_report_compares_release_date_with_the_document_without_rewriting_it(self):
        import json
        from test_report import report

        q = night_case()
        q["benefits"]["events"] = [
            sick(20260608, 2, missed=[[20260608, 0], [20260609, 450]])
        ]
        page = report(json.dumps(q)).stdout
        for fragment in (
            "После ночной смены",
            "07:30",
            "09:00",
            "по листу 08.06.2026",
            "по п. 17 ожидается 09.06.2026",
            "435 мин",
            "450 мин",
            "Сверьте дату",
        ):
            self.assertIn(fragment, page[:2500])

    def test_hospital_admission_uses_its_own_date_and_flags_the_overlap(self):
        q = night_case()
        q["afterNight"]["visits"][0]["kind"] = "hospital"
        q["benefits"]["events"] = [sick(20260608, 1, missed=[[20260608, 0]])]
        q["period"]["months"][0].update(relief=0)
        del q["period"]["months"][0]["reliefDays"]
        r = compute(q)
        self.assertIn("time", r)
        self.assertEqual(r["time"]["afterNight"][0]["expected"], 20260608)
        self.assertEqual(r["time"]["warnings"], ["nightHospitalReview"])
        self.assertEqual(r["settlements"], [])
        self.assertEqual(r["previews"][0]["benefits"], 0)
        self.assertEqual(r["previews"][0]["slip"]["worked_minutes"], 540)
        q["afterNight"]["visits"][0]["kind"] = "emergency"
        self.assertEqual(compute(q), {"error": "invalidNightVisit"})

    def test_visit_must_be_after_the_shift_and_before_resuming_work(self):
        for change in [
            dict(id="X"),
            dict(certificate="wrong"),
            dict(date=20260609),
            dict(minute=449),
            dict(minute=450),
            dict(minute=1440),
        ]:
            q = night_case()
            q["afterNight"]["visits"][0].update(change)
            self.assertEqual(compute(q), {"error": "invalidNightVisit"})
        q = night_case()
        q["afterNight"]["visits"][0]["minute"] = 1321
        q["period"]["shifts"].append(shift(20260608, 1320, 1410, []))
        self.assertEqual(compute(q), {"error": "invalidNightVisit"})

    def test_last_night_of_certificate_does_not_cover_the_next_morning(self):
        q = night_case()
        q["afterNight"]["plan"][1] = shift(20260609, 1320, 1800, [[1560, 1590]])
        q["benefits"]["events"] = [sick(20260609, 1, missed=[[20260609, 120]])]
        q["period"]["months"][0].update(relief=120, reliefDays=[[20260609, 120]])
        r = compute(q)
        self.assertIn("nightReturnReview", r["time"]["warnings"])
        self.assertEqual(r["time"]["afterNight"][0]["afterRelease"], 330)
        self.assertEqual(r["previews"][0]["benefits"], 400000)
        q["period"]["shifts"].append(shift(20260610, 0, 360, [[120, 150]]))
        r = compute(q)
        self.assertEqual(r["time"]["warnings"], [])
        self.assertEqual(r["settlements"][0]["slip"]["worked_minutes"], 870)

    def test_december_shift_january_release_and_zero_hours_on_rest_days(self):
        for year in range(2023, 2027):
            with self.subTest(year=year):
                end = year * 10000 + 1231
                first = (year + 1) * 10000 + 101
                night = shift(end, 1320, 1800, [[1440, 1470]])
                p = historical(end, first + 6, [night], [end // 100, first // 100])
                p.update(periodEnds=[end])
                b = summed(
                    end // 100,
                    sick(first + 1, 2, missed=[[first + 1, 0], [first + 2, 0]]),
                )
                v = dict(
                    id="S", certificate="doc-S", shiftDate=end, date=first, minute=420
                )
                q = dict(
                    mode="close",
                    period=p,
                    benefits=b,
                    advances=[],
                    afterNight=dict(plan=[night], visits=[v]),
                )
                r = compute(q)
                self.assertIn("time", r)
                x = r["time"]["afterNight"][0]
                self.assertEqual(
                    (x["worked"], x["expected"], x["missed"]), (330, first + 1, 0)
                )
                self.assertEqual(r["time"]["windows"][1]["holiday"], 330)
                self.assertEqual([a["benefits"] for a in r["settlements"]], [0, 0])

    def test_2023_stays_a_preview_until_historical_basis_is_confirmed(self):
        night = shift(20230607, 1320, 1800, [[1440, 1470]])
        p = historical(20230607, 20230612, [night], [202306])
        p["months"][0]["relief"] = 450
        doc = sick(20230609, 1, missed=[[20230609, 450]])
        v = dict(
            id="S", certificate="doc-S", shiftDate=20230607, date=20230608, minute=420
        )
        q = dict(
            mode="close",
            period=p,
            benefits=summed(202305, doc),
            advances=[],
            afterNight=dict(
                plan=[night, shift(20230609, 540, 1020, [[780, 810]])], visits=[v]
            ),
        )
        r = compute(q)
        self.assertIn("historicalBenefitReview", r["time"]["warnings"])
        self.assertEqual(r["settlements"], [])
        self.assertEqual(r["previews"][0]["benefits"], 1500000)

    def test_final_tax_source_has_wages_and_sick_pay_once_and_rejects_conflict(self):
        from test_taxes import row, ledger

        q = night_case()
        m = row(202606, basic=False)
        del m["gross"]
        t = ledger(m, source=q)
        self.assertEqual(compute(t)["months"][0]["slip"]["gross"], 4750000)
        q["benefits"]["events"] = [
            sick(20260608, 2, missed=[[20260608, 0], [20260609, 450]])
        ]
        self.assertEqual(compute(t), {"error": "sourceReview"})

    def test_later_work_and_a_different_plan_are_not_part_of_the_previous_night(self):
        q = night_case()
        q["benefits"]["events"] = [
            sick(20260608, 2, missed=[[20260608, 0], [20260609, 450]])
        ]
        q["period"]["shifts"].append(shift(20260608, 1320, 1410, []))
        self.assertEqual(compute(q), {"error": "workedDuringAbsence"})
        q["period"]["shifts"].pop()
        q["afterNight"]["plan"][0]["breaks"] = [[1440, 1470]]
        self.assertEqual(compute(q), {"error": "invalidNightPlan"})
        q["afterNight"]["plan"][0] = q["period"]["shifts"][0]
        q["afterNight"]["visits"] *= 2
        self.assertEqual(compute(q), {"error": "invalidNightVisit"})

    def test_unpaid_tail_counts_no_work_but_visit_is_after_physical_end(self):
        q = night_case()
        night = shift(20260607, 1320, 1470, [[1425, 1470]])
        q["period"]["shifts"] = [night]
        q["afterNight"]["plan"][0] = night
        v = q["afterNight"]["visits"][0]
        v["minute"] = 15
        self.assertEqual(compute(q), {"error": "invalidNightVisit"})
        v["minute"] = 60
        r = compute(q)
        self.assertIn("time", r)
        x = r["time"]["afterNight"][0]
        self.assertEqual((x["finish"], x["worked"], x["expected"]), (30, 0, 20260609))
        self.assertEqual(r["settlements"][0]["slip"]["worked_minutes"], 105)
