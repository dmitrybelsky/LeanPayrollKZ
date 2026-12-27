"""Q17. One time balance, alternative supported decisions in tiyn."""

import unittest

from test_disputes import approval, closing, crossover
from test_history import historical
from test_payroll import compute
from test_period import shift


class JuneDecision(unittest.TestCase):
    def test_documented_method_reaches_final_settlement(self):
        for method, minutes, excluded in [
            ("old", 120, 0),
            ("byDate", 60, 60),
            ("atClose", 0, 150),
        ]:
            with self.subTest(method=method):
                p = crossover()
                preview = compute(p)["transition"]
                premium = minutes * 100000 // 60
                p["overtimeApproval"] = dict(
                    approval(),
                    method=method,
                    basis="ACT <1>",
                    overtime=minutes,
                    premium=premium,
                    snapshot=preview["snapshot"],
                )
                final = compute(closing(p))
                time = final["time"]
                self.assertEqual(time["overtime"], minutes)
                self.assertEqual(time["transition"]["method"], method)
                self.assertEqual(time["transition"]["excluded"], excluded)
                self.assertEqual(time["months"][0]["overtimePremium"], premium)
                slip = final["settlements"][0]["slip"]
                self.assertEqual(slip["gross"], 2250000 + premium)
                self.assertEqual(slip["net"], (2250000 + premium) * 792 // 1000)

    def test_equal_totals_do_not_revalidate_a_different_timesheet(self):
        p = crossover()
        saved = dict(
            approval(),
            method="byDate",
            basis="ORDER",
            snapshot=compute(p)["transition"]["snapshot"],
        )
        for patch in (
            dict(method="other"),
            dict(snapshot={}),
            dict(basis=" "),
            dict(method="old"),
        ):
            self.assertEqual(
                compute(dict(p, overtimeApproval=dict(saved, **patch))),
                {"error": "invalidTransitionApproval"},
            )
        p["overtimeApproval"] = saved
        p["shifts"][1].update(start=490, stop=940)
        self.assertEqual(compute(p), {"error": "invalidTransitionApproval"})

    def test_actual_end_and_night_break_straddling_midnight(self):
        p = historical(
            20260607, 20260630, [shift(20260607, 1200, 1800, [[1430, 1450]])], [202606]
        )
        p.update(termination=20260608, close=False)
        t = compute(p)["transition"]
        self.assertEqual(
            t["pre"], dict(actual=230, holiday=0, special=230, night=110, overlap=110)
        )
        self.assertEqual(
            t["post"], dict(actual=350, holiday=0, special=0, night=350, overlap=0)
        )
        p["overtimeApproval"] = dict(
            approval(),
            through=20260608,
            actual=580,
            before=230,
            after=0,
            method="atClose",
            basis="ORDER",
            snapshot=t["snapshot"],
            overtime=0,
            premium=0,
        )
        r = compute(p)
        self.assertEqual(
            (r["exitAudit"]["excluded"], r["exitAudit"]["overtime"]), (230, 0)
        )
        self.assertEqual(
            r["months"][0]["weightedHalfMinutes"], 3 * 120 + 6 * 110 + 3 * 350
        )

    def test_only_holiday_or_rest_is_excluded_once_even_at_night(self):
        for year in range(2023, 2028):
            day = year * 10000 + 706
            p = historical(day, day, [shift(day, 1320, 1440, [])], [day // 100])
            p.update(schedule="roster", offDays=[day])
            r = compute(p)
            self.assertEqual(
                [r[k] for k in ("actual", "night", "holiday", "special", "overlap")],
                [120] * 5,
            )
            self.assertEqual(r["overtime"], 120 if year < 2026 else 0)
            self.assertEqual(r["months"][0]["weightedHalfMinutes"], 720)
            self.assertNotIn("transition", r)

    def test_html_reports_the_selected_basis_and_actual_difference(self):
        import json
        import subprocess
        from test_payroll import ROOT

        p = crossover()
        p["overtimeApproval"] = dict(
            approval(),
            method="old",
            basis="ACT <1>",
            overtime=120,
            premium=200000,
            snapshot=compute(p)["transition"]["snapshot"],
        )
        page = subprocess.run(
            ["python3", ROOT / "app/report.py"],
            input=json.dumps(closing(p)),
            capture_output=True,
            text=True,
            check=True,
        ).stdout
        self.assertIn("Применено по прежнему правилу", page)
        self.assertIn("ACT &lt;1&gt;", page)
        self.assertIn("составляет 2 000 ₸", page)

    def test_replay_invalidates_full_snapshot_on_money_correction(self):
        from test_replay import replay

        p = crossover()
        p["overtimeApproval"] = dict(
            approval(),
            method="byDate",
            basis="ORDER",
            snapshot=compute(p)["transition"]["snapshot"],
        )
        journal = dict(
            original=p,
            corrections=[dict(id="R", reason="bonus", month=202606, amount=100)],
        )
        revised = replay(journal)["versions"][-1]["result"]
        self.assertIn("overtimeTransitionReview", revised["warnings"])

    def test_approved_choice_stays_visible_in_tax_register(self):
        from test_taxes import ledger, row

        p = crossover()
        p["overtimeApproval"] = dict(
            approval(),
            method="atClose",
            basis="ACT",
            overtime=0,
            premium=0,
            snapshot=compute(p)["transition"]["snapshot"],
        )
        month = row(202606, basic=False)
        del month["gross"]
        r = compute(ledger(month, source=p))
        m = r["months"][0]
        self.assertEqual(m["slip"]["gross"], 2250000)
        self.assertEqual(
            m["time"]["transitionDecision"],
            dict(document="LEGAL-1", method="atClose", basis="ACT", excluded=150),
        )
