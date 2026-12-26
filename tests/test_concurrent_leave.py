"""Independent leave amounts through public Lean JSON and HTML, money in tiyn."""

import unittest
from test_payroll import compute, facts
from test_benefits import leave, request, row, term


def ministry():
    # MTSZN 24.09.2025. 1,500,000 KZT over 2,000 hours. Nine calendar days.
    q = request(leave(20250901, 9))
    months = [202409, 202410, 202411, 202412] + list(range(202501, 202509))
    q.update(
        basis="summed",
        loadBP=5000,
        hired=202409,
        history=[row(ym, 12500000, 10000, 10000) for ym in months],
    )
    return q


class PartTime(unittest.TestCase):
    def test_half_load_summed_uses_reduced_balance(self):
        q = ministry()
        r = compute(q)
        self.assertIn("events", r)
        e = r["events"][0]
        self.assertEqual(e["average"]["rate"], 75000)
        self.assertEqual(e["gross"], 1886932)
        self.assertEqual(e["roundedHoursGross"], 1886625)

    def test_contract_salary_fallback_not_halved_twice(self):
        q = request(leave())
        # Dec 2026 22 days of 4 hours, salary 176,000 KZT at half load.
        q.update(hired=202612, history=[], basis="summed", salary=17600000, loadBP=5000)
        e = compute(q)["events"][0]
        self.assertEqual(e["average"]["rate"], 200000)
        self.assertEqual(e["gross"], 3918414)


def pair():
    main = request(leave(days=14))
    side = request(leave(days=14))
    side.update(loadBP=5000, history=[row(202611, 10000000)], salary=10000000)
    return dict(
        mode="concurrentLeave",
        main=dict(employer="A", contract="C1", benefits=main),
        secondary=dict(employer="A", contract="C2", benefits=side),
    )


class ConcurrentLeave(unittest.TestCase):
    def test_two_histories_one_employer_and_no_second_reduction(self):
        q = pair()
        r = compute(q)
        self.assertIn("jobs", r)
        self.assertEqual(
            [j["event"]["average"]["rate"] for j in r["jobs"]], [1000000, 500000]
        )
        self.assertEqual([j["event"]["last"] for j in r["jobs"]], [20261228] * 2)
        self.assertEqual(
            r["months"],
            [
                dict(
                    month=202612,
                    employer="A",
                    gross=15000000,
                    contracts=[
                        dict(contract="C1", gross=10000000),
                        dict(contract="C2", gross=5000000),
                    ],
                )
            ],
        )

    def test_external_confirmation_and_optional_unpaid_gap(self):
        q = pair()
        q["main"] = dict(
            employer="X",
            contract="C1",
            order=dict(start=20261214, days=20, document="ref"),
        )
        r = compute(q)
        self.assertIn("jobs", r)
        self.assertEqual((len(r["jobs"]), r["months"][0]["gross"]), (1, 5000000))
        self.assertEqual((r["differenceDays"], r["unpaidDates"]), (6, []))
        q["unpaidRequest"] = "application"
        r = compute(q)
        self.assertEqual(
            r["unpaidDates"],
            [20261229, 20261230, 20261231, 20270103, 20270104, 20270105],
        )
        self.assertEqual(len(r["months"]), 1)
        self.assertEqual(r["months"][0]["gross"], 5000000)

    def test_independent_service_books_and_no_reduction_of_annual_leave(self):
        q = pair()
        q["main"]["benefits"]["events"] = [leave(days=30)]
        q["secondary"]["benefits"]["events"] = [leave(days=24)]
        q["unpaidRequest"] = "A"
        for key, annual in [("main", 30), ("secondary", 24)]:
            q[key]["book"] = dict(
                mode="leaveBook",
                start=20261101,
                asOf=20270131,
                annual=annual,
                rounding="nearest",
                evidence=key,
                absences=[],
                vacations=[],
            )
        r = compute(q)
        self.assertIn("jobs", r)
        a, b = [x["book"] for x in r["jobs"]]
        self.assertEqual(
            (a["used"], a["excluded"], b["used"], b["excluded"]), (30, 0, 24, 6)
        )
        self.assertEqual(b["years"][0]["entitlement"], 24)
        del q["unpaidRequest"]
        self.assertEqual(compute(q)["jobs"][1]["book"]["excluded"], 0)
        q["secondary"]["book"]["annual"] = 12
        self.assertEqual(compute(q), {"error": "invalidLeaveBook"})

    def test_part_week_hourly_balance_is_not_summed_time(self):
        # 0.4 of 40 hours/week, 64 hours at 2000 KZT. 10 working days in leave.
        q = pair()
        q["secondary"]["benefits"].update(
            basis="hour", loadBP=4000, history=[row(202611, 12800000, 3840, 3840)]
        )
        r = compute(q)
        self.assertIn("jobs", r)
        event = r["jobs"][1]["event"]
        self.assertEqual((event["average"]["rate"], event["gross"]), (200000, 6400000))
        self.assertEqual(event["lines"][0]["units"], 1920)

    def test_report_shows_two_orders_and_both_roundings(self):
        import json
        from test_report import report

        q = pair()
        q["main"]["benefits"]["events"] = [leave(days=20)]
        q["unpaidRequest"] = "application"
        r = report(json.dumps(q))
        self.assertEqual(r.returncode, 0, r.stderr)
        for word in (
            "Внутреннее совместительство",
            "C1",
            "C2",
            "Без сохранения",
            "50 000",
            "180 000",
        ):
            self.assertIn(word, r.stdout)
        r = report(json.dumps(ministry()))
        self.assertIn("18 869,32", r.stdout)
        self.assertIn("18 866,25", r.stdout)

    def test_all_years_same_basis_for_leave_and_unused_leave(self):
        for year, n in enumerate([7827273, 7900283, 7827273, 7836827, 7859091], 2023):
            with self.subTest(year=year):
                q = request(leave(year * 10000 + 201, 14))
                q.update(
                    basis="summed",
                    loadBP=5000,
                    hired=year * 100 + 1,
                    history=[row(year * 100 + 1, 16000000, 4800, 4800)],
                )
                r = compute(q)
                self.assertEqual(r["events"][0]["gross"], n)
                self.assertEqual(
                    "historicalBenefitReview" in r.get("warnings", []), year == 2023
                )
                q["events"] = [term(year * 10000 + 201, 14)]
                self.assertEqual(compute(q)["events"][0]["unusedPay"], n)

    def test_2023_roster_already_contains_part_time_minutes(self):
        q = facts("roster-2023")
        q["loadBP"] = 5000
        e = compute(q)["events"][0]
        self.assertEqual((e["gross"], e["comparison"]["balance"]), (15400000, 7827273))

    def test_worked_short_days_premium_and_holiday_are_not_lost(self):
        q = facts("leave")
        q.update(loadBP=5000, account=None)
        for h in q["history"]:
            h.update(gross=10000000, salary=10000000)
        q["bonuses"][0]["amount"] = 4500000
        e = compute(q)["events"][1]
        self.assertEqual(
            (e["last"], e["lines"][0]["units"], e["gross"]), (20261221, 5, 2875000)
        )

    def test_no_duplicate_payroll_or_fake_confirmation(self):
        for change, code in [
            (dict(contract="C1"), "invalidLeaveJob"),
            (dict(benefits=dict(request(leave()), loadBP=0)), "invalidLoad"),
            (dict(benefits=dict(request(leave()), loadBP=10001)), "invalidLoad"),
            (
                dict(benefits=dict(request(leave(20261215)), loadBP=5000)),
                "leaveDatesMismatch",
            ),
            (dict(employer="X"), "primaryOrderRequired"),
        ]:
            q = pair()
            q["secondary"].update(change)
            self.assertEqual(compute(q), {"error": code})
        q = pair()
        q["unpaidRequest"] = "application"
        self.assertEqual(compute(q), {"error": "invalidUnpaidRequest"})

    def test_internal_leave_entered_once_into_contract_payroll(self):
        from test_taxes import ledger, row as tax_month

        q = pair()
        m = compute(q)["months"][0]
        x = tax_month(m["month"], contracts=m["contracts"], matrix=True)
        del x["gross"]
        r = compute(ledger(x))["months"][0]
        self.assertEqual(r["slip"]["gross"], 15000000)
        self.assertEqual(r["slip"]["basic_deduction"], 12975000)
        self.assertEqual(r["slip"]["ipn"], 22500)
        self.assertEqual(sum(a["gross"] for a in r["allocations"]), 15000000)

    def test_2023_unconfirmed_method_never_yields_payroll_rows(self):
        q = pair()
        side = facts("roster-2023")
        side.pop("historical")
        side["loadBP"] = 5000
        q["secondary"]["benefits"] = side
        q["main"] = dict(
            contract="PRIMARY",
            employer="B",
            order=dict(start=20230201, days=14, document="A"),
        )
        r = compute(q)
        self.assertEqual(r["months"], [])
        self.assertEqual(r["previews"][0]["gross"], 7827273)
