"""2024 payroll boundaries. Synthetic cases through the public JSON interfaces."""

import unittest

from test_p45_p57 import rule


class Open2024(unittest.TestCase):
    def test_repeated_minutes_belong_to_february_in_both_rosters(self):
        shift = dict(
            person="X",
            contract="A",
            shift="N",
            date=20240229,
            start=1200,
            stop=1920,
            rollbackMinutes=60,
        )
        feb = dict(shift, stop=1440)
        march = dict(
            person="X", contract="A", shift="N", date=20240301, start=0, stop=480
        )

        def audit():
            return rule(
                "shiftAudit",
                version="V",
                approvedVersion="V",
                approved=[shift],
                t13=[feb, march],
                absences=[],
                periodEnds=[20240229, 20240331],
                approvedPeriodEnds=[20240229, 20240331],
            )

        for extra in (60, 25, 0):
            feb["rollbackMinutes"] = shift["rollbackMinutes"] = extra
            r = audit()
            self.assertTrue(r["matched"])
            self.assertEqual(
                [(p["periodEnd"], p["minutes"], p["night"]) for p in r["pieces"]],
                [(20240229, 240 + extra, 120 + extra), (20240331, 480, 360)],
            )
        feb["rollbackMinutes"] = 60
        self.assertEqual(audit()["issues"][0]["code"], "differentMinutes")
        for row in (march, feb):
            row["rollbackMinutes"] = 1 if row is march else 61
            with self.assertRaisesRegex(ValueError, "invalidRollback"):
                audit()
            del row["rollbackMinutes"]
        with self.assertRaisesRegex(ValueError, "clockChangeRequired"):
            audit()

    def test_ordinary_services_cannot_absorb_employer_pension(self):
        wage = dict(
            gross=30000000,
            ipn=2000000,
            opv=3000000,
            opvr=300000,
            oppv=0,
            sn=1100000,
            vosms=600000,
            oosms=600000,
            so=630000,
            taxable=20000000,
        )
        service = dict(
            fee=10000000, opv=1000000, vosms=200000, ipn=880000, so=0, totalSO=630000
        )

        def accrual(regime, row):
            return rule(
                "formAccrual",
                year=2024,
                quarter=1,
                monthly=True,
                form="200.05",
                terms=dict(regime=regime),
                row=row,
            )

        result = accrual("company", dict(wage, services=service))
        self.assertEqual(result["cells"]["200.00.013"], 300000)
        self.assertEqual(result["detail"]["AD"], 300000)
        self.assertEqual(result["services"]["AD"], 0)
        with self.assertRaisesRegex(ValueError, "serviceOPVR"):
            accrual("company", dict(wage, services=dict(service, opvr=1)))
        with self.assertRaisesRegex(ValueError, "serviceOPVR"):
            accrual("contract", dict(wage, so=0, opvr=1))

    def test_summed_sick_amount_and_minutes_are_separate_monthly_limits(self):
        from test_disputes import summed, sick, compute
        from test_payroll import ROOT
        import json
        import subprocess
        import sys

        p = summed(202401, sick(20240229, 2, missed=[[20240229, 480], [20240301, 480]]))
        # February, five days per week, 21 * 8 h. 60 min remain, not 480.
        p.update(used=[[202402, 8000000]], usedMinutes=[[202402, 10020]])
        e = compute(p)["events"][0]
        self.assertEqual(
            [(line["units"], line["amount"]) for line in e["lines"]],
            [(60, 200000), (480, 1600000)],
        )
        self.assertEqual([line["priorMinutes"] for line in e["sickBasis"]], [10020, 0])
        report = subprocess.check_output(
            [sys.executable, "app/report.py"], cwd=ROOT, input=json.dumps(p), text=True
        )
        self.assertIn("Ранее учтено 10020 мин", report)
        for previous in (
            [],
            [[202402, 0]],
            [[202402, 10081]],
            [[202402, 5], [202402, 5]],
        ):
            self.assertEqual(
                compute(dict(p, usedMinutes=previous)), {"error": "invalidUsedMinutes"}
            )
        del p["usedMinutes"]
        self.assertEqual(compute(p), {"error": "invalidUsedMinutes"})

    def test_cash_cannot_exhaust_another_obligations_opv(self):
        from test_settlement import pay, result, year_data

        d = year_data(2024, 3)

        def form(*events):
            d["events"] = list(events)
            return result(d)["forms"][0]

        a = pay(period="2024-01", date=20240201)
        b = dict(a, id="p2", date=20240215)
        issue = "cashAllocationReview"
        self.assertNotIn(issue, form(a, b)["warnings"])
        self.assertIn(issue, form(a, dict(b, opv=b["opv"] + 1))["warnings"])
        self.assertIn(issue, form(dict(a, opv=a["paidIncome"]))["warnings"])
        back = dict(a, id="r", kind="return", reference="p1", date=20240212)
        self.assertNotIn(issue, form(a, back, b)["warnings"])

    def test_rounded_match_does_not_release_an_excess_tiyn(self):
        from test_settlement import pay, invoke, year_data
        from pathlib import Path
        from tempfile import TemporaryDirectory
        import json

        d = year_data(2024, 3)
        a = pay(period="2024-01", date=20240201)
        b = dict(a, id="p2", date=20240215)
        d["events"] = [a, b]
        with TemporaryDirectory() as tmp:
            f = Path(tmp) / "control.csv"
            f.write_text(invoke(d, "--template").stdout)
            b["opv"] += 1
            r = json.loads(invoke(d, "--fno", f).stdout)
            self.assertFalse(r["differences"])
            self.assertEqual(r["blockedQuarters"], ["2024-Q1"])

    def test_after_repeated_hour_only_next_missed_shift_is_sick(self):
        from test_disputes import historical, shift, sick, summed, compute

        night = dict(shift(20240229, 1200, 1920, []), rollbackMinutes=60)
        p = historical(20240229, 20240304, [night], [202402, 202403])
        p["periodEnds"] = [20240229]
        p["months"][1].update(relief=480, reliefDays=[[20240304, 480]])
        b = summed(
            202402,
            sick(20240302, 3, missed=[[20240302, 0], [20240303, 0], [20240304, 480]]),
        )
        visit = dict(
            id="S", certificate="doc-S", shiftDate=20240229, date=20240301, minute=540
        )
        plan = [dict(night), shift(20240304, 540, 1020, [])]
        close = dict(
            mode="close",
            period=p,
            benefits=b,
            advances=[],
            afterNight=dict(visits=[visit], plan=plan),
        )
        r = compute(close)
        self.assertIn("time", r)
        self.assertEqual(
            [(w["actual"], w["night"]) for w in r["time"]["windows"]],
            [(300, 180), (480, 360)],
        )
        visit = r["time"]["afterNight"][0]
        self.assertEqual((visit["worked"], visit["missed"]), (480, 480))
        self.assertEqual([m["benefits"] for m in r["settlements"]], [0, 1600000])
        plan[0]["rollbackMinutes"] = 0
        self.assertEqual(compute(close), {"error": "invalidNightPlan"})

    def test_annual_bonus_only_months_preceding_payment(self):
        from test_benefits import row, request, compute

        p = request(dict(average=dict(id="A", date=20240115)))
        p.update(
            hired=202301,
            history=[row(202300 + i, 1000000, 1, 1) for i in range(1, 13)],
            bonuses=[
                dict(id="B", kind="annual", first=202301, paid=202312, amount=1200000)
            ],
        )
        self.assertEqual(compute(p)["events"][0]["average"]["rate"], 1091667)

    def test_summed_leave_and_termination_straddle_correction_to_908(self):
        from test_disputes import summed, leave, term, compute

        for start, edition in ((20240411, "504"), (20240412, "78")):
            p = summed(202403, leave(start, 14))
            p.update(
                loadBP=5000,
                history=[dict(p["history"][0], gross=16000000, worked=4800, norm=4800)],
            )
            e = compute(p)["events"][0]
            self.assertEqual(e["hourBasis"]["edition"], edition)
            self.assertEqual(e["gross"], 7900283)
            p["events"] = [term(start, 14)]
            self.assertEqual(compute(p)["events"][0]["unusedPay"], 7900283)

    def test_employer_pension_limits_and_preexisting_status(self):
        from test_taxes import ledger, row, compute

        for birth, wage, pension in (
            (1974, 30000000, 0),
            (1975, 0, 0),
            (1975, 5000000, 127500),
            (1975, 8500000, 127500),
            (1975, 30000000, 450000),
            (1975, 425000000, 6375000),
            (1975, 500000000, 6375000),
        ):
            m = compute(ledger(row(202401, wage), birth=birth))["months"][0]
            self.assertEqual(m["slip"]["opvr"], pension)
        jan = row(202401, status="permanent12", statusFrom=20231231, evidence="ACT")
        self.assertEqual(compute(ledger(jan))["months"][0]["slip"]["opvr"], 0)
        self.assertEqual(
            compute(ledger(dict(jan, statusFrom=20240102)))["error"],
            "statusDateRequired",
        )

    def test_hire_and_trip_after_correction_of_june_calendar(self):
        from test_first_trip import first_trip, shift, compute

        for date, minutes in (
            (20240504, 480),
            (20240508, 0),
            (20240616, 0),
            (20240617, 480),
        ):
            self.assertEqual(
                compute(first_trip(date, date, [date // 100]))["actual"], minutes
            )
        p = first_trip(20240617, 20240619, [202406])
        p["months"][0]["salary"] = 30000000
        p["shifts"] = [shift(20240617)]
        p["firstTrip"].update(
            start=20240618,
            before=dict(
                byDate=[[20240617, 480]],
                regularExtra=100000,
                excluded=0,
                document="PAY",
                gross=1600000,
            ),
        )
        m = compute(p)["months"][0]
        self.assertEqual(m["trip"]["basePay"], 3000000)
        self.assertEqual(m["trip"]["before"]["average"]["rate"], 1600000)
        self.assertEqual(m["slip"]["gross"], 4600000)

    def test_december_wages_settled_in_january_are_not_a_new_pension_base(self):
        from test_settlement import year_data, result, pay

        d = year_data(2024, 3)
        d["opening"] = [
            dict(
                person="A",
                period="2023-12",
                incomeType="wage",
                net=23760000,
                ipn=2640000,
                opv=3000000,
            )
        ]
        d["events"] = [pay(period="2023-12", date=20240110)]
        f = result(d)["forms"][0]
        self.assertEqual(f["lines"]["200.00.013"], [4500, 4500, 4500, 13500])
        self.assertEqual(f["lines"]["200.00.002"], [15000, 0, 0, 15000])
        self.assertEqual(f["persons"][0]["columns"]["AD"], 13500)
        self.assertEqual(f["persons"][0]["columns"]["S"], 150000)

    def test_nonresident_wages_do_not_use_future_scale(self):
        from test_extended import foreign, ledger, compute

        for ym in (202401, 202404, 202409, 202412):
            m = compute(ledger(foreign(ym, 4000000000)))["months"][0]
            self.assertEqual(m["foreignAudit"]["wageTax"], 400000000)
            self.assertNotIn("scale", m)

    def test_timecard_prices_and_closes_the_same_repeated_minutes(self):
        from test_p45_p57 import cli
        from test_timecard import shift
        from test_history import historical

        period = historical(20240229, 20240301, [], [202402, 202403])
        del period["shifts"]
        n = shift(20240229, 1200, 1920, breaks=[[1430, 1450]], rollbackMinutes=40)
        row = dict(
            person="P",
            contract="M",
            to=20241231,
            plan=[n],
            actual=[n],
            period=period,
            rates=[{"from": 20240101, "hour": 120000, "order": "A"}],
        )
        row["from"] = 20240101
        d = dict(organization="KZ", year=2024, month=2, rows=[row])
        out = cli(["app/timecard.py"], d)
        self.assertIn("rows", out)
        r = out["rows"][0]
        self.assertEqual((r["minutes"], r["night"], r["base"]), (270, 150, 540000))
        self.assertEqual(r["period"]["actual"], 740)
        self.assertEqual(r["period"]["overtime"], 40)
        d["month"] = 3
        r = cli(["app/timecard.py"], d)["rows"][0]
        self.assertEqual((r["minutes"], r["night"]), (470, 350))
        del n["rollbackMinutes"]
        self.assertEqual(cli(["app/timecard.py"], d)["error"], "clockChangeRequired")

    def test_february_handover_and_archived_number_are_independent(self):
        from test_p45_p57 import cli, order, post

        transfer = order("TR", "transfer", 20240229, material=False, position="Y")
        h = dict(
            organization="KZ",
            asOf=20240331,
            people=[dict(id="P", number="7"), dict(id="Q", number="7")],
            positions=[post(), post("Y")],
            orders=[
                order(on=20240101, material=True),
                transfer,
                order("E", "exit", 20240301),
                order("H2", on=20240302, person="Q", contract="D", position="Y"),
            ],
        )

        def codes():
            return {i["code"] for i in cli(["app/personnel.py"], h)["issues"]}

        self.assertIn("handoverRequired", codes())
        transfer["handover"] = "ACT"
        self.assertEqual(codes(), {"archivedPersonnelNumber"})
        h["orders"][-1]["person"] = "P"
        self.assertFalse(codes())

    def test_review_cannot_move_from_leap_day_to_new_month(self):
        s = dict(
            id="X",
            owner="A",
            priority="P1",
            revision=1,
            threshold=10,
            lead=1,
            group="G",
            document="ORD",
        )
        decision = dict(s, author="B", reason="ACT", action="waive", close=20240229)
        for date, matched in ((20240229, True), (20240301, False)):
            r = rule(
                "signalReview",
                asOf=20240229,
                groups=[dict(id="G", close=date)],
                signals=[s],
                decisions=[decision],
            )
            self.assertEqual(r["matched"], matched)

    def test_second_contract_only_overlaps_in_repeated_hour(self):
        n = dict(
            person="A",
            contract="C",
            shift="S",
            date=20240229,
            start=1200,
            stop=1440,
            rollbackMinutes=60,
        )
        other = dict(
            n,
            contract="D",
            shift="T",
            start=1190,
            breaks=[[1200, 1440]],
            rollbackMinutes=20,
        )

        def audit():
            return rule(
                "shiftAudit",
                version="V",
                approvedVersion="V",
                approved=[n, other],
                t13=[n, other],
                periodEnds=[20240229],
                approvedPeriodEnds=[20240229],
                absences=[],
            )

        self.assertEqual(
            [(x["code"], x["minutes"]) for x in audit()["issues"]],
            [("contractOverlap", 20)],
        )
        other["rollbackMinutes"] = 0
        self.assertTrue(audit()["matched"])
        n["rollbackMinutes"] = 40
        for other_minutes, low in ((20, 0), (30, 10)):
            other["rollbackMinutes"] = other_minutes
            r = audit()
            self.assertFalse(r["matched"])
            item = r["issues"][0]
            self.assertEqual(item["code"], "rollbackOverlapReview")
            self.assertEqual(
                (item["minMinutes"], item["maxMinutes"]), (low, other_minutes)
            )

    def test_partial_repeated_absence_requires_actual_overlap(self):
        n = dict(id="A", date=20240229, start=1320, end=1440, rollbackMinutes=40)
        absent = dict(n, start=1439, rollbackMinutes=25)
        args = dict(
            month=202402,
            first=20240201,
            last=20240229,
            plan=[n],
            actual=[n],
            inferred=True,
            absent=[absent],
        )
        with self.assertRaisesRegex(ValueError, "rollbackReview"):
            rule("attendance", **args)
        n["rollbackMinutes"] = 60
        r = rule("attendance", **args)
        self.assertEqual(r["shifts"][0]["rollbackMinutes"], 35)
        self.assertEqual(r["lines"][0]["night"], 154)

    def test_institution_report_cannot_be_reused_across_years(self):
        s = dict(
            organization="KZ", month=202401, release="3.1", revision=1, snapshot="x"
        )

        def check(profile, month):
            return rule(
                "acceptanceGate",
                manifest=dict(s, profile=profile, proofs={"r": "a" * 64}),
                approval=dict(s, author="a", reviewer="b", manifest="pin"),
                pin="pin",
                replay=dict(
                    scope=dict(s, evidence="export"),
                    eligible=True,
                    reproduced=True,
                    lastMonth=202401,
                    references=["r"],
                    organizations=["KZ"],
                ),
                reports={
                    "P55": dict(
                        s,
                        month=month,
                        stage="P55",
                        result=dict(issues=[], costMatched=False),
                    )
                },
            )

        self.assertEqual(check("company", 202401)["notApplicable"], ["P55"])
        self.assertIn("P55", check("institution", 202401)["blocked"])
        with self.assertRaisesRegex(ValueError, "reportScope"):
            check("institution", 202312)

    def test_rotation_including_leap_day(self):
        from test_rotation import rotation, compute

        p = rotation(2024)
        night = dict(
            date=20240229, start=1200, stop=1920, breaks=[], rollbackMinutes=60
        )
        p["rotation"]["blocks"].append(
            dict(first=20240228, last=20240302, kind="ordinary")
        )
        p["rotation"]["plan"].append(dict(night))
        p["shifts"].append(night)
        r = compute(p)
        self.assertIn("rotation", r)
        self.assertEqual(r["rotation"]["travel"], 360)
        self.assertEqual((r["actual"], r["night"], r["overtime"]), (1440, 540, 60))
        self.assertEqual([m["actual"] for m in r["months"]], [660, 300, 480])

    def test_every_repeated_minute_with_breaks_on_both_sides_of_midnight(self):
        from test_rule_parity import batch, request

        cases, expected = [], []
        for n in range(61):
            for start, end in [(1320, 1440), (1200, 1920), (1365, 1560)]:
                for a, b in [(1390, 1400), (1430, min(end, 1450))]:
                    shift = dict(
                        id="N",
                        date=20240229,
                        start=start,
                        end=end,
                        breaks=[[a, b]],
                        rollbackMinutes=n,
                    )
                    paid = set(range(start, end)) - set(range(a, b))
                    for ym, before in [(202402, True), (202403, False)]:
                        cases.append(
                            request(
                                "attendance",
                                dict(
                                    month=ym,
                                    first=20240201,
                                    last=20240331,
                                    inferred=False,
                                    plan=[shift],
                                    actual=[shift],
                                    absent=[],
                                ),
                            )
                        )
                        part = [t % 1440 for t in paid if (t < 1440) == before]
                        extra = n if before else 0
                        expected.append(
                            (
                                len(part) + extra,
                                sum(t < 360 or t >= 1320 for t in part) + extra,
                                len(paid) + n,
                            )
                        )
        for q, reply, ref in zip(cases, batch(cases), expected, strict=True):
            x = reply["result"]
            shift = x["shifts"][0]
            duration = (
                shift["stop"] - shift["start"] - sum(b - a for a, b in shift["breaks"])
            )
            self.assertEqual(
                (
                    x["norm"],
                    sum(line["night"] for line in x["lines"]),
                    duration + shift.get("rollbackMinutes", 0),
                ),
                ref,
                q,
            )
