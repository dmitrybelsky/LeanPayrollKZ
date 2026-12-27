"""Public timecard and earnings reconciliation, local dates, integer tiyn."""

import json
import subprocess
import sys
import unittest
from pathlib import Path
from copy import deepcopy
from tempfile import TemporaryDirectory

ROOT = Path(__file__).resolve().parents[1]


def shift(on=20260608, start=540, end=1020, code="S", **more):
    return dict(id=code, date=on, start=start, end=end, **more)


class Card(unittest.TestCase):
    def setUp(self):
        self.row = {
            "person": "A",
            "contract": "C",
            "from": 20230101,
            "to": 20271231,
            "plan": [],
            "actual": [],
            "rates": [{"from": 20230101, "hour": 200000, "order": "H"}],
        }
        self.data = dict(organization="ORG", year=2026, month=6, rows=[self.row])

    def call(self, *args):
        p = subprocess.run(
            [sys.executable, ROOT / "app/timecard.py", *args],
            input=json.dumps(self.data),
            capture_output=True,
            text=True,
        )
        self.assertTrue(p.stdout, p.stderr)
        r = json.loads(p.stdout)
        self.assertEqual(
            p.returncode, 2 if "error" in r else int(not r["ready"]), p.stderr
        )
        return r

    def rules(self):
        return {i["rule"] for i in self.call()["issues"]}

    def test_overnight_break_and_tariff_split(self):
        self.row["actual"] = [shift(20260607, 1320, 1800, breaks=[[1430, 1450]])]
        self.row["rates"].append({"from": 20260608, "hour": 250000, "order": "T"})
        out = self.call()["rows"][0]
        self.assertEqual(
            (out["minutes"], out["night"], out["base"]), (460, 460, 1825000)
        )
        self.assertEqual(
            [(i["date"], i["minutes"]) for i in out["lines"]],
            [(20260607, 110), (20260608, 350)],
        )

    def test_source_overlap_after_night_and_approved_absences(self):
        self.row.update(
            actual=[shift(20260607, 1320, 1800)],
            absences=[shift(start=180, end=480, kind="sick", order="N")],
        )
        out = self.call()
        self.assertEqual(
            [(i["rule"], i["minutes"]) for i in out["issues"]], [("V048", 180)]
        )
        self.row["absences"][0]["start"] = 360
        self.assertTrue(self.call()["ready"])
        self.row["actual"].append(shift(start=359, end=450, code="S2"))
        self.assertIn("duplicateMinutes", {i["code"] for i in self.call()["issues"]})
        self.row.update(
            mode="deviations",
            plan=[shift()],
            absences=[shift(start=600, end=780, kind="sick", order="D")],
        )
        del self.row["actual"]
        self.assertEqual(self.call()["rows"][0]["minutes"], 300)
        self.row["mode"] = "full"
        self.assertIn("C048T", self.rules())

    def test_assignment_gap_late_timesheet_and_missing_worker(self):
        self.data.update(expected=[["A", "C"], ["B", "D"]])
        self.row.update(
            to=20260615,
            actual=[
                shift(20260614, code="before", codePay="extra", received=20260620),
                shift(20260616, code="after"),
            ],
            terms=[
                {"from": 20260601, "to": 20260610, "codes": []},
                {"from": 20260614, "to": 20260615, "codes": ["base"]},
            ],
        )
        out = self.call()
        self.assertEqual({i["rule"] for i in out["issues"]}, {"V005", "V006", "C048T"})
        self.assertEqual(out["rows"][0]["recalculate"], ["before"])
        self.assertEqual(out["rows"][0]["minutes"], 480)
        self.row["actual"].append(shift(20260612, code="gap"))
        self.assertIn("V046", self.rules())
        self.row.update(
            actual=[],
            plan=[shift()],
            transfer="pending",
            evaluationRequired=True,
            evaluation=False,
            errors=[dict(date=20260608, code="PDC")],
        )
        self.assertTrue({"C006", "C007", "C012", "C015"} <= self.rules())

    def test_paid_absence_units_and_individual_rotation(self):
        plan = [shift(20260601 + i, 480, 1080, str(i)) for i in range(4)]
        self.row.update(
            plan=plan,
            absences=[dict(x, kind="annual", order="VAC") for x in plan],
            paidAbsences=[dict(order="VAC", kind="annual", unit="hours", value=48)],
        )
        self.assertEqual(
            [(i["rule"], i["minutes"]) for i in self.call()["issues"]], [("V033", 480)]
        )
        payment = self.row["paidAbsences"][0]
        payment["value"] = 40
        self.assertTrue(self.call()["ready"])
        payment.update(unit="days", value=8, sourceUnit="hours")
        self.assertIn("V055", self.rules())
        payment.update(unit="days", value=4, conversion="ACT")
        self.assertTrue(self.call()["ready"])
        payment.update(kind="sick")
        self.assertIn("C029", self.rules())

    def test_advance_and_duplicate_after_shift_split(self):
        self.row.update(
            actual=[shift(20260607, 1320, 1800)],
            advance={"minutes": 720, "hour": 250000},
            paid=[dict(shift="S", kind="base", amount=1600000)] * 2
            + [dict(shift="S", kind="night", amount=800000)],
        )
        out = self.call()
        self.assertEqual(
            {i["rule"]: i["amount"] for i in out["issues"]},
            {"V050": 1600000, "V043": 1000000},
        )
        self.row["advance"] = {"fixed": 1200000}
        self.row["paid"] = [
            dict(shift="S", date=20260607, kind="base", amount=400000),
            dict(shift="S", date=20260608, kind="base", amount=1200000),
        ]
        self.assertTrue(self.call()["ready"])
        self.row["paid"][1]["amount"] = 1100000
        self.assertIn("V052", self.rules())
        self.row["paid"] = []
        self.assertIn("C038", self.rules())

    def test_month_boundary_gap_and_round_once_on_unbroken_rate(self):
        item = shift(20260607, 1320, 1800, breaks=[[1430, 1450]])
        self.row.update(actual=[item], advance={"minutes": 480, "hour": 200000})
        self.assertEqual(self.call()["rows"][0]["base"], 1533333)
        self.assertEqual(self.call()["issues"][0]["amount"], 66667)
        item["date"] = 20260630
        self.assertEqual(self.call()["rows"][0]["base"], 366667)
        self.data["month"] = 7
        self.assertEqual(self.call()["rows"][0]["minutes"], 350)
        self.data["month"] = 6
        item["date"] = 20260607
        self.row["rates"][0]["to"] = 20260606
        self.row["rates"].append({"from": 20260608, "hour": 220000, "order": "H2"})
        self.assertEqual(self.call()["issues"][0]["minutes"], 110)
        self.assertEqual(self.call()["rows"][0]["base"], 1283333)
        self.row["rates"][0]["to"] = 20260607
        self.assertEqual(self.call()["rows"][0]["base"], 1650000)
        self.row["paid"] = [dict(shift="S", kind="night", amount=825000)]
        self.row["codes"] = [{"kind": "night", "from": 20260608, "to": 20260630}]
        self.assertEqual(
            [
                (i["rule"], i["minutes"])
                for i in self.call()["issues"]
                if i["rule"] == "V005"
            ],
            [("V005", 110)],
        )

    def test_lean_period_rebuilt_from_card_7_8_and_personal_limits(self):
        from test_shift_boundaries import june

        period = june()
        del period["shifts"]
        self.row.update(
            period=period,
            actual=[shift(20260607, 1320, 1800, breaks=[[1430, 1450]])],
            limits=dict(month=109, day=109),
        )
        out = self.call()
        view = out["rows"][0]["period"]
        self.assertEqual([w["actual"] for w in view["windows"]], [110, 350])
        self.assertEqual(view["months"][0]["slip"]["gross"], 3033333)
        self.assertEqual(view["months"][0]["overtimePremium"], 183333)
        self.assertIn("monthLimit", {i["code"] for i in out["issues"]})
        self.row["limits"] = dict(month=110)
        self.assertTrue(self.call()["ready"])
        period["shifts"] = []
        self.assertIn("error", self.call())

    def test_calendar_cycles_off_days_swaps_and_views(self):
        self.data.update(year=2024, month=5)
        self.row.update(
            mode="deviations",
            calendar=dict(week=5, hours=40, start=540),
            **{"from": 20240504, "to": 20240508},
        )
        del self.row["actual"], self.row["plan"]
        out = self.call()["rows"][0]
        self.assertEqual([line["date"] for line in out["lines"]], [20240504, 20240506])
        del self.row["calendar"]
        self.row["cycle"] = dict(
            anchor=20240504, days=[dict(start=540, end=1080, breaks=[[780, 840]]), None]
        )
        self.row["swaps"] = [dict(source=20240504, target=20240505, approved=False)]
        self.assertIn("F156", self.rules())
        self.row["swaps"][0].update(approved=True, order="W")
        out = self.call("--person", "A", "--date", "20240505")
        self.assertEqual(out["view"][0]["intervals"], [[540, 780], [840, 1080]])
        self.assertEqual(out["rows"][0]["minutes"], 1440)
        self.row.update(actual=[shift(20240505, 540, 1140)], limits=dict(day=119))
        self.assertIn("F161", self.rules())
        self.assertEqual(self.call()["rows"][0]["shortfall"], 960)

    def test_profile_radius_qr_replay_and_missing_checkout(self):
        punch = dict(
            id="S",
            profile="A",
            channel="mobile",
            date=20260608,
            start=540,
            distance=100,
            qr="Q",
        )
        self.row.update(
            plan=[shift()],
            radius=100,
            marks=[punch],
            qr=[dict(id="Q", person="A", date=20260608, start=539, end=541)],
        )
        del self.row["actual"]
        out = self.call()
        self.assertIn("F158", {i["rule"] for i in out["issues"]})
        self.assertEqual(out["rows"][0]["notices"][0]["proposedEnd"], 1020)
        self.assertEqual(out["rows"][0]["minutes"], 0)
        punch.update(closeOrder="OK")
        self.assertEqual(self.call()["rows"][0]["minutes"], 480)
        punch.update(distance=101)
        self.assertIn("F158", self.rules())
        punch.update(distance=100, profile="OTHER")
        self.assertIn("F089", self.rules())
        punch["profile"] = "A"
        self.row["marks"].append(dict(punch, id="COPY"))
        self.assertIn("F089", self.rules())

    def test_locked_version_and_approved_change_with_original_timeline(self):
        with TemporaryDirectory() as tmp:
            args = ["--db", Path(tmp) / "log", "--submit"]
            self.row["actual"] = [shift()]
            wf = dict(
                version=1,
                deadline=20260703,
                stages=["manager", "hr"],
                decisions=[dict(actor="manager", date=20260701)],
                open=["R"],
            )
            self.data["workflow"] = wf
            self.assertFalse(self.call(*args)["ready"])
            wf["decisions"].append(dict(actor="hr", date=20260704))
            wf["open"] = []
            self.assertIn("F160", self.rules())
            wf["decisions"][1]["date"] = 20260702
            out = self.call(*args)
            self.assertTrue(out["stored"])
            self.assertTrue(self.call(*args)["replay"])
            self.row["actual"][0]["end"] -= 60
            self.assertFalse(self.call(*args)["ready"])
            wf.update(
                version=2,
                parent=out["checksum"],
                change=dict(id="CR", reason="clock", actor="A", approvedBy="manager"),
            )
            r = self.call(*args)
            self.assertTrue(r["stored"])
            self.assertEqual(r["changes"][0]["minutes"], -60)
            old = self.call("--db", args[1], "--read", "1")
            self.assertEqual(old["rows"][0]["minutes"], 480)
            self.assertEqual(old["rows"][0]["lines"][0]["intervals"], [[540, 1020]])

    def test_lean_resident_taxable_dividends_are_separate_from_wages(self):
        from test_payroll import compute

        for year, mrp in enumerate([345000, 369200, 393200, 432500, 469300], 2023):
            data = dict(
                mode="payBasis",
                month=year * 100 + 4,
                priorTaxable=230000 * mrp - 10000,
                taxableDividend=40000,
            )
            r = compute(data)
            self.assertEqual(r["mrp"], mrp)
            self.assertEqual(r["annualIPNDelta"], 4000 if year <= 2025 else 5000)
        self.assertIn("error", compute(dict(data, month=202801)))

    def test_monthly_fraction_split_day_and_piece(self):
        self.row["rates"] = [
            {"from": 20260601, "monthly": 30000000, "norm": 9600, "order": "H"}
        ]
        self.row["actual"] = [shift(20260601 + i, code=str(i)) for i in range(8)]
        self.row["paid"] = [
            dict(shift=str(i), kind="base", amount=1875000) for i in range(8)
        ]
        r = self.call()
        self.assertEqual(r["rows"][0]["base"], 12000000)
        self.assertEqual(
            sum(i["amount"] for i in r["issues"] if i["rule"] == "V051"), 3000000
        )
        self.row["rates"][0].update(norm=4800, loadBP=5000)
        self.assertEqual(self.call()["rows"][0]["base"], 12000000)
        self.row["rates"] = [
            {"from": 20260601, "daily": 1000000, "standard": 480, "order": "A"},
            {"from": 20260602, "piece": 150000, "order": "B"},
        ]
        self.row.update(
            actual=[shift(end=780, on=20260601), shift(20260602, code="Q", units=5)]
        )
        del self.row["paid"]
        self.assertEqual(self.call()["rows"][0]["base"], 1250000)
        self.row.update(
            actual=[shift(20260601 + i, code=str(i)) for i in range(20)],
            rates=[
                {"from": 20260601, "hour": 200000, "order": "H"},
                {"from": 20260611, "hour": 250000, "order": "J"},
            ],
            paid=[dict(shift=str(i), kind="base", amount=1600000) for i in range(20)],
        )
        r = self.call()
        self.assertEqual(r["rows"][0]["base"], 36000000)
        self.assertEqual(
            sum(i["amount"] for i in r["issues"] if i["rule"] == "V052"), -4000000
        )

    def test_dated_allowance_replacement_three_days_reserve_and_incentive(self):
        self.row.update(actual=[shift(20260601 + i, code=str(i)) for i in range(5)])
        self.row["awards"] = [
            {
                "id": "SUB",
                "kind": "substitution",
                "from": 20260601,
                "to": 20260603,
                "bp": 1000,
                "order": "M",
                "average": True,
            },
            dict(
                id="BON",
                kind="performance",
                order="B",
                plan=10,
                units=17,
                tiers=[dict(after=0, price=10000), dict(after=5, price=20000)],
                reduction=5000,
                reason="ACT",
                average=False,
            ),
            dict(id="R", kind="reserve", order="R", bp=300, average=False),
            dict(id="M", kind="aid", order="D", mrp=2, average=False),
        ]
        r = self.call()["rows"][0]
        self.assertEqual(
            (r["base"], r["gross"], r["averageBase"], r["reserve"]),
            (8000000, 9430000, 8480000, 240000),
        )
        self.row["awards"][0]["bp"] = 1500
        after = self.call()["rows"][0]
        self.assertEqual(after["gross"] - r["gross"], 240000)
        self.assertEqual(after["reserve"], 240000)
        self.row["awards"].append(
            dict(
                id="Q", kind="mentoring", order="X", bdo=2000000, bp=1000, average=True
            )
        )
        self.assertEqual(self.call()["rows"][0]["gross"], 9870000)
        del self.row["awards"][0]["order"]
        self.assertIn("F092", self.rules())

    def tax(self):
        self.row.update(
            actual=[shift()],
            rates=[
                {"from": 20230101, "daily": 30000000, "standard": 480, "order": "W"}
            ],
        )
        self.data["taxpayers"] = [
            dict(
                id="A",
                birthYear=1990,
                opening=dict(tax=0, taxable=0, basic=0, unused=0),
                applications=[dict(id="D", kind="basic", start=20230101, agent="ORG")],
            )
        ]
        return self.data["taxpayers"][0]

    def test_one_ledger_per_person_annual_rules_and_revocation(self):
        t = self.tax()
        for y, ipn, opvr in [
            (2023, 2157000, 0),
            (2024, 2123120, 450000),
            (2025, 2089520, 750000),
            (2026, 1342500, 1050000),
            (2027, 1232100, 1350000),
        ]:
            self.data["year"] = y
            self.row["actual"][0]["date"] = y * 10000 + 608
            out = self.call()["payroll"][0]["slip"]
            self.assertEqual((out["ipn"], out["opvr"]), (ipn, opvr))
        t["applications"][0].update(revoked=20270601, withdrawal="R")
        self.assertEqual(self.call()["payroll"][0]["slip"]["basic_deduction"], 0)
        self.data["rows"].append(dict(self.row, contract="C2"))
        self.assertEqual(self.call()["payroll"][0]["slip"]["gross"], 60000000)
        t.update(
            country="GB",
            workCountry="KZ",
            reliefs=[dict(payment="opv", end=20270531)],
            used=1,
            annualLimit=1,
            claimed=1,
        )
        self.assertTrue({"C004", "C019", "C020"} <= self.rules())
        self.assertEqual(self.call()["payroll"][0]["slip"]["opv"], 6000000)

    def test_mixed_services_monthly_or_final_and_dividend_outside_salary(self):
        t = self.tax()
        facts = dict(
            signedOn=20260608,
            jobFunction=False,
            personalSubordination=False,
            wage=False,
        )
        t.update(
            service=dict(
                schedule="monthly",
                facts=facts,
                review="A",
                acts=[
                    dict(id="M", month=202606, amount=10000000),
                    dict(id="N", month=202607, amount=5000000),
                ],
            ),
            dividend=dict(
                resident=True,
                document="V",
                gross=1000000,
                taxable=1000000,
                priorTaxable=0,
            ),
        )
        a = self.call()["payroll"][0]
        self.assertEqual(a["dividend"]["annualIPNDelta"], 50000)
        self.assertEqual(a["services"]["so"], 450000)
        t["service"].update(schedule="final", end=20260731)
        self.assertNotIn("services", self.call()["payroll"][0])
        self.data["month"] = 7
        self.row["actual"][0]["date"] = 20260708
        self.assertEqual(self.call()["payroll"][0]["services"]["so"], 675000)
        facts["wage"] = True
        self.assertEqual(self.call()["payroll"][0]["error"], "employmentRequired")
        facts.update(signedOn=20260607)
        self.assertEqual(self.call()["payroll"][0]["error"], "contractReview")

    def test_deductions_signs_annual_limit_and_documented_refund(self):
        t = self.tax()
        line = dict(
            id="D",
            kind="party",
            document="U",
            input=-10000,
            posted=10000,
            used=90001,
            cap=100000,
            year=2026,
        )
        t.update(deductions=[line], ipnRefund=dict(amount=10000))
        self.assertTrue({"F168", "C033", "C040", "C046", "C034"} <= self.rules())
        line.update(consent="OK", input=10000, posted=-10000, used=90000)
        t["ipnRefund"].update(original=202605, recalculation="R", posting="D")
        self.assertEqual(self.call()["issues"], [])
        line.update(inputSign=-1, postedSign=1, input=-10000, posted=10000)
        self.assertEqual(self.call()["issues"], [])
        line.update(input=-31000000, posted=31000000)
        self.assertIn("C037", self.rules())
        line.update(
            refund=True, input=10000, posted=-10000, original=202605, recalculation="R"
        )
        self.assertTrue(self.call()["ready"])
        line["year"] = 2025
        self.assertIn("C046", self.rules())

    def test_final_settlement_benefit_bridges_and_late_payment(self):
        from test_benefits import request, term

        self.data.update(month=12)
        self.row.update(
            to=20261218,
            actual=[shift(20261218)],
            benefits=request(term()),
            final=dict(paid=20261224, unusedPay=0),
            pendingOrders=[dict(id="X", balance=5000)],
            later=[dict(id="P", date=20261225, amount=100000)],
        )
        self.assertEqual(self.rules(), {"C017", "C023", "C036"})
        self.row["final"].update(paid=20261223, unusedPay=5000000)
        self.row["pendingOrders"][0].update(review="ACT")
        self.row["later"][0].update(kind="bonus", document="B", origin=202611)
        out = self.call()
        self.assertTrue(out["ready"])
        self.assertEqual(out["rows"][0]["gross"], 6600000)
        self.assertEqual(out["rows"][0]["benefits"]["events"][0]["due"], 20261223)
        self.row["later"][0]["origin"] = 202701
        self.assertIn("C036", self.rules())

    def test_nonstaff_services_and_budget_care_do_not_create_salary(self):
        from test_p20_21 import family

        t = self.tax()
        self.data.update(year=2025, month=1, rows=[])
        t.update(
            applications=[],
            family=family(20250101, kind="care", child=1, claimant="mother"),
            service=dict(
                schedule="monthly",
                review="S",
                facts=dict(
                    signedOn=20250101,
                    jobFunction=False,
                    personalSubordination=False,
                    wage=False,
                ),
                acts=[dict(id="A", month=202501, amount=5000000)],
            ),
            policy=dict(serviceAct=dict(signedOn=20250131, document="A")),
        )
        result = self.call()["payroll"][0]
        self.assertEqual(result["slip"]["gross"], 5000000)
        self.assertEqual(result["slip"]["opvr"], 0)
        self.assertEqual(result["family"]["source"], "budget")
        self.assertEqual(result["family"]["net"], 2264900)
        del t["service"], t["policy"]
        t.update(
            other=[
                dict(
                    id="N",
                    kind="license",
                    document="ACT",
                    gross=2000000,
                    taxable=2000000,
                    ipn=200000,
                )
            ]
        )
        result = self.call()["payroll"][0]
        self.assertEqual(result["outsidePayroll"][0]["ipn"], 200000)
        self.assertNotIn("slip", result)

    def test_concurrent_bases_and_manual_average_evidence(self):
        self.row["actual"] = [shift()]
        side = deepcopy(self.row)
        side.update(
            contract="B",
            actual=[shift(start=540, end=780)],
            rates=[{"from": 20230101, "hour": 100000, "order": "B"}],
        )
        self.data["rows"].append(side)
        out = self.call()
        self.assertEqual([x["hourly"] for x in out["averageSources"]], [200000, 100000])
        self.data.update(
            pools=[dict(id="POOL", person="A", contracts=["C", "B"], mode="parallel")]
        )
        self.assertIn("F101", self.rules())
        self.data["pools"][0].update(basis="RULE")
        out = self.call()
        self.assertEqual(out["pooled"][0]["hourly"], 166667)
        self.assertEqual(len(out["averageSources"]), 2)
        self.row["manualAverage"] = dict(amount=2200000, minutes=480)
        self.assertIn("F100", self.rules())
        self.row["manualAverage"]["order"] = "M"
        self.assertEqual(self.call()["averageSources"][0]["hourly"], 275000)

    def test_individual_calendar_premiums_and_cycle_carry_at_month_boundary(self):
        self.row.update(
            schedule="standard",
            actual=[shift(20260607, 1320, 1800, breaks=[[1430, 1450]])],
        )
        r = self.call()["rows"][0]
        self.assertEqual((r["special"], r["night"], r["gross"]), (110, 460, 2850000))
        self.row["schedule"] = "roster"
        self.row.update(
            offDays=[], actual=[shift(20260630, 1320, 1800, breaks=[[1430, 1450]])]
        )
        self.data["month"] = 7
        explicit = self.call()["rows"][0]
        self.assertEqual(explicit["gross"], 1750000)
        del self.row["actual"], self.row["plan"]
        self.row.update(
            mode="deviations",
            cycle=dict(
                anchor=20260630,
                days=[dict(start=1320, end=1800, breaks=[[1430, 1450]])] + [None] * 31,
            ),
        )
        self.assertEqual(self.call()["rows"][0]["gross"], 1750000)
        self.row.update(actual=[shift(20260706, 1320, 1440)], mode="full")
        self.assertEqual(self.call()["rows"][0]["gross"], 1200000)

    def test_personnel_approved_calendar_leave_only_and_plan_deviation(self):
        self.row.update(mode="deviations", plan=[shift(), shift(20260609, code="T")])
        del self.row["actual"]
        self.data["personnel"] = dict(
            organization="ORG",
            asOf=20260630,
            ready=True,
            export=[
                dict(
                    person="A",
                    contract="C",
                    request="R",
                    kind="annual",
                    order="V",
                    dates=[20260608],
                )
            ],
        )
        out = self.call()["rows"][0]
        self.assertEqual(out["minutes"], 480)
        self.assertEqual(out["norm"], 480)
        self.row.update(actual=[shift(20260609, code="T", end=960)])
        self.data["workflow"] = dict(
            stages=["manager"],
            decisions=[dict(actor="manager", date=20260702)],
            deadline=20260703,
        )
        self.assertIn("F160", self.rules())
        self.row["deviationOrder"] = "DOC"
        self.assertTrue(self.call()["ready"])
        self.data["personnel"]["ready"] = False
        self.assertIn("C029", self.rules())
        self.data["personnel"]["organization"] = "wrong"
        self.assertIn("error", self.call())

    def test_missing_or_out_of_month_input_never_presents_confirmed_zero(self):
        self.row.update(actual=[shift(20260529)])
        self.assertIn("C015", self.rules())
        self.row.update(
            mode="deviations",
            plan=[shift(), shift(20260609, code="B")],
            actual=[shift(end=1080), shift(20260609, code="B", end=1080)],
            limits=dict(day=60, month=119),
        )
        self.assertIn("F161", self.rules())
        self.row["limits"]["month"] = 120
        self.assertTrue(self.call()["ready"])
        self.row["paid"] = [dict(shift="S", kind="base", amount=0)]
        self.assertIn(
            ("C038", "S"), {(i["rule"], i.get("shift")) for i in self.call()["issues"]}
        )
        self.row.update(actual=[], plan=[], mode="full", expectedMinutes=480)
        self.assertIn("C015", self.rules())

    def test_revised_allowance_changes_only_linked_amounts(self):
        self.tax()
        self.row.update(
            awards=[
                {
                    "id": "S",
                    "kind": "service",
                    "bp": 1000,
                    "order": "B",
                    "average": True,
                }
            ]
        )
        wf = dict(
            version=1,
            deadline=20260710,
            stages=["M"],
            decisions=[dict(actor="M", date=20260701)],
        )
        self.data["workflow"] = wf
        with TemporaryDirectory() as tmp:
            args = ["--db", Path(tmp) / "t", "--submit"]
            r = self.call(*args)
            wf.update(
                version=2,
                parent=r["checksum"],
                change=dict(id="CR", reason="order", actor="A", approvedBy="M"),
            )
            self.row["awards"][0].update(bp=2000, order="B2")
            out = self.call(*args)
            self.assertEqual(out["changes"][0]["gross"], 3000000)
            self.assertEqual(out["changes"][0]["averageBase"], 3000000)
            self.assertEqual(out["taxChanges"][0]["fields"]["opv"], 300000)
            self.assertNotIn("basic_deduction", out["taxChanges"][0]["fields"])
            self.assertTrue(out["stored"])

    def test_catalog_version_change_and_overlap_are_not_silent(self):
        self.row.update(
            actual=[shift(), shift(20260609, code="B")],
            awards=[
                {
                    "id": "A",
                    "rule": "MENTOR",
                    "from": 20260608,
                    "to": 20260609,
                    "order": "M",
                }
            ],
        )
        self.data["catalog"] = [
            {
                "id": "R1",
                "rule": "MENTOR",
                "kind": "mentoring",
                "from": 20230101,
                "to": 20260608,
                "bp": 1000,
                "average": True,
            },
            {
                "id": "R2",
                "rule": "MENTOR",
                "kind": "mentoring",
                "from": 20260609,
                "to": 20271231,
                "bp": 2000,
                "average": True,
            },
        ]
        out = self.call()
        self.assertEqual(out["rows"][0]["gross"], 3680000)
        self.assertEqual([x["version"] for x in out["rows"][0]["awards"]], ["R1", "R2"])
        self.data["catalog"][0]["to"] = 20260609
        self.assertIn("F171", self.rules())
        self.data["catalog"][0]["to"] = 20260607
        self.assertIn("F171", self.rules())

    def test_annual_wage_service_windows_and_public_holiday(self):
        t = self.tax()
        for y in range(2023, 2028):
            with self.subTest(year=y):
                self.data.update(year=y, month=7)
                self.row.update(
                    actual=[shift(y * 10000 + 706, 1320, 1440)],
                    rates=[{"from": 20230101, "hour": 5000000, "order": "H"}],
                )
                t["service"] = dict(
                    schedule="monthly",
                    review="S",
                    facts=dict(
                        signedOn=y * 10000 + 701,
                        jobFunction=False,
                        personalSubordination=False,
                        wage=False,
                    ),
                    acts=[dict(id="A", month=y * 100 + 7, amount=10000000)],
                )
                if y == 2025:
                    self.row["rates"][0]["hour"] = 12000000
                    self.assertEqual(
                        self.call()["payroll"][0]["error"], "limitDecisionRequired"
                    )
                    self.row["rates"][0]["hour"] = 5000000
                    t["service"]["socialLimit"] = "shared"
                out = self.call()
                self.assertEqual(
                    (out["rows"][0]["gross"], out["rows"][0]["special"]),
                    (30000000, 120),
                )
                self.assertEqual(
                    out["payroll"][0]["services"]["so"], 0 if y < 2025 else 450000
                )
                self.assertEqual(out["payroll"][0]["slip"]["gross"], 40000000)
                self.assertEqual(out["payroll"][0]["serviceActs"], ["A"])

    def test_summed_unified_source_and_personal_schedule_consistency(self):
        from test_shift_boundaries import june

        p = june()
        del p["shifts"]
        self.row.update(
            period=p, actual=[shift(20260607, 1320, 1800, breaks=[[1430, 1450]])]
        )
        r = self.call()["rows"][0]
        self.assertEqual((r["special"], r["gross"]), (110, 3033333))
        self.row["rates"][0]["hour"] = 250000
        self.assertIn("V052", self.rules())
        self.row["schedule"] = "roster"
        self.assertIn("F087", self.rules())

    def test_tax_slip_carries_actual_minutes_of_all_contracts(self):
        self.tax()
        self.row["plan"] = deepcopy(self.row["actual"])
        self.data["rows"].append(
            dict(self.row, contract="T", actual=[shift(start=540, end=780)])
        )
        s = self.call()["payroll"][0]["slip"]
        self.assertEqual((s["worked_minutes"], s["scheduled_minutes"]), (720, 960))

    def test_advance_signed_half_tiyn_is_symmetric(self):
        self.row["actual"]=[shift()]
        for minutes,amount in [(479,-3334),(481,3334)]:
            self.row["advance"]=dict(minutes=minutes,hour=200010)
            self.assertEqual(self.call()["issues"][0]["amount"],amount)
