"""Historical FX wires and dated payroll insurance via the pinned CLI."""

from test_wage_advances import WageFixture, payroll
from test_zup_v4 import Period, edit
from test_cash_profiles import rate


def overdue(root):
    def agreement(s):
        u = s["unified"]
        u.setdefault("advanceContracts", []).append(
            dict(
                person="P",
                contract="FUTURE",
                currency="USD",
                scale=100,
                document="D",
                approvedBy="M",
                tax="nonresident",
                expiryBasis="ordinary",
                expiryEvidence="foreign registration, standard term",
            )
        )
        u.setdefault("fxRates", []).extend(
            rate(str(y), y * 10000 + 605, "market", 500) for y in (2023, 2024)
        )

    def wires(e):
        for y in (2023, 2024):
            e.setdefault("fxAdvances", []).append(
                dict(
                    person="P",
                    contract="FUTURE",
                    kind="advance",
                    document="wire",
                    id=str(y),
                    operation=str(y),
                    date=y * 10000 + 606,
                    minute=820,
                    currency="USD",
                    foreignNet=10000,
                    amount=5000000,
                    ipn=0,
                )
            )

    edit(root, "scope", agreement)
    edit(root, "events", wires)


class Expiry(WageFixture):
    def test_two_issue_cohorts(self):
        overdue(self.root)
        r = self.check()
        self.assertIn("advanceIncome", r, str(r)[:160])
        self.assertEqual(
            [(x["advance"], x["date"], x["income"]) for x in r["advanceIncome"]],
            [("2023", 20250606, 5000000), ("2024", 20260606, 5000000)],
        )
        self.assertEqual(r["status"], "review")


def slices(year=2026, start=12, wage=10000000, rest=20000000):
    base = year * 10000 + 600
    return [
        dict(
            first=base + 1,
            last=base + start - 1,
            social="temporary",
            wage=wage,
            document="entry",
            confirmedOn=base + 1,
        ),
        dict(
            first=base + start,
            last=base + 30,
            social="permanent",
            wage=rest,
            document="permit",
            confirmedOn=base + start,
        ),
    ]


class Insurance(WageFixture):
    def test_change_on_act_date(self):
        payroll(self.root, 2026, coverageSlices=slices())
        r = self.check()
        self.assertIn("annualResidence", r, str(r)[:180])
        p = r["annualResidence"][0]["payroll"]
        t = p["target"]
        self.assertEqual(
            (t["opv"], t["vosms"], t["so"], t["serviceSo"]),
            (4000000, 800000, 900000, 900000),
        )
        self.assertEqual((t["oosms"], t["opvr"], t["ipn"]), (600000, 700000, 3132500))
        self.assertEqual(
            [x["services"] for x in p["months"][0]["coverageSlices"]], [0, 20000000]
        )

    def test_after_last_act_and_reverse_change(self):
        payroll(self.root, 2026, coverageSlices=slices(start=13))
        t = self.check()["annualResidence"][0]["payroll"]["target"]
        self.assertEqual(
            (t["opv"], t["so"], t["serviceSo"], t["ipn"]), (2000000, 900000, 0, 3462500)
        )

        def swap(s):
            a, b = s["unified"]["annualResidence"][0]["payroll"]["coverageSlices"]
            a["social"], b["social"] = b["social"], a["social"]

        edit(self.root, "scope", swap)
        t = self.check()["annualResidence"][0]["payroll"]["target"]
        self.assertEqual((t["opv"], t["so"], t["serviceSo"]), (3000000, 450000, 900000))

    def test_contract_only_in_2025(self):
        payroll(self.root, 2025, coverageSlices=slices(2025, wage=0, rest=0))
        t = self.check()["annualResidence"][0]["payroll"]["target"]
        self.assertEqual((t["opv"], t["so"], t["serviceSo"]), (2000000, 0, 900000))

    def test_dated_hazard_and_one_minimum(self):
        from test_cash_annual import annual

        xs = slices(2025, wage=24000000, rest=6000000)
        xs[0].update(citizenship="UZ", hazardous=8000000)
        xs[1].update(hazardous=2000000)
        annual(
            self.root,
            2025,
            person="P",
            otherIpn=1670000,
            payroll=dict(basicMonths=[], coverageSlices=xs),
        )
        p = self.check()["annualResidence"][0]["payroll"]
        self.assertEqual(len(p["months"]), 12)
        m = p["months"][5]["target"]
        self.assertEqual((m["oppv"], m["so"], m["opvr"]), (100000, 425000, 212500))

    def test_missing_overlap_or_arbitrary_base(self):
        payroll(self.root, 2026, coverageSlices=slices())
        for field, value, expected in [
            ("first", 20260611, "annualSliceDates"),
            ("first", 20260613, "annualSliceDates"),
            ("last", 20260629, "annualSliceDates"),
            ("wage", 19999999, "annualSliceAmounts"),
            ("social", "eaeu", "coverageReview"),
            ("confirmedOn", 20270101, "annualSliceDates"),
        ]:
            xs = slices()
            xs[1][field] = value
            edit(
                self.root,
                "scope",
                lambda s: s["unified"]["annualResidence"][0]["payroll"].update(
                    coverageSlices=xs
                ),
            )
            self.assertEqual(self.check().get("error"), expected, field)


def returns(root):
    def scope(s):
        s["unified"]["fxRates"].extend(
            [
                rate("on", 20260606, "official", 520),
                rate("late", 20260607, "official", 540),
            ]
        )

    def events(e):
        wire = next(x for x in e["fxAdvances"] if x["id"] == "2024")
        for code, date, units, value in [
            ("late", 20260607, 6000, 3240000),
            ("on", 20260606, 4000, 2080000),
        ]:
            e["fxAdvances"].append(
                dict(
                    wire,
                    id=code,
                    operation=code,
                    kind="return",
                    original="2024",
                    date=date,
                    foreignNet=units,
                    amount=value,
                )
            )

    edit(root, "scope", scope)
    edit(root, "events", events)


class Reconciliation(WageFixture):
    def test_balance_on_expiry_is_preserved_after_full_return(self):
        overdue(self.root)
        returns(self.root)
        r = self.check()
        a = r["advanceIncome"][1]
        self.assertEqual(
            (a["income"], a["foreignNet"], a["subsequent"]), (3000000, 6000, ["late"])
        )
        self.assertEqual(
            (r["fxAdvances"][1]["remaining"], r["fxAdvances"][1]["fxDifference"]),
            (0, -320000),
        )
        self.assertIn("advanceAfterIncomeReview", [x["warning"] for x in r["warnings"]])
        self.assertEqual(a["returnedAfter"], 3000000)
        self.assertEqual(a["offsetAfter"], 0)

    def test_leap_anniversary_and_special_cases(self):
        overdue(self.root)

        def change(s):
            s["unified"]["fxRates"][1]["date"] = 20240228

        edit(self.root, "scope", change)
        edit(self.root, "events", lambda e: e["fxAdvances"][1].update(date=20240229))
        self.assertEqual(self.check()["advanceIncome"][1]["date"], 20260228)
        edit(self.root, "events", lambda e: e["fxAdvances"][0].update(ipn=1))
        r = self.check()
        self.assertEqual([x["advance"] for x in r["advanceIncome"]], ["2024"])
        self.assertIn("advanceDeadlineReview", [x["warning"] for x in r["warnings"]])
        edit(
            self.root,
            "scope",
            lambda s: s["unified"]["advanceContracts"][0].pop("expiryBasis"),
        )
        self.assertNotIn("advanceIncome", self.check())

    def test_act_on_deadline_with_offset_booked_later(self):
        from test_cash_profiles import forex
        from test_wage_advances import advance

        forex(self.root, 2026)
        advance(self.root, 2026, 20240612)

        def approved(s):
            s["unified"]["advanceContracts"][0].update(
                expiryBasis="ordinary", expiryEvidence="approval"
            )

        edit(self.root, "scope", approved)
        r = self.check()
        self.assertIn("fxAdvances", r, str(r)[:130])
        self.assertNotIn("advanceIncome", r)
        edit(self.root, "events", lambda e: e["fxAdvances"][0].update(date=20240611))
        edit(
            self.root,
            "scope",
            lambda s: next(
                q for q in s["unified"]["fxRates"] if q["id"] == "ADV2026"
            ).update(date=20240610),
        )
        r = self.check()
        a = r["advanceIncome"][0]
        self.assertEqual(
            (a["income"], a["offsetAfter"], a["openBook"]), (1632000, 1632000, 0)
        )
        self.assertEqual(r["cashDifferences"], [])

    def test_annual_resident_decision_prevents_automatic_nr_income(self):
        overdue(self.root)
        from test_cash_annual import annual

        annual(
            self.root, 2025, person="P", otherIpn=1670000, payroll=dict(basicMonths=[])
        )
        r = self.check()
        self.assertEqual([a["advance"] for a in r["advanceIncome"]], ["2024"])
        self.assertEqual(r["fxAdvances"][0]["expiryReview"], "resident")

    def test_one_minor_unit_and_no_duplicate_after_early_return(self):
        overdue(self.root)

        def change(e):
            for a in list(e["fxAdvances"]):
                n = 9999 if a["id"] == "2023" else 10000
                e["fxAdvances"].append(
                    dict(
                        a,
                        id="R" + a["id"],
                        operation="R" + a["id"],
                        original=a["id"],
                        kind="return",
                        date=20240606,
                        minute=821,
                        foreignNet=n,
                        amount=n * 500,
                    )
                )

        edit(self.root, "events", change)
        r = self.check()
        self.assertEqual(
            [(a["advance"], a["foreignNet"], a["income"]) for a in r["advanceIncome"]],
            [("2023", 1, 500)],
        )

    def test_opening_week_2023_needs_last_2022_quote(self):
        overdue(self.root)
        edit(self.root, "events", lambda e: e["fxAdvances"][0].update(date=20230101))
        edit(
            self.root,
            "scope",
            lambda s: s["unified"]["fxRates"][0].update(date=20221230),
        )
        r = self.check()
        self.assertIn("advanceIncome", r, str(r)[:180])
        self.assertEqual(r["advanceIncome"][0]["date"], 20250101)


def example(root):
    from test_wage_advances import combined

    combined(root)
    overdue(root)
    returns(root)

    def update(s):
        u = s["unified"]
        u["advanceContracts"][-1].update(person="N2025")
        p = u["annualResidence"][-1]["payroll"]
        del p["coverage"]
        p["coverageSlices"] = slices()

    edit(root, "scope", update)

    def wire(e):
        for x in e["fxAdvances"]:
            if x["contract"] == "FUTURE":
                x["person"] = "N2025"

    edit(root, "events", wire)


class Report(Period):
    def test_local_report(self):
        import subprocess
        import sys
        from shutil import copytree
        from test_treaty_cash import SAMPLE

        copytree(SAMPLE, self.root, dirs_exist_ok=True)
        example(self.root)
        r = self.check("--require-registers", "--require-bank")
        self.assertEqual(r.get("status"), "review", str(r)[:160])
        self.assertEqual(r["cashDifferences"] + r["differences"], [])
        self.assertEqual([a["income"] for a in r["advanceIncome"]], [5000000, 3000000])
        out = subprocess.run(
            [
                sys.executable,
                "app/zup_period.py",
                str(self.root),
                "--pin",
                r["sha256"],
                "--csv",
            ],
            capture_output=True,
            text=True,
        )
        self.assertEqual(out.returncode, 1)
        for term in (
            "Интервалы страхования",
            "Признание дохода по авансу",
            "20260612",
            "30 000",
            "permit",
        ):
            self.assertTrue(term in out.stdout, term)


class Limits(WageFixture):
    def test_social_limit_is_shared_by_insured_amounts(self):
        f = self.root / "schedule.csv"
        f.write_text(
            f.read_text().replace("EMP;2026-06;300000;", "EMP;2026-06;600000;")
        )
        payroll(self.root, 2026, coverageSlices=slices(rest=50000000))
        r = self.check()
        self.assertIn("annualResidence", r, str(r)[:145])
        t = r["annualResidence"][0]["payroll"]["target"]
        self.assertEqual((t["so"], t["serviceSo"]), (2250000, 725000))

    def test_only_acts_in_covered_slice_contribute(self):
        payroll(self.root, 2026, coverageSlices=slices())

        def sign(f):
            next(x["act"] for x in f["services"] if x["act"]["document"] == "E2026")[
                "signedOn"
            ] = 20260611

        edit(self.root, "flows", sign)
        r = self.check()
        self.assertIn("annualResidence", r, str(r)[:180])
        m = r["annualResidence"][0]["payroll"]["months"][0]
        self.assertEqual(
            [s["services"] for s in m["coverageSlices"]], [10000000, 10000000]
        )
        self.assertEqual(
            (m["target"]["opv"], m["target"]["serviceSo"]), (3000000, 450000)
        )

    def test_two_covered_intervals_one_floor_and_one_cap(self):
        parts = slices(wage=3000000, rest=4000000)
        parts[0].update(social="permanent", last=20260606)
        parts.insert(
            1,
            dict(
                first=20260607,
                last=20260611,
                wage=23000000,
                document="leave",
                confirmedOn=20260607,
                social="temporary",
            ),
        )
        payroll(self.root, 2026, coverageSlices=parts)
        r = self.check()
        self.assertIn("annualResidence", r, str(r)[:180])
        t = r["annualResidence"][0]["payroll"]["target"]
        self.assertEqual((t["opvr"], t["so"], t["opv"]), (297500, 425000, 2700000))

    def test_overlap_with_monthly_policy(self):
        payroll(
            self.root,
            2026,
            coverageSlices=slices(),
            coverage=[
                dict(
                    first=202606,
                    last=202606,
                    social="permanent",
                    confirmedOn=20260601,
                    document="D",
                )
            ],
        )
        self.assertEqual(self.check()["error"], "annualCoverageOverlap")

    def test_health_cap_for_wage_and_services(self):
        f = self.root / "schedule.csv"
        f.write_text(
            f.read_text().replace("EMP;2026-06;300000;", "EMP;2026-06;1700000;")
        )
        payroll(self.root, 2026, coverageSlices=slices(rest=160000000))
        t = self.check()["annualResidence"][0]["payroll"]["target"]
        self.assertEqual(
            (t["vosms"], t["oosms"], t["serviceSo"]), (3400000, 4800000, 0)
        )
