"""Integration via the public ZUP period CLI, amounts in tiyn."""

from shutil import copytree

from test_cash_annual import annual
from test_cash_profiles import forex, payment, rate
from test_treaty_cash import SAMPLE, split
from test_zup_v4 import Period, edit


def payroll(root, y, **options):
    annual(root, y, payroll=dict(basicMonths=[y * 100 + 6], **options))


class WageFixture(Period):
    def setUp(self):
        super().setUp()
        copytree(SAMPLE, self.root, dirs_exist_ok=True)
        for y in [2025, 2026]:
            split(self.root, y)


class Reassessment(WageFixture):
    def test_residence_does_not_change_insurance(self):
        payroll(self.root, 2026)
        r = self.check()
        self.assertIn("annualResidence", r, str(r)[:180])
        a = r["annualResidence"][0]
        self.assertIn("payroll", a)
        p = a["payroll"]
        self.assertEqual(p["original"]["ipn"], 5000000)
        self.assertEqual(
            (p["target"]["opv"], p["target"]["oosms"], p["target"]["so"]), (0, 0, 0)
        )
        self.assertEqual(p["target"]["basic_deduction"], 12975000)
        self.assertEqual(
            (a["targetIpn"], a["netWithheld"], a["refund"]), (3702500, 5000000, 1297500)
        )
        self.assertEqual(p["months"][0]["target"]["wageIpn"], 1702500)
        self.assertEqual(p["months"][0]["target"]["serviceIpn"], 2000000)

    def test_monthly_insurance_decision_for_wage_and_services(self):
        payroll(
            self.root,
            2026,
            coverage=[
                dict(
                    first=202606,
                    last=202606,
                    social="permanent",
                    document="permit",
                    confirmedOn=20260601,
                )
            ],
        )
        r = self.check()
        self.assertIn("annualResidence", r, str(r)[:160])
        a = r["annualResidence"][0]
        p = a["payroll"]
        t = p["target"]
        self.assertEqual(
            (t["opv"], t["vosms"], t["so"], t["serviceSo"]),
            (5000000, 1000000, 1350000, 900000),
        )
        self.assertEqual((t["oosms"], t["sn"], t["opvr"]), (900000, 1584000, 1050000))
        self.assertEqual((a["targetIpn"], a["refund"]), (3012500, 1987500))
        self.assertEqual(p["months"][0]["socialProof"], "permit")
        self.assertEqual(p["delta"]["employer"], 3084000)

    def test_salary_withholding_is_read_from_zup(self):
        payroll(self.root, 2026)
        f = self.root / "control.csv"
        f.write_text(
            f.read_text().replace(
                "EMP;2026-06;300000;0;0;30000;", "EMP;2026-06;300000;0;0;31000;"
            )
        )
        r = self.check()
        self.assertEqual(r["status"], "different")
        a = r["annualResidence"][0]
        self.assertEqual((a["netWithheld"], a["refund"]), (5100000, 1397500))
        self.assertEqual(a["payroll"]["original"]["wageIpn"], 3000000)

    def test_all_coverage_months_must_be_supported(self):
        proof = dict(
            first=202605,
            last=202606,
            social="permanent",
            document="permit",
            confirmedOn=20260601,
        )
        payroll(self.root, 2026, coverage=[proof])
        self.assertEqual(self.check()["error"], "annualCoverageMonths")
        edit(
            self.root,
            "scope",
            lambda s: s["unified"]["annualResidence"][0]["payroll"]["coverage"].append(
                proof
            ),
        )
        self.assertEqual(self.check()["error"], "annualCoverageOverlap")


def advance(root, y, day=None):
    d = day or y * 10000 + 605

    def scope(s):
        u = s["unified"]
        u.setdefault("advanceContracts", []).append(
            dict(
                person=f"N{y}",
                contract=f"H{y}",
                document=f"AG{y}",
                currency="USD",
                scale=100,
                approvedBy="M",
                tax="nonresident",
            )
        )
        u["fxRates"].append(
            rate(
                f"ADV{y}",
                d - 1 if d < 20260101 else d,
                "market" if d < 20260101 else "official",
                510,
            )
        )
        u["fxRates"] = [q for q in u["fxRates"] if q["id"] != f"C{y}"]

    edit(root, "scope", scope)

    def events(e):
        e.setdefault("fxAdvances", []).append(
            dict(
                id=f"AV{y}",
                operation=f"WIRE{y}",
                kind="advance",
                date=d,
                minute=620,
                person=f"N{y}",
                contract=f"H{y}",
                currency="USD",
                foreignNet=3200,
                amount=1632000,
                ipn=0,
                document="bank",
            )
        )
        payment(e, f"C{y}").update(advanceRef=f"AV{y}", offsetDocument=f"offset{y}")

    edit(root, "events", events)


class Advances(Period):
    def setUp(self):
        super().setUp()
        copytree(SAMPLE, self.root, dirs_exist_ok=True)
        for y in (2025, 2026):
            split(self.root, y)
            forex(self.root, y)

    def test_cross_year_advance_applied_only_once(self):
        advance(self.root, 2025)
        advance(self.root, 2026, 20251223)
        r = self.check()
        self.assertIn("fxAdvances", r, str(r)[:160])
        self.assertEqual(r["cashDifferences"], [])
        for a in r["fxAdvances"]:
            self.assertEqual(
                (a["issued"], a["applied"], a["remaining"]), (3200, 3200, 0)
            )
            self.assertEqual(a["deadline"], a["date"] + 20000)
            self.assertEqual((a["paid"], a["settled"]), (1632000, 1632000))
        self.assertEqual(r["totals"]["closing"], 0)
        j = next(m for m in r["treatyCashMonths"] if m["month"] == 202606)
        self.assertEqual((j["advanceApplied"], j["directPaid"]), (1632000, 4000000))

    def test_prepayment_tax_and_partial_return(self):
        advance(self.root, 2026)

        def change(e):
            first = e["fxAdvances"][0]
            first.update(foreignNet=4000, amount=2040000, ipn=510000)
            e["fxAdvances"].append(
                dict(
                    first,
                    id="BACK",
                    operation="back",
                    kind="return",
                    original="AV2026",
                    date=20260606,
                    foreignNet=800,
                    amount=416000,
                    ipn=0,
                )
            )

        edit(self.root, "events", change)
        edit(
            self.root,
            "scope",
            lambda s: s["unified"]["fxRates"].append(
                rate("BACK", 20260606, "official", 520)
            ),
        )
        r = self.check()
        a = r["fxAdvances"][0]
        self.assertEqual(
            (a["remaining"], a["unallocatedIpn"], a["fxDifference"]), (0, 102000, -8000)
        )
        self.assertEqual(a["events"][1]["prepaidIpn"], 408000)
        self.assertIn("advanceBalanceReview", [w["warning"] for w in r["warnings"]])

    def test_overallocation_and_wrong_owner(self):
        advance(self.root, 2026)
        edit(
            self.root,
            "events",
            lambda e: payment(e, "D2026").update(
                advanceRef="AV2026", offsetDocument="D"
            ),
        )
        self.assertEqual(self.check()["error"], "advanceCapacity")
        edit(self.root, "events", lambda e: e["fxAdvances"][0].update(person="P"))
        self.assertEqual(self.check()["error"], "advanceContract")

    def test_return_without_any_act_and_unspent_balance(self):
        advance(self.root, 2026)

        def change(e):
            del payment(e, "C2026")["advanceRef"]
            del payment(e, "C2026")["offsetDocument"]
            e["fxAdvances"].append(
                dict(
                    e["fxAdvances"][0],
                    kind="return",
                    id="K",
                    operation="K",
                    original="AV2026",
                    date=20260607,
                    foreignNet=1200,
                    amount=600000,
                )
            )

        edit(self.root, "events", change)
        edit(
            self.root,
            "scope",
            lambda s: s["unified"]["fxRates"].extend(
                [
                    rate("BACK", 20260607, "official", 500),
                    rate("C2026", 20260628, "official", 510),
                ]
            ),
        )
        r = self.check()
        a = r["fxAdvances"][0]
        self.assertEqual(
            (a["remaining"], a["deadline"], a["remainingBook"], a["fxDifference"]),
            (2000, 20270605, 1020000, 12000),
        )
        self.assertIn("advanceBalanceReview", [w["warning"] for w in r["warnings"]])

    def test_no_same_day_advance_or_missing_wire(self):
        advance(self.root, 2026, 20260612)
        self.assertEqual(self.check()["error"], "advanceOffset")
        edit(self.root, "events", lambda e: e.update(fxAdvances=[]))
        self.assertEqual(self.check()["error"], "unknownAdvance")


class FullYear(WageFixture):
    def test_two_full_years_one_social_limit_and_one_deduction(self):
        for y in (2025, 2026):
            annual(
                self.root,
                y,
                person="P",
                otherIpn=1670000,
                payroll=dict(basicMonths=[y * 100 + m for m in range(1, 13)]),
            )
        a, b = self.check()["annualResidence"]
        for x in (a, b):
            self.assertEqual(len(x["payroll"]["months"]), 12)
            self.assertEqual(x["payroll"]["delta"]["employeeSocial"], 0)
            self.assertEqual(x["payroll"]["target"]["oppv"], 500000)
        self.assertEqual((a["targetIpn"], b["targetIpn"]), (26744240, 17780000))
        self.assertEqual((a["delta"], b["delta"]), (-6605760, -15570000))

    def test_reclassification_to_nonresident_without_deductions_on_ordinary_acts(self):
        annual(
            self.root,
            2026,
            person="P",
            otherIpn=1670000,
            tax="nonresident",
            noCentreProof="D",
            stays=[],
            payroll=dict(
                basicMonths=[],
                coverage=[
                    dict(
                        first=202601,
                        last=202612,
                        social="permanent",
                        citizenship="UZ",
                        document="PERMIT",
                        confirmedOn=20260101,
                    )
                ],
            ),
        )
        r = self.check()
        self.assertIn("annualResidence", r, str(r)[:130])
        a = r["annualResidence"][0]
        self.assertEqual(a["payroll"]["target"]["serviceIpn"], 4000000)

    def test_initial_foreign_wage_months_also_replay(self):
        def border(profiles):
            for m in next(x for x in profiles if x["person"] == "P")["ledger"][
                "months"
            ]:
                if m["month"] == 202506:
                    m["residenceChange"] = dict(
                        previous="nonresident",
                        effective=20250601,
                        confirmedOn=20250601,
                        document="R",
                    )
                if m["month"] < 202506:
                    m["crossBorder"] = dict(
                        tax="nonresident",
                        citizenship="UZ",
                        social="permanent",
                        workCountry="KZ",
                        taxProof="initial",
                        socialProof="permit",
                    )

        edit(self.root, "profiles", border)
        annual(
            self.root, 2025, person="P", otherIpn=1670000, payroll=dict(basicMonths=[])
        )
        r = self.check()
        self.assertIn("annualResidence", r, str(r)[:120])
        p = r["annualResidence"][0]["payroll"]
        self.assertEqual(p["original"]["wageIpn"], 33480000)
        self.assertEqual(p["target"]["wageIpn"], 31680000)


def combined(root):
    from test_cash_profiles import international_example

    international_example(root)
    annual(
        root,
        2025,
        person="P",
        otherIpn=1670000,
        payroll=dict(basicMonths=[202500 + m for m in range(1, 13)]),
    )
    payroll(
        root,
        2026,
        coverage=[
            dict(
                first=202606,
                last=202606,
                social="permanent",
                document="permit",
                confirmedOn=20260601,
            )
        ],
    )
    advance(root, 2025)
    advance(root, 2026, 20251223)

    def quotes(s):
        service = next(x for x in s["unified"]["services"] if x["document"] == "F2026")
        service["foreignFee"]["recognitionRate"] = "REC2026"
        s["unified"]["fxRates"].extend(
            [
                rate("REC2026", 20260612, "official", 500),
                rate("BACK", 20250605, "market", 520),
                rate("AV3", 20260604, "official", 490),
            ]
        )

    edit(root, "scope", quotes)

    def wires(e):
        first, second = e["fxAdvances"]
        first.update(foreignNet=4000, amount=2040000)
        e["fxAdvances"].append(
            dict(
                first,
                id="BACK",
                operation="back",
                kind="return",
                original="AV2025",
                date=20250606,
                foreignNet=800,
                amount=416000,
            )
        )
        e["fxAdvances"].append(
            dict(
                second,
                id="AV3",
                operation="WIRE3",
                date=20260604,
                foreignNet=6400,
                amount=3136000,
                ipn=784000,
            )
        )
        payment(e, "D2026").update(advanceRef="AV3", offsetDocument="offset3")

    edit(root, "events", wires)


class Combined(Period):
    def test_csv_explains_reassessment_and_advance_wire(self):
        import subprocess
        import sys

        copytree(SAMPLE, self.root, dirs_exist_ok=True)
        combined(self.root)
        r = self.check()
        self.assertEqual(r.get("status"), "review", str(r)[:155])
        self.assertEqual(r["cashDifferences"] + r["differences"], [])
        self.assertEqual(r["annualResidence"][-1]["refund"], 2579500)
        self.assertEqual(r["fxAdvances"][0]["fxDifference"], -8000)
        self.assertEqual(r["totals"]["closing"], 0)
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
            cwd=SAMPLE.parents[1],
        )
        self.assertEqual(out.returncode, 1)
        for label in [
            "Перерасчёт зарплаты и социальных платежей",
            "Валютные авансы",
            "СО по ГПХ",
            "WIRE2025",
            "offset3",
            "31 360",
            "7 840",
        ]:
            self.assertIn(label, out.stdout)

    def test_one_wire_two_offsets_preserves_tax_and_currency(self):
        copytree(SAMPLE, self.root, dirs_exist_ok=True)
        split(self.root, 2026)
        forex(self.root, 2026)
        advance(self.root, 2026)

        def change(e):
            e["fxAdvances"][0].update(foreignNet=9600, amount=4896000, ipn=1224000)
            payment(e, "D2026").update(
                advanceRef="AV2026", offsetDocument="final", amount=3264000, ipn=816000
            )

        edit(self.root, "events", change)
        r = self.check()
        self.assertEqual(r.get("cashDifferences"), [], str(r)[:130])
        a = r["fxAdvances"][0]
        self.assertEqual([x["prepaidIpn"] for x in a["events"]], [408000, 816000])
        self.assertEqual(
            (a["applied"], a["remaining"], a["unallocatedIpn"]), (9600, 0, 0)
        )
        self.assertEqual(r["totals"]["closing"], 0)

    def test_open_advance_control_date_uses_issue_year(self):
        copytree(SAMPLE, self.root, dirs_exist_ok=True)
        for y in (2025, 2026):
            split(self.root, y)
            forex(self.root, y)
            advance(self.root, y)

        def open_wire(e):
            for a in e["fxAdvances"]:
                a.update(foreignNet=4000, amount=2040000)

        edit(self.root, "events", open_wire)
        edit(self.root, "scope", lambda s: s.update(asOf=20270605))
        r = self.check()
        self.assertIn("fxAdvances", r, str(r)[:110])
        self.assertEqual([x["deadline"] for x in r["fxAdvances"]], [20270605, 20270605])
        self.assertEqual(
            sum(w["warning"] == "advanceDeadlineReview" for w in r["warnings"]), 2
        )

    def test_prior_advance_cannot_be_rewritten(self):
        import tempfile
        from pathlib import Path

        copytree(SAMPLE, self.root, dirs_exist_ok=True)
        split(self.root, 2025)
        forex(self.root, 2025)
        advance(self.root, 2025)
        with tempfile.TemporaryDirectory() as before:
            pin = self.run_cli("--inventory")["sha256"]
            copytree(self.root, Path(before), dirs_exist_ok=True)
            for k in ["scope", "bank", "registers", "flows"]:
                edit(self.root, k, lambda s: s.update(snapshot="S2", revision=2))
            edit(
                self.root,
                "events",
                lambda e: e["fxAdvances"][0].update(document="another"),
            )
            self.assertEqual(
                self.check("--prior", before, "--prior-pin", pin)["error"],
                "advanceHistory",
            )

    def test_salary_only_without_service_payments(self):
        copytree(SAMPLE, self.root, dirs_exist_ok=True)

        def remove(data, key):
            data[key] = [x for x in data[key] if x.get("contract") != "H2026"]

        edit(self.root, "scope", lambda s: remove(s["unified"], "services"))
        edit(self.root, "flows", lambda f: remove(f, "services"))
        edit(self.root, "events", lambda e: remove(e, "payments"))
        for name in ("control", "components"):
            f = self.root / (name + ".csv")
            f.write_text(
                "".join(
                    x
                    for x in f.read_text().splitlines(keepends=True)
                    if ";H2026;" not in x
                )
            )
        annual(self.root, 2026, otherIpn=0, payroll=dict(basicMonths=[202606]))
        r = self.check()
        self.assertIn("annualResidence", r, str(r)[:160])
        a = r["annualResidence"][0]
        self.assertEqual(
            (a["targetIpn"], a["refund"], a["acts"]), (1702500, 1297500, [])
        )

    def test_ordinary_citizen_cannot_be_marked_as_eaeu_for_social_payments(self):
        copytree(SAMPLE, self.root, dirs_exist_ok=True)
        split(self.root, 2026)
        payroll(
            self.root,
            2026,
            coverage=[
                dict(
                    first=202606,
                    last=202606,
                    social="eaeu",
                    document="permit",
                    confirmedOn=20260601,
                )
            ],
        )
        self.assertIn("coverageReview", self.check()["error"])

    def test_partial_advance_without_any_registered_act(self):
        copytree(SAMPLE, self.root, dirs_exist_ok=True)

        def agreement(s):
            s["unified"]["advanceContracts"] = [
                dict(
                    person="P",
                    contract="FUTURE",
                    currency="EUR",
                    scale=100,
                    document="D",
                    approvedBy="M",
                    tax="resident",
                )
            ]
            s["unified"]["fxRates"] = [
                rate("EUR", 20261102, "official", 540, currency="EUR")
            ]

        edit(self.root, "scope", agreement)
        edit(
            self.root,
            "events",
            lambda e: e.update(
                fxAdvances=[
                    dict(
                        person="P",
                        contract="FUTURE",
                        kind="advance",
                        document="wire",
                        id="A",
                        operation="A",
                        date=20261102,
                        minute=820,
                        currency="EUR",
                        foreignNet=2000,
                        amount=1080000,
                        ipn=0,
                    )
                ]
            ),
        )
        r = self.check()
        self.assertEqual(r.get("status"), "review", str(r)[:160])
        a = r["fxAdvances"][0]
        self.assertEqual(
            (a["remaining"], a["deadline"], a["remainingBook"]), (2000, 0, 1080000)
        )
        self.assertEqual(r["totals"]["closing"], 0)
