"""Overdue nonresident advances in the public period import. Money in tiyn."""

from test_coverage_overdue import overdue, returns, example
from test_cash_profiles import rate
from test_wage_advances import WageFixture
from test_zup_v4 import Period, edit


def decisions(root):
    def add(s):
        u = s["unified"]
        u["fxRates"].extend(
            [
                rate("M25", 20250605, "market", 510),
                rate("O26", 20260606, "official", 530),
            ]
        )
        u["advanceTax"] = [
            dict(
                advance=key,
                document="decision-" + key,
                approvedBy="M",
                confirmedOn=day,
                timing="expiry",
                valuation="recognition",
                rate=code,
                treatment="standard20",
                withheld=0,
            )
            for key, day, code in [("2023", 20250606, "M25"), ("2024", 20260606, "O26")]
        ]

    edit(root, "scope", add)


class AdvanceTax(WageFixture):
    def setUp(self):
        super().setUp()
        overdue(self.root)
        decisions(self.root)

    def test_recognition_rate_is_distinct_from_issue_book_value(self):
        r = self.check()
        self.assertIn("advanceTax", r, str(r)[:120])
        self.assertEqual(
            [
                (
                    x["date"],
                    x["quote"]["date"],
                    x["book"],
                    x["income"],
                    x["ipn"],
                    x["withheld"],
                )
                for x in r["advanceTax"]
            ],
            [
                (20250606, 20250605, 5000000, 5100000, 1020000, 0),
                (20260606, 20260606, 5000000, 5300000, 1060000, 0),
            ],
        )
        self.assertEqual(r["status"], "review")

    def test_quarter_rollover_and_first_workday_are_derived(self):
        edit(self.root, "events", lambda e: e["fxAdvances"][0].update(date=20230630))

        def change(s):
            u = s["unified"]
            u["fxRates"][0]["date"] = 20230629
            u["fxRates"] += [
                rate("JUL", 20250630, "market", 520),
                rate("MON", 20260608, "official", 540),
            ]
            a, b = u["advanceTax"]
            a.update(timing="followingDay", rate="JUL", confirmedOn=20250701)
            b.update(timing="workingExpiry", rate="MON", confirmedOn=20260608)

        edit(self.root, "scope", change)
        r = self.check()
        self.assertIn("advanceTax", r, str(r)[:130])
        self.assertEqual(
            [(x["date"], x["income"]) for x in r["advanceTax"]],
            [(20250701, 5200000), (20260608, 5400000)],
        )

    def test_approved_late_return_reverses_tax_at_original_quote(self):
        returns(self.root)

        def change(s):
            u = s["unified"]
            u["fxRates"] = [q for q in u["fxRates"] if q["id"] != "on"]
            u["advanceTax"][1].update(withheld=636000, withholdingProof="budget")
            u["advanceCorrections"] = [
                dict(
                    advance="2024",
                    event="late",
                    action="correctOriginal",
                    document="rev1",
                    approvedBy="M",
                    confirmedOn=20260608,
                )
            ]

        edit(self.root, "scope", change)
        edit(
            self.root,
            "events",
            lambda e: next(x for x in e["fxAdvances"] if x["id"] == "on").update(
                amount=2120000
            ),
        )
        r = self.check()
        self.assertIn("advanceTax", r, str(r)[:130])
        x = r["advanceTax"][1]
        self.assertEqual((x["income"], x["ipn"]), (3180000, 636000))
        self.assertEqual(
            (x["correctedIncome"], x["correctedIpn"], x["overWithheld"]), (0, 0, 636000)
        )
        self.assertEqual(x["changes"][0]["ipnDelta"], -636000)
        self.assertEqual(x["changes"][0]["incomeDelta"], -3180000)

    def test_documented_issue_rate_and_missing_tax_proof(self):
        def change(s):
            s["unified"]["advanceTax"][0].update(valuation="issue", rate="2023")

        edit(self.root, "scope", change)
        a = self.check()["advanceTax"][0]
        self.assertEqual(
            (a["quote"]["date"], a["income"], a["ipn"]), (20230605, 5000000, 1000000)
        )
        for overrides, code in [
            (dict(rate="O26"), "advanceTaxRate"),
            (dict(treatment="treaty"), "advanceTaxDecision"),
            (dict(confirmedOn=20250605), "advanceTaxDecision"),
            (dict(withheld=1), "advanceTaxWithheld"),
            (dict(withheld=1000001, withholdingProof="B"), "advanceTaxWithheld"),
            (dict(date=20250607), "advanceTaxDecision"),
            (dict(advance="2024"), "advanceTaxDecision"),
        ]:

            def invalidate(s):
                u = s["unified"]
                u["advanceTax"][0] = dict(
                    advance="2023",
                    document="D",
                    approvedBy="M",
                    confirmedOn=20250606,
                    timing="expiry",
                    valuation="issue",
                    rate="2023",
                    treatment="standard20",
                    withheld=0,
                )
                u["advanceTax"][0].update(overrides)

            edit(self.root, "scope", invalidate)
            self.assertEqual(self.check().get("error"), code, overrides)


def late_act(root):
    from test_cash_profiles import forex
    from test_wage_advances import advance

    forex(root, 2026)
    advance(root, 2026, 20240611)

    def add(s):
        u = s["unified"]
        u["advanceContracts"][-1].update(
            expiryBasis="ordinary", expiryEvidence="eligibility"
        )
        u["advanceTax"] = [
            dict(
                advance="AV2026",
                document="D",
                approvedBy="M",
                confirmedOn=20260611,
                timing="expiry",
                valuation="issue",
                rate="ADV2026",
                treatment="standard20",
                withheld=326400,
                withholdingProof="W",
            )
        ]
        u["advanceCorrections"] = [
            dict(
                advance="AV2026",
                event="C2026",
                action="correctOriginal",
                document="REV",
                approvedBy="M",
                confirmedOn=20260701,
            )
        ]

    edit(root, "scope", add)


class Offset(WageFixture):
    def test_late_act_tax_is_linked_not_added_twice(self):
        late_act(self.root)
        r = self.check()
        self.assertIn("advanceTax", r, str(r)[:150])
        x = r["advanceTax"][0]
        c = x["changes"][0]
        self.assertEqual(
            (c["act"], c["actIpn"], c["ipnDelta"], c["netIpnImpact"]),
            ("F2026", 408000, -326400, 81600),
        )
        self.assertEqual((x["correctedIpn"], x["overWithheld"]), (0, 326400))
        self.assertEqual(r["cashDifferences"], [])


def split_returns(root):
    def change(s):
        u = s["unified"]
        u["fxRates"] += [
            rate("return1", 20260701, "official", 550),
            rate("return2", 20260902, "official", 560),
        ]
        u["advanceTax"][1].update(withheld=1060000, withholdingProof="W")
        u["advanceCorrections"] = [
            dict(
                advance="2024",
                event=name,
                action="correctOriginal",
                document=name,
                approvedBy="M",
                confirmedOn=day,
            )
            for name, day in (("R1", 20260701), ("R2", 20260902))
        ]

    def events(e):
        a = next(x for x in e["fxAdvances"] if x["id"] == "2024")
        for name, units, day, k in [
            ("R2", 2000, 20260902, 560),
            ("R1", 4000, 20260701, 550),
        ]:
            e["fxAdvances"].append(
                dict(
                    a,
                    kind="return",
                    id=name,
                    operation=name,
                    original="2024",
                    date=day,
                    foreignNet=units,
                    amount=units * k,
                )
            )

    edit(root, "scope", change)
    edit(root, "events", events)


class Reprice(WageFixture):
    def setUp(self):
        super().setUp()
        overdue(self.root)
        decisions(self.root)
        split_returns(self.root)

    def test_late_returns_in_another_quarter(self):
        a = self.check()["advanceTax"][1]
        self.assertEqual([x["event"] for x in a["changes"]], ["R1", "R2"])
        self.assertEqual([x["ipnDelta"] for x in a["changes"]], [-424000, -212000])
        self.assertEqual(
            (a["correctedIncome"], a["correctedIpn"], a["overWithheld"]),
            (2120000, 424000, 636000),
        )

    def test_unknown_or_repeated_approval_is_blocked(self):
        for patch, err in [
            (dict(advance="2023"), "advanceCorrectionScope"),
            (dict(event="R2"), "advanceCorrection"),
            (dict(event="missing"), "advanceCorrectionScope"),
            (dict(confirmedOn=20260630), "advanceCorrectionScope"),
        ]:

            def change(s):
                c = s["unified"]["advanceCorrections"][0]
                c.update(advance="2024", event="R1", confirmedOn=20260701)
                c.update(patch)

            edit(self.root, "scope", change)
            self.assertEqual(self.check().get("error"), err, patch)

    def test_no_automatic_tax_refund_or_second_charge(self):
        edit(self.root, "scope", lambda s: s["unified"].pop("advanceCorrections"))
        a = self.check()["advanceTax"][1]
        self.assertTrue(a["pending"])
        self.assertEqual(
            (a["ipn"], a["correctedIpn"], a["overWithheld"]), (1060000, 1060000, 0)
        )

    def test_forms_show_annual_editions_and_original_quarter_correction(self):
        r = self.check()
        self.assertIn("advance200", r, str(r)[:145])
        f = r["advance200"]
        self.assertEqual(
            [(a["quarter"], a["edition"]) for a in f["forms"]],
            [("2025-Q2", "39"), ("2026-Q2", "695")],
        )
        a, b = f["forms"]
        self.assertEqual(a["lines"]["200.00.001"], [0, 0, 10200, 10200])
        self.assertEqual(
            a["persons"][0]["columns"], dict(P=51000, Z=10200, AB=51000, AC=10200)
        )
        self.assertEqual(
            b["persons"][0]["columns"], dict(O=21200, V=4240, X=21200, Y=4240)
        )
        self.assertEqual(b["lines"]["200.01.001.E"], 21200)
        for code in ("200.01.001", "200.01.007", "200.01.008"):
            self.assertEqual(b["lines"][code], [0, 0, 21200, 21200])
        self.assertEqual(f["initial"][1]["lines"]["200.01.003"], [0, 0, 10600, 10600])
        self.assertEqual(
            f["additional"][1]["lines"]["200.00.001"], [0, 0, -6360, -6360]
        )
        self.assertEqual(f["additional"][1]["persons"][0]["columns"]["O"], -31800)
        self.assertFalse(f["filingVerified"])

    def test_fractional_repricing_rounds_residual_once(self):
        def quote(s):
            next(x for x in s["unified"]["fxRates"] if x["id"] == "O26").update(
                numerator=50049, denominator=100
            )
            s["unified"]["advanceTax"][1].update(withheld=1000980)

        def adjust(e):
            for x in e["fxAdvances"]:
                if x["kind"] == "return":
                    x.update(foreignNet=1, amount=550 if x["id"] == "R1" else 560)

        edit(self.root, "scope", quote)
        edit(self.root, "events", adjust)
        a = self.check()["advanceTax"][1]
        self.assertEqual(
            (a["income"], a["correctedIncome"], a["correctedIpn"]),
            (5004900, 5003899, 1000780),
        )
        self.assertEqual([e["incomeDelta"] for e in a["changes"]], [-500, -501])

    def test_retain_and_correct_are_independent(self):
        edit(
            self.root,
            "scope",
            lambda s: s["unified"]["advanceCorrections"][0].update(action="retain"),
        )
        x = self.check()["advanceTax"][1]
        self.assertEqual((x["correctedIncome"], x["correctedIpn"]), (4240000, 848000))
        self.assertFalse(x["pending"])

    def export(self, *args):
        import subprocess
        import sys

        return subprocess.run(
            [
                sys.executable,
                "app/zup_period.py",
                str(self.root),
                "--pin",
                self.run_cli("--inventory")["sha256"],
                *args,
            ],
            capture_output=True,
            text=True,
        )

    def test_export_and_reconcile_original_and_additional(self):
        from hashlib import sha256

        out = self.export("--advance-200", "history")
        self.assertEqual(out.returncode, 1, out.stderr[:140])
        self.assertIn("KZ;2026-Q2;695;0;200.00.001;;;IV;10600", out.stdout)
        self.assertIn("KZ;2026-Q2;695;1;200.02;P;2;Y;-6360", out.stdout)
        f = self.root.parent / (self.root.name + "-control.csv")
        self.addCleanup(f.unlink, missing_ok=True)
        f.write_text(out.stdout)

        def compare():
            return self.check(
                "--advance-control", str(f), sha256(f.read_bytes()).hexdigest()
            )

        r = compare()
        self.assertEqual(r["advance200"]["differences"], [])
        self.assertTrue(r["advance200"]["controlPinned"])
        f.write_text(out.stdout.replace(";Y;-6360", ";Y;-6359"))
        r = compare()
        self.assertEqual(r["status"], "different")
        self.assertEqual(r["advance200"]["additionalDraft"][0]["delta"], -1)
        self.assertEqual(
            self.check("--advance-control", str(f), "0" * 64)["error"],
            "changedFnoControl",
        )

    def test_pending_corrections_block_export(self):
        edit(self.root, "scope", lambda s: s["unified"].pop("advanceCorrections"))
        self.assertIn(
            "advanceDecisionRequired", self.export("--advance-200", "history").stdout
        )


class Cutoff(WageFixture):
    def test_return_before_approved_working_expiry_extinguishes_income(self):
        overdue(self.root)
        decisions(self.root)

        def change(s):
            u = s["unified"]
            u["fxRates"].extend(
                [
                    rate("SUN", 20260607, "official", 530),
                    rate("MON", 20260608, "official", 540),
                ]
            )
            u["advanceTax"][1].update(
                timing="workingExpiry", confirmedOn=20260608, rate="MON"
            )

        def wire(e):
            e["fxAdvances"].append(
                dict(
                    e["fxAdvances"][1],
                    id="B",
                    operation="B",
                    original="2024",
                    kind="return",
                    date=20260607,
                    amount=5300000,
                )
            )

        edit(self.root, "scope", change)
        edit(self.root, "events", wire)
        r = self.check()
        self.assertIn("advanceTax", r, str(r)[:170])
        self.assertEqual([a["advance"] for a in r["advanceTax"]], ["2023"])
        self.assertEqual(r["fxAdvances"][1]["settledBy"], 20260608)

    def test_december_to_january_changes_rate_and_edition(self):
        overdue(self.root)
        decisions(self.root)
        edit(self.root, "events", lambda e: e["fxAdvances"][0].update(date=20231231))

        def change(s):
            u = s["unified"]
            u["fxRates"][0]["date"] = 20231229
            u["fxRates"].append(rate("JAN", 20260101, "official", 550))
            u["advanceTax"][0].update(
                timing="followingDay", confirmedOn=20260101, rate="JAN"
            )

        edit(self.root, "scope", change)
        r = self.check()
        self.assertIn("advance200", r, str(r)[:145])
        f = r["advance200"]["forms"][0]
        self.assertEqual(
            (f["quarter"], f["edition"], f["lines"]["200.00.001"]),
            ("2026-Q1", "695", [11000, 0, 0, 11000]),
        )


def advance_example(root):
    example(root)

    def change(s):
        u = s["unified"]
        next(q for q in u["fxRates"] if q["id"] == "late").update(date=20260701)
        u["advanceTax"] = [
            dict(
                advance=ref,
                document="NR-" + ref,
                approvedBy="M",
                confirmedOn=day,
                timing="expiry",
                valuation="recognition",
                rate=code,
                treatment="standard20",
                withheld=tax,
                withholdingProof="T-" + ref,
            )
            for ref, day, code, tax in [
                ("2023", 20250606, "BACK", 1040000),
                ("2024", 20260606, "on", 624000),
            ]
        ]
        u["advanceCorrections"] = [
            dict(
                advance="2024",
                event="late",
                action="correctOriginal",
                document="REV-26",
                approvedBy="M",
                confirmedOn=20260702,
            )
        ]

    edit(root, "scope", change)
    edit(
        root,
        "events",
        lambda e: next(x for x in e["fxAdvances"] if x["id"] == "late").update(
            date=20260701
        ),
    )


class LocalReport(Period):
    def test_csv_has_tax_and_reassessment_with_original_basis(self):
        import subprocess
        import sys
        from test_treaty_cash import SAMPLE, copytree

        copytree(SAMPLE, self.root, dirs_exist_ok=True)
        advance_example(self.root)
        r = self.check("--require-bank", "--require-registers")
        self.assertEqual(r.get("status"), "review", str(r)[:130])
        self.assertEqual(r["differences"] + r["cashDifferences"], [])
        f = r["advance200"]
        self.assertEqual(
            f["additional"][1]["lines"]["200.00.001"], [0, 0, -6240, -6240]
        )
        self.assertEqual(f["forms"][0]["persons"][0]["columns"]["Z"], 10400)
        out = subprocess.run(
            [
                sys.executable,
                "app/zup_period.py",
                str(self.root),
                "--pin",
                r["sha256"],
                "--csv",
            ],
            text=True,
            capture_output=True,
        )
        self.assertEqual(out.returncode, 1, out.stderr[:120])
        for label in [
            "Налоговая оценка аванса",
            "Изменение ИПН",
            "REV-26",
            "−6 240",
            "31 200",
        ]:
            self.assertTrue(label in out.stdout, label)


class Evidence(WageFixture):
    def test_tax_decisions_and_corrections_are_part_of_the_snapshot(self):
        import tempfile
        from pathlib import Path
        from shutil import copytree

        overdue(self.root)
        decisions(self.root)
        split_returns(self.root)
        with tempfile.TemporaryDirectory() as before:
            pin = self.run_cli("--inventory")["sha256"]
            copytree(self.root, Path(before), dirs_exist_ok=True)
            for k in ["scope", "bank", "registers", "flows"]:
                edit(self.root, k, lambda s: s.update(snapshot="S2", revision=2))
            args = ("--prior", before, "--prior-pin", pin)
            self.assertEqual(self.check(*args).get("changes"), [])
            for kind in ("advanceTax", "advanceCorrections"):
                edit(
                    self.root,
                    "scope",
                    lambda s: s["unified"][kind][0].update(document="ALTERED"),
                )
                self.assertEqual(self.check(*args).get("error"), "changedCashEvidence")
                edit(
                    self.root,
                    "scope",
                    lambda s: s["unified"][kind][0].update(
                        document="decision-2023" if kind == "advanceTax" else "R1"
                    ),
                )

    def test_same_month_lots_and_rounding_after_grouping(self):
        overdue(self.root)
        decisions(self.root)

        def small(e):
            a = e["fxAdvances"][0]
            a.update(foreignNet=3, amount=1500)
            e["fxAdvances"].append(dict(a, id="second", operation="second"))

        def more(s):
            u = s["unified"]
            u["advanceTax"].append(
                dict(u["advanceTax"][0], advance="second", document="D2")
            )

        edit(self.root, "events", small)
        edit(self.root, "scope", more)
        f = self.check()["advance200"]["forms"][0]
        self.assertEqual(len(f["persons"]), 1)
        self.assertEqual(f["persons"][0]["columns"]["P"], 31)
        self.assertEqual(f["lines"]["200.01.001"], [0, 0, 31, 31])

    def test_resident_conflict_and_unknown_advance_are_rejected(self):
        overdue(self.root)
        decisions(self.root)
        from test_cash_annual import annual

        edit(
            self.root,
            "scope",
            lambda s: s["unified"]["advanceTax"][0].update(advance="nonexistent"),
        )
        self.assertEqual(self.check().get("error"), "advanceTaxScope")
        edit(
            self.root,
            "scope",
            lambda s: s["unified"]["advanceTax"][0].update(advance="2023"),
        )
        annual(
            self.root, 2025, person="P", otherIpn=1670000, payroll=dict(basicMonths=[])
        )
        self.assertEqual(self.check().get("error"), "advanceTaxScope")
