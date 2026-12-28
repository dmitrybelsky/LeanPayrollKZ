"""Public period replay. All input and JSON output amounts in tiyn."""

from shutil import copytree

from test_cash_profiles import forex, payment, periods, rate, service
from test_treaty_cash import SAMPLE, act, split
from test_zup_v4 import Period, edit


def recognition(root, y):
    def add(s):
        service(s, f"F{y}")["foreignFee"]["recognitionRate"] = f"REC{y}"
        s["unified"]["fxRates"].append(
            rate(f"REC{y}", y * 10000 + 612, "market" if y == 2025 else "official", 480)
        )

    edit(root, "scope", add)


class Annual(Period):
    def test_recognition_on_distinct_accrual_date_requires_evidence(self):
        recognition(self.root, 2026)
        annual(self.root, 2026)

        def change(s):
            next(q for q in s["unified"]["fxRates"] if q["id"] == "REC2026").update(
                date=20260615
            )
            service(s, "F2026")["foreignFee"].update(recognitionOn=20260615)

        edit(self.root, "scope", change)
        self.assertIn("recognitionEvidence", self.check()["error"])
        edit(
            self.root,
            "scope",
            lambda s: service(s, "F2026")["foreignFee"].update(
                recognitionEvidence="ACCRUAL"
            ),
        )
        r = self.check()
        self.assertEqual(r["annualResidence"][0]["taxable"], 19760000)
        self.assertEqual(
            act(r, "F2026")["cashTax"]["entries"][0]["fx"]["recognition"]["date"],
            20260615,
        )

    def test_annual_evidence_may_be_added_but_not_replaced(self):
        recognition(self.root, 2025)

        def snapshot(name):
            import tempfile

            tmp = tempfile.TemporaryDirectory()
            self.addCleanup(tmp.cleanup)
            from pathlib import Path

            p = Path(tmp.name) / name
            copytree(self.root, p)
            return str(p), self.run_cli("--inventory")["sha256"]

        def revision(n):
            for k in ["scope", "bank", "registers", "flows"]:
                edit(self.root, k, lambda s: s.update(snapshot=f"S{n}", revision=n))

        p, pin = snapshot("first")
        revision(2)
        annual(self.root, 2025)
        r = self.check("--prior", p, "--prior-pin", pin)
        self.assertEqual(r["annualResidence"][0]["refund"], 16000)
        self.assertEqual(r["changes"], [])
        p, pin = snapshot("second")
        revision(3)
        edit(
            self.root,
            "scope",
            lambda s: s["unified"]["annualResidence"][0].update(document="changed"),
        )
        self.assertEqual(
            self.check("--prior", p, "--prior-pin", pin)["error"], "changedCashEvidence"
        )

    def test_recognition_rate_is_pinned_to_act_date_and_kind(self):
        recognition(self.root, 2025)
        annual(self.root, 2025)

        def quote(**fields):
            edit(
                self.root,
                "scope",
                lambda s: next(
                    q for q in s["unified"]["fxRates"] if q["id"] == "REC2025"
                ).update(**fields),
            )

        quote(date=20250611)
        self.assertEqual(self.check()["error"], "missingRecognitionRate")
        quote(date=20250612, kind="official")
        self.assertEqual(self.check()["error"], "missingRecognitionRate")

    def test_reversal_net_cannot_be_subtracted_twice(self):
        fx_reverse(self.root, 2026)
        recognition(self.root, 2026)
        annual(self.root, 2026, deduction=760000)
        r = self.check()
        a = r["annualResidence"][0]
        self.assertEqual(
            (a["targetIpn"], a["netWithheld"], a["delta"], a["remainingGross"]),
            (1900000, 1796000, 104000, 1000000),
        )

    def test_treaty_status_needs_separate_evidence(self):
        annual(self.root, 2026, basis="treaty", tax="nonresident")
        self.assertIn("tieBreaker", self.check()["error"])
        edit(
            self.root,
            "scope",
            lambda s: s["unified"]["annualResidence"][0].update(
                tieBreaker="residence treaty article"
            ),
        )
        self.assertEqual(self.check()["annualResidence"][0]["delta"], 0)

    def test_actual_withholding_not_replaced_by_lean(self):
        recognition(self.root, 2025)
        annual(self.root, 2025)
        edit(self.root, "events", lambda e: payment(e, "D2025").update(ipn=780000))
        r = self.check()
        self.assertEqual(r["annualResidence"][0]["withheld"], 1988000)
        self.assertEqual(r["annualResidence"][0]["refund"], 12000)
        self.assertEqual(r["cashDifferences"][0]["delta"], -4000)

    def test_late_relief_does_not_invent_cash_refund(self):
        from test_treaty_cash import late, approve, refund

        late(self.root, 2025)
        approve(self.root, 2025)
        annual(self.root, 2025, tax="nonresident", stays=[], noCentreProof="D")
        a = self.check()["annualResidence"][0]
        self.assertEqual((a["refund"], a["refunded"]), (800000, 0))
        refund(self.root, 2025)
        a = self.check()["annualResidence"][0]
        self.assertEqual((a["refund"], a["refunded"]), (0, 800000))

    def test_cross_year_fx_reversal_restores_original_year(self):
        fx_reverse(self.root, 2025)
        edit(
            self.root, "events", lambda e: e["ipnAdjustments"][0].update(date=20260104)
        )
        annual(self.root, 2025, tax="nonresident", stays=[], noCentreProof="D")
        r = self.check()
        a = r["annualResidence"][0]
        self.assertEqual(
            (a["taxable"], a["reversed"], a["delta"]), (8980000, 196000, 0)
        )
        self.assertEqual(
            next(x for x in r["treatyCashMonths"] if x["month"] == 202601)["ipn"],
            -196000,
        )

    def test_resident_fx_reversal_uses_original_tax_rate(self):
        periods(self.root, 2026)
        recognition(self.root, 2026)
        fx_reverse(self.root, 2026)

        def change(e):
            payment(e, "B2026").update(ipn=600000, amount=5400000)
            payment(e, "D2026").update(ipn=384000, amount=3616000, foreignNet=7232)
            payment(e, "R2026").update(amount=940160, foreignNet=1808)
            e["ipnAdjustments"][0].update(ipn=-96000)

        edit(self.root, "events", change)
        edit(
            self.root,
            "scope",
            lambda s: next(
                q for q in s["unified"]["fxRates"] if q["id"] == "D2026"
            ).update(numerator=500),
        )
        r = self.check()
        self.assertEqual(r.get("cashDifferences"), [], str(r)[:150])
        a = act(r, "F2026")
        self.assertEqual(
            (a["balance"], a["ipn"], a["taxable"]), (1000000, 696000, 4920000)
        )

    def test_wrong_ipn_rejected_before_second_reversal(self):
        fx_reverse(self.root, 2026)
        edit(self.root, "events", lambda e: e["ipnAdjustments"][0].update(ipn=-196001))
        self.assertIn("reversalTax", self.check()["error"])

        def duplicate(e):
            e["ipnAdjustments"][0].update(ipn=-196000)
            e["ipnAdjustments"].append(dict(e["ipnAdjustments"][0], id="X", minute=721))

        edit(self.root, "events", duplicate)
        self.assertIn("fxReversalReturn", self.check()["error"])

    def test_days_overlap_and_incomplete_period(self):
        annual(self.root, 2026, stays=[[20260101, 20260701]])
        self.assertEqual(self.check()["error"], "annualStatus")

        def decision(**fields):
            edit(
                self.root,
                "scope",
                lambda s: s["unified"]["annualResidence"][0].update(**fields),
            )

        decision(stays=[[20260101, 20260701], [20260701, 20260702]])
        self.assertEqual(self.check()["error"], "annualStays")
        decision(confirmedOn=20261230)
        self.assertEqual(self.check()["error"], "annualConfirmation")

    def test_missing_recognition_rate_and_duplicate_year(self):
        annual(self.root, 2026, basis="centre", stays=[], centreProof="C")
        self.assertEqual(self.check()["error"], "annualRecognitionRate")
        recognition(self.root, 2026)
        self.assertEqual(self.check()["annualResidence"][0]["days"], 0)
        annual(self.root, 2026)
        self.assertEqual(self.check()["error"], "annualScope")

    def test_reverse_reissued_usd_uses_first_payment_for_tax(self):
        fx_reverse(self.root, 2026)

        def events(e):
            returned = payment(e, "R2026")
            again = dict(
                returned,
                id="AG",
                operation="AG",
                kind="credit",
                reissueOf="R2026",
                amount=848000,
                minute=700,
                date=20260903,
            )
            del again["original"]
            e["payments"].extend(
                [
                    again,
                    dict(
                        returned, id="RX", operation="RX", original="AG", date=20260904
                    ),
                ]
            )
            e["ipnAdjustments"][-1].update(original="RX", date=20260905)

        edit(self.root, "events", events)
        edit(
            self.root,
            "scope",
            lambda s: s["unified"]["fxRates"].extend(
                [
                    rate("AG", 20260903, "official", 530),
                    rate("RX", 20260904, "official", 520),
                ]
            ),
        )
        r = self.check()
        self.assertIn("rows", r, str(r)[:120])
        a = act(r, "F2026")
        self.assertEqual(
            (a["ipn"], a["balance"], a["fxDifference"]), (996000, 1000000, -52000)
        )

    def test_annual_csv_reports_review_and_historical_amounts(self):
        import subprocess
        import sys

        copytree(SAMPLE, self.root, dirs_exist_ok=True)
        annual_example(self.root)
        r = self.check()
        self.assertEqual(r.get("status"), "review", str(r.get("differences", r))[:150])
        self.assertEqual(r["cashDifferences"], [])
        a, b = r["annualResidence"]
        self.assertEqual(
            (a["delta"], a["reversed"], b["delta"]), (-16000, 196000, -600000)
        )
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
        for field in (
            "Годовой перерасчёт ИПН",
            "FINAL2025",
            "REC2025",
            "−160",
            "−6 000",
        ):
            self.assertIn(field, out.stdout)

    def test_final_nonresident_respects_treaty_and_fx_on_payment(self):
        periods(self.root, 2026, back=True)
        edit(
            self.root,
            "events",
            lambda e: payment(e, "B2026").update(amount=5400000, ipn=600000),
        )
        annual(
            self.root,
            2026,
            tax="nonresident",
            stays=[[20260101, 20260701]],
            noCentreProof="checked",
        )
        r = self.check()
        self.assertIn("annualResidence", r, str(r)[:100])
        a = r["annualResidence"][0]
        self.assertEqual(
            (a["days"], a["taxable"], a["targetIpn"], a["refund"]),
            (182, 9960000, 1992000, 600000),
        )
        self.assertEqual(a["withheld"], 2592000)

    def test_year_reprices_all_acts_and_preserves_withheld(self):
        for y in [2025, 2026]:
            recognition(self.root, y)
            annual(self.root, y, otherBase=3673250000 if y == 2026 else 0)
        r = self.check()
        self.assertIn("annualResidence", r, str(r)[:100])
        first, last = r["annualResidence"]
        self.assertEqual(
            (
                first["days"],
                first["taxable"],
                first["targetIpn"],
                first["withheld"],
                first["delta"],
            ),
            (183, 19760000, 1976000, 1992000, -16000),
        )
        self.assertEqual(
            (last["days"], last["targetIpn"], last["delta"]), (183, 2814000, 822000)
        )
        self.assertEqual(len(last["acts"]), 3)
        self.assertEqual(act(r, "F2026")["ipn"], 1192000)
        self.assertIn("annualIpnReview", [w["warning"] for w in r["warnings"]])

    def test_resident_reverse_releases_threshold_before_next_act(self):
        periods(self.root, 2026, 3673250000)
        recognition(self.root, 2026)

        def change(e):
            payment(e, "B2026").update(ipn=750000, amount=5250000)
            e["payments"].append(
                dict(
                    person="N2026",
                    contract="H2026",
                    month=202606,
                    act="E2026",
                    id="R",
                    operation="RT",
                    date=20260716,
                    minute=600,
                    kind="return",
                    amount=3450000,
                    original="B2026",
                )
            )
            e["ipnAdjustments"] = [
                dict(
                    id="X",
                    action="reverse",
                    act="E2026",
                    original="R",
                    date=20260716,
                    minute=601,
                    gross=4000000,
                    ipn=-550000,
                    document="DEC",
                    approvedBy="M",
                    reason="reverse",
                )
            ]
            payment(e, "D2026").update(ipn=526000, amount=3474000, foreignNet=6948)

        edit(self.root, "events", change)
        edit(
            self.root,
            "scope",
            lambda s: next(
                q for q in s["unified"]["fxRates"] if q["id"] == "D2026"
            ).update(numerator=500),
        )
        r = self.check()
        self.assertEqual(r.get("cashDifferences"), [], str(r)[:125])
        a = act(r, "E2026")
        self.assertEqual((a["balance"], a["ipn"]), (4000000, 200000))
        self.assertEqual(
            act(r, "F2026")["cashTax"]["entries"][-1]["priorBase"], 3675250000
        )

    def setUp(self):
        super().setUp()
        copytree(SAMPLE, self.root, dirs_exist_ok=True)
        for y in [2025, 2026]:
            split(self.root, y)
            forex(self.root, y)

    def test_recognition_rate_separate_from_book_and_payment(self):
        for y in [2025, 2026]:
            periods(self.root, y)
            recognition(self.root, y)

            def pay(e):
                payment(e, f"B{y}").update(amount=5400000, ipn=600000)
                payment(e, f"D{y}").update(amount=3616000, ipn=384000, foreignNet=7232)

            edit(self.root, "events", pay)
            edit(
                self.root,
                "scope",
                lambda s: next(
                    q for q in s["unified"]["fxRates"] if q["id"] == f"D{y}"
                ).update(numerator=500),
            )
        r = self.check()
        self.assertEqual(r.get("cashDifferences"), [], str(r)[:160])
        for y in [2025, 2026]:
            a = act(r, f"F{y}")
            x = a["cashTax"]["entries"][-1]
            self.assertEqual(
                (x["taxable"], x["ipn"], a["balance"]), (3840000, 384000, 0)
            )
            self.assertEqual(x["fx"]["recognition"]["id"], f"REC{y}")

    def test_reverse_fx_return_restores_book_capacity(self):
        for y in (2025, 2026):
            fx_reverse(self.root, y)
        r = self.check()
        self.assertIn("rows", r, str(r)[:170])
        for y in (2025, 2026):
            a = act(r, f"F{y}")
            self.assertEqual(
                (a["ipn"], a["taxable"], a["balance"], a["fxDifference"]),
                (996000, 4980000, 1000000, -68000),
            )
            self.assertEqual(a["cashTax"]["unresolvedReturns"], 0)
            self.assertEqual(a["cashTax"]["entries"][-1]["fx"]["difference"], 20000)


def fx_reverse(root, y):
    day = y * 10000
    edit(
        root,
        "scope",
        lambda s: s["unified"]["fxRates"].append(
            rate(
                f"R{y}",
                day + (829 if y == 2025 else 902),
                "market" if y == 2025 else "official",
                520,
            )
        ),
    )

    def events(e):
        e["payments"].append(
            dict(
                person=f"N{y}",
                contract=f"H{y}",
                month=y * 100 + 6,
                act=f"F{y}",
                id=f"R{y}",
                operation=f"RT{y}",
                date=day + 902,
                minute=600,
                kind="return",
                amount=832000,
                foreignNet=1600,
                currency="USD",
                original=f"D{y}",
            )
        )
        e.setdefault("ipnAdjustments", []).append(
            dict(
                id=f"REV{y}",
                action="reverse",
                act=f"F{y}",
                original=f"R{y}",
                date=day + 903,
                minute=720,
                gross=1000000,
                foreignGross=2000,
                ipn=-196000,
                document=f"R-{y}",
                approvedBy="M",
                reason="reverse withholding",
            )
        )

    edit(root, "events", events)


def annual(root, y, **overrides):
    decision = dict(
        person=f"N{y}",
        year=y,
        tax="resident",
        basis="days",
        document=f"FINAL{y}",
        approvedBy="M",
        confirmedOn=y * 10000 + 1231,
        stays=[[(y - 1) * 10000 + 1201, y * 10000 + 601]],
        otherBase=0,
        deduction=0,
        otherIpn=800000,
        baseEvidence=f"REG{y}",
    )
    decision.update(overrides)
    edit(
        root,
        "scope",
        lambda s: s["unified"].setdefault("annualResidence", []).append(decision),
    )


def annual_example(root):
    from test_cash_profiles import international_example

    international_example(root)
    recognition(root, 2025)
    annual(root, 2025)
    annual(
        root,
        2026,
        tax="nonresident",
        stays=[[20260101, 20260701]],
        noCentreProof="CHECKED",
    )
    fx_reverse(root, 2025)
    edit(
        root,
        "scope",
        lambda s: s["unified"]["fxRates"].append(rate("NEW", 20250903, "market", 490)),
    )

    def pay(e):
        new = dict(
            payment(e, "D2025"),
            id="NEW",
            operation="NEW",
            date=20250904,
            gross=1000000,
            ipn=196000,
            amount=784000,
            foreignGross=2000,
            foreignNet=1600,
        )
        e["payments"].append(new)

    edit(root, "events", pay)
    f = root / "control.csv"
    f.write_text(f.read_text().replace(";179680;", ";179200;"))
