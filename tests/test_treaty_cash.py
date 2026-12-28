"""Public period import. Synthetic payments in tiyn, control extracts in tenge."""

from pathlib import Path
from shutil import copytree
from test_zup_v4 import Period, edit

SAMPLE = Path(__file__).resolve().parents[1] / "examples" / "zup-v4"


def leg(y, key, day, amount, doc="E", **extra):
    return dict(
        person=f"N{y}",
        contract=f"H{y}",
        month=y * 100 + 6,
        act=f"{doc}{y}",
        id=f"{key}{y}",
        operation=f"OP-{key}{y}",
        date=day,
        minute=660,
        kind="credit",
        amount=amount,
        **extra,
    )


def split(root, y):
    def approve(s):
        for a in s["unified"]["services"]:
            if a["document"] in (f"E{y}", f"F{y}"):
                a["cashBasis"] = True

    edit(root, "scope", approve)

    def payments(e):
        e["payments"] = [x for x in e["payments"] if x["contract"] != f"H{y}"]
        e["payments"] += [
            leg(y, "A", y * 10000 + 628, 4000000, gross=4000000, ipn=0),
            leg(y, "B", y * 10000 + 715, 6000000, gross=6000000, ipn=0),
            leg(y, "C", y * 10000 + 628, 1600000, "F", gross=2000000, ipn=400000),
            leg(y, "D", y * 10000 + 801, 3200000, "F", gross=4000000, ipn=800000),
            leg(y, "U", y * 10000 + 628, 3200000, "U"),
        ]

    edit(root, "events", payments)


def act(r, doc):
    return next(
        a for row in r["rows"] for a in row.get("acts", []) if a["document"] == doc
    )


class Cash(Period):
    def setUp(self):
        super().setUp()
        copytree(SAMPLE, self.root, dirs_exist_ok=True)
        for y in (2025, 2026):
            split(self.root, y)

    def test_partial_payments_and_fixed_base(self):
        r = self.check()
        self.assertEqual(r.get("status"), "matched", str(r)[:160])
        for y in (2025, 2026):
            self.assertEqual(
                [x["ipn"] for x in act(r, f"E{y}")["cashTax"]["entries"]], [0, 0]
            )
            f = act(r, f"F{y}")
            self.assertEqual((f["paid"], f["ipn"], f["balance"]), (4800000, 1200000, 0))
            self.assertEqual(
                [(x["date"], x["ipn"]) for x in f["cashTax"]["entries"]],
                [(y * 10000 + 628, 400000), (y * 10000 + 801, 800000)],
            )

    def test_late_certificate_approved_separately_from_payment(self):
        late(self.root, 2025)
        r = self.check()
        a = act(r, "E2025")
        self.assertEqual((a["ipn"], a["net"], a["balance"]), (800000, 9200000, 0))
        self.assertEqual(a["cashTax"]["pendingRelief"], 800000)
        approve(self.root, 2025)
        a = act(self.check(), "E2025")
        self.assertEqual((a["ipn"], a["net"], a["balance"]), (0, 10000000, 800000))
        self.assertEqual(
            [x["ipn"] for x in a["cashTax"]["entries"]], [800000, 0, -800000]
        )
        refund(self.root, 2025)
        r = self.check()
        self.assertEqual(r["status"], "matched", str(r["warnings"])[:180])
        self.assertEqual(act(r, "E2025")["balance"], 0)


def late(root, y):
    edit(
        root,
        "flows",
        lambda f: next(a for a in f["services"] if a["act"]["document"] == f"E{y}")[
            "terms"
        ]["treaty"].update(received=y * 10000 + 710),
    )
    edit(
        root,
        "events",
        lambda e: next(a for a in e["payments"] if a["id"] == f"A{y}").update(
            amount=3200000, ipn=800000
        ),
    )


def approve(root, y):
    edit(
        root,
        "events",
        lambda e: e.setdefault("ipnAdjustments", []).append(
            dict(
                id=f"ADJ{y}",
                action="relief",
                act=f"E{y}",
                original=f"A{y}",
                date=y * 10000 + 720,
                minute=600,
                ipn=-800000,
                document=f"DEC-{y}",
                approvedBy="M",
                reason="late certificate",
            )
        ),
    )


def refund(root, y):
    edit(
        root,
        "events",
        lambda e: e["payments"].append(
            leg(y, "TOP", y * 10000 + 725, 800000, refundOf=f"ADJ{y}")
        ),
    )


def send_back(root, y):
    def add(e):
        r = leg(y, "RET", y * 10000 + 902, 800000, "F", original=f"D{y}")
        r["kind"] = "return"
        e["payments"].append(r)

    edit(root, "events", add)


def reverse(root, y):
    edit(
        root,
        "events",
        lambda e: e.setdefault("ipnAdjustments", []).append(
            dict(
                id=f"REV{y}",
                action="reverse",
                act=f"F{y}",
                original=f"RET{y}",
                date=y * 10000 + 903,
                minute=720,
                gross=1000000,
                ipn=-200000,
                document=f"R-{y}",
                approvedBy="M",
                reason="reverse withholding",
            )
        ),
    )


def reissue(root, y):
    edit(
        root,
        "events",
        lambda e: e["payments"].append(
            leg(y, "NEW", y * 10000 + 1001, 800000, "F", gross=1000000, ipn=200000)
        ),
    )


class Returns(Period):
    def setUp(self):
        super().setUp()
        copytree(SAMPLE, self.root, dirs_exist_ok=True)
        split(self.root, 2026)

    def test_partial_return_reversal_and_reissue(self):
        send_back(self.root, 2026)
        r = self.check()
        self.assertIn("treatyCash", r, str(r)[:120])
        a = act(r, "F2026")
        self.assertEqual(
            (a["ipn"], a["balance"], a["returned"]), (1200000, 800000, 800000)
        )
        reverse(self.root, 2026)
        a = act(self.check(), "F2026")
        self.assertEqual(
            (a["ipn"], a["net"], a["balance"]), (1000000, 5000000, 1000000)
        )
        reissue(self.root, 2026)
        r = self.check()
        self.assertEqual(r["status"], "matched")
        self.assertEqual(
            [x["ipn"] for x in act(r, "F2026")["cashTax"]["entries"]],
            [400000, 800000, 0, -200000, 200000],
        )


class Dates(Period):
    def setUp(self):
        super().setUp()
        copytree(SAMPLE, self.root, dirs_exist_ok=True)
        split(self.root, 2025)

    def test_year_boundary_new_certificate_period(self):
        edit(
            self.root,
            "events",
            lambda e: next(a for a in e["payments"] if a["id"] == "B2025").update(
                date=20260110, amount=4800000, ipn=1200000
            ),
        )
        r = self.check()
        self.assertEqual(act(r, "E2025")["ipn"], 1200000)
        edit(
            self.root,
            "flows",
            lambda f: next(a for a in f["services"] if a["act"]["document"] == "E2025")[
                "terms"
            ]["treaty"].update(validThrough=20261231),
        )
        edit(
            self.root,
            "events",
            lambda e: next(a for a in e["payments"] if a["id"] == "B2025").update(
                amount=6000000, ipn=0
            ),
        )
        self.assertEqual(self.check()["status"], "matched")

    def test_first_payment_next_year(self):
        def change(f):
            z = next(a for a in f["services"] if a["act"]["document"] == "E2025")[
                "terms"
            ]["treaty"]
            z.update(paidOn=20260105, validThrough=20261231)

        edit(self.root, "flows", change)
        edit(
            self.root,
            "events",
            lambda e: [
                x.update(date=20260105 if x["id"] == "A2025" else 20260203)
                for x in e["payments"]
                if x.get("act") == "E2025"
            ],
        )
        r = self.check()
        self.assertEqual(r.get("status"), "matched", str(r)[:140])
        self.assertEqual(act(r, "E2025")["treaty"]["deadline"], 20270331)


class Control(Period):
    def setUp(self):
        super().setUp()
        copytree(SAMPLE, self.root, dirs_exist_ok=True)
        split(self.root, 2025)

    def test_tax_shift_is_visible_even_with_matching_total(self):
        def shift(e):
            for p in e["payments"]:
                if p["id"] == "C2025":
                    p.update(ipn=400001, amount=1599999)
                if p["id"] == "D2025":
                    p.update(ipn=799999, amount=3200001)

        edit(self.root, "events", shift)
        r = self.check()
        self.assertEqual(r.get("status"), "different", str(r)[:125])
        self.assertEqual(
            [
                (x["operation"], x["delta"])
                for x in r["cashDifferences"]
                if x["field"] == "ipn"
            ],
            [("C2025", 1), ("D2025", -1)],
        )
        self.assertEqual(r["differences"], [])

    def test_csv(self):
        import subprocess
        import sys

        r = self.check()
        data = subprocess.check_output(
            [
                sys.executable,
                "app/zup_period.py",
                str(self.root),
                "--pin",
                r["sha256"],
                "--csv",
            ],
            cwd=SAMPLE.parents[1],
            text=True,
        )
        self.assertIn("F2025;D2025;20250801", data)

    def test_prior_delta(self):
        late(self.root, 2025)
        pin = self.run_cli("--inventory")["sha256"]
        before = self.root / "prior"
        copytree(self.root, before, ignore=lambda *_: ["prior"])
        for key in ("scope", "registers", "flows", "bank"):
            edit(self.root, key, lambda x: x.update(snapshot="S2", revision=2))
        approve(self.root, 2025)
        refund(self.root, 2025)
        r = self.check("--prior", str(before), "--prior-pin", pin)
        self.assertEqual(r.get("status"), "matched", str(r)[:120])
        self.assertEqual(
            {
                x["field"]: x["delta"]
                for x in r["changes"]
                if x["field"] in ("ipn", "gross", "net")
            },
            {"ipn": -800000, "net": 800000},
        )

    def test_partial_gross_only(self):
        edit(
            self.root,
            "events",
            lambda e: e["payments"].remove(
                next(x for x in e["payments"] if x["id"] == "D2025")
            ),
        )
        r = self.check()
        a = act(r, "F2025")
        self.assertEqual(
            (a["paid"], a["ipn"], a["taxable"], a["cashTax"]["remainingGross"]),
            (1600000, 400000, 2000000, 4000000),
        )
        x = next(x for x in r["rows"] if x["contract"] == "H2025")
        self.assertEqual(x["matrix"]["totals"]["ipn"], 6000000)

    def test_reinstate_after_paid_refund_creates_overpayment(self):
        late(self.root, 2025)
        approve(self.root, 2025)
        refund(self.root, 2025)
        edit(
            self.root,
            "events",
            lambda e: e["ipnAdjustments"].append(
                dict(
                    id="REVOKE",
                    act="E2025",
                    action="reinstate",
                    original="A2025",
                    date=20250801,
                    minute=610,
                    ipn=800000,
                    approvedBy="M",
                    document="REVOCATION",
                    reason="withdrawn exemption",
                )
            ),
        )
        r = self.check()
        self.assertIn("rows", r, str(r)[:120])
        a = act(r, "E2025")
        self.assertEqual(
            (a["ipn"], a["balance"], a["cashTax"]["overpayment"]),
            (800000, -800000, 800000),
        )

    def test_duplicate_adjustment_rejected(self):
        late(self.root, 2025)
        approve(self.root, 2025)
        approve(self.root, 2025)
        self.assertIn("cashAdjustment", self.check()["error"])

    def test_cross_act_return_rejected(self):
        send_back(self.root, 2025)
        edit(self.root, "events", lambda e: e["payments"][-1].update(act="E2025"))
        self.assertIn("unknownTaxPayment", self.check()["error"])

    def test_reissue_cash_only(self):
        send_back(self.root, 2025)
        edit(
            self.root,
            "events",
            lambda e: e["payments"].append(
                leg(2025, "NEW", 20250903, 800000, "F", reissueOf="RET2025")
            ),
        )
        r = self.check()
        self.assertEqual(r["status"], "matched")
        self.assertEqual(act(r, "F2025")["cashTax"]["withheldAtPayment"], 1200000)

    def test_payment_periods_not_duplicated_when_reissued(self):
        send_back(self.root, 2025)
        reverse(self.root, 2025)
        reissue(self.root, 2025)
        r = self.check()
        self.assertEqual(
            [(x["month"], x["paid"], x["ipn"]) for x in r["treatyCashMonths"]],
            [
                (202506, 5600000, 400000),
                (202507, 6000000, 0),
                (202508, 3200000, 800000),
                (202509, -800000, -200000),
                (202510, 800000, 200000),
            ],
        )

    def test_cumulative_rounding_on_small_payments(self):
        def change(e):
            p = next(a for a in e["payments"] if a["id"] == "C2025")
            p.update(gross=2, amount=2, ipn=0)
            e["payments"].extend(
                [
                    leg(2025, "C2", 20250629, 1, "F", gross=2, ipn=1),
                    leg(2025, "C3", 20250630, 1599997, "F", gross=1999996, ipn=399999),
                ]
            )

        edit(self.root, "events", change)
        r = self.check()
        self.assertEqual(r.get("status"), "matched", str(r)[:120])

    def test_return_of_tax_topup_and_retry(self):
        late(self.root, 2025)
        approve(self.root, 2025)
        refund(self.root, 2025)

        def change(e):
            row = leg(2025, "TOPRET", 20250730, 100000, original="TOP2025")
            row["kind"] = "return"
            e["payments"].append(row)

        edit(self.root, "events", change)
        a = act(self.check(), "E2025")
        self.assertEqual(
            (a["cashTax"]["refundDue"], a["ipn"], a["balance"]), (100000, 0, 100000)
        )
        edit(
            self.root,
            "events",
            lambda e: e["payments"].append(
                leg(2025, "TOP2", 20250801, 100000, refundOf="ADJ2025")
            ),
        )
        self.assertEqual(self.check()["status"], "matched")

    def test_double_reverse_is_not_a_new_tax_credit(self):
        send_back(self.root, 2025)
        reverse(self.root, 2025)
        edit(
            self.root,
            "events",
            lambda e: e["ipnAdjustments"].append(
                dict(e["ipnAdjustments"][0], id="DOUBLE", minute=721)
            ),
        )
        self.assertIn("unknownCashReturn", self.check()["error"])

    def test_mixed_insurance(self):
        edit(
            self.root,
            "profiles",
            lambda p: next(x for x in p if x["person"] == "N2025")["ledger"]["months"][
                0
            ]["crossBorder"].update(social="permanent"),
        )
        r = self.check()
        self.assertNotEqual(r.get("cashDifferences"), [])

    def test_mismatched_refund_after_decision(self):
        late(self.root, 2025)
        approve(self.root, 2025)
        refund(self.root, 2025)
        edit(self.root, "events", lambda e: e["payments"][-1].update(amount=800001))
        self.assertIn("invalidTaxRefund", self.check()["error"])

    def test_social_amounts_reserved_once(self):
        edit(
            self.root,
            "profiles",
            lambda p: next(x for x in p if x["person"] == "N2025")["ledger"]["months"][
                0
            ]["crossBorder"].update(social="permanent"),
        )

        def include(e):
            for x in e["payments"]:
                if x["id"] in ["A2025", "B2025", "C2025", "D2025"]:
                    other = {
                        "A2025": 660000,
                        "B2025": 990000,
                        "C2025": 330000,
                        "D2025": 660000,
                    }[x["id"]]
                    x.update(other=other, amount=x["amount"] - other)

        edit(self.root, "events", include)
        r = self.check()
        self.assertEqual(r["cashDifferences"], [])
        self.assertEqual(act(r, "F2025")["balance"], 0)

    def test_deadline_is_per_payment_not_per_act(self):
        late(self.root, 2025)
        edit(
            self.root,
            "flows",
            lambda f: next(a for a in f["services"] if a["act"]["document"] == "E2025")[
                "terms"
            ]["treaty"].update(received=20260401, validThrough=20261231),
        )
        edit(
            self.root,
            "events",
            lambda e: next(x for x in e["payments"] if x["id"] == "B2025").update(
                date=20260402
            ),
        )
        r = self.check()
        self.assertIn("rows", r, str(r)[:120])
        tax = act(r, "E2025")["cashTax"]
        self.assertEqual(
            [(x["deadline"], x["ipn"]) for x in tax["entries"]],
            [(20260331, 800000), (20270331, 0)],
        )
        self.assertEqual(tax["pendingRelief"], 0)
        self.assertIn(
            "certificateDeadlineReview", [x["warning"] for x in r["warnings"]]
        )
        approve(self.root, 2025)
        edit(
            self.root, "events", lambda e: e["ipnAdjustments"][0].update(date=20260402)
        )
        self.assertIn("invalidTaxDecision", self.check()["error"])

    def test_deadline_inclusive(self):
        late(self.root, 2025)
        edit(
            self.root,
            "flows",
            lambda f: next(a for a in f["services"] if a["act"]["document"] == "E2025")[
                "terms"
            ]["treaty"].update(received=20260331),
        )
        edit(
            self.root,
            "events",
            lambda e: next(x for x in e["payments"] if x["id"] == "B2025").update(
                ipn=1200000, amount=4800000
            ),
        )
        r = self.check()
        self.assertEqual(act(r, "E2025")["cashTax"]["pendingRelief"], 2000000)
