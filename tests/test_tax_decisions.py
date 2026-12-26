"""Regression cases at the public Lean JSON and Python report boundaries."""

import json
import unittest

from test_extended import compute, services, row, ledger, split, foreign, report, replay


def mixed(ym, wage=70000000, fee=33333300, **options):
    part = services(fee)
    part.pop("socialLimit")
    part.update(options)
    return row(ym, wage, services=part)


class Disputes(unittest.TestCase):
    def test_priority_changes_in_2026(self):
        for ym in [202301, 202401, 202501, 202502, 202512, 202601]:
            with self.subTest(ym=ym):
                if 202501 <= ym <= 202512:
                    self.assertEqual(compute(ledger(mixed(ym)))["error"], "limitDecisionRequired")
                    for policy, so in [("shared", 0), ("separate", 1500000)]:
                        m = compute(ledger(mixed(ym, socialLimit=policy)))["months"][0]
                        self.assertEqual(m["services"]["so"], so)
                        self.assertIn("mixedLimitReview", m["warnings"])
                else:
                    m = compute(ledger(mixed(ym)))["months"][0]
                    self.assertEqual(m["services"]["so"], 0)
                    self.assertNotIn("mixedLimitReview", m["warnings"])
        self.assertEqual(
            compute(ledger(mixed(202601, socialLimit="separate")))["error"], "sharedLimitRequired"
        )

    def test_cap_before_rounding(self):
        x = mixed(202601, 60000100, 10000000, socialLimit="shared")
        a = compute(ledger(x))["months"][0]
        c = a["services"]
        self.assertEqual((a["slip"]["so"], c["so"]), (2700100, 275000))
        self.assertEqual((c["wageBase"], c["feeBase"], c["ceiling"]), (54000090, 5499910, 59500000))
        self.assertEqual(c["roundingGap"], 100)
        self.assertIn("socialRoundingReview", a["warnings"])
        b = compute(ledger(mixed(202601, 60000000, 10000000)))["months"][0]
        self.assertEqual((b["services"]["so"], b["services"]["roundingGap"]), (275000, 0))
        self.assertNotIn("socialRoundingReview", b["warnings"])

    def test_contract_facts_are_checked_on_signing_date(self):
        clean = dict(signedOn=20260608, jobFunction=False, personalSubordination=False, wage=False)
        self.assertEqual(compute(ledger(mixed(202606)))["error"], "contractFactsRequired")
        for key in ["jobFunction", "personalSubordination", "wage"]:
            bad = dict(clean, **{key: True})
            for day, reason in [(20260607, "contractReview"), (20260608, "employmentRequired")]:
                x = mixed(202607, facts=dict(bad, signedOn=day))
                self.assertEqual(compute(ledger(x))["error"], reason)
        self.assertIn("error", compute(ledger(mixed(202606, facts=dict(clean, signedOn=20260701)))))
        x = mixed(202606, facts=clean)
        self.assertEqual(compute(ledger(x))["months"][0]["qualification"], "independent")
        self.assertIn(
            "contractFactsReview",
            compute(ledger(mixed(202512, socialLimit="shared")))["months"][0]["warnings"],
        )

    def test_reclassification_changes_payer_and_recomputes_month(self):
        for ym in [202301, 202401, 202501, 202606, 202701]:
            stamp = ym * 100 + 8
            facts = dict(signedOn=stamp, jobFunction=True, personalSubordination=False, wage=False)
            x = mixed(ym, 20000000, 10000000, facts=facts, independent=False)
            a = compute(ledger(x))["months"][0]
            self.assertEqual(a["qualification"], "employment")
            self.assertNotIn("services", a)
            self.assertEqual(a["slip"], compute(ledger(row(ym)))["months"][0]["slip"])
            if ym == 202606:
                s = a["slip"]
                self.assertEqual((s["ipn"], s["so"], s["net"]), (1342500, 1350000, 25057500))
            self.assertIn(
                "error",
                compute(ledger(mixed(ym, facts=facts, independent=False, socialLimit="shared"))),
            )
            self.assertIn(
                "error",
                compute(ledger(mixed(ym, facts=dict(facts, jobFunction=False), independent=False))),
            )

    def test_evidence_per_fund_at_retirement(self):
        def method(window):
            return dict(window=window, evidence="fund reply")

        for ym in [202301, 202401, 202501, 202601, 202701]:
            x = split(ym, 31, "retired", 15000000, 15000000)
            x["funds"] = dict(health=method("end"), social=method("end"), pension=method("end"))
            r = compute(ledger(x, birth=ym // 100 - 63))
            self.assertNotIn("error", r)
            a = r["months"][0]
            self.assertEqual(
                a["eligible"], dict(health=0, pension=0, employerPension=15000000, social=0)
            )
            self.assertEqual(a["slip"]["so"], 0)
            self.assertEqual(a["slip"]["vosms"], 0)
            self.assertEqual(a["slip"]["opv"], 0)
        x = dict(split(202606, 30, "student", 15000000, 15000000), funds=dict(health=method("end")))
        s = compute(ledger(x))["months"][0]["slip"]
        self.assertEqual((s["vosms"], s["oosms"], s["opvr"], s["so"]), (0, 0, 1050000, 1350000))
        x["funds"]["health"] = method("start")
        s = compute(ledger(x))["months"][0]["slip"]
        self.assertEqual((s["vosms"], s["oosms"]), (600000, 900000))
        for bad in [{}, dict(health=method("fake")), dict(health=dict(window="end", evidence=" "))]:
            self.assertIn("error", compute(ledger(dict(x, funds=bad))))
        self.assertIn("error", compute(ledger(row(202601, funds=x["funds"]))))
        self.assertIn(
            "error",
            compute(
                ledger(dict(split(after="retired"), funds=dict(pension=method("start"))), birth=1963)
            ),
        )

    def test_delta_against_actual_segments_and_distinct_age_dates(self):
        x = split(202606, 30, "student", 15000000, 15000000)
        x["funds"] = dict(health=dict(window="end", evidence="letter"))
        a = compute(ledger(x))["months"][0]
        self.assertEqual(a["fundDelta"], dict(ipn=30000, net=270000, employer=-432000))
        y = split(202606, 30, "ageOnly", 15000000, 9000000)
        y["segments"][1]["stop"] = 20260620
        y["gross"] = 30000000
        y["segments"].append(
            dict(start=20260621, stop=20260630, gross=6000000, status="retired", evidence="appointment")
        )
        a = compute(ledger(y, birth=1963))["months"][0]
        self.assertEqual(
            a["eligible"],
            dict(pension=15000000, employerPension=15000000, health=24000000, social=15000000),
        )
        y["segments"][1]["status"] = "retired"
        y["segments"][2]["status"] = "ageOnly"
        self.assertIn("error", compute(ledger(y, birth=1963)))

    def test_nonresident_bands_and_reopening(self):
        for ym in (202301, 202401, 202501):
            a = compute(ledger(foreign(ym, 4000000000)))["months"][0]
            self.assertEqual(a["slip"]["ipn"], 400000000)
            self.assertNotIn("scale", a)
        x = ledger(foreign(202603, 2000000000), foreign(202604, 2000000000))
        a, b = compute(x)["months"]
        self.assertEqual(
            b["scale"],
            dict(
                threshold=3676250000,
                prior=2000000000,
                lower=1676250000,
                upper=323750000,
                annualIPN=216187500,
                monthlyIPN=200000000,
                delta=16187500,
            ),
        )
        self.assertEqual(b["slip"]["ipn"], 216187500)
        adj = dict(id="March", month=202603, amount=-500000000, reason="revision")
        v = replay(dict(original=x, corrections=[adj]))["versions"][1]
        self.assertEqual(v["quarters"], ["2026-Q1", "2026-Q2"])
        self.assertEqual([r["ipn"] for r in v["changes"]], [-50000000, -16187500])
        self.assertEqual(v["result"]["months"][1]["scale"]["delta"], 0)
        d, j = compute(ledger(foreign(202612, 3676250001), foreign(202701, 3989050000)))["months"]
        self.assertEqual((d["scale"]["upper"], d["slip"]["ipn"]), (1, 367625000))
        self.assertEqual(
            (j["scale"]["upper"], j["scale"]["prior"], j["slip"]["ipn"]), (0, 0, 398905000)
        )
        self.assertNotIn("scale", compute(ledger(dict(foreign(), regime="contract")))["months"][0])

    def test_explain_decision_and_money_in_html(self):
        signs = dict(signedOn=20260608, jobFunction=True, personalSubordination=False, wage=False)
        for data, labels in [
            (
                ledger(mixed(202601, 60000100, 10000000)),
                ["Общий предел", "54 999,10", "округлен", "27 001"],
            ),
            (ledger(mixed(202512, socialLimit="separate")), ["Раздельный предел", "15 000", "2025"]),
            (
                ledger(mixed(202606, 20000000, 10000000, independent=False, facts=signs)),
                ["Переквалификация", "20260608", "13 500", "трудовая функция"],
            ),
            (
                ledger(foreign(202603, 2000000000), foreign(202604, 2000000000)),
                ["нарастающим итогом", "Помесячно", "161 875", "3 237 500"],
            ),
            (
                ledger(
                    dict(
                        split(202606, 30, "student", 15000000, 15000000),
                        funds=dict(health=dict(window="end", evidence="<роль>")),
                    )
                ),
                ["на конец месяца", "&lt;роль&gt;", "2 700", "4 320"],
            ),
        ]:
            page = report(json.dumps(data))
            self.assertEqual(page.returncode, 0, page.stderr)
            for label in labels:
                self.assertIn(label, page.stdout)
            self.assertNotIn("<роль>", page.stdout)

    def test_replay_reclassifies_without_editing_accruals(self):
        facts = dict(signedOn=20260608, jobFunction=False, personalSubordination=False, wage=False)
        x = mixed(202606, 20000000, 10000000, facts=facts)
        change = dict(
            id="C",
            reason="inspection",
            month=202606,
            serviceDecision=dict(facts=dict(facts, wage=True), independent=False, review="case"),
        )
        orig = ledger(x)
        r = replay(dict(original=orig, corrections=[change, change]))
        self.assertEqual(r["duplicates"], ["C"])
        before, after = r["versions"]
        self.assertEqual(before["input"], orig)
        self.assertEqual(after["quarters"], ["2026-Q2"])
        d = after["changes"][0]
        self.assertEqual(
            [d[k] for k in ["gross", "so", "service_so", "ipn", "net", "opvr", "oosms"]],
            [0, 450000, -450000, 45000, 405000, 350000, 300000],
        )
        for bad in [
            dict(change["serviceDecision"], fee=1),
            dict(change["serviceDecision"], review=" "),
        ]:
            self.assertIn(
                "error", replay(dict(original=orig, corrections=[dict(change, serviceDecision=bad)]))
            )
        y = ledger(split(202606, 30, "student", 15000000, 15000000))
        fix = dict(
            id="F", month=202606, reason="reply", funds=dict(health=dict(window="end", evidence="F"))
        )
        v = replay(dict(original=y, corrections=[fix]))["versions"][1]
        self.assertEqual(v["changes"][0]["net"], 270000)

    def test_one_tiyn_base_gap_requires_a_decision_even_when_so_is_equal(self):
        x = mixed(202501, 56666668, 1000000)
        self.assertEqual(compute(ledger(x))["error"], "limitDecisionRequired")
        for mode, base in [("shared", 8499999), ("separate", 8500000)]:
            x["services"]["socialLimit"] = mode
            m = compute(ledger(x))["months"][0]
            c = m["services"]
            self.assertEqual((c["sharedSO"], c["separateSO"], c["feeBase"]), (425000, 425000, base))
            self.assertIn("mixedLimitReview", m["warnings"])
