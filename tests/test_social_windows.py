"""P32, questions 11 and 12. Public JSON amounts in tiyn."""

import json
import unittest

from test_extended import compute, ledger, report, row, split
from test_p22_23 import payday, settlement
from test_recognition import mixed as bank_split
from test_register import invoke as register
from test_settlement import invoke, result
from test_tax_decisions import mixed


def march():
    d = settlement(202503)
    d["asOf"] = 20250626
    m = d["register"]["employees"][0]["ledger"]["months"][0]
    m.update(regime="contract")
    return d, m


class SocialWindows(unittest.TestCase):
    def test_act_and_two_late_instalments(self):
        d, m = march()
        s = compute(ledger(m))["months"][0]["slip"]
        for month in (4, 5):
            d["events"].append(
                payday(
                    period="2025-03",
                    id=str(month),
                    date=20250010 + month * 100,
                    paidIncome=15000000,
                    ipn=s["ipn"] // 2,
                    amount=s["net"] // 2,
                    opv=1500000,
                )
            )
        d["funds"]["allocations"] = [dict(payment="4", amounts=dict(vosms=300000))]
        f = result(d)["funds"]
        self.assertEqual(
            [
                (i["fund"], i["month"], i["amount"], i["deadline"])
                for i in f["items"]
                if i["fund"] in ("so", "vosms")
            ],
            [
                ("so", 202503, 1350000, 20250425),
                ("vosms", 202504, 300000, 20250526),
                ("vosms", 202505, 300000, 20250625),
            ],
        )

    def test_act_and_contract_have_distinct_dates(self):
        d, m = march()
        act = dict(signedOn=20250331, document="A-1")
        m["serviceAct"] = act
        a = compute(ledger(m))["months"][0]
        self.assertEqual(a["serviceTiming"]["act"], act)
        self.assertEqual(a["serviceTiming"]["so"], 1350000)
        self.assertEqual(result(d)["funds"]["items"][0]["overdue"], 1350000)
        for bad in (
            dict(act, signedOn=20250401),
            dict(act, signedOn=20250332),
            dict(act, document=" "),
        ):
            self.assertEqual(
                compute(ledger(dict(m, serviceAct=bad)))["error"], "invalidServiceAct"
            )
        x = mixed(
            202503,
            30000000,
            10000000,
            facts=dict(
                signedOn=20250320,
                jobFunction=False,
                personalSubordination=False,
                wage=False,
            ),
        )
        x["serviceAct"] = dict(act, signedOn=20250319)
        self.assertEqual(compute(ledger(x))["error"], "invalidServiceAct")
        x["serviceAct"] = act
        d["register"]["employees"][0]["ledger"] = ledger(x)
        f = result(d)["funds"]
        self.assertEqual(f["byFund"]["so"]["amount"], 1800000)
        self.assertNotIn("so", f["pending"][0]["amounts"])

    def test_rounding_decision_affects_only_fee_then_tax_and_net(self):
        def policy(ym, **kwargs):
            return mixed(ym, 60000100, 10000000, **kwargs)

        choice = dict(method="combined", evidence="approved calculation")
        default = compute(ledger(policy(202601)))["months"][0]
        revised = compute(ledger(policy(202601, socialRounding=choice)))["months"][0]
        a, b = default["slip"], revised["slip"]
        c = revised["services"]
        self.assertEqual(
            (c["sharedTotal"], c["combinedTotal"], c["totalSO"]),
            (2975100, 2975000, 2975000),
        )
        self.assertEqual((c["so"], c["roundingGap"], b["so"]), (274900, 100, 2700100))
        self.assertEqual((b["ipn"] - a["ipn"], b["net"] - a["net"]), (10, 90))
        for ym, opt in [
            (202401, {}),
            (202512, dict(socialLimit="separate")),
            (202601, dict(socialRounding=dict(choice, evidence=" "))),
        ]:
            self.assertEqual(
                compute(ledger(policy(ym, **dict(dict(socialRounding=choice), **opt))))[
                    "error"
                ],
                "socialRoundingReview",
            )

    def test_minimum_and_ceiling_change_together(self):
        for ym, limit, fee_so in [
            (202512, "shared", 175000),
            (202512, "separate", 425000),
            (202601, "shared", 175000),
        ]:
            x = mixed(ym, 62222300, 3888900, socialLimit=limit)
            c = compute(ledger(x))["months"][0]["services"]
            self.assertEqual((c["wageBase"], c["sharedBase"]), (56000070, 3499930))
            self.assertEqual((c["totalSO"], c["so"]), (2800100 + fee_so, fee_so))
            self.assertEqual(c["separateTotal"], 3225100 if ym == 202512 else 2975200)

    def test_partial_opv_requires_evidence_and_reconciles_to_actual_deduction(self):
        for ym in (202301, 202307, 202401, 202501, 202601, 202701):
            birth = ym // 100 - 63
            m = split(ym, 31, "ageOnly", 15000000, 15000000)
            m["funds"] = dict(pension=dict(window="start", evidence="P"))
            self.assertEqual(
                compute(ledger(m, birth=birth))["error"], "opvWindowReview"
            )
            m["opvAllocation"] = dict(method="proportional", evidence="split")
            a = compute(ledger(m, birth=birth))["months"][0]
            self.assertEqual(a["slip"]["so"], 472500 if ym < 202501 else 675000)
            audit = a["windowAudit"]
            self.assertEqual(
                (audit["opvForSO"], audit["opvOutsideSO"], audit["socialBase"]),
                (1500000, 1500000, 13500000),
            )
            self.assertEqual(audit["segments"]["opv"], 1500000)
            self.assertEqual(audit["end"]["opv"], 0)
            self.assertEqual(audit["end"]["so"], 0)
            self.assertEqual(audit["end"]["vosms"], 600000)
            self.assertEqual(audit["selected"]["opv"], 3000000)
            self.assertEqual([i["opvForSO"] for i in audit["intervals"]], [1500000, 0])

    def test_documented_parts_and_proportional_cap(self):
        m = split(202601, 31, "retired", 30000000, 480000000)
        m["funds"] = dict(pension=dict(window="start", evidence="P"))

        def calculate(**opts):
            return compute(ledger(dict(m, opvAllocation=opts), birth=1963))

        p = calculate(method="proportional", evidence="P")["months"][0]
        self.assertEqual(
            (p["slip"]["opv"], p["windowAudit"]["opvForSO"]), (42500000, 2500000)
        )
        manual = dict(method="document", amounts=[3000000, 39500000], evidence="A")
        a = calculate(**manual)["months"][0]
        self.assertEqual(a["slip"]["so"], 1350000)
        self.assertEqual(a["windowAudit"]["opvOutsideSO"], 39500000)
        for bad in (
            dict(evidence=" "),
            dict(method="proportional"),
            dict(amounts=[42500000]),
            dict(amounts=[3000001, 39499999]),
            dict(amounts=[3000000, 39500001]),
        ):
            self.assertEqual(
                calculate(**dict(manual, **bad))["error"], "opvWindowReview"
            )

    def test_independent_health_dates_and_disability(self):
        for ym in (202301, 202307, 202401, 202501, 202601, 202701):
            for status in ("student", "group3", "temporary12", "permanent12"):
                m = split(ym, 31, status, 15000000, 15000000)
                m.update(
                    matrix=True,
                    funds=dict(employerHealth=dict(window="end", evidence="F")),
                )
                a = compute(ledger(m))["months"][0]
                audit = a["windowAudit"]
                s = audit["selected"]
                self.assertEqual((s["vosms"], s["oosms"]), (300000, 0))
                self.assertEqual(
                    (audit["segments"]["oosms"], audit["end"]["vosms"]), (450000, 0)
                )
                self.assertEqual(audit["intervals"][0]["bases"]["oosms"], 0)
                self.assertEqual(
                    s["opv"], 1500000 if status == "permanent12" else 3000000
                )
                self.assertEqual(
                    s["opvr"],
                    {2023: 0, 2024: 225000, 2025: 375000, 2026: 525000, 2027: 675000}[
                        ym // 100
                    ]
                    * (1 if status == "permanent12" else 2),
                )
                self.assertGreater(audit["end"]["so"], 0)

    def test_one_total_across_funds_register_zup_and_form(self):
        d = bank_split()
        d["asOf"] = 20260331
        d["register"]["employees"][0]["ledger"]["months"][0]["serviceAct"] = dict(
            signedOn=20260131, document="signed"
        )
        d["funds"] = dict(
            opening=[],
            transfers=[],
            allocations=[
                dict(
                    payment="salary",
                    amounts=dict(opvr=175000, oosms=150000, vosms=100000),
                ),
                dict(payment="fee", amounts=dict(opvr=0, oosms=0, vosms=40000)),
            ],
        )
        r = result(d)
        f = r["forms"][0]
        self.assertEqual(f["lines"]["200.00.008"], [7200, 13500, 13500, 34200])
        self.assertEqual(f["persons"][1]["columns"]["W"], 2700)
        self.assertEqual(r["funds"]["byFund"]["so"]["amount"], 3420000)
        control = (
            "Организация;Подразделение;Физлицо;Договор;Месяц;Начислено;СО;СО всего\n"
            "KZ;D;A;CA;2026-01;160000;4500;7200\n"
            "KZ;D;A;CA;2026-02;300000;13500;13500\n"
            "KZ;D;A;CA;2026-03;300000;13500;13500\n"
        )
        reg = json.loads(register(d["register"], control).stdout)
        self.assertEqual(reg["totals"]["totalSO"], 3420000)
        self.assertEqual(reg["differences"], [])
        altered = json.loads(
            register(d["register"], control.replace("7200", "4500")).stdout
        )
        self.assertEqual(altered["differences"][0]["delta"], -270000)
        d["funds"]["allocations"][1]["amounts"]["so"] = 270000
        self.assertIn("serviceSOByAct", invoke(d).stdout)

    def test_future_act_rejected(self):
        d, m = march()
        d["asOf"] = 20250330
        m.update(serviceAct=dict(signedOn=20250331, document="future"))
        self.assertIn("futureServiceAct", invoke(d).stdout)

    def test_html_discloses_comparisons_and_evidence(self):
        dec = mixed(202512, 62222300, 3888900, socialLimit="separate")
        doc = report(json.dumps(ledger(dec))).stdout
        for text in ("29 751", "32 251"):
            self.assertIn(text, doc)
        x = mixed(
            202601,
            60000100,
            10000000,
            socialRounding=dict(method="combined", evidence="A<B"),
        )
        x["serviceAct"] = dict(signedOn=20260128, document="D<1")
        doc = report(json.dumps(ledger(x))).stdout
        for text in ("29 751", "29 750", "A&lt;B", "D&lt;1", "ВОСМС по выплате"):
            self.assertIn(text, doc)
        y = split(202601, 31, "ageOnly", 15000000, 15000000)
        y.update(
            funds=dict(pension=dict(window="start", evidence="P")),
            opvAllocation=dict(method="proportional", evidence="X<Y"),
        )
        doc = report(json.dumps(ledger(y, birth=1963))).stdout
        for text in (
            "На конец месяца",
            "По датам",
            "ОПВ в базе СО",
            "135 000",
            "X&lt;Y",
        ):
            self.assertIn(text, doc)

    def test_scenarios_do_not_roll_forward(self):
        june = split(202606, 30, "student", 15000000, 15000000)
        june["funds"] = dict(
            health=dict(window="end", evidence="F"),
            employerHealth=dict(window="segments", evidence="D"),
        )
        july = row(202607, status="student", evidence="S")
        a, b = compute(ledger(june, july))["months"]
        self.assertEqual(a["slip"]["oosms"], 450000)
        self.assertEqual(a["slip"]["vosms"], 0)
        plain = compute(
            dict(
                ledger(july), opening=a["slip"]["closing"], openingSource="closed June"
            )
        )
        self.assertEqual(b["slip"], plain["months"][0]["slip"])

    def test_year_end_does_not_move_the_act_or_reapply_the_minimum(self):
        for year, so in [(2023, 0), (2024, 0), (2025, 425000), (2026, 225000)]:
            d = settlement(year * 100 + 12)
            d["asOf"] = (year + 1) * 10000 + 125
            m = d["register"]["employees"][0]["ledger"]["months"][0]
            m.update(
                regime="contract",
                gross=5000000,
                serviceAct=dict(signedOn=year * 10000 + 1231, document="Dec"),
            )
            s = compute(ledger(m))["months"][0]["slip"]
            d["events"] = [
                payday(
                    period=f"{year}-12",
                    date=(year + 1) * 10000 + 106,
                    paidIncome=5000000,
                    ipn=s["ipn"],
                    opv=s["opv"],
                    amount=s["net"],
                )
            ]
            items = result(d)["funds"]["items"]
            self.assertEqual(
                [(i["month"], i["amount"]) for i in items if i["fund"] == "so"],
                [(year * 100 + 12, so)] if so else [],
            )
            self.assertEqual(
                [(i["period"], i["month"]) for i in items if i["fund"] == "vosms"],
                [(year * 100 + 12, (year + 1) * 100 + 1)],
            )
