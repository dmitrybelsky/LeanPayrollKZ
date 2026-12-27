"""P22 and P23, public JSON and statement interfaces. All amounts are tiyn."""

import unittest
from test_payroll import compute, facts
from test_taxes import ledger, row
from test_extras import line
from test_p20_21 import family


def claim(date):
    f = family(
        date, days=126, supplement=dict(average=11200000, award=4200000, document="D")
    )
    f["history"] = [
        dict(
            month=(date // 100 - 1 if date // 100 % 100 > 1 else date // 100 - 89),
            payer="A",
            base=12000000,
        )
    ]
    return f


class Matrix(unittest.TestCase):
    def test_maternity_is_pensionable_even_when_ipn_exempt(self):
        for date, opvr in [
            (20230101, 0),
            (20230701, 0),
            (20240927, 555000),
            (20240928, 488544),
            (20250101, 807040),
            (20260101, 1295000),
            (20270101, 1665000),
        ]:
            with self.subTest(date=date):
                r = compute(ledger(row(date // 100, familyClaim=claim(date))))[
                    "months"
                ][0]["slip"]
                self.assertEqual((r["opv"], r["opvr"]), (3700000, opvr))

    def test_each_payment_has_eight_independent_objects(self):
        x = row(
            202601,
            30000000,
            matrix=True,
            earnings=[
                line("E", "aral", zone="crisis", base=10000000),
                line("B", "birthAid", amount=1000000),
                line("F", "funeral", amount=1000000),
            ],
            expenses=[
                dict(
                    id="T",
                    kind="domestic",
                    date=20260104,
                    firstDay=20260104,
                    amount=3000000,
                    evidence="T",
                )
            ],
            hazardous=20000000,
            evidence="J",
        )
        res = compute(ledger(x))
        self.assertIn("months", res)
        m = res["months"][0]
        matrix = m["matrix"]
        parts = {item["id"]: item["bases"] for item in matrix["lines"]}
        self.assertEqual(
            parts["E"],
            dict(
                ipn=0, opv=0, opvr=0, oppv=0, vosms=3000000, oosms=3000000, so=0, sn=0
            ),
        )
        self.assertEqual(parts["T"]["so"], 405000)
        self.assertEqual(parts["B"]["opv"], 1000000)
        self.assertEqual((parts["F"]["sn"], parts["F"]["ipn"]), (1000000, 0))
        self.assertEqual(
            matrix["totals"],
            dict(
                ipn=31405000,
                opv=31405000,
                opvr=31405000,
                oppv=20000000,
                vosms=34405000,
                oosms=34405000,
                so=31405000,
                sn=32405000,
            ),
        )
        self.assertEqual(
            (m["slip"]["opv"], m["slip"]["vosms"], m["oppv"]),
            (3140500, 688100, 1000000),
        )

    def test_professional_excludes_zone_through_both_codes(self):
        for month in (202301, 202307, 202401, 202501, 202601, 202701):
            x = row(
                month,
                30000000,
                hazardous=30000001,
                evidence="H",
                earnings=[line("E", "semey", zone="maximum")],
            )
            self.assertEqual(compute(ledger(x)), {"error": "invalidHazardousBase"})

    def test_contract_and_combined_month_separate_social_objects(self):
        for year in range(2023, 2028):
            x = row(
                year * 100 + 1, 30000000, matrix=True, regime="contract", basic=False
            )
            r = compute(ledger(x))
            self.assertIn("months", r)
            b = r["months"][0]["matrix"]["totals"]
            self.assertEqual(
                (b["so"], b["oosms"], b["opvr"], b["sn"]),
                (30000000 if year >= 2025 else 0, 0, 0, 0),
            )
        q = facts("ext-mixed")
        q["months"][0]["matrix"] = True
        m = compute(q)["months"][0]
        self.assertEqual(m["matrix"]["gross"], m["slip"]["gross"])
        self.assertEqual(m["matrix"]["lines"][-1]["kind"], "services")

    def test_rotation_training_and_relocation_in_one_month(self):
        def exp(k, day, **kw):
            return dict(
                id=k + str(day),
                date=20260100 + day,
                kind=k,
                amount=3000000,
                evidence="bill",
                **kw,
            )

        x = row(
            202601,
            matrix=True,
            expenses=[
                exp("rotationMeal", 1),
                exp("rotationHousing", 1),
                exp("commute", 1),
                exp("ppe", 1),
                exp("uniform", 1),
                exp("tuition", 1),
                exp("relocationRent", 30, firstDay=20260101),
                exp("relocationRent", 31, firstDay=20260101),
            ],
        )
        r = compute(ledger(x))
        self.assertIn("months", r)
        m = r["months"][0]
        self.assertEqual(m["matrix"]["totals"]["ipn"], 33405000)
        self.assertEqual((m["slip"]["opv"], m["slip"]["gross"]), (3340500, 54000000))
        x["expenses"].append(exp("rotationMeal", 1))
        self.assertEqual(compute(ledger(x)), {"error": "duplicateDay"})

    def test_hub_citizen_exempt_ipn_and_health_but_pension_and_social(self):
        for year in range(2023, 2028):
            x = row(
                year * 100 + 1,
                0,
                matrix=True,
                basic=False,
                earnings=[line("H", "hubCitizen", amount=30000000)],
            )
            r = compute(ledger(x))
            self.assertIn("months", r)
            m = r["months"][0]
            b = m["matrix"]["totals"]
            self.assertEqual(
                (b["ipn"], b["vosms"], b["opv"], b["so"], b["sn"]),
                (0, 0, 30000000, 30000000, 30000000),
            )
            s = m["slip"]
            self.assertEqual(
                (s["ipn"], s["vosms"], s["opv"], s["net"]), (0, 0, 3000000, 27000000)
            )
            self.assertEqual(s["sn"], 1620000)

    def test_wage_kinds_in_register_and_report(self):
        from test_register import invoke, person
        import json

        a = person("A", 0)
        kinds = [
            "salary",
            "night",
            "holiday",
            "overtime",
            "vacation",
            "unusedLeave",
            "sick",
            "average",
            "rotationTravel",
            "severance",
            "hubCitizen",
        ]
        a["ledger"]["months"] = [
            row(
                202601,
                0,
                matrix=True,
                earnings=[line(k, k, amount=10000000) for k in kinds],
            )
        ]
        org = dict(organization="K", employees=[a])
        r = json.loads(invoke(org).stdout)
        self.assertIn("rows", r)
        self.assertEqual(r["rows"][0]["matrix"]["totals"]["opv"], 110000000)
        self.assertEqual(r["rows"][0]["matrix"]["totals"]["ipn"], 100000000)
        self.assertIn("Матрица облагаемости", invoke(org, None, "--html").stdout)


def account(fund="sn", ym=202601, amount=14600000, **extra):
    return dict(
        person="A", fund=fund, period=ym, month=ym, amount=amount, events=[], **extra
    )


def funds(*items, date=20260228, **kw):
    return compute(dict(mode="funds", asOf=date, items=list(items), **kw))


class FundLedger(unittest.TestCase):
    def test_payment_day_counts_against_old_principal(self):
        x = account()
        x["events"] = [dict(id="P1", kind="pay", amount=7300000, date=20260227)]
        q = funds(x)
        self.assertIn("items", q)
        r = q["items"][0]
        self.assertEqual(
            (r["deadline"], r["debt"], r["overdue"], r["penalty"]),
            (20260225, 7300000, 7300000, 22500),
        )
        self.assertEqual(
            [(s["days"], s["principal"], s["rateBP"]) for s in r["segments"]],
            [(2, 14600000, 1800), (1, 7300000, 1800)],
        )

    def test_calendar_rate_cut_and_horizontal_monitoring(self):
        r = funds(account(ym=202307), date=20230828)["items"][0]
        self.assertEqual(
            [(v["first"], v["last"], v["rateBP"]) for v in r["segments"]],
            [(20230826, 20230827, 1675), (20230828, 20230828, 1650)],
        )
        self.assertEqual(r["penalty"], 25000)
        for ym, deadline in [
            (202301, 20230227),
            (202402, 20240326),
            (202502, 20250326),
            (202602, 20260326),
            (202609, 20261027),
            (202702, 20270325),
        ]:
            self.assertEqual(
                funds(account(ym=ym), date=deadline)["items"][0]["deadline"], deadline
            )
        r = funds(account(), account("opv"), monitoring="monitoring-act")
        self.assertIn("items", r)
        self.assertEqual([x["penalty"] for x in r["items"]], [14040, 27000])

    def test_prepayment_credit_offsets_refund_and_penalty_paid(self):
        a, b = account(), account(ym=202602)
        a["events"] = [
            dict(id="P", kind="pay", date=20260227, amount=15000000),
            dict(id="R", kind="refund", date=20260228, amount=100000),
            dict(id="C", kind="offsetOut", date=20260228, amount=200000),
            dict(id="F", kind="penaltyPay", date=20260228, amount=15000),
        ]
        b["events"] = [dict(id="C", kind="offsetIn", date=20260228, amount=200000)]
        r = funds(a, b)
        self.assertIn("items", r)
        i, j = r["items"]
        self.assertEqual(
            (i["overpaid"], i["penalty"], i["penaltyDebt"], j["debt"], j["overdue"]),
            (100000, 18000, 3000, 14400000, 0),
        )
        self.assertEqual(funds(a), {"error": "unpairedOffset"})
        a["events"][1]["amount"] = 400001
        self.assertEqual(funds(a, b), {"error": "insufficientCredit"})
        self.assertEqual(funds(b, b), {"error": "duplicateFundItem"})

    def test_future_rate_is_explicit_and_dated(self):
        x = account(ym=202701)
        self.assertEqual(funds(x, date=20270227), {"error": "rateHistoryRequired"})
        patch = dict(
            through=20270227,
            document="scenario",
            rates=[[20261227, 1500], [20270227, 1400]],
        )
        r = funds(x, date=20270227, extension=patch)
        self.assertIn("items", r)
        self.assertEqual(r["items"][0]["penalty"], 14500)
        patch["rates"][0][0] = 20261226
        self.assertEqual(
            funds(x, date=20270227, extension=patch), {"error": "invalidRates"}
        )


def settlement(ym=202601):
    from test_settlement import sample

    d = sample([ym])
    d.update(asOf=20260328, funds=dict(opening=[], transfers=[], allocations=[]))
    return d


def payday(**kw):
    from test_settlement import pay

    return pay(
        **dict(
            dict(
                period="2026-01",
                date=20260205,
                amount=23760000,
                ipn=2640000,
                opv=3000000,
                paidIncome=30000000,
            ),
            **kw,
        )
    )


class FundsReport(unittest.TestCase):
    def test_unpaid_then_paid_all_funds_including_professional(self):
        from test_settlement import result

        d = settlement()
        d["register"]["employees"][0]["ledger"]["months"][0].update(
            hazardous=20000000, evidence="H"
        )
        r = result(d)
        self.assertIn("funds", r)
        self.assertEqual({i["fund"] for i in r["funds"]["items"]}, {"sn", "so"})
        self.assertEqual(r["funds"]["pending"][0]["amounts"]["oppv"], 1000000)
        d["events"] = [payday()]
        f = result(d)["funds"]
        self.assertFalse(f["pending"])
        self.assertEqual(len(f["items"]), 8)
        for i in f["items"]:
            self.assertEqual(
                i["deadline"], 20260225 if i["fund"] in ("so", "sn") else 20260326
            )
        self.assertEqual(f["byFund"]["opv"]["penalty"], 3699)

    def test_split_payday_requires_proven_amounts_and_keeps_two_clocks(self):
        from test_settlement import result, invoke

        d = settlement()
        d["events"] = [
            payday(amount=11880000, paidIncome=15000000, ipn=1320000, opv=1500000)
        ]
        self.assertIn("fundAllocationRequired", invoke(d).stdout)
        d["funds"]["allocations"] = [
            dict(payment="p1", amounts=dict(vosms=300000, oosms=450000, opvr=525000))
        ]
        f = result(d)["funds"]
        self.assertEqual(f["pending"][0]["amounts"]["opv"], 1500000)
        self.assertEqual(f["byFund"]["opvr"]["amount"], 525000)
        d["events"].append(
            payday(
                id="p2",
                date=20260301,
                amount=11880000,
                paidIncome=15000000,
                ipn=1320000,
                opv=1500000,
            )
        )
        f = result(d)["funds"]
        self.assertEqual(
            [x["deadline"] for x in f["items"] if x["fund"] == "opv"],
            [20260326, 20260427],
        )
        self.assertFalse(f["pending"])
        d["funds"]["allocations"][0]["amounts"]["opvr"] = 1050001
        self.assertIn("fundAllocationMismatch", invoke(d).stdout)

    def test_act_so_and_receipt_based_gph_and_no_duplicate_ep_shares(self):
        from test_settlement import result

        for year in range(2023, 2028):
            d = settlement(year * 100 + 1)
            d["asOf"] = year * 10000 + 220
            x = d["register"]["employees"][0]["ledger"]["months"][0]
            x.update(regime="contract")
            s = compute(ledger(x))["months"][0]["slip"]
            self.assertEqual([i["fund"] for i in result(d)["funds"]["items"]],
                             ["so"] if year >= 2025 else [])
            d["events"] = [
                payday(
                    period=f"{year}-01",
                    date=year * 10000 + 205,
                    ipn=s["ipn"],
                    amount=s["net"],
                )
            ]
            f = result(d)["funds"]
            self.assertEqual("so" in f["byFund"], year >= 2025)
            self.assertTrue(all(i["month"] == year * 100 + (1 if i["fund"] == "so" else 2)
                                for i in f["items"]))
        d = settlement()
        q = facts("tax-single")
        d["register"]["employees"][0]["ledger"] = q
        f = result(d)["funds"]
        self.assertEqual(set(f["byFund"]), {"ep"})
        self.assertEqual(
            f["byFund"]["ep"]["amount"], compute(q)["months"][0]["single"]["due"]
        )
        self.assertEqual(f["pending"][0]["amounts"], {"oppv": 1000000})

    def test_bank_lots_do_not_cross_net_and_offset_needs_a_document(self):
        from test_settlement import result, invoke

        d = settlement()
        d["funds"]["opening"] = [
            dict(person="B", period=202512, month=202512, fund="sn", amount=1000000)
        ]
        a = dict(person="A", period=202601, month=202601)
        b = dict(person="B", period=202512, month=202512)
        t = d["funds"]["transfers"]
        t.append(
            dict(
                id="bank",
                fund="sn",
                date=20260225,
                kind="pay",
                amount=2500000,
                parts=[dict(a, amount=2000000), dict(b, amount=500000)],
            )
        )
        f = result(d)["funds"]["byFund"]["sn"]
        self.assertEqual((f["overpaid"], f["debt"]), (416000, 500000))
        t.append(
            dict(
                id="offset-act",
                fund="sn",
                date=20260226,
                kind="offset",
                amount=300000,
                source=a,
                target=b,
            )
        )
        t.append(
            dict(
                id="bank-return",
                fund="sn",
                date=20260227,
                kind="refund",
                amount=100000,
                parts=[dict(a, amount=100000)],
            )
        )
        f = result(d)["funds"]["byFund"]["sn"]
        self.assertEqual((f["overpaid"], f["debt"]), (16000, 200000))
        t[0]["amount"] += 1
        self.assertIn("unbalancedFundDocument", invoke(d).stdout)
        t[0]["amount"] -= 1
        t[0]["parts"][0]["person"] = "C"
        self.assertIn("unknownFundItem", invoke(d).stdout)

    def test_existing_remit_and_return_do_not_duplicate_withholding(self):
        from test_settlement import result, invoke

        d = settlement()
        d["events"] = [
            payday(),
            dict(kind="remit", id="R", month="2026-02", date=20260320, amount=2640000),
        ]
        self.assertEqual(result(d)["funds"]["byFund"]["ipn"]["debt"], 0)
        d["events"].append(
            payday(
                id="reverse",
                kind="return",
                date=20260324,
                reference="p1",
                amount=11880000,
                ipn=1320000,
                opv=1500000,
                paidIncome=15000000,
            )
        )
        d["funds"]["allocations"] = [
            dict(
                payment="reverse", amounts=dict(vosms=300000, oosms=450000, opvr=525000)
            )
        ]
        f = result(d)["funds"]
        self.assertEqual(f["byFund"]["ipn"]["overpaid"], 1320000)
        self.assertEqual(f["pending"][0]["amounts"]["opvr"], 525000)
        d["funds"]["transfers"] = [
            dict(
                id="R", date=20260320, kind="pay", fund="ipn", amount=2640000, parts=[]
            )
        ]
        self.assertIn("duplicateFundDocument", invoke(d).stdout)

    def test_new_tax_payment_reconciles_old_cash_and_html(self):
        from test_settlement import result, invoke

        d = settlement()
        d["events"] = [payday()]
        d["funds"]["transfers"] = [
            dict(
                id="IB",
                fund="ipn",
                kind="pay",
                date=20260326,
                amount=2640000,
                parts=[dict(person="A", period=202601, month=202602, amount=2640000)],
            )
        ]
        r = result(d)
        self.assertEqual(r["cash"]["2026-02"]["outstanding"], 0)
        self.assertEqual(r["remittedByDate"], {"2026-03": 2640000})
        self.assertEqual(r["funds"]["byFund"]["ipn"]["penalty"], 0)
        html = invoke(d, "--html").stdout
        self.assertIn("Расчёты с бюджетом и фондами", html)
        self.assertIn("Периоды начисления пени", html)


class FundSafety(unittest.TestCase):
    def test_no_zero_extension(self):
        ext = dict(through=20261228, document="x", rates=[[20261227, 0]])
        self.assertEqual(
            funds(account(ym=202611), date=20261228, extension=ext),
            {"error": "invalidRates"},
        )

    def test_legal_trigger(self):
        for i in [
            account("opvr", 202312),
            dict(account(), month=202602),
            dict(account("ep"), month=202602),
        ]:
            self.assertEqual(funds(i), {"error": "invalidFundItem"})

    def test_offsets_change_account_but_not_pension_owner(self):
        a, b = account("opv"), dict(account("opv"), person="B")
        a["events"] = [
            dict(id="P", kind="pay", date=20260227, amount=15000000),
            dict(id="X", kind="offsetOut", date=20260228, amount=100000),
        ]
        b["events"] = [dict(a["events"][1], kind="offsetIn")]
        self.assertEqual(funds(a, b), {"error": "invalidOffset"})
        a["events"] += b["events"]
        self.assertEqual(funds(a), {"error": "invalidOffset"})

    def test_standalone_html(self):
        from test_report import report
        import json

        r = report(json.dumps(facts("fund-interest")))
        self.assertEqual(r.returncode, 0, r.stderr)
        for value in ("Периоды начисления пени", "73 000", "225", "20260225"):
            self.assertIn(value, r.stdout)

    def test_downward_revision_keeps_deposit_and_rebuilds_debt(self):
        from test_settlement import result

        d = settlement()
        d["corrections"] = [
            dict(
                id="C",
                person="A",
                date=20260301,
                month=202601,
                amount=-1000000,
                reason="fix",
            )
        ]
        d["funds"]["transfers"] = [
            dict(
                id="prev",
                date=20260225,
                kind="pay",
                fund="sn",
                amount=1584000,
                parts=[dict(person="A", period=202601, month=202601, amount=1584000)],
            )
        ]
        r = result(d)["funds"]
        self.assertEqual(r["byFund"]["sn"]["overpaid"], 52800)
        for g, key in [("byPerson", "A"), ("byPeriod", "202601")]:
            self.assertEqual(
                (r[g][key]["paid"], r[g][key]["overpaid"]), (1584000, 52800)
            )


class MatrixProfiles(unittest.TestCase):
    def matrix(self, q):
        q["months"][0]["matrix"] = True
        m = compute(q)
        self.assertIn("months", m)
        return m["months"][0]["matrix"]

    def test_segment_rules_reuse_verified_windows(self):
        q = facts("ext-split")
        r = self.matrix(q)
        self.assertEqual([part["bases"]["opv"] for part in r["lines"]], [9000000, 0])
        self.assertEqual(r["totals"]["so"], 30000000)
        q["months"][0]["funds"] = {"pension": dict(window="start", evidence="E")}
        self.assertEqual(self.matrix(q)["totals"]["opv"], 30000000)

    def test_foreign_treaty_threshold_changes_only_ipn(self):
        q = facts("ext-cn")
        b = self.matrix(q)["totals"]
        self.assertEqual((b["ipn"], sum(b.values())), (30000000, 30000000))
        q["months"][0]["crossBorder"]["treaty"]["stays"][0][1] = 20260701
        self.assertEqual(sum(self.matrix(q)["totals"].values()), 0)

    def test_special_social_tax_and_branches(self):
        for regime in ["entrepreneur", "farm", "simplified", "specialized"]:
            r = self.matrix(ledger(row(202601, regime=regime, evidence="act")))
            self.assertEqual(r["totals"]["sn"], 0)
        b = self.matrix(facts("tax-single"))["totals"]
        self.assertEqual((b["sn"], b["oppv"]), (0, 20000000))
        r = self.matrix(facts("branches"))
        self.assertEqual([part["amount"] for part in r["lines"]], [120000000, 80000000])


class NoncashAndCorrections(unittest.TestCase):
    def test_employer_provision_is_not_cash(self):
        for year in range(2023, 2028):
            x = row(year * 100 + 1, matrix=True)
            ref = compute(ledger(x))["months"][0]["slip"]
            x["expenses"] = [
                dict(
                    id="P",
                    kind="ppe",
                    amount=200000,
                    date=year * 10000 + 101,
                    evidence="delivery",
                    direct=True,
                )
            ]
            r = compute(ledger(x))
            self.assertIn("months", r)
            a = r["months"][0]
            self.assertEqual(a["matrix"]["totals"]["ipn"], 30000000)
            self.assertEqual(a["slip"]["net"], ref["net"])
            self.assertEqual(
                a["slip"]["gross_plus_employer"], ref["gross_plus_employer"] + 200000
            )

    def test_professional_payment_via_corporation_from_2024(self):
        for year, amount in enumerate(
            [4056700, 4340700, 4622800, 5085100, 5517300], 2023
        ):
            x = row(
                year * 100 + 1,
                0,
                matrix=True,
                expenses=[
                    dict(
                        id="P",
                        kind="occupationalBenefit",
                        amount=amount,
                        date=year * 10000 + 101,
                        evidence="award",
                        direct=True,
                    )
                ],
            )
            r = compute(ledger(x, birth=1968))
            if year == 2023:
                self.assertEqual(r, {"error": "professionalPaymentReview"})
                continue
            self.assertIn("months", r)
            a = r["months"][0]
            self.assertEqual(sum(a["matrix"]["totals"].values()), 0)
            self.assertEqual(a["slip"]["net"], 0)
            self.assertIn("professionalPaymentReview", a["warnings"])
            x["expenses"][0]["amount"] += 1
            self.assertEqual(
                compute(ledger(x, birth=1968)), {"error": "professionalPaymentReview"}
            )

    def test_full_payment_revised_after_bank_receipt(self):
        from test_settlement import result

        d = settlement()
        d["events"] = [payday()]
        d["funds"]["transfers"] = [
            dict(
                id="OP",
                date=20260320,
                kind="pay",
                fund="opv",
                amount=3000000,
                parts=[dict(person="A", period=202601, month=202602, amount=3000000)],
            )
        ]
        d["corrections"] = [
            dict(
                id="C",
                person="A",
                date=20260327,
                month=202601,
                amount=-1000000,
                reason="fix",
            )
        ]
        r = result(d)
        self.assertIn("fundRevisionReview", r["warnings"])
        f = r["funds"]
        self.assertEqual(f["byFund"]["opv"]["overpaid"], 100000)
        self.assertEqual(f["byFund"]["opv"]["penalty"], 0)
        self.assertEqual(f["restatements"][0]["payment"], "p1")
        self.assertEqual(r["cash"]["2026-02"]["opv"], 3000000)


class PenaltyOracle(unittest.TestCase):
    def test_leap_day_year_boundary_and_partial_payment_daily_reference(self):
        from datetime import date, timedelta
        from fractions import Fraction

        x = account(ym=202312, amount=100000003)
        x["events"] = [
            dict(kind="pay", date=20240229, id="leap", amount=79000000),
            dict(kind="pay", date=20240301, id="close", amount=21000003),
        ]
        item = funds(x, date=20240305)["items"][0]
        day = date(2024, 1, 26)
        exact = Fraction()
        while day <= date(2024, 3, 1):
            bp = 1525 if day < date(2024, 2, 26) else 1475
            principal = 100000003 if day <= date(2024, 2, 29) else 21000003
            exact += Fraction(principal * bp * 125, 365 * 10000 * 100)
            day += timedelta(days=1)
        self.assertEqual(item["penalty"], int(exact + Fraction(1, 2)))
        self.assertEqual(item["debt"], 0)
        self.assertEqual(sum(t["days"] for t in item["segments"]), 36)

    def test_monitoring_changes_only_from_first_january(self):
        x = account("ipn", 202511)
        r = funds(x, monitoring="act", date=20260102)["items"][0]
        self.assertEqual(
            [(s["days"], s["multiplierBP"]) for s in r["segments"]],
            [(6, 12500), (2, 6500)],
        )
        self.assertEqual(r["penalty"], 63360)
