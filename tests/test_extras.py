"""Public taxes interface. Amounts in tiyn."""

import unittest
from test_payroll import compute
from test_taxes import ledger, row


def line(key, kind, **kw):
    return dict(id=key, kind=kind, document="ref-" + key, **kw)


def collect(*orders, **kw):
    return dict(orders=list(orders), evidence="eligible cash", **kw)


def pension(ym, gross, *orders, **kw):
    return row(
        ym,
        gross,
        status="retired",
        evidence="retirement",
        collection=collect(*orders, **kw),
    )


class Collections(unittest.TestCase):
    def test_first_priority_and_protected_minimum(self):
        child = line("A", "alimony", children=1)
        bank = line("B", "other", amount=5000000)
        month = pension(202601, 8000000, bank, child)
        actual = compute(ledger(month, birth=1950))
        self.assertIn("months", actual)
        m = actual["months"][0]
        self.assertEqual(m["slip"]["net"], 5085100)
        self.assertEqual(m["withheld"], 2914900)
        self.assertEqual(
            [(o["id"], o["taken"], o["remaining"]) for o in m["collection"]["orders"]],
            [("A", 2000000, 0), ("B", 914900, 4085100)],
        )

    def test_priority_proration_and_residual(self):
        a = line("A", "alimony", amount=6000000)
        b = line("B", "injury", amount=3000000)
        for orders in ((b, a), (a, b)):
            m = compute(ledger(pension(202601, 10000001, *orders), birth=1950))[
                "months"
            ][0]
            self.assertEqual(
                [x["taken"] for x in m["collection"]["orders"]], [3333333, 1666667]
            )
            self.assertEqual(m["balance"], 5000001)
        for year, pm in enumerate([40567, 43407, 46228, 50851, 55173], 2023):
            m = compute(
                ledger(
                    pension(year * 100 + 1, pm * 100, line("C", "labor", amount=100)),
                    birth=1950,
                )
            )["months"][0]
            self.assertEqual(m["collection"]["minimum"], pm * 100)
            self.assertEqual(m["collection"]["total"], 0)

    def test_protected_consent_rollover_and_exit(self):
        loan = line("L", "loan", amount=7000000, consent="signed", opening=100)
        dues = line("U", "union", bp=100, consent="signed")
        m = pension(202612, 10000000, loan, excluded=2000000)
        n = pension(
            202701, 10000000, dict(loan, amount=0), dues, dismissal=True, excluded=0
        )
        del n["collection"]["orders"][0]["opening"]
        result = compute(ledger(m, n, birth=1950))
        self.assertIn("months", result)
        x, y = result["months"]
        self.assertEqual(x["collection"]["total"], 4000000)
        self.assertEqual(y["collection"]["orders"][0]["opening"], 3000100)
        self.assertEqual(y["balance"], 6899900)
        self.assertIn("dismissalReview", y["warnings"])
        self.assertEqual(
            compute(ledger(m, row(202701, status="retired", evidence="r"), birth=1950)),
            {"error": "unresolvedOrder"},
        )
        for kind in ["union", "loan", "damage"]:
            m = pension(202601, 8000000, line("x", kind, amount=500))
            self.assertEqual(
                compute(ledger(m, birth=1950)), {"error": "missingConsent"}
            )

    def test_mixed_floor_and_untransferred_child_support(self):
        child = line("A", "alimony", children=2, transferred=100, transferRef="R")
        m = pension(202601, 9000000, child, dismissal=True, excluded=0)
        result = compute(ledger(m, birth=1950))["months"][0]
        self.assertEqual(result["collection"]["orders"][0]["unremitted"], 2999900)
        self.assertIn("alimonyNotice3Days", result["warnings"])
        self.assertIn("alimonyTransfer3Days", result["warnings"])
        m["collection"]["orders"].append(line("B", "labor", amount=3000000))
        self.assertEqual(
            compute(ledger(m, birth=1950)), {"error": "mixedMinimumReview"}
        )


class Earnings(unittest.TestCase):
    def test_piecework_and_contract_supplements(self):
        lines = [
            line("job", "piece", units=25, rate=82000, bp=1000),
            line("k", "kpi", base=100005, bp=1000),
        ]
        for i, kind in enumerate(
            [
                "class",
                "seniority",
                "hazard",
                "region",
                "combine",
                "expand",
                "bonus",
                "aid",
            ]
        ):
            lines.append(line(str(i), kind, amount=10000))
        for year in range(2023, 2028):
            data = row(year * 100 + 5, 0, earnings=lines)
            r = compute(ledger(data))
            self.assertIn("months", r)
            m = r["months"][0]
            self.assertEqual(m["earnings"]["lines"][0]["amount"], 2255000)
            self.assertEqual(
                m["slip"],
                compute(ledger(row(data["month"], 2345001)))["months"][0]["slip"],
            )
        lines.append(lines[0])
        self.assertEqual(compute(ledger(data)), {"error": "duplicateEarning"})

    def test_substitution_by_work_date(self):
        def duty(day):
            return line(
                str(day),
                "substitute",
                date=20260600 + day,
                included=True,
                amount=120000,
            )

        m = compute(ledger(row(202606, earnings=[duty(7), duty(8)])))["months"][0]
        self.assertEqual([r["amount"] for r in m["earnings"]["lines"]], [0, 120000])
        self.assertEqual(
            compute(ledger(row(202607, earnings=[duty(8)]))),
            {"error": "invalidEarningDate"},
        )

    def test_downtime_and_duplicate_time(self):
        for ym, mzp in [
            (202301, 70000),
            (202307, 70000),
            (202501, 85000),
            (202701, 110000),
        ]:

            def idle(k, start, **kw):
                return line(
                    k,
                    k,
                    date=ym * 100 + 4,
                    start=start,
                    stop=start + 120,
                    norm=9600,
                    **kw,
                )

            lines = [
                idle("neutral", 0),
                idle("employer", 120, base=300001),
                idle("worker", 240),
            ]
            r = compute(ledger(row(ym, earnings=lines)))
            self.assertIn("months", r)
            m = r["months"][0]
            self.assertEqual(
                [x["amount"] for x in m["earnings"]["lines"]],
                [mzp * 100 // 80, 150001, 0],
            )
            self.assertEqual("idleActCheck" in m["warnings"], ym >= 202307)
            lines[-1] = idle("worker", 239)
            self.assertEqual(
                compute(ledger(row(ym, earnings=lines))), {"error": "downtimeOverlap"}
            )

    def test_environment_is_health_only_and_occupational_base_is_separate(self):
        for year, mrp in enumerate([3450, 3692, 3932, 4325, 4693], 2023):
            for eco, extra in [
                (line("z", "semey", zone="maximum"), mrp * 175),
                (line("z", "aral", zone="crisis", base=30000000), 9000000),
            ]:
                ym = year * 100 + 1
                m = compute(
                    ledger(
                        row(
                            ym,
                            earnings=[eco],
                            hazardous=30000000 + extra,
                            evidence="scope",
                        )
                    )
                )["months"][0]
                slip = m["slip"]
                self.assertEqual(slip["gross"], 30000000 + extra)
                self.assertEqual(slip["opv"], 3000000)
                self.assertEqual(
                    slip["vosms"], 100 * ((slip["gross"] * 2 + 5000) // 10000)
                )
                self.assertEqual(m["oppv"], (slip["gross"] * 5 + 50) // 100)
                self.assertEqual(
                    slip["taxable"], 27000000 - slip["vosms"] - slip["basic_deduction"]
                )
        self.assertEqual(
            compute(
                ledger(
                    row(
                        202601,
                        earnings=[
                            line("A", "aral", zone="crisis", base=100),
                            line("S", "semey", zone="maximum"),
                        ],
                    )
                )
            ),
            {"error": "zoneReview"},
        )

    def test_aid_annual_cap_by_kind_and_new_code(self):
        a = line("B", "birthAid", amount=40000000)
        b = line("F", "funeral", amount=41000000)
        years = [row(202500 + i, earnings=[a, b]) for i in range(1, 13)]
        years.append(row(202601, earnings=[a, b]))
        r = compute(ledger(*years))
        self.assertIn("months", r)
        x, y, *_, z = r["months"]
        self.assertEqual(x["earnings"]["exempt"], 2 * 94 * 393200)
        self.assertEqual(y["earnings"]["exempt"], 0)
        self.assertEqual(z["earnings"]["exempt"], 94 * 432500)
        self.assertEqual(z["slip"]["opv"], (111000000 - 94 * 432500) // 10)
        self.assertIn("funeralSocialTaxReview", z["warnings"])

    def test_target_net_rounding_cliff_and_low_income(self):
        for year, top in [(2023, 8625000), (2024, 9230000), (2025, 9830000)]:
            ref = compute(ledger(row(year * 100 + 1, top)))["months"][0]["slip"]
            target = ref["net"]
            data = row(year * 100 + 1, 0, targetNet=target)
            res = compute(ledger(data))
            self.assertIn("months", res)
            self.assertEqual(res["months"][0]["slip"], ref)
            data["targetNet"] += 1
            high = compute(ledger(data))["months"][0]
            self.assertGreater(high["topUp"], top + 100000)
            self.assertEqual(high["slip"]["net"], target + 1)
        # At gross 25.00 the medical deduction jumps from zero to a full tenge.
        for target in (2159, 2241, 2249, 2250, 2251):
            expected = next(
                g
                for g in range(3001)
                if g - (g + 5) // 10 - 100 * ((2 * g + 5000) // 10000) >= target
            )
            m = compute(ledger(row(202601, 0, targetNet=target)))["months"][0]
            self.assertEqual(m["topUp"], expected)

    def test_non_cash_is_not_paid_twice_or_included_in_alimony(self):
        lines = [
            line("S", "inKind", amount=500000),
            line("R", "employerPaid", amount=100000),
        ]
        data = row(
            202601,
            0,
            earnings=lines,
            targetNet=10000000,
            collection=collect(line("A", "alimony", children=1)),
        )
        m = compute(ledger(data))["months"][0]
        self.assertEqual(m["earnings"]["noncash"], 600000)
        self.assertEqual(m["collection"]["total"], 2500000)
        self.assertEqual(m["balance"], 7500000)
        self.assertEqual(m["slip"]["gross"], m["withheld"] + m["balance"] + 600000)
        self.assertEqual(
            compute(ledger(row(202601, 0, earnings=lines))),
            {"error": "insufficientCash"},
        )


class Flow(unittest.TestCase):
    def test_unremitted_is_carried_without_second_withholding(self):
        a = line("A", "alimony", amount=1000000)
        m = pension(202601, 9000000, a)
        n = pension(
            202602, 9000000, dict(a, amount=0, transferred=1000000, transferRef="B")
        )
        result = compute(ledger(m, n, birth=1950))
        self.assertIn("months", result)
        x, y = result["months"]
        self.assertEqual(x["balance"], 8000000)
        self.assertEqual(y["balance"], 9000000)
        self.assertEqual(y["collection"]["orders"][0]["priorUnremitted"], 1000000)
        self.assertEqual(y["collection"]["orders"][0]["unremitted"], 0)
        self.assertEqual(
            compute(ledger(m, row(202602, status="retired", evidence="R"), birth=1950)),
            {"error": "unresolvedOrder"},
        )

    def test_remittance_does_not_discharge_wage_debt(self):
        from test_settlement import sample, result, invoke

        data = sample((202601,))
        m = data["register"]["employees"][0]["ledger"]["months"][0]
        m.update(
            collection=collect(
                line(
                    "C", "alimony", amount=1000000, transferred=1000000, transferRef="T"
                )
            )
        )
        self.assertIn("transferEvidence", invoke(data).stdout)
        data["events"] = [
            dict(
                id="T",
                kind="collection",
                person="A",
                order="C",
                period="2026-01",
                date=20260202,
                amount=1000000,
            )
        ]
        r = result(data)
        self.assertEqual(r["totals"]["paid"], 0)
        self.assertEqual(r["totals"]["due"], 22760000)
        self.assertEqual(r["accounts"][0]["collection"]["orders"][0]["unremitted"], 0)
        data["events"][0]["amount"] -= 1
        self.assertIn("transferEvidence", invoke(data).stdout)

    def test_reports_escape_and_aggregate(self):
        from test_report import report
        from test_register import org, invoke
        import json

        data = org()
        q = data["employees"][0]["ledger"]
        q["months"][0].update(
            earnings=[line("<K>", "bonus", amount=500000)],
            collection=collect(line("A", "alimony", children=1)),
        )
        entry = json.loads(invoke(data).stdout)["rows"][0]
        self.assertEqual(entry["collection"]["total"], 6039000)
        for expected, page in enumerate(
            [report(json.dumps(q)), invoke(data, None, "--html")]
        ):
            self.assertEqual(page.returncode, expected, page.stderr)
            self.assertIn("&lt;K&gt;", page.stdout)
            self.assertIn("Алименты", page.stdout)
            self.assertIn("60 390", page.stdout)
            self.assertNotIn("<K>", page.stdout)

    def test_one_time_assistance_protected_even_when_taxable(self):
        for ym in (202301, 202501, 202601, 202701):
            cash = compute(ledger(row(ym)))["months"][0]["slip"]["net"]
            x = row(
                ym,
                earnings=[line("D", "birthAid", amount=1000000)],
                collection=collect(line("A", "alimony", children=1)),
            )
            m = compute(ledger(x))["months"][0]
            self.assertEqual(m["collection"]["cash"], cash)
            self.assertEqual(m["collection"]["total"], (cash + 2) // 4)
            self.assertGreater(m["collection"]["excluded"], 0)

    def test_source_advance_cannot_silently_reduce_a_writ(self):
        from test_payroll import facts

        x = row(
            202612,
            employmentChange=True,
            collection=collect(
                line("A", "alimony", children=3), dismissal=True, excluded=0
            ),
        )
        del x["gross"]
        src = facts("final-pay")
        src["advances"][0][1][0][1] = 18000000
        self.assertEqual(
            compute(ledger(x, source=src)), {"error": "advanceCollectionReview"}
        )

    def test_late_alimony_measured_from_wage_payment(self):
        from test_settlement import sample, result

        data = sample((202601,))
        m = data["register"]["employees"][0]["ledger"]["months"][0]
        m.update(
            collection=collect(
                line(
                    "C", "alimony", amount=1000000, transferred=1000000, transferRef="T"
                )
            )
        )
        data["events"] = [
            dict(
                id="T",
                kind="collection",
                person="A",
                order="C",
                period="2026-01",
                date=20260206,
                amount=1000000,
            ),
            dict(
                id="pay",
                kind="payment",
                person="A",
                period="2026-01",
                date=20260202,
                amount=22760000,
            ),
        ]
        self.assertIn("lateAlimonyReview", result(data)["warnings"])
        data["events"][0]["date"] = 20260205
        self.assertNotIn("lateAlimonyReview", result(data)["warnings"])

    def test_medical_costs_and_correction_share_one_limit_through_2024(self):
        for year, mrp in [(2023, 345000), (2024, 369200)]:
            x = row(
                year * 100 + 1,
                100000000,
                basic=False,
                medical=80 * mrp,
                evidence="M",
                earnings=[line("M", "medicalAid", amount=60 * mrp)],
            )
            y = row(
                year * 100 + 2,
                100000000,
                basic=False,
                earnings=[line("M2", "medicalAid", amount=20 * mrp)],
            )
            a, b = compute(ledger(x, y))["months"]
            self.assertEqual(a["additional"], 34 * mrp)
            self.assertEqual(a["credits"]["medical"], 94 * mrp)
            self.assertEqual(b["earnings"]["exempt"], 0)

    def test_quarter_after_recalculation_and_transfer(self):
        from test_settlement import year_data, result

        data = year_data(2026, 3)
        m = data["register"]["employees"][0]["ledger"]["months"][0]
        m.update(
            earnings=[line("K", "bonus", amount=1000000)],
            collection=collect(
                line(
                    "A", "alimony", amount=1000000, transferred=1000000, transferRef="T"
                )
            ),
        )
        data["events"] = [
            dict(
                id="T",
                kind="collection",
                person="A",
                order="A",
                period="2026-01",
                date=20260202,
                amount=1000000,
            )
        ]
        data["corrections"] = [
            dict(
                id="fix",
                person="A",
                date=20260401,
                month=202601,
                amount=1000000,
                reason="rate",
            )
        ]
        r = result(data)
        self.assertEqual(r["versions"][0]["changes"][0]["delta"]["net"], 792000)
        f = r["forms"][0]["lines"]
        self.assertEqual(f["200.01.001"][0], 320000)
        self.assertEqual(f["200.00.001"][3], 0)
        self.assertEqual(f["200.01.007"][3], 0)

    def test_statutory_ranks_and_internal_debt(self):
        kinds = ["labor", "author", "secured", "budget", "other", "training", "damage"]
        orders = [
            line(
                k, k, amount=1000000, **({"consent": "signed"} if k == "damage" else {})
            )
            for k in kinds
        ]
        m = pension(202601, 11000000, *reversed(orders))
        rows = compute(ledger(m, birth=1950))["months"][0]["collection"]["orders"]
        self.assertEqual([r["kind"] for r in rows], kinds)
        self.assertEqual([r["taken"] for r in rows], [1000000] * 5 + [500000, 0])
        m["collection"]["orders"].append(orders[0])
        self.assertEqual(compute(ledger(m, birth=1950)), {"error": "duplicateOrder"})

    def test_high_progression_target_and_flat_zero(self):
        for year, mrp in [(2026, 432500), (2027, 469300)]:
            target = 9000 * mrp
            m = compute(ledger(row(year * 100 + 1, 0, targetNet=target)))["months"][0]
            self.assertEqual(m["slip"]["net"], target)
            self.assertGreater(m["slip"]["taxable"], 8500 * mrp)
            prev = compute(ledger(row(year * 100 + 1, m["topUp"] - 1)))["months"][0]
            self.assertLess(prev["slip"]["net"], target)
            x = row(
                year * 100 + 1,
                earnings=[line("X", "bonus", amount=123)],
                targetNet=1000,
            )
            self.assertEqual(compute(ledger(x))["months"][0]["topUp"], 0)

    def test_aid_opening_and_evidence(self):
        m = row(202411, earnings=[line("A", "birthAid", amount=2500000)])
        self.assertEqual(compute(ledger(m)), {"error": "missingAidOpening"})
        used = dict(birthAid=94 * 369200 - 100, medicalAid=0, funeral=0)
        r = compute(ledger(m, aidOpening=used, openingSource="YTD"))
        self.assertEqual(r["months"][0]["earnings"]["exempt"], 100)

    def test_2023_asset_recovery_date(self):
        for date in (20230723, 20230724):
            order = line("X", "assetRecovery", date=date, amount=400000)
            r = compute(ledger(row(202307, collection=collect(order))))
            if date == 20230723:
                self.assertEqual(r, {"error": "invalidOrderDate"})
            else:
                self.assertEqual(
                    r["months"][0]["collection"]["orders"][0]["priority"], 4
                )

    def test_basic_share_excludes_one_time_incentives(self):
        mix = dict(base=7500000, oneTime=5000000, evidence="salary structure")
        x = row(
            202301, 7500000, payMix=mix, earnings=[line("B", "bonus", amount=7500000)]
        )
        m = compute(ledger(x))["months"][0]
        self.assertNotIn("basicShareReview", m["warnings"])
        mix["base"] -= 1
        m = compute(ledger(x))["months"][0]
        self.assertIn("basicShareReview", m["warnings"])
        mix["oneTime"] = 15000000
        self.assertEqual(compute(ledger(x)), {"error": "invalidPayMix"})
