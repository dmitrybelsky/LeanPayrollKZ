"""Public JSON, payroll and reporting contracts, 2023–27. Money in tiyn."""

import json
import unittest

from test_payroll import compute, facts
from test_taxes import row, ledger


def book(start=20230101, as_of=20231231, **kw):
    return dict(
        dict(
            mode="leaveBook",
            start=start,
            asOf=as_of,
            annual=24,
            rounding="nearest",
            evidence="POL-1",
            absences=[],
            vacations=[],
        ),
        **kw,
    )


class Service(unittest.TestCase):
    def test_work_year_extends_only_for_excluded_days(self):
        b = book(
            as_of=20240110,
            absences=[
                dict(kind="maternity", start=20230201, end=20230606, document="M"),
                dict(kind="care", start=20230607, end=20230614, document="C"),
                dict(kind="unpaid", start=20240102, end=20240103, document="U"),
            ],
        )
        r = compute(b)
        self.assertIn("years", r)
        self.assertEqual(
            (r["years"][0]["through"], r["excluded"], r["available"]),
            (20240110, 10, 24),
        )
        self.assertEqual(len(r["years"]), 1)
        b = book(20240229, 20250228)
        self.assertEqual(compute(b)["available"], 24)

    def test_vacation_fifo_carry_and_reserve(self):
        b = book(
            as_of=20241231,
            opening=4,
            additions=[dict(kind="disability12", days=6, document="D")],
            vacations=[dict(id="V", start=20230320, days=14)],
            reserve=dict(
                rate=1000000, burdenBP=1200, opening=10000000, evidence="IAS19"
            ),
        )
        r = compute(b)
        self.assertIn("available", r)
        self.assertEqual((r["available"], r["used"], r["carry"]), (50, 14, 20))
        self.assertEqual(r["vacations"][0]["through"], 20230405)
        self.assertEqual([y["remaining"] for y in r["years"]], [20, 30])
        self.assertEqual(
            (r["reserve"]["total"], r["reserve"]["change"]), (56000000, 46000000)
        )
        b["additions"][0]["days"] = 5
        self.assertEqual(compute(b), {"error": "invalidAdditionalLeave"})

    def test_interruption_recall_and_advance(self):
        v = dict(id="A", start=20230109, days=14, request="R")
        b = book(
            as_of=20230131,
            vacations=[v],
            absences=[dict(kind="sick", start=20230110, end=20230111, document="L")],
        )
        r = compute(b)
        self.assertEqual((r["used"], r["advanced"], r["deferred"]), (12, 10, 2))
        v.pop("request")
        self.assertEqual(compute(b), {"error": "transferRequestRequired"})
        b["absences"] = []
        v["recall"] = dict(date=20230116, consent="C", decision="carry", eligible=True)
        self.assertEqual(compute(b)["deferred"], 7)
        v["recall"]["decision"] = "pay"
        r = compute(b)
        self.assertEqual(
            (r["used"], r["compensated"], r["deferred"], r["advanced"]), (7, 7, 0, 12)
        )
        b["additions"] = [dict(kind="hazard", days=6, document="D")]
        self.assertEqual(compute(b), {"error": "recallForbidden"})

    def test_no_manual_days_at_termination(self):
        src = facts("final-pay")
        b = src["benefits"]
        b["leaveBook"] = book(20261101, 20261218, opening=4)
        termination = b["events"][0]["termination"]
        self.assertEqual(compute(src), {"error": "duplicateUnusedDays"})
        del termination["unused"]
        r = compute(src)
        self.assertIn("leaveBook", r)
        self.assertEqual(r["leaveBook"]["available"], 7)
        self.assertEqual(r["events"], compute(facts("final-pay"))["events"])
        m = row(202612, employmentChange=True)
        del m["gross"]
        self.assertEqual(
            compute(ledger(m, source=src))["months"][0]["slip"]["gross"], 28936827
        )


def family(date, kind="birth", **kw):
    return dict(mode="family", date=date, kind=kind, evidence="GFSS", history=[], **kw)


class Family(unittest.TestCase):
    def test_real_2025_cutover_multiple_payers(self):
        for day, days, gross in [
            (7, 126, 336000000),
            (8, 126, 249900000),
            (8, 140, 279650000),
        ]:
            data = family(20250400 + day, days=days)
            data["history"] = [
                dict(month=m, payer=p, base=40000000)
                for p in "AB"
                for m in [*range(202404, 202413), 202501, 202502, 202503]
            ]
            r = compute(data)
            self.assertIn("gross", r)
            self.assertEqual((r["gross"], r["net"]), (gross, gross * 9 // 10))

    def test_care_minimum_cap_and_gaps(self):
        for ym, mrp in [(20230101, 3450), (20250101, 3932), (20270101, 4325)]:
            f = family(ym, kind="care", child=1, claimant="mother")
            r = compute(f)
            self.assertEqual(r["source"], "budget")
            self.assertEqual(r["net"], ((mrp * 576 + 99) // 100) * 100)
        f = family(20260131, kind="care", child=2, claimant="parent")
        f["history"] = [
            dict(month=202500 + i, payer="A", base=40000000) for i in range(1, 13)
        ]
        self.assertEqual(compute(f)["net"], 7200000)
        f["history"] += [
            dict(month=202500 + i, payer=p, base=40000000)
            for p in "BCD"
            for i in range(1, 13)
        ]
        self.assertEqual(compute(f)["gross"], 23800000)
        f.update(date=20270131, history=[])
        self.assertEqual(compute(f), {"error": "claimantReview"})

    def test_late_previous_month_adoption_and_topup(self):
        f = family(
            20260601,
            kind="adoption",
            birth=20260511,
            supplement=dict(average=10000000, award=4000000, document="act"),
        )
        f["history"] = [
            dict(month=m, payer="A", base=42000000, received=20260604)
            for m in [202604, 202605]
        ]
        r = compute(f)
        self.assertEqual(
            (r["days"], r["gross"], r["supplement"]), (35, 4200000, 6000000)
        )
        self.assertIn("lateContributionReview", r["warnings"])
        self.assertIn("awardDifference", r["warnings"])
        self.assertEqual(r["net"], 3780000)

    def test_only_contractual_difference_enters_payroll(self):
        for year, mrp in enumerate([345000, 369200, 393200, 432500, 469300], 2023):
            f = family(
                year * 10000 + 101,
                days=126,
                supplement=dict(average=11200000, award=4200000, document="agreement"),
            )
            f["history"] = [dict(month=(year - 1) * 100 + 12, payer="A", base=12000000)]
            q = ledger(row(year * 100 + 1, 30000000, familyClaim=f))
            r = compute(q)
            self.assertIn("months", r)
            m = r["months"][0]
            self.assertEqual(m["slip"]["gross"], 37000000)
            self.assertEqual(m["familyClaim"]["exempt"], 12 * mrp)
            self.assertEqual(m["slip"]["opv"], (37000000 - 12 * mrp) // 10)


def split_month(ym=202601):
    x = row(ym, basic=False)
    del x["gross"]
    x["contracts"] = [
        dict(contract="CA", department="D", gross=120000000),
        dict(contract="CB", department="E", gross=80000000),
    ]
    return x


class Contracts(unittest.TestCase):
    def test_share_one_cap_exact_and_stable(self):
        x = split_month()
        r = compute(ledger(x))
        self.assertIn("months", r)
        m = r["months"][0]
        self.assertEqual(m["slip"]["vosms"], 3400000)
        a, b = m["allocations"]
        self.assertEqual([a["vosms"], b["vosms"]], [2040000, 1360000])
        self.assertEqual((a["ipn"], a["net"]), (10596000, 95364000))
        self.assertEqual(a["net"] + b["net"], m["slip"]["net"])
        x["contracts"].reverse()
        self.assertEqual(compute(ledger(x))["months"][0]["allocations"], [a, b])

    def test_transfer_occupational_base_and_each_order(self):
        from test_extras import collect, line

        x = split_month(202402)
        x["contracts"] = [
            dict(
                contract="CA",
                department="E",
                start=20240216,
                stop=20240229,
                gross=15000000,
            ),
            dict(
                contract="CA",
                department="D",
                start=20240201,
                stop=20240215,
                gross=15000000,
                hazardous=10000000,
            ),
        ]
        x.update(
            hazardous=10000000,
            evidence="H",
            collection=collect(
                line("A", "alimony", amount=1000001), line("B", "other", amount=2000001)
            ),
        )
        r = compute(ledger(x))
        self.assertIn("months", r)
        m = r["months"][0]
        a, b = m["allocations"]
        self.assertEqual((a["oppv"], b["oppv"]), (500000, 0))
        self.assertEqual(a["orders"], {"A": 500001, "B": 1000000})
        self.assertEqual(b["orders"], {"A": 500000, "B": 1000001})
        self.assertEqual(a["net"] + b["net"], m["slip"]["net"])
        x["contracts"][0]["start"] = 20240215
        self.assertEqual(compute(ledger(x)), {"error": "contractOverlap"})

    def test_register_contracts_and_department_totals(self):
        from test_register import person, invoke

        a = person("A", 0)
        a["ledger"]["months"] = [split_month()]
        org = dict(organization="K", employees=[a])
        report = json.loads(invoke(org).stdout)
        self.assertIn("byDepartment", report)
        self.assertEqual(len(report["rows"]), 1)
        self.assertEqual(report["byDepartment"]["E"]["vosms"], 1360000)
        self.assertEqual(report["byContract"]["CB"]["gross"], 80000000)
        for k, v in report["totals"].items():
            self.assertEqual(sum(d[k] for d in report["byDepartment"].values()), v, k)
        self.assertIn("Распределение по договорам", invoke(org, None, "--html").stdout)

    def test_reassign_closed_branch_without_changing_person_or_fno(self):
        from test_settlement import year_data, result
        from copy import deepcopy

        d = year_data(2026, 3)
        original = d["register"]["employees"][0]["ledger"]
        original["months"][0] = split_month()
        revised = deepcopy(original)
        revised["months"][0]["contracts"][1]["department"] = "F"
        d["corrections"] = [
            dict(id="TR", person="A", date=20260401, reason="transfer", ledger=revised)
        ]
        r = result(d)
        change = r["versions"][0]["changes"][0]
        self.assertEqual(change["delta"]["net"], 0)
        self.assertEqual(change["byDepartment"]["E"]["ipn"], -7064000)
        self.assertEqual(change["byDepartment"]["F"]["ipn"], 7064000)
        self.assertEqual(r["forms"][0]["lines"]["200.01.001"][0], 2000000)
        self.assertFalse(r["adjustments"])

    def test_two_employers_certificate_and_no_duplicate_basic(self):
        from test_register import person, invoke

        for year, limit in enumerate(
            [70000000, 85000000, 85000000, 170000000, 220000000], 2023
        ):
            m = year * 100 + 1
            a, b = person("A", limit - 5000000), person("A", 20000000)
            x, y = [emp["ledger"]["months"][0] for emp in (a, b)]
            x.update(month=m, basic=True)
            y.update(month=m)
            orgs = [
                dict(organization=k, employees=[e]) for k, e in [("K1", a), ("K2", b)]
            ]
            group = dict(
                organizations=orgs[::-1],
                coordination=[
                    dict(person="A", month=m, order=["K1", "K2"], certificate="cert")
                ],
            )
            result = json.loads(invoke(group).stdout)
            self.assertIn("byOrganization", result)
            second = result["byOrganization"]["K2"]
            self.assertEqual(
                (second["vosms"], second["oosms"], second["opv"]),
                (100000, 600000, 2000000),
            )
            self.assertEqual(result["totals"]["vosms"], limit // 50)
            y["basic"] = True
            self.assertIn("duplicateBasic", invoke(group).stdout)
            y["basic"] = False
            group["coordination"] = []
            self.assertIn("missingCertificate", invoke(group).stdout)


class Presentation(unittest.TestCase):
    def test_new_html(self):
        from test_report import report
        from test_register import person, invoke

        for data, label in [
            (book(), "Отпускной стаж"),
            (family(20260101, "care", child=1, claimant="mother"), "Пособие"),
            (ledger(split_month()), "Договор"),
        ]:
            p = report(json.dumps(data))
            self.assertEqual(p.returncode, 0, p.stderr)
            self.assertIn(label, p.stdout)
        a, b = person("A", 10000000), person("A", 10000000)
        group = dict(
            organizations=[
                dict(organization=n, employees=[p]) for n, p in [("K1", a), ("K2", b)]
            ],
            coordination=[
                dict(person="A", month=202601, order=["K1", "K2"], certificate="doc")
            ],
        )
        p = invoke(group, None, "--html")
        self.assertIn("K2", p.stdout, p.stderr)
        self.assertIn("По работодателям", p.stdout)


class Boundaries(unittest.TestCase):
    def test_zone_and_fractional_inventory(self):
        for zone, days in [
            ("extreme", 14),
            ("maximum", 12),
            ("elevated", 10),
            ("minimum", 7),
            ("preferential", 5),
            ("disaster", 12),
            ("crisis", 9),
            ("precrisis", 7),
        ]:
            b = book(zone=dict(code=zone, document="proof"))
            self.assertEqual(compute(b)["available"], 24 + days)
        for method, expected in [("down", 11), ("nearest", 12), ("up", 12)]:
            b = book(
                20250101,
                20250701,
                rounding=method,
                reserve=dict(rate=36500, burdenBP=0, opening=0, evidence="R"),
            )
            r = compute(b)
            self.assertEqual(r["available"], expected)
            self.assertEqual(r["reserve"]["value"], 436800)
            self.assertEqual(r["reserve"]["roundedValue"], 36500 * expected)

    def test_care_is_not_18_month_cash_window(self):
        f = family(20240331, kind="care", child=2, claimant="mother")
        r = compute(f)
        self.assertEqual(
            (r["cashAnniversary"], r["leaveAnniversary"]), (20250930, 20270331)
        )
        b = book(
            20240101,
            20270401,
            absences=[
                dict(
                    start=20240601,
                    end=20270401,
                    kind="care",
                    document="C",
                    birth=20240331,
                )
            ],
        )
        self.assertEqual(compute(b), {"error": "carePeriodReview"})

    def test_unchanged_care_period_and_unique_orders(self):
        from test_extras import collect, line

        for date in [20230101, 20230701, 20250131, 20270101]:
            f = family(date, kind="care", child=1, claimant="mother")
            f["history"] = [dict(month=date // 100 - 200, payer="A", base=28000000)]
            self.assertEqual(compute(f)["months"], 24)
            f["history"][0]["month"] -= 100
            self.assertEqual(compute(f), {"error": "invalidFundMonth"})
        x = split_month()
        x.update(
            collection=collect(
                line("A", "other", amount=1000001), line("A", "other", amount=2000001)
            )
        )
        self.assertEqual(compute(ledger(x)), {"error": "duplicateOrder"})

    def test_exit_allocates_advance_and_preserves_leave_disclosure(self):
        src = facts("final-pay")
        b = src["benefits"]
        b["leaveBook"] = book(20261101, 20261218, opening=4)
        del b["events"][0]["termination"]["unused"]
        x = split_month(202612)
        x.update(employmentChange=True)
        for s, n in zip(x["contracts"], [18936827, 10000000]):
            s["gross"] = n
        result = compute(ledger(x, source=src))
        self.assertIn("months", result)
        r = result["months"][0]
        self.assertEqual(r["leaveBook"]["available"], 7)
        self.assertEqual(sum(p["paid"] for p in r["allocations"]), 5000000)
        for part in r["allocations"]:
            self.assertEqual(part["balance"], part["net"] - part["paid"])
        x["contracts"][1]["gross"] += 1
        self.assertEqual(
            compute(ledger(x, source=src)), {"error": "grossAllocationMismatch"}
        )

    def test_split_and_non_provision_checked_by_work_year(self):
        b = book(as_of=20241231)
        self.assertIn("twoYearReview", compute(b)["warnings"])
        b["vacations"] = [
            dict(id="1", start=20230601, days=24),
            dict(id="2", start=20240601, days=5),
        ]
        self.assertIn("splitLeaveReview", compute(b)["warnings"])
        b["vacations"].append(dict(id="3", start=20240602, days=1))
        self.assertEqual(compute(b), {"error": "vacationOverlap"})

    def test_evidence_date_changes_from_payment_to_receipt(self):
        for year, expected in [(2025, 20000000), (2026, 10000000)]:
            f = family(year * 10000 + 601, days=126)
            f["history"] = [
                dict(
                    month=year * 100 + m,
                    payer="A",
                    base=10000000,
                    paid=year * 10000 + 531,
                    received=year * 10000 + 602,
                )
                for m in [4, 5]
            ]
            self.assertEqual(compute(f)["income"], expected)

    def test_early_2023_historical_dates(self):
        f = family(20230103, "adoption", birth=20221220)
        f["history"] = [dict(month=202212, payer="A", base=10000000, received=20230102)]
        self.assertEqual(compute(f)["days"], 42)
        b = book(
            absences=[
                dict(
                    kind="care",
                    start=20230201,
                    end=20230228,
                    document="D",
                    birth=20221220,
                )
            ]
        )
        self.assertEqual(compute(b)["excluded"], 28)

    def test_branch_csv_does_not_hide_offsetting_errors(self):
        from test_register import HEADER, person, invoke

        a = person("A", 0)
        a["ledger"]["months"] = [split_month()]
        org = dict(organization="K", employees=[a])
        sample = HEADER + "K;D;A;CA;2026-01;1200000,01\nK;E;A;CB;2026-01;799999,99\n"
        p = invoke(org, sample, "--by-contract")
        self.assertEqual(p.returncode, 1, p.stderr)
        r = json.loads(p.stdout)
        self.assertEqual(
            [(d["contract"], d["delta"]) for d in r["differences"]],
            [("CA", 1), ("CB", -1)],
        )
        self.assertEqual(len(r["rows"]), 1)
        self.assertEqual(
            len(invoke(org, None, "--by-contract", "--csv").stdout.splitlines()), 3
        )

    def test_five_year_allocation_invariants(self):
        from random import Random

        rng = Random(2023)
        requests = []
        for year in range(2023, 2028):
            for count in range(2, 8):
                x = split_month(year * 100 + 1)
                x["basic"] = count % 2 == 0
                x["contracts"] = [
                    dict(contract=f"C{i}", gross=rng.randint(2000000, 1900000000))
                    for i in range(count)
                ]
                requests.extend(
                    [
                        ledger(x),
                        ledger(
                            row(
                                x["month"],
                                sum(p["gross"] for p in x["contracts"]),
                                basic=x["basic"],
                            )
                        ),
                    ]
                )
        results = compute(dict(mode="batch", ledgers=requests))["results"]
        for split, unified in zip(results[::2], results[1::2], strict=True):
            m = split["months"][0]
            self.assertEqual(m["slip"], unified["months"][0]["slip"])
            for k in (
                "gross",
                "opv",
                "ipn",
                "basic_deduction",
                "taxable",
                "vosms",
                "net",
                "oosms",
                "opvr",
                "sn",
                "so",
                "gross_plus_employer",
            ):
                self.assertEqual(
                    sum(part[k] for part in m["allocations"]), m["slip"][k], k
                )

    def test_sample_exit_control_full_money_and_advance(self):
        from test_register import ROOT, invoke

        p = invoke(
            facts("branch-exit"),
            (ROOT / "examples" / "branch-control.csv").read_text(),
            "--by-contract",
        )
        r = json.loads(p.stdout)
        self.assertEqual(
            (r["status"], r["compared"], r["totals"]["balance"]),
            ("matched", 2, 17918000),
        )
        self.assertEqual(sum(x["paid"] for x in r["contractRows"]), 5000000)
        self.assertEqual(r["rows"][0]["leaveBook"]["available"], 7)

    def test_report_retains_contract_order_and_award_warning(self):
        from test_extras import collect, line
        from test_report import report

        x = split_month()
        x.update(collection=collect(line("REF82", "other", amount=1000000)))
        p = report(json.dumps(ledger(x)))
        self.assertGreaterEqual(p.stdout.count("REF82"), 3)
        f = family(
            20260101,
            days=126,
            supplement=dict(average=11200000, award=4000000, document="agreement"),
        )
        f["history"] = [dict(month=202512, payer="A", base=12000000)]
        p = report(json.dumps(ledger(row(202601, familyClaim=f))))
        self.assertIn("отличается от расчёта", p.stdout)
