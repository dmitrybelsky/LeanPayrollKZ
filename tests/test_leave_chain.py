"""Chains rooted in one leave order. All amounts in tiyn."""

from copy import deepcopy
import unittest

from test_leave_breaks import jobs, recall, approve
from test_benefits import row, sick
from test_extras import line, pension
from test_taxes import ledger
from test_payroll import compute


def step(j, parent, event, start, days, **changes):
    b = deepcopy(j["benefits"])
    b["events"] = [dict(leave=dict(id=event, start=start, days=days, granted=0))]
    for m in (202612, 202701):
        if m < start // 100:
            b["history"].append(row(m, b["history"][0]["gross"]))
    return dict(parent=parent, order="O-" + event, benefits=b, **changes)


def chain():
    q = jobs()
    for j in (q["main"], q["secondary"]):
        j["recall"] = recall()
        j["chain"] = [
            step(j, "L", "B", 20270111, 6, recall=recall(date=20270115, order="RB")),
            step(j, "B", "C", 20270201, 2),
        ]
    return q


class Chain(unittest.TestCase):
    def test_recall_twice_rebooks_only_released_days(self):
        r = compute(chain())
        self.assertIn("jobs", r)
        self.assertEqual([m["gross"] for m in r["months"]], [6000000, 6000000, 3000000])
        x = r["jobs"][1]
        self.assertEqual((x["book"]["used"], x["book"]["deferred"]), (12, 2))
        self.assertEqual([v["deferred"] for v in x["book"]["vacations"]], [2, 0, 0])
        self.assertEqual(x["adjustment"]["rebooked"], 6)
        self.assertEqual(x["chain"][0]["adjustment"]["delta"], -500000)
        self.assertEqual(x["chain"][1]["parent"], "B")

    def test_split_branch_cannot_exceed_balance_or_reuse_an_order(self):
        q = chain()
        j = q["secondary"]
        j["chain"].append(step(j, "L", "D", 20270208, 2))
        approve(q)
        r = compute(q)
        self.assertEqual((r["jobs"][1]["book"]["used"], r["jobs"][1]["book"]["deferred"]), (14, 0))
        j["chain"][-1]["benefits"]["events"][0]["leave"]["days"] = 3
        self.assertEqual(compute(q), {"error": "invalidReplacement"})
        j["chain"].pop()
        j["chain"][1]["order"] = "O-B"
        self.assertEqual(compute(q), {"error": "duplicateChainOrder"})

    def test_repeated_sick_moves_have_one_cap_for_one_contract(self):
        q = jobs()
        for j in (q["main"], q["secondary"]):
            b = j["benefits"]
            b["history"] = [row(202611, 80000000)]
            j["recall"] = recall()
            a = step(
                j,
                "L",
                "B",
                20270111,
                6,
                transfer=dict(kind="sick", date=20270111, order="TB", request="1"),
            )
            a["benefits"]["events"].append(sick(20270111, 4, name="S1"))
            c = step(
                j,
                "B",
                "C",
                20270118,
                4,
                transfer=dict(kind="sick", date=20270118, order="TC", request="2"),
            )
            c["benefits"]["events"].append(sick(20270118, 3, name="S2"))
            j["chain"] = [a, c]
        r = compute(q)
        parts = r["jobs"][0]["chain"]
        self.assertEqual([p["sickness"][0]["gross"] for p in parts], [11732500, 0])
        self.assertEqual(r["jobs"][0]["book"]["deferred"], 5)
        c["benefits"]["events"][1]["sick"]["certificate"] = "doc-S1"
        self.assertEqual(compute(q), {"error": "duplicateAbsence"})

    def test_review_is_bound_to_each_link(self):
        q = chain()
        del q["main"]["chain"]
        approve(q)
        q["secondary"]["chain"][1]["parent"] = "L"
        self.assertEqual(compute(q), {"error": "invalidAlignment"})

    def test_no_silent_reset_of_sick_units_within_one_month(self):
        q = jobs()
        for j in (q["main"], q["secondary"]):
            j["recall"] = recall()
            a = step(
                j,
                "L",
                "B",
                20270111,
                6,
                transfer=dict(kind="sick", date=20270111, order="TB", request="1"),
            )
            a["benefits"]["events"].append(sick(20270111, 4, name="S1"))
            c = step(
                j,
                "B",
                "C",
                20270118,
                4,
                transfer=dict(kind="sick", date=20270118, order="TC", request="2"),
            )
            c["benefits"]["basis"] = "summed"
            c["benefits"]["events"].append(sick(20270118, 1, name="S2", missed=[[20270118, 480]]))
            j["chain"] = [a, c]
        self.assertEqual(compute(q), {"error": "chainSickBasisReview"})


def claim(**changes):
    return dict(
        dict(
            id="D2",
            contract="C2",
            event="L",
            order="O",
            expectedGross=3000000,
            paidNet=4400000,
            revisedNet=1800000,
            returned=0,
            withheld=0,
            payment="P2",
            act="A2",
            notice="N2",
            date=20261222,
        ),
        **changes,
    )


def recovery(*months):
    return ledger(
        *months, birth=1950, leaveRecovery=dict(employer="A", leave=chain(), claims=[claim()])
    )


class AutoRecovery(unittest.TestCase):
    def test_one_net_debt_and_one_cap_across_december_and_january(self):
        dec = pension(
            202612,
            4000000,
            line("K", "alimony", amount=1500000, transferred=1500000, transferRef="T"),
        )
        jan = pension(202701, 8000000)
        del jan["collection"]
        q = recovery(dec, jan)
        first = compute(q)
        self.assertIn("months", first)
        self.assertEqual(first, compute(q))
        x, y = first["months"]
        self.assertEqual([x["balance"], y["balance"]], [2000000, 5900000])
        a, b = [m["collection"]["orders"][-1] for m in (x, y)]
        self.assertEqual((a["current"], a["taken"], a["remaining"]), (2600000, 500000, 2100000))
        self.assertEqual((b["current"], b["opening"], b["remaining"]), (0, 2100000, 0))
        self.assertEqual(first["leaveDebts"][0]["outstanding"], 0)

    def test_cap_after_alimony_and_cash_already_paid(self):
        from test_payroll import facts

        m = pension(202612, 20780556, line("K", "alimony", amount=8000000))
        q = recovery(m)
        r = compute(q)
        self.assertEqual(r["months"][0]["collection"]["total"], 10000000)
        self.assertEqual(r["leaveDebts"][0]["outstanding"], 600000)
        # 200 000 KZT net, 110 000 already advanced, then 80 000 alimony.
        src = facts("advances")
        q["birthYear"] = 1990
        m.update(status="ordinary")
        del m["evidence"], m["gross"]
        src["account"].update(opening=q["opening"])
        src["account"]["months"][0].update(wages=23614284, advances=[["P", 11000000]])
        q["source"] = src
        r = compute(q)
        self.assertIn("leaveDebts", r)
        self.assertEqual(
            (r["months"][0]["balance"], r["leaveDebts"][0]["outstanding"]), (0, 1600000)
        )

    def test_no_deduction_where_sick_pay_offsets_released_leave(self):
        from test_payroll import facts

        q = recovery(pension(202612, 4000000))
        r = q["leaveRecovery"]
        r["leave"] = facts("leave-transfer")
        r["claims"] = [
            claim(order="TR-19", expectedGross=1000000, paidNet=4400000, revisedNet=4400000)
        ]
        result = compute(q)
        self.assertIn("leaveDebts", result)
        self.assertEqual(result["leaveDebts"][0]["taken"], 0)

    def test_closed_period_needs_opening_reconciliation_and_no_duplicate_payments(self):
        q = recovery(pension(202701, 4000000))
        r = q["leaveRecovery"]
        self.assertEqual(compute(q), {"error": "leaveOpeningRequired"})
        dec = recovery(pension(202612, 1000000))
        dec["leaveRecovery"]["claims"][0]["returned"] = 100000
        r["claims"] = [compute(dec)["leaveDebts"][0]["nextClaim"]]
        result = compute(q)
        self.assertEqual(result["leaveDebts"][0]["taken"], 2000000)
        self.assertIsNone(result["leaveDebts"][0]["nextClaim"])
        entry = result["months"][0]["collection"]["orders"][0]
        self.assertEqual((entry["opening"], entry["current"]), (2000000, 0))
        stale = deepcopy(q)
        stale["leaveRecovery"]["claims"][0]["withheld"] = 0
        self.assertEqual(compute(stale), {"error": "leaveOpeningConflict"})
        stale = deepcopy(q)
        stale["months"][0]["month"] = 202702
        self.assertEqual(compute(stale), {"error": "leaveOpeningConflict"})
        r["claims"].append(claim(event="B", id="B", order="RB", date=20270116))
        self.assertEqual(compute(q), {"error": "duplicateLeaveDebt"})

    def test_no_payment_means_no_withholding_and_compensation_is_protected(self):
        from test_payroll import facts

        q = recovery(pension(202701, 6000000))
        r = q["leaveRecovery"]
        r["claims"] = [
            claim(
                event="B",
                order="RB",
                date=20270116,
                expectedGross=500000,
                paidNet=0,
                revisedNet=1700000,
            )
        ]
        self.assertEqual(compute(q)["leaveDebts"][0]["principal"], 0)
        r["leave"] = facts("leave-recall")
        r["claims"] = [claim(prior="DEC")]
        self.assertEqual(compute(q), {"error": "leaveCompensationProtected"})

    def test_stale_unknown_ineligible_or_manual_debt(self):
        for fields, err in [
            (dict(notice=" "), "leaveDebtEvidence"),
            (dict(act=""), "leaveDebtEvidence"),
            (dict(date=20261220), "leaveDebtEvidence"),
            (dict(payment=""), "leaveDebtEvidence"),
            (dict(contract="X"), "leaveDebtSource"),
            (dict(expectedGross=3000001), "staleLeaveDebt"),
            (dict(order="old"), "staleLeaveDebt"),
            (dict(revisedNet=10), "invalidLeaveDebt"),
            (dict(withheld=1), "leaveOpeningConflict"),
            (dict(returned=3000000), "invalidLeaveDebt"),
        ]:
            q = recovery(pension(202612, 8000000))
            q["leaveRecovery"]["claims"][0].update(fields)
            self.assertEqual(compute(q), {"error": err})
        q = recovery(pension(202612, 8000000, line("manual", "recalledLeave", amount=10)))
        self.assertEqual(compute(q), {"error": "duplicateLeaveDebt"})
        q = recovery(pension(202612, 8000000))
        del q["leaveRecovery"]["leave"]["main"]["chain"]
        self.assertEqual(compute(q), {"error": "leaveDebtReview"})

    def test_only_same_employer_may_recover_from_wages(self):
        from test_register import invoke, person

        q = recovery(pension(202612, 8000000, excluded=0))
        org = dict(organization="Other", employees=[dict(person("1", 0), ledger=q)])
        self.assertIn("leaveEmployerMismatch", invoke(org).stdout)
        org["organization"] = "A"
        self.assertIn("internalOrderReview", invoke(org).stdout)
        q["months"][0]["regime"] = "contract"
        self.assertEqual(compute(q), {"error": "leaveEmploymentRequired"})

    def test_reports_show_lineage_and_debt(self):
        import json
        from test_report import report

        q = chain()
        q["main"]["chain"][1]["order"] = "<C>"
        html = report(json.dumps(q)).stdout
        for label in ["&lt;C&gt;", "из B", "Отзыв · RB", "01.02.2027"]:
            self.assertIn(label, html)
        q = recovery(pension(202612, 4000000))
        q["leaveRecovery"]["claims"][0]["notice"] = "<N>"
        html = report(json.dumps(q)).stdout
        for label in [
            "&lt;N&gt;",
            "Долг по отпускным",
            "26 000",
            "удержано 20 000",
            "остаток 6 000",
        ]:
            self.assertIn(label, html)

    def test_register_checks_prior_against_a_separate_closed_statement(self):
        import json
        import tempfile
        from pathlib import Path
        from test_register import invoke, person

        def org(month, gross):
            return dict(
                organization="A",
                employees=[dict(person("1", 0), ledger=recovery(pension(month, gross)))],
            )

        dec = json.loads(invoke(org(202612, 1000000)).stdout)
        jan = org(202701, 8000000)
        claims = jan["employees"][0]["ledger"]["leaveRecovery"]["claims"]
        self.assertIn("leaveDebts", dec["rows"][0])
        claims[0] = dec["rows"][0]["leaveDebts"][0]["nextClaim"]
        self.assertIn("leavePriorRegisterRequired", invoke(jan).stdout)
        with tempfile.TemporaryDirectory() as folder:
            path = Path(folder) / "closed.json"

            def run(previous):
                path.write_text(json.dumps(previous))
                return json.loads(invoke(jan, None, "--prior-register", str(path)).stdout)

            self.assertEqual(run(dec)["rows"][0]["leaveDebts"][0]["taken"], 2100000)
            paid = json.loads(invoke(org(202612, 8000000)).stdout)
            self.assertEqual(run(paid), {"error": "leavePriorMismatch"})
            dec["rows"][0]["person"] = "2"
            self.assertEqual(run(dec), {"error": "leavePriorMismatch"})

    def test_every_year_from_2023_repeat_recall_after_march_holiday(self):
        from test_benefits import leave
        from test_concurrent_leave import pair
        from test_p20_21 import book

        for year in range(2023, 2028):
            with self.subTest(year=year):
                y = year * 10000
                q = recovery(pension(year * 100 + 2, 4000000))
                src = pair()
                for j in (src["main"], src["secondary"]):
                    j["book"] = book(y + 101, y + 430)
                    b = j["benefits"]
                    b.update(
                        hired=year * 100 + 1,
                        events=[leave(y + 201, 14)],
                        history=[row(year * 100 + 1, b["history"][0]["gross"])],
                    )
                    j["recall"] = recall(date=y + 208)
                    j["chain"] = []
                    for idx, (parent, event, start, days) in enumerate(
                        [("L", "B", y + 306, 5), ("B", "C", y + 401, 3)]
                    ):
                        part = deepcopy(b)
                        part["history"] = [
                            row(year * 100 + k, b["history"][0]["gross"]) for k in range(1, 3 + idx)
                        ]
                        part["events"] = [
                            dict(leave=dict(id=event, start=start, days=days, granted=0))
                        ]
                        j["chain"].append(dict(parent=parent, order="O-" + event, benefits=part))
                    j["chain"][0]["recall"] = recall(date=y + 309, order="R2")
                r = compute(src)
                self.assertIn("jobs", r)
                self.assertEqual([a["book"]["deferred"] for a in r["jobs"]], [2, 2])
                q["leaveRecovery"].update(
                    leave=src,
                    claims=[claim(date=y + 209, revisedNet=2200000, expectedGross=2500000)],
                )
                r = compute(q)
                self.assertIn("leaveDebts", r)
                self.assertEqual(
                    (r["leaveDebts"][0]["taken"], r["leaveDebts"][0]["outstanding"]),
                    (2000000, 200000),
                )

    def test_two_contracts_share_protected_cash_and_round_once(self):
        q = recovery(pension(202612, 4000001, excluded=1000000))
        claims = q["leaveRecovery"]["claims"]
        claims.append(
            claim(
                id="D1",
                contract="C1",
                expectedGross=6000000,
                paidNet=8800000,
                revisedNet=3600000,
                payment="P1",
                act="A1",
            )
        )
        for _ in range(2):
            r = compute(q)
            self.assertEqual(
                {o["claim"]["id"]: o["taken"] for o in r["leaveDebts"]},
                {"D1": 1000000, "D2": 500000},
            )
            self.assertEqual(r["months"][0]["balance"], 2500001)
            claims.reverse()

    def test_new_payment_starts_only_after_second_act(self):
        q = recovery(pension(202612, 4000000), pension(202701, 4000000), pension(202702, 4000000))
        q["leaveRecovery"]["claims"].append(
            claim(
                id="D3",
                event="B",
                order="RB",
                date=20270116,
                expectedGross=500000,
                paidNet=2200000,
                revisedNet=1700000,
                payment="P3",
                act="A3",
                notice="N3",
            )
        )
        r = compute(q)
        self.assertIn("months", r)
        self.assertEqual([m["collection"]["total"] for m in r["months"]], [2000000, 1100000, 0])
        self.assertEqual([x["taken"] for x in r["leaveDebts"]], [2600000, 500000])
        self.assertTrue(all(x["nextClaim"] is None for x in r["leaveDebts"]))
