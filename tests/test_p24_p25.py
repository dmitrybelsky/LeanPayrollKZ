"""Public payroll and settlement reports. Amounts in tiyn."""

import json
import unittest
from pathlib import Path
from tempfile import TemporaryDirectory

from test_settlement import sample, result, invoke, pay
from test_leave_breaks import jobs, recall


def vacation():
    data = sample((202612,))
    data["register"].update(organization="A")
    data["register"]["employees"][0]["contract"] = "C1"
    data["leaves"] = [dict(person="A", id="O1", leave=jobs())]
    changed = jobs()
    for j in (changed["main"], changed["secondary"]):
        j["recall"] = recall()
    data["corrections"] = [
        dict(person="A", id="R", leaveId="O1", leave=changed, reason="recall", date=20261223)
    ]
    return data


class Replay(unittest.TestCase):
    def test_recall_reprices_original_payroll_without_rewriting_bank(self):
        q = vacation()
        q["events"] = [
            pay(
                period="2026-12",
                date=20261218,
                amount=35640000,
                ipn=3960000,
                opv=4500000,
                paidIncome=45000000,
            )
        ]
        r = result(q)
        change = r["versions"][0]["changes"][0]
        self.assertEqual(change["before"]["gross"], 45000000)
        d = change["delta"]
        self.assertEqual(
            [d[k] for k in ("gross", "opv", "vosms", "ipn", "net")],
            [-9000000, -900000, -180000, -792000, -7128000],
        )
        self.assertEqual(r["accounts"][0]["overpaid"], 7128000)
        self.assertEqual(r["cash"]["2026-12"]["ipn"], 3960000)
        self.assertEqual(r["accounts"][0]["ipnPending"], -792000)
        self.assertIn("taxPeriodReview", r["warnings"])

    def test_transfer_reprices_split_contracts_and_successive_orders(self):
        from test_leave_chain import chain

        q = vacation()
        ledger = q["register"]["employees"][0]["ledger"]
        month = ledger["months"][0]
        del month["gross"]
        month["contracts"] = [
            dict(contract="C1", gross=20000000),
            dict(contract="C2", gross=10000000),
        ]
        ledger["months"] = [dict(month, month=m) for m in (202612, 202701, 202702)]
        q["asOf"] = 20270301
        q["corrections"].append(
            dict(
                q["corrections"][0],
                id="R2",
                date=20270220,
                reason="rebook",
                supersedes="R",
                leave=chain(),
            )
        )
        r = result(q)
        self.assertEqual([a["gross"] for a in r["accounts"]], [36000000, 36000000, 33000000])
        v = r["versions"][1]
        self.assertEqual([c["delta"]["gross"] for c in v["changes"]], [6000000, 3000000])
        self.assertEqual(v["changes"][0]["byContract"]["C2"]["gross"], 2000000)
        self.assertEqual(v["leaveId"], "O1")
        q["corrections"][-1]["supersedes"] = "old"
        self.assertEqual(json.loads(invoke(q).stdout), {"error": "staleLeaveSource"})

    def test_source_identity_period_and_duplicate_coverage(self):
        from copy import deepcopy
        from test_leave_chain import chain

        for case, code in [
            ("duplicate", "duplicateLeaveSource"),
            ("contract", "leaveIdentity"),
            ("future", "futureCorrection"),
            ("hidden", "leaveBaseConflict"),
        ]:
            q = vacation()
            if case == "duplicate":
                q["leaves"].append(dict(deepcopy(q["leaves"][0]), id="O2"))
            if case == "contract":
                q["corrections"][0]["leave"]["secondary"]["contract"] = "C-other"
            if case == "future":
                q["asOf"] = 20270228
                q["corrections"][0]["leave"] = chain()
                q["register"]["employees"][0]["ledger"]["months"] = sample(
                    (202612, 202701, 202702)
                )["register"]["employees"][0]["ledger"]["months"]
            if case == "hidden":
                q["corrections"].append(
                    dict(
                        id="X",
                        person="A",
                        date=20261231,
                        reason="replace",
                        ledger=sample((202612,))["register"]["employees"][0]["ledger"],
                    )
                )
            self.assertEqual(json.loads(invoke(q).stdout).get("error"), code, case)

    def test_annual_threshold_reprices_following_month_with_unchanged_gross(self):
        q = sample((202601, 202602))
        q["register"]["employees"][0]["ledger"]["months"][0]["gross"] = 3722150000
        q["corrections"] = [
            dict(
                id="FIX", person="A", reason="prior", month=202601, amount=-10000000, date=20260301
            )
        ]
        r = result(q)
        a, b = r["taxReplay"]
        self.assertEqual([a["period"], a["gross"], a["ipn"]], ["2026-01", -10000000, -1000000])
        self.assertEqual(
            [b["period"], b["gross"], b["ipn"], b["netBeforeOrders"]],
            ["2026-02", 0, -500000, 500000],
        )
        self.assertEqual(b["recorded"], "2026-03")
        self.assertIn("Изменение налогов", invoke(q, "--html").stdout)


class Journal(unittest.TestCase):
    def setUp(self):
        work = TemporaryDirectory()
        self.addCleanup(work.cleanup)
        self.path = str(Path(work.name) / "ledger.sqlite")

    def call(self, action="read", key=None, rev=None, org="KZ", **body):
        payload = dict(action=action, organization=org, **body)
        if key is not None:
            payload.update(id=key, expectedRevision=rev)
        p = invoke(payload, "--journal", self.path)
        self.assertTrue(p.stdout, p.stderr)
        return json.loads(p.stdout)

    def test_saved_across_processes_idempotent_and_scoped(self):
        q = sample((202301,))
        q["asOf"] = 20230131
        posted = self.call("post", "B", 0, data=q)
        self.assertEqual(posted.get("revision"), 1)
        self.assertEqual(self.call()["accounts"][0]["gross"], 30000000)
        self.assertEqual(self.call("post", "B", 0, data=q), posted)
        self.assertEqual(self.call(org="B"), {"error": "journalNotFound"})
        q["asOf"] = 20230201
        self.assertEqual(self.call("post", "B", 0, data=q), {"error": "journalIdConflict"})
        self.assertEqual(self.call("post", "C", 0, data=q), {"error": "journalStale"})
        self.assertEqual(self.call()["revision"], 1)

    def test_close_sequentially_and_correct_as_a_new_revision(self):
        q = sample((202512,))
        q["asOf"] = 20251230
        self.call("post", "B", 0, data=q)
        self.assertEqual(
            self.call("close", "C", 1, period="2025-12"), {"error": "monthNotComplete"}
        )
        q["asOf"] = 20251231
        self.call("post", "B2", 1, data=q)
        old = self.call("close", "C", 2, period="2025-12")
        self.assertEqual(old["closedThrough"], "2025-12")
        q["asOf"] = 20260228
        ledger = q["register"]["employees"][0]["ledger"]
        ledger["months"].extend(
            sample((202601, 202602))["register"]["employees"][0]["ledger"]["months"]
        )
        q["corrections"] = [
            dict(person="A", id="R1", date=20260101, reason="fix", month=202512, amount=1000000)
        ]
        r = self.call("post", "B3", 3, data=q)
        self.assertEqual(r["accounts"][0]["gross"], 31000000)
        self.assertEqual(self.call(revision=3), old)
        self.assertEqual(self.call("close", "C2", 4, period="2026-02"), {"error": "closeSequence"})
        self.assertEqual(self.call("close", "C2", 4, period="2026-01")["closedThrough"], "2026-01")
        ledger["months"][0]["gross"] = 1
        self.assertEqual(self.call("post", "B4", 5, data=q), {"error": "journalHistory"})
        ledger["months"][0]["gross"] = 30000000
        q["corrections"].append(dict(q["corrections"][0], id="R2"))
        self.assertEqual(self.call("post", "B4", 5, data=q), {"error": "closedDocument"})
        self.assertEqual(self.call()["revision"], 5)

    def test_duplicate_payment_and_repeated_internal_order_are_atomic(self):
        from test_extras import line, collect

        q = sample((202512, 202601))
        payment = pay(evidence="BANK/17/2")
        q["events"] = [payment]
        self.assertEqual(self.call("post", "P", 0, data=q).get("revision"), 1)
        q["events"].append(dict(payment, id="new"))
        self.assertEqual(self.call("post", "X", 1, data=q), {"error": "duplicateBankLine"})
        self.assertEqual(self.call()["totals"]["paid"], 11880000)
        q["events"].pop()
        q["events"].append(dict(payment, id="next", evidence="BANK/17/3"))
        self.assertEqual(self.call("post", "X", 1, data=q)["totals"]["paid"], 23760000)
        x = sample((202512, 202601))
        x["register"]["organization"] = "E"
        for i, m in enumerate(x["register"]["employees"][0]["ledger"]["months"]):
            m["collection"] = collect(
                dict(line(f"D{i}", "recalledLeave", amount=10000), document="ACT")
            )
        self.assertEqual(
            self.call("post", "P", 0, org="E", data=x), {"error": "duplicateLeaveOrder"}
        )

    def test_reverse_after_close_keeps_old_snapshot_and_cannot_resurrect(self):
        q = vacation()
        self.call("post", "B", 0, org="A", data=q)
        closed = self.call("close", "C", 1, org="A", period="2026-12")
        undo = dict(target="R", date=20270103, reason="cancel wrong recall")
        r = self.call("reverse", "U", 2, org="A", **undo)
        self.assertEqual(r.get("revision"), 3)
        self.assertEqual(r["accounts"][0]["gross"], 45000000)
        self.assertEqual(r["journalDelta"][0]["delta"]["ipn"], 792000)
        self.assertEqual(r["reversals"], [dict(undo, id="U")])
        self.assertEqual(self.call(org="A", revision=2), closed)
        self.assertEqual(self.call("reverse", "U", 2, org="A", **undo), r)
        self.assertEqual(
            self.call("reverse", "U2", 3, org="A", **undo), {"error": "alreadyReversed"}
        )
        q["asOf"] = 20270131
        self.assertEqual(
            self.call("post", "B2", 3, org="A", data=q)["accounts"][0]["gross"], 45000000
        )
        self.assertEqual(
            self.call("reverse", "U3", 4, org="A", **dict(undo, target="missing", date=20270201)),
            {"error": "unknownReversal"},
        )

    def test_closed_withholding_may_not_be_reduced_and_collected_again(self):
        from test_extras import line, pension

        q = sample((202512,))
        q["asOf"] = 20251231
        ledger = q["register"]["employees"][0]["ledger"]
        ledger.update(
            birthYear=1950,
            months=[pension(202512, 4000000, line("D", "recalledLeave", amount=2600000))],
        )
        self.call("post", "B", 0, data=q)
        old = self.call("close", "C", 1, period="2025-12")
        self.assertEqual(old["accounts"][0]["collection"]["total"], 2000000)
        q["asOf"] = 20260131
        ledger["months"].append(pension(202601, 4000000, line("D", "recalledLeave", amount=0)))
        q["corrections"] = [
            dict(id="ERR", date=20260105, person="A", month=202512, amount=-1000000, reason="fix")
        ]
        self.assertEqual(
            self.call("post", "J", 2, data=q).get("error"), "closedWithholdingConflict"
        )
        q["corrections"].clear()
        saved = self.call("post", "J", 2, data=q)
        self.assertEqual(saved["accounts"][1]["collection"]["total"], 600000)
        self.assertEqual(self.call("read", revision=2), old)

    def test_bank_reversal_preserves_audit_and_refuses_double_entry(self):
        q = sample((202512,))
        q["events"] = [pay(evidence="B/1")]
        self.call("post", "P", 0, data=q)
        correction = dict(
            target="p1", date=20270104, reason="mistaken import", mistakenImport="BANK-ERR"
        )
        r = self.call("reverse", "S", 1, **correction)
        self.assertEqual(r["totals"]["paid"], 0)
        self.assertEqual(r["journalDelta"][0]["delta"]["paid"], -11880000)
        self.assertEqual(self.call(revision=1)["journal"][0]["evidence"], "B/1")
        q["asOf"] = 20270104
        q["events"].append(pay(id="copy", evidence="B/1"))
        self.assertEqual(self.call("post", "P2", 2, data=q), {"error": "duplicateBankLine"})
        q["events"].pop()
        q["corrections"] = [
            dict(person="A", date=20270103, id=code, month=202512, amount=100000, reason="fix")
            for code in ("K", "K2")
        ]
        self.assertEqual(self.call("post", "P2", 2, data=q).get("error"), "duplicateCorrection")

    def test_reprice_at_accrual_rules_not_document_year(self):
        for ym, opvr, so, sn in [
            (202306, 0, 315000, 521000),
            (202307, 0, 315000, 521000),
            (202401, 150000, 315000, 521000),
            (202501, 250000, 450000, 518000),
            (202601, 350000, 450000, 528000),
            (202701, 450000, 450000, 528000),
        ]:
            with self.subTest(ym=ym):
                q = sample((ym,))
                q.update(
                    asOf=20270228,
                    corrections=[
                        dict(
                            person="A",
                            month=ym,
                            amount=10000000,
                            id="E",
                            date=20270201,
                            reason="error",
                        )
                    ],
                )
                a = result(q)["taxReplay"][0]
                self.assertEqual(
                    (
                        a["accrualYear"],
                        a["opv"],
                        a["ipn"],
                        a["vosms"],
                        a["oosms"],
                        a["opvr"],
                        a["so"],
                        a["sn"],
                    ),
                    (ym // 100, 1000000, 880000, 200000, 300000, opvr, so, sn),
                )
                self.assertTrue(a["priorYearReview"] == (ym < 202701))

    def test_single_job_paid_leave_is_repriced_without_a_second_contract(self):
        from test_payroll import compute

        q = vacation()
        for x in [q["leaves"][0], q["corrections"][0]]:
            x["leave"] = dict(mode="singleLeave", job=x["leave"]["main"])
        amounts = compute(q["corrections"][0]["leave"])
        self.assertEqual(amounts["months"][0]["gross"], 4000000)
        self.assertEqual(result(q)["taxReplay"][0]["netBeforeOrders"], -4752000)

    def test_single_leave_report_and_confirmed_recovery(self):
        from test_payroll import compute
        from test_report import report
        from test_leave_chain import claim, recovery
        from test_extras import pension

        q = recovery(pension(202612, 4000000))
        src = dict(mode="singleLeave", job=vacation()["corrections"][0]["leave"]["main"])
        q["leaveRecovery"].update(
            leave=src,
            claims=[
                claim(contract="C1", expectedGross=6000000, paidNet=7920000, revisedNet=3168000)
            ],
        )
        self.assertEqual(compute(q)["leaveDebts"][0]["outstanding"], 2752000)
        html = report(json.dumps(src)).stdout
        self.assertIn("Отпуск по одному договору", html)
        self.assertNotIn("совместительство", html)

    def test_approved_recovery_offsets_prior_overpayment_exactly_once(self):
        from test_leave_chain import claim

        q = vacation()
        q["asOf"] = 20270131
        for x in [q["leaves"][0], q["corrections"][0]]:
            x["leave"] = dict(mode="singleLeave", job=x["leave"]["main"])
        ledger = q["register"]["employees"][0]["ledger"]
        ledger["months"].append(dict(ledger["months"][0], month=202701))
        q["events"] = [
            dict(
                id=key,
                kind="payment",
                person="A",
                date=20261215,
                period="2026-12",
                amount=n,
                evidence=key + "/1",
            )
            for key, n in [("P2", 7920000), ("salary", 23760000)]
        ]
        proof = claim(
            contract="C1", expectedGross=6000000, paidNet=7920000, revisedNet=3168000, date=20270106
        )
        q["corrections"].append(
            dict(
                person="A",
                id="withhold",
                date=20270106,
                reason="act",
                leaveId="O1",
                supersedes="R",
                recover=[proof],
            )
        )
        r = self.call("post", "B", 0, org="A", data=q)
        self.assertIn("accounts", r)
        dec, jan = r["accounts"]
        self.assertEqual((dec["overpaid"], dec["recovered"], dec["returned"]), (0, 4752000, 0))
        self.assertEqual((jan["collection"]["total"], jan["due"]), (4752000, 19008000))
        self.assertEqual(r["totals"]["paid"], 31680000)
        self.assertEqual(r["journalDelta"][0]["delta"]["recovered"], 4752000)
        self.assertEqual(
            self.call(
                "reverse",
                "U",
                1,
                org="A",
                target="P2",
                date=20270201,
                reason="error",
                mistakenImport="ERR",
            ),
            {"error": "leaveRecoveryDependency"},
        )
        q["events"][1]["date"] = 20270109
        later = json.loads(
            invoke(
                dict(
                    q, events=[{k: v for k, v in e.items() if k != "evidence"} for e in q["events"]]
                )
            ).stdout
        )
        self.assertEqual(later.get("error"), "leaveOverpaymentReview")
        q["events"][1]["date"] = 20261215
        q["events"][0]["amount"] -= 1
        self.assertEqual(
            self.call("post", "wrong", 1, org="A", data=q), {"error": "journalHistory"}
        )
        q["events"][0].pop("evidence")
        q["events"][1].pop("evidence")
        self.assertEqual(json.loads(invoke(q).stdout).get("error"), "leavePaymentEvidence")

    def test_closed_snapshot_by_month_and_html_audit(self):
        q = sample((202512,))
        q["asOf"] = 20251231
        self.call("post", "B", 0, data=q)
        frozen = self.call("close", "C", 1, period="2025-12")
        q["asOf"] = 20260131
        q["corrections"] = [
            dict(
                person="A", id="K", reason="adjustment", month=202512, date=20260131, amount=1000000
            )
        ]
        changed = self.call("post", "N", 2, data=q)
        self.assertEqual(changed["closedVersions"], {"2025-12": 2})
        self.assertEqual(self.call(closedPeriod="2025-12"), frozen)
        self.assertEqual(changed["journalDelta"][0]["delta"]["gross"], 1000000)
        html = invoke(
            dict(action="read", organization="KZ"), "--journal", self.path, "--html"
        ).stdout
        self.assertIn("Версия 3", html)
        self.assertIn("Закрыто по 2025-12", html)
        self.assertIn("Изменения относительно предыдущей версии", html)

    def test_order_cannot_be_reopened_or_renamed_using_an_opening_balance(self):
        from test_extras import line, collect

        for new_id, doc in [("D2", "ACT"), ("D", "ACT2")]:
            with self.subTest(new_id=new_id):
                q = sample((202512, 202601))
                a, b = q["register"]["employees"][0]["ledger"]["months"]
                a["collection"] = collect(
                    dict(line("D", "recalledLeave", opening=100000, amount=0), document="ACT")
                )
                b["collection"] = collect(
                    dict(line(new_id, "recalledLeave", amount=100000), document=doc)
                )
                self.assertEqual(
                    self.call("post", "P", 0, data=q).get("error"), "duplicateLeaveOrder"
                )

    def test_bank_entry_requires_error_evidence_to_reverse(self):
        q = sample((202512,))
        q["events"] = [pay(evidence="B/01")]
        self.call("post", "P", 0, data=q)
        undo = dict(target="p1", date=20270104, reason="mistaken import")
        self.assertEqual(
            self.call("reverse", "VOID", 1, **undo).get("error"), "bankReversalEvidence"
        )
        r = self.call("reverse", "VOID", 1, **undo, mistakenImport="act-4")
        self.assertEqual(r["reversals"][0]["original"]["evidence"], "B/01")
        self.assertEqual(r["reversals"][0]["original"]["amount"], 11880000)
        self.assertEqual(r["reversals"][0]["mistakenImport"], "act-4")
        self.assertIn("bankReversalReview", r["warnings"])

    def test_future_month_after_full_ledger_revision_replays_without_replacing_history(self):
        from copy import deepcopy

        q = sample((202512,))
        q["asOf"] = 20251231
        replacement = deepcopy(q["register"]["employees"][0]["ledger"])
        replacement["months"][0].update(gross=31000000)
        q["corrections"] = [
            dict(id="rep", person="A", ledger=replacement, date=20251231, reason="timesheet")
        ]
        self.assertEqual(self.call("post", "D", 0, data=q)["revision"], 1)
        self.call("close", "Z", 1, period="2025-12")
        q["asOf"] = 20260131
        q["register"]["employees"][0]["ledger"]["months"].append(
            dict(replacement["months"][0], month=202601, gross=27000000)
        )
        current = self.call("post", "J", 2, data=q)
        self.assertEqual([a["gross"] for a in current["accounts"]], [31000000, 27000000])

    def test_two_processes_cannot_both_post_against_one_revision(self):
        from concurrent.futures import ThreadPoolExecutor

        q = sample((202512,))
        self.call("post", "B", 0, data=q)
        q["events"] = [pay(evidence="B/1")]
        with ThreadPoolExecutor(2) as pool:
            futures = [pool.submit(self.call, "post", n, 1, data=q) for n in ("p", "q")]
        answers = [f.result() for f in futures]
        self.assertEqual(sum(x.get("error") == "journalStale" for x in answers), 1)
        self.assertEqual(self.call()["totals"]["paid"], 11880000)
        self.assertEqual(self.call()["revision"], 2)
        self.assertEqual(self.call("post", "p3", 2, data=q).get("error"), "unchangedJournal")

    def test_paid_transfer_crosses_2025_2026_with_two_distinct_tax_editions(self):
        from copy import deepcopy
        from test_benefits import request, leave, row

        q = sample((202512, 202601))
        b = request(leave(20251201, 14))
        b.update(hired=202511, history=[row(202511)])
        src = dict(mode="singleLeave", job=dict(employer="KZ", contract="CA", benefits=b))
        q["leaves"] = [dict(id="L", person="A", leave=src)]
        new = deepcopy(src)
        after = deepcopy(b)
        after["events"] = [dict(leave=dict(id="L2", start=20260112, days=14, granted=0))]
        after["history"].append(row(202512))
        new["job"].update(
            transfer=dict(kind="agreement", order="T", request="statement", date=20251128),
            replacement=dict(order="O2", benefits=after),
        )
        q["corrections"] = [
            dict(date=20260201, id="T", reason="late order", person="A", leaveId="L", leave=new)
        ]
        q["events"] = [pay(date=20251125)]
        self.assertEqual(json.loads(invoke(q).stdout).get("error"), "unallocatedPayment")
        q["events"] = [pay(date=20251205)]
        r = result(q)
        self.assertEqual(
            [(x["gross"], x["opvr"], x["sn"]) for x in r["taxReplay"]],
            [(-10000000, -250000, -518000), (10000000, 350000, 528000)],
        )
        self.assertEqual(r["versions"][0]["quarters"], ["2025-Q4", "2026-Q1"])
        self.assertEqual(r["cash"]["2025-12"]["paid"], 11880000)

    def test_recovery_cannot_use_unrelated_overpayment_to_exceed_repriced_net(self):
        from test_payroll import facts

        q = facts("payroll-journal/preview")
        q["events"][1]["amount"] += 500000
        q["corrections"][1]["recover"][0]["revisedNet"] -= 500000
        self.assertEqual(json.loads(invoke(q).stdout).get("error"), "leaveTaxDeltaReview")

    def test_single_job_does_not_credit_a_different_contract(self):
        from test_payroll import facts

        q = facts("payroll-journal/preview")
        q["register"]["employees"][0]["contract"] = "unrelated"
        self.assertEqual(json.loads(invoke(q).stdout).get("error"), "leaveContractRequired")
