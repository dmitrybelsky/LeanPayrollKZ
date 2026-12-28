"""P79–P80. Synthetic statements and local exchange. Amounts in tiyn."""

import unittest
from copy import deepcopy
from test_p45_p57 import rule, cli
from test_p64_p65 import batch
from test_p69_p70 import exchange, retry


def book(y=2025):
    q = batch(y)
    bank, cash = q["statement"]["lines"]
    who = dict(person="P", contract="C")
    a = dict(who, obligation="wage")
    org = dict(organization="KZ", month=y * 100 + 2)
    st = dict(org, revision=1, sent=y * 10000 + 220)
    first = dict(st, id="S", lines=[dict(bank, **a, amount=60)])
    second = dict(st, id="T", lines=[dict(cash, **a, amount=40)])
    archive = dict(
        statements=[first, dict(deepcopy(first), revision=2), second],
        projects=[dict(q["projects"][0], bank="123")],
        banks=[dict(id="123")],
        obligations=[dict(a, net=100, due=bank["due"])],
    )
    credit = dict(
        receipt="B",
        operation="debit-1",
        channel="bank",
        kind="credit",
        account=bank["account"],
        project="Z",
        bank="123",
        date=y * 10000 + 220,
        amount=60,
        allocations=[dict(a, id="A", statement="S", revision=1, line="01", amount=60)],
    )
    repeat = deepcopy(credit)
    repeat["allocations"][0]["revision"] = 2
    paid = dict(
        receipt="K",
        operation="cash-1",
        channel="cash",
        kind="cash",
        signed=True,
        till="T",
        date=y * 10000 + 221,
        amount=40,
        allocations=[dict(a, id="C", statement="T", revision=1, line="02", amount=40)],
    )
    execution = dict(receipts=[credit, repeat, paid], balances=[q["balances"][0]])
    return dict(org, date=q["date"], archive=archive, execution=execution)


class Payments(unittest.TestCase):
    def test_two_revisions_and_cash_count_one_debit(self):
        for year in range(2023, 2028):
            q = book(year)
            r = rule("statementBook", **q)
            self.assertTrue(r["matched"], r)
            self.assertEqual((r["bankNet"], r["cashNet"], r["receipts"]), (60, 40, 2))
            self.assertEqual(r["balances"][0]["paid"], 100)

    def test_credit_predates_copy_but_not_original(self):
        q = book()
        q["archive"]["projects"][0]["end"] = 20250221
        q["archive"]["statements"][1]["sent"] = 20250221
        self.assertEqual(rule("statementBook", **q)["bankNet"], 60)
        q["execution"]["receipts"].pop(0)
        with self.assertRaisesRegex(ValueError, "allocationScope"):
            rule("statementBook", **q)

    def test_later_increase_cannot_authorize_earlier_debit(self):
        q = book()
        q["archive"]["statements"][0]["lines"][0]["amount"] = 59
        with self.assertRaisesRegex(ValueError, "excessCredit"):
            rule("statementBook", **q)

    def test_reduced_instruction_after_partial_refund(self):
        q = book()
        q["archive"]["statements"][1]["lines"][0]["amount"] = 50
        q["archive"]["obligations"][0]["net"] = 90
        q["execution"]["balances"][0].update(net=90, paid=90)
        charge = q["execution"]["receipts"][0]
        q["execution"]["receipts"].append(
            dict(
                charge,
                kind="return",
                receipt="R",
                operation="refund",
                amount=10,
                allocations=[
                    dict(charge["allocations"][0], amount=10, id="R", reference="A")
                ],
            )
        )
        r = rule("statementBook", **q)
        self.assertTrue(r["matched"], r)
        self.assertEqual((r["bankNet"], r["returned"]), (50, 10))
        q["execution"]["receipts"].pop()
        with self.assertRaisesRegex(ValueError, "excessCredit"):
            rule("statementBook", **q)

    def test_closed_project_accepts_only_historical_credits_and_refunds(self):
        q = book(2024)
        receipts = q["execution"]["receipts"]
        charge = receipts[0]
        refund = dict(
            charge,
            receipt="R",
            operation="return",
            kind="return",
            date=20250301,
            amount=25,
            allocations=[
                dict(charge["allocations"][0], id="R", amount=25, reference="A")
            ],
        )
        receipts.append(refund)
        q["date"] = 20250301
        q["execution"]["balances"][0].update(paid=75, remaining=25)
        r = rule("statementBook", **q)
        self.assertEqual(
            (r["bankNet"], r["returned"], r["balances"][0]["remaining"]), (35, 25, 25)
        )
        self.assertFalse(r["matched"])
        self.assertNotIn("balanceMismatch", [i["code"] for i in r["issues"]])
        q["archive"]["banks"][0].update(end=20240219)
        with self.assertRaisesRegex(ValueError, "inactiveBank"):
            rule("statementBook", **q)

    def test_no_relabelled_or_deleted_execution(self):
        for tamper in [
            "account",
            "bank",
            "operation",
            "signed",
            "revision",
            "removed",
            "channel",
            "shifted",
        ]:
            q = book()
            a, b, c = q["execution"]["receipts"]
            if tamper == "account":
                a["account"] = "KZ"
            if tamper == "bank":
                a["bank"] = b["bank"] = "999"
            if tamper == "operation":
                b["receipt"] = "another"
            if tamper == "signed":
                c["signed"] = False
            if tamper == "revision":
                q["archive"]["statements"][1]["revision"] = 3
            if tamper == "removed":
                q["archive"]["statements"][1]["lines"][0]["line"] = "03"
            if tamper == "channel":
                c["kind"] = "credit"
                c["account"] = a["account"]
            if tamper == "shifted":
                b["allocations"][0]["obligation"] = "other"
            with self.subTest(tamper=tamper), self.assertRaises(ValueError):
                rule("statementBook", **q)

    def test_partial_deposit_and_split_between_obligations(self):
        q = book()
        archive = q["archive"]
        a, _, c = q["execution"]["receipts"]
        archive["obligations"][0]["net"] = 80
        archive["obligations"].append(
            dict(archive["obligations"][0], obligation="bonus", net=20)
        )
        for st in archive["statements"][:2]:
            instruction = st["lines"][0]
            instruction["amount"] = 40
            st["lines"].append(
                dict(instruction, line="03", amount=20, obligation="bonus")
            )
        for r in q["execution"]["receipts"][:2]:
            p = r["allocations"][0]
            p["amount"] = 40
            r["allocations"].append(
                dict(p, id="extra", line="03", amount=20, obligation="bonus")
            )
        c.update(kind="deposit")
        q["execution"]["balances"][0].update(paid=60, remaining=40, deposited=40)
        out = rule("statementBook", **q)
        self.assertTrue(out["matched"], out)
        self.assertEqual(
            [(x["obligation"], x["paid"]) for x in out["obligations"]],
            [("bonus", 20), ("wage", 40)],
        )
        c2 = deepcopy(c)
        c2.update(receipt="K2", operation="release", kind="release")
        c2["allocations"][0].update(id="C2", reference="C")
        q["execution"]["receipts"].append(c2)
        q["execution"]["balances"][0].update(paid=100, remaining=0, deposited=0)
        self.assertTrue(rule("statementBook", **q)["matched"])
        archive["obligations"][1]["net"] -= 1
        with self.assertRaisesRegex(ValueError, "overAllocation"):
            rule("statementBook", **q)

    def test_shared_journal_across_cli_runs_and_years(self):
        from tempfile import TemporaryDirectory
        from pathlib import Path
        from test_p58_p71 import put

        with TemporaryDirectory() as temp:
            root = Path(temp)

            def submit(q):
                return cli(
                    [
                        "app/assurance.py",
                        "statement-book",
                        str(root / "archive"),
                        "--pin",
                        put(root / "archive", q["archive"]),
                        "--execution",
                        str(root / "execution"),
                        "--execution-pin",
                        put(root / "execution", q["execution"]),
                        "--journal",
                        str(root / "book.db"),
                    ],
                    {k: q[k] for k in ("organization", "month", "date")},
                )

            first = submit(book())
            self.assertTrue(first["matched"])
            self.assertEqual(submit(book()), first)
            q = book()
            q["execution"]["receipts"].pop()
            self.assertEqual(submit(q)["error"], "paymentHistory")
            self.assertEqual(submit(book(2026))["error"], "reusedPayment")
            self.assertEqual(submit(book()), first)

    def test_gate_requires_a_pinned_catalogue(self):
        from test_p58_p71 import SignedGate, put

        f = SignedGate()
        f.setUp()
        self.addCleanup(f.doCleanups)
        q = book(2026)
        q["date"] = 20260301
        r = rule("statementBook", **q)
        root = f.r / "inputs"
        f.stage(
            "P50",
            dict(
                book=True,
                date=q["date"],
                archive=put(root / "P50.archive", q["archive"]),
                execution=put(root / "P50.execution", q["execution"]),
            ),
            r,
        )
        f.policy.update(
            approvedInputs=dict(P50=f.m["inputs"]["P50"]),
            inventory=dict(f.s, payroll=[dict(person="P", contract="C", net=100)]),
        )
        self.assertIn("P79", f.check(True)["blocked"])
        f.policy["paymentCatalogue"] = {
            k: q["archive"][k] for k in ["projects", "banks"]
        }
        self.assertIn("P79", f.check(True)["blocked"])
        f.policy["paymentHistory"] = put(root / "P50.history", [book(2025)])
        self.assertIn("P79", f.check(True)["blocked"])
        f.policy["paymentHistory"] = put(root / "P50.history", [])
        out = f.check(True)
        self.assertIn("P50", out["reproduced"], out)
        self.assertFalse({"P64", "P79", "P50"}.intersection(out["blocked"]), out)
        f.policy["paymentCatalogue"]["banks"][0]["id"] = "other"
        self.assertIn("P79", f.check(True)["blocked"])


class Exchange(unittest.TestCase):
    def test_zero_funds_late_enbek_and_business_duplicate(self):
        for y in range(2023, 2028):
            d = exchange(y)
            retry(d)
            due = rule("channelTrial", **d)["deadlines"][0]["due"]
            accepted = d["response"]["answers"][1]["history"][-1]
            accepted["at"] = d["response"]["signedOn"] = due
            self.assertTrue(rule("channelTrial", **d)["matched"])
            accepted["at"] = d["response"]["signedOn"] = due + 1
            r = rule("channelTrial", **d)
            self.assertFalse(r["matched"])
            self.assertEqual(r["results"][1]["status"], "accepted")
            self.assertTrue(r["results"][1]["late"])
            self.assertEqual(r["retry"], [])
            accepted["at"] = d["response"]["signedOn"] = due
            for x in [d["dispatch"]["items"][0], d["response"]["answers"][0]["item"]]:
                x["payload"]["amount"] = 0
            r = rule("channelTrial", **d)
            self.assertFalse(r["matched"])
            self.assertEqual(r["results"][0]["code"], "zeroAmount")
            self.assertEqual(r["results"][1]["status"], "accepted")
            d["dispatch"]["items"].append(
                dict(d["dispatch"]["items"][1], id="another", reference="other")
            )
            with self.assertRaisesRegex(ValueError, "duplicateBusinessEvent"):
                rule("channelTrial", **d)

    def test_permanent_failure_cannot_requeue(self):
        line = dict(id="e", digest="a" * 64, version=1)
        prior = dict(line, attempt=1, status="pending", receipt="")
        ack = dict(prior, status="rejected", receipt="N", code="permanent")
        rejected = rule("exchangeRows", batch=[line], prior=[prior], answers=[ack])
        same = rule("exchangeRows", batch=[line], prior=rejected["rows"], answers=[])
        self.assertEqual(same["send"], [])
        self.assertEqual(same["rows"][0]["code"], "permanent")


class LocalExchange(unittest.TestCase):
    def setUp(self):
        from test_p41_p42 import Fixture

        f = Fixture()
        f.setUp()
        self.addCleanup(f.doCleanups)
        self.f = f
        self.send = f.allow("clerk", ["send/hcm.time", "status/hcm.time"])
        self.background = f.allow("scheduler", ["send/hcm.time", "status/hcm.time"])
        self.peer = f.allow("HCM", ["inbox/hcm.time", "answer/hcm.time"])

    def test_manual_and_background_share_one_business_event(self):
        row = dict(
            id="first", version=1, payload=dict(person="P", date=20260105, minutes=480)
        )
        q = dict(route="hcm.time", rows=[row])
        first = self.send("send", **q)
        row["id"] = "retry"
        self.assertEqual(self.background("send", **q)["send"], [])
        self.assertEqual(self.background("status", **q)["rows"][0]["status"], "pending")
        ack = dict(first["rows"][0], status="accepted", receipt="hcm-1")
        self.peer("answer", route=q["route"], answers=[ack])
        self.assertEqual(self.send("status", **q)["rows"], [ack])
        self.assertEqual(self.send("send", **q)["send"], [])
        with self.assertRaisesRegex(ValueError, "unchangedRevision"):
            self.background("send", route=q["route"], rows=[dict(row, version=2)])
        row["payload"]["minutes"] = 481
        with self.assertRaisesRegex(ValueError, "conflictingDigest"):
            self.send("send", **q)
        row.update(schema="kz/2", version=2)
        with self.assertRaisesRegex(ValueError, "channelVersion"):
            self.background("send", **q)

    def test_late_retry_does_not_block_timely_event(self):
        client = self.f.allow("HR", ["send/enbek"])
        peer = self.f.allow("ESUTD", ["answer/enbek"])
        self.f.api.clock = lambda: 20260106
        rows = [
            dict(
                id="hire",
                version=1,
                payload=dict(person="P", contract="C", date=20260105, action="hire"),
            )
        ]
        first = client("send", route="enbek", rows=rows)
        peer(
            "answer",
            route="enbek",
            answers=[
                dict(
                    first["rows"][0],
                    status="rejected",
                    receipt="late",
                    code="temporary",
                )
            ],
        )
        self.f.api.clock = lambda: 20260114
        rows[0]["id"] = "scheduled"
        rows.append(
            dict(
                id="on-time",
                version=1,
                payload=dict(person="Q", contract="T", date=20260113, action="hire"),
            )
        )
        result = client("send", route="enbek", rows=rows)
        self.assertEqual(result["send"], ["on-time"])
        self.assertEqual(result["review"], ["hire"])
        self.assertEqual(result["rows"][0]["attempt"], 1)

    def test_absent_receiver_has_no_success_or_retry(self):
        row = dict(
            id="lost", version=1, payload=dict(person="P", date=20260105, minutes=480)
        )
        answer = self.background("status", route="hcm.time", rows=[row])
        self.assertEqual(
            answer, dict(rows=[dict(id="lost", status="unknown")], send=[])
        )


class SignedExchange(unittest.TestCase):
    def setUp(self):
        from test_p69_p70 import Evidence

        self.e = Evidence()
        self.e.setUp()
        self.addCleanup(self.e.doCleanups)

    def test_deleted_observations_need_recipient_enquiry(self):
        d = exchange()
        self.assertTrue(self.e.journal(d)["retry"])
        path = self.e.f.r / "channels.db"
        path.unlink()
        self.assertEqual(self.e.journal(d).get("error"), "recipientStatusRequired")

    def test_receipt_cannot_be_replaced_under_a_new_reference(self):
        d = exchange()
        self.e.journal(d)
        a = d["response"]["answers"][1]
        d["dispatch"]["items"][1].update(id="alias", reference="new")
        a.update(id="alias", item=deepcopy(d["dispatch"]["items"][1]))
        a["history"][0]["receipt"] = "second"
        self.assertIn("error", self.e.journal(d))

    def test_gate_requires_independent_routes_and_prior(self):
        from test_p58_p71 import put

        f = self.e.f
        d = exchange()
        retry(d)
        self.e.sign(
            "P54",
            dict(dispatch=d["dispatch"]),
            d["response"],
            rule("channelTrial", **d),
        )
        self.assertIn("P80", f.check(True)["blocked"])
        f.policy["interfaces"] = deepcopy(d["dispatch"]["interfaces"])
        path = f.r / "inputs/P54.archive"
        f.policy["channelArchive"] = put(path, [])
        self.assertNotIn("P80", f.check(True)["blocked"])
        f.policy["interfaces"][0]["source"] = "UPP"
        self.assertIn("P80", f.check(True)["blocked"])
        f.policy["interfaces"] = d["dispatch"]["interfaces"]
        put(path, [{}])
        self.assertEqual(f.check(True)["error"], "pinMismatch")


class Recovery(unittest.TestCase):
    def test_http_receiver_survives_loss_of_sender_ids(self):
        import json
        import subprocess
        import sys
        from test_payroll import ROOT

        result = json.loads(
            subprocess.check_output([sys.executable, ROOT / "examples/gateway_demo.py"])
        )
        self.assertEqual(result["resend"], ["B"])
        self.assertEqual(result["observed"], ["accepted", "rejected"])
        self.assertEqual(result["backgroundRepeat"], [])
        self.assertEqual(result["settled"], ["accepted", "accepted"])

    def test_lookup_requires_same_content_and_missing_receiver_is_quarantined(self):
        from test_p41_p42 import Fixture

        f = Fixture()
        f.setUp()
        self.addCleanup(f.doCleanups)
        submit = f.allow("clerk", ["send/hcm.time", "status/hcm.time"])
        row = dict(
            id="old", version=1, payload=dict(person="P", date=20260105, minutes=480)
        )
        q = dict(route="hcm.time", rows=[row])
        submit("send", **q)
        row["payload"]["minutes"] += 1
        with self.assertRaisesRegex(ValueError, "conflictingDigest"):
            submit("status", **q)
        row["payload"]["minutes"] -= 1
        f.path.unlink()
        with self.assertRaisesRegex(ValueError, "recipientStatusRequired"):
            submit("send", **q)

    def test_zero_rules_for_finance_and_information(self):
        from test_p41_p42 import Fixture, ROUTES

        f = Fixture()
        f.setUp()
        self.addCleanup(f.doCleanups)
        submit = f.allow("clerk", ["send/bus.accounting", "send/smartErg"])
        with self.assertRaisesRegex(ValueError, "zeroAmount"):
            submit(
                "send",
                route="bus.accounting",
                rows=[
                    dict(
                        id="a",
                        version=1,
                        payload=dict(ROUTES["bus.accounting"], amount=0),
                    )
                ],
            )
        out = submit(
            "send",
            route="smartErg",
            rows=[
                dict(
                    id="slip",
                    version=1,
                    payload=dict(person="P", gross=0, withheld=0, net=0),
                )
            ],
        )
        self.assertEqual(out["send"], ["slip"])
