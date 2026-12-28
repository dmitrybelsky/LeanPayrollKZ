"""Public Lean JSON and local reports, synthetic data only."""

from test_payroll import compute, ROOT
import json
import subprocess
import sys
import unittest


def evaluate(op, data):
    result = compute(dict(mode="rules", op=op, data=data))
    if "error" in result:
        raise ValueError(result["error"])
    return result["result"]


def posting():
    return dict(
        id="line1",
        document="payroll",
        person="P",
        contract="C",
        department="D",
        project="East",
        kind="gross",
        debit="7210",
        credit="3350",
        amount=4000000,
    )


class Posting(unittest.TestCase):
    def test_same_totals_wrong_actual_centre(self):
        row = posting()
        actual = dict(row, project="West", receipt="FI-1")
        q = dict(
            month=202301,
            organization="KZ",
            expected=[row],
            draft=[row],
            actual=[actual],
        )
        out = evaluate("postingCheck", q)
        self.assertFalse(out["ready"])
        self.assertEqual(
            [
                (f["rule"], f["field"], f["document"], f["person"])
                for f in out["issues"]
            ],
            [("KZ21", "project", "payroll", "P")],
        )


class PayDates(unittest.TestCase):
    def test_preceding_workday_and_exit(self):
        for ym, dom, expected in [
            (202302, 5, 20230303),
            (202312, 1, 20231229),
            (202402, 10, 20240307),
            (202505, 1, 20250530),
            (202605, 7, 20260605),
            (202705, 5, 20270604),
        ]:
            q = dict(month=ym, day=dom, week=5)
            self.assertEqual(evaluate("payDeadline", q), expected)
        self.assertEqual(
            evaluate("payDeadline", dict(month=202605, day=7, week=6)), 20260606
        )
        self.assertEqual(
            evaluate("payDeadline", dict(month=202403, exit=20240319, week=5)), 20240327
        )
        for day in (0, 11):
            with self.assertRaises(ValueError):
                evaluate("payDeadline", dict(month=202304, day=day))
        with self.assertRaisesRegex(ValueError, "calendarRequired"):
            evaluate("payDeadline", dict(month=202712, day=5))

    def test_rate_at_each_execution_and_no_guess_for_future(self):
        q = dict(due=20260605, amount=36500000, policy="365")
        for when, days, bp, fee in [
            (20260605, 0, 1800, 0),
            (20260607, 2, 1800, 45000),
            (20260608, 3, 1700, 63750),
        ]:
            x = evaluate("wageDelay", dict(q, date=when))
            self.assertEqual((x["days"], x["rateBP"], x["fee"]), (days, bp, fee))
        leap = dict(due=20231231, date=20240101, amount=36600000)
        self.assertEqual(
            evaluate("wageDelay", dict(leap, policy="actual"))["fee"], 19688
        )
        self.assertEqual(evaluate("wageDelay", leap)["review"], "dayBasisRequired")
        future = dict(q, due=20270105, date=20270106)
        self.assertEqual(evaluate("wageDelay", future)["review"], "rateRequired")
        self.assertEqual(
            evaluate("wageDelay", dict(future, rateBP=1500, basis="NB"))["fee"], 18750
        )


def event(doc, kind, amount, date=20230605, **more):
    return dict(id=doc, kind=kind, amount=amount, date=date, **more)


class Execution(unittest.TestCase):
    def test_split_advance_return_and_deposit(self):
        bank = event("B", "credit", 100, part="bank", receipt="S1", account="one")
        back = event(
            "R", "return", 20, 20230606, part="bank", reference="B", receipt="S2"
        )
        dep = event("D", "deposit", 100, part="cash", receipt="register")
        q = dict(
            month=202305,
            asOf=20230607,
            due=20230605,
            net=300,
            paid=100,
            policy="365",
            events=[
                event("A", "advance", 100, 20230515, receipt="A1"),
                bank,
                dep,
                back,
            ],
        )
        x = evaluate("payExecution", q)
        self.assertEqual((x["debt"], x["deposited"], x["settled"]), (120, 100, 180))
        retry = event(
            "T",
            "credit",
            20,
            20230607,
            part="bank",
            reference="R",
            receipt="S3",
            account="two",
        )
        cash = event(
            "C",
            "release",
            100,
            20230607,
            part="cash",
            reference="D",
            receipt="RKO",
            signed=True,
        )
        q["events"] += [cash, retry]
        x = evaluate("payExecution", q)
        self.assertEqual((x["debt"], x["settled"], x["deposited"]), (0, 300, 0))
        self.assertEqual([p["amount"] for p in x["delays"]], [100, 20])
        self.assertTrue(all(p["review"] == "liabilityReview" for p in x["delays"]))
        for extra in [cash, dict(retry, id="repeat"), dict(retry, id="z", receipt="Z")]:
            with self.assertRaises(ValueError):
                evaluate("payExecution", dict(q, events=q["events"] + [extra]))


A = "KZ231230000000000001"
B = "KZ931230000000000002"
PAYER = "KZ661230000000000003"


def instruction(**kw):
    return dict(dict(id="p", channel="bank", account=A, approved=A, rest=True), **kw)


def codes(x):
    return {i["rule"] for i in x["issues"]}


class Distribution(unittest.TestCase):
    def test_fixed_priority_and_approved_version(self):
        primary = dict(instruction(), fixed=50000)
        del primary["rest"]
        secondary = instruction(id="b", account=B, approved=B)
        q = dict(date=20230705, amount=300000, parts=[primary, secondary])
        x = evaluate("payPlan", q)
        self.assertEqual([p["amount"] for p in x["parts"]], [50000, 250000])
        self.assertFalse(codes(x))
        for key, v, rule in [
            ("account", "KZ23123000000000000#", "V028"),
            ("account", A[:-1] + "2", "V028"),
            ("account", "", "C009"),
            ("approved", B, "V030"),
            ("reported", 0, "V040"),
            ("reported", 40000, "V026"),
        ]:
            self.assertIn(
                rule,
                codes(
                    evaluate(
                        "payPlan", dict(q, parts=[dict(primary, **{key: v}), secondary])
                    )
                ),
            )
        self.assertIn(
            "V029",
            codes(evaluate("payPlan", dict(q, parts=[instruction(), secondary]))),
        )
        future = dict(secondary, start=20230706, approved=A)
        self.assertFalse(
            codes(evaluate("payPlan", dict(q, parts=[instruction(), future])))
        )
        q.update(
            amount=101,
            parts=[
                dict(id="a", channel="cash", bp=7000),
                dict(id="b", channel="cash", bp=3000),
            ],
        )
        self.assertEqual(
            [p["amount"] for p in evaluate("payPlan", q)["parts"]], [71, 30]
        )
        q["parts"][1]["bp"] = 2900
        self.assertIn("V026", codes(evaluate("payPlan", q)))


def worker(person="P", net=300):
    return dict(
        person=person,
        gross=net + 100,
        withheld=100,
        net=net,
        paid=0,
        parts=[instruction()],
        events=[],
    )


def batch(**kw):
    payer = dict(organization="ORG", account=PAYER, approved=PAYER, enabled=True)
    return dict(
        dict(
            month=202305,
            date=20230605,
            asOf=20230604,
            day=5,
            week=5,
            organization="ORG",
            run="J1",
            version="v1",
            stage="prepare",
            payer=payer,
            limit=1000,
            people=[worker()],
        ),
        **kw,
    )


class Batch(unittest.TestCase):
    def test_shared_account_and_batch_limit(self):
        q = batch()
        x = evaluate("payRun", q)
        self.assertTrue(x["ready"], x)
        self.assertEqual(x["file"][0]["amount"], 300)
        second = worker("B")
        second["parts"][0]["account"] = "kz23 1230 0000 0000 0001"
        q["people"].append(second)
        x = evaluate("payRun", q)
        self.assertEqual(x["notices"][0]["rule"], "V044")
        self.assertTrue(x["ready"])
        q["people"].append(worker("C"))
        x = evaluate("payRun", q)
        self.assertEqual(codes(x), {"V044"})
        self.assertFalse(x["file"])
        q["people"] = [worker(str(i), 35000000) for i in range(30)]
        q.update(
            limit=1000000000,
            exceptions=[
                dict(account=A, people=[str(i) for i in range(30)], document="X")
            ],
        )
        x = evaluate("payRun", q)
        self.assertEqual(codes(x), {"V045"})
        self.assertEqual(x["issues"][0]["excess"], 50000000)
        self.assertFalse(x["file"])
        self.assertIn("V039", codes(evaluate("payRun", batch(payer={}))))

    def test_issued_pending_cancel_external_and_negative(self):
        r = worker()
        r["parts"][0]["issued"] = "order"
        q = batch(people=[r])
        x = evaluate("payRun", q)
        self.assertFalse(x["file"])
        self.assertEqual(codes(x), {"V017", "C011"})
        r["parts"][0]["sent"] = 20230604
        self.assertEqual(codes(evaluate("payRun", q)), {"V017"})
        r["parts"][0]["cancelled"] = "void"
        r["events"] = [
            event(
                "E",
                "external",
                300,
                20230604,
                part="p",
                receipt="Ext",
                replaces="order",
            )
        ]
        x = evaluate("payRun", q)
        self.assertTrue(x["ready"], x)
        self.assertFalse(x["file"])
        self.assertEqual(x["archive"][0]["debt"], 0)
        del r["events"][0]["replaces"]
        self.assertIn("V031", codes(evaluate("payRun", q)))
        r = worker(net=-100)
        x = evaluate("payRun", batch(people=[r]))
        self.assertIn("V060", codes(x))
        r = worker(net=0)
        r["parts"] = []
        self.assertTrue(evaluate("payRun", batch(people=[r]))["ready"])
        r.update(net=1)
        self.assertTrue(
            {"V016", "V025"} <= codes(evaluate("payRun", batch(people=[r])))
        )
        x = evaluate("payRun", batch(stage="reconcile", asOf=20230606))
        self.assertTrue({"V017", "KZ19"} <= codes(x))
        self.assertFalse(x["file"])
        self.assertEqual(x["archive"][0]["debt"], 300)

    def test_writ_recipient_loan_exit_and_correction(self):
        r = worker(net=100000)
        r.update(
            gross=180000,
            withheld=80000,
            obligations=[
                dict(document="W1", recipient="R", taken=30000),
                dict(document="W2", recipient="R", taken=20000),
                dict(
                    document="L",
                    kind="loan",
                    planned=50000,
                    taken=30000,
                    opening=100000,
                    closing=70000,
                    reason="limit",
                    consent="C",
                ),
            ],
            remittances=[dict(document="W1", recipient="R", amount=50000, id="wire")],
        )
        q = batch(people=[r], limit=500000)
        x = evaluate("payRun", q)
        self.assertEqual(
            [i["delta"] for i in x["issues"] if i["rule"] == "V027"], [20000, -20000]
        )
        self.assertIn("V041", codes(x))
        r["obligations"][2].update(carry=20000, nextMonth=202306)
        r["remittances"][0]["amount"] = 30000
        r["remittances"].append(
            dict(document="W2", recipient="R", amount=20000, id="wire2")
        )
        self.assertTrue(evaluate("payRun", q)["ready"])
        r.update(
            exit=20230531,
            reimbursements=[
                dict(id="A", date=20230520, amount=18000),
                dict(id="B", date=20230601, amount=18000, repeat=True),
            ],
            correction="pending",
        )
        x = evaluate("payRun", q)
        self.assertEqual(len([i for i in x["issues"] if i["rule"] == "V059"]), 2)
        self.assertIn("V031", codes(x))


class PostingControls(unittest.TestCase):
    def test_no_netting_four_months(self):
        periods = [
            dict(
                month=ym,
                rows=[
                    dict(person="A", kind="salary", amount=amount),
                    dict(person="A", kind="overtime", amount=400000 - amount),
                ],
            )
            for ym, amount in zip(
                [202310, 202311, 202312, 202401], [390000, 390000, 400000, 320000]
            )
        ]
        q = dict(month=202401, periods=periods)
        x = evaluate("costHistory", q)
        self.assertEqual(
            {v["kind"]: v["change"] for v in x["changes"]},
            {"salary": -80000, "overtime": 80000},
        )
        self.assertEqual(x["series"][0]["amounts"], [390000, 390000, 400000, 320000])
        with self.assertRaises(ValueError):
            evaluate("costHistory", dict(q, periods=periods[1:]))

    def test_expected_postings_follow_analytics_and_bank_reversals(self):
        entries = [
            posting(),
            dict(posting(), kind="opvr", credit="3250", amount=100000),
        ]
        for x in entries:
            del x["id"]
        q = dict(
            organization="KZ",
            month=202501,
            entries=entries,
            mappings=[
                dict(center="base", program="p", source="city"),
                dict(person="P", center="person", program="p", source="city"),
                dict(
                    person="P", kind="opvr", center="tax", program="p2", source="state"
                ),
                dict(person="P", kind="opvr", start=20250201, center="future"),
            ],
            funding=True,
            payments=[
                dict(
                    person="P",
                    id="B",
                    date=20250103,
                    amount=10,
                    kind="credit",
                    receipt="s1",
                ),
                dict(
                    person="P",
                    id="R",
                    date=20250105,
                    amount=5,
                    kind="return",
                    receipt="s2",
                    reference="B",
                ),
            ],
        )
        x = evaluate("postingDraft", q)
        self.assertTrue(x["ready"], x)
        e = x["entries"]
        self.assertEqual([t["center"] for t in e[:2]], ["person", "tax"])
        self.assertEqual(e[1]["program"], "p2")
        self.assertEqual(
            [(t["debit"], t["credit"]) for t in e[2:]],
            [("3350", "1030"), ("1030", "3350")],
        )
        check = dict(
            month=202501,
            organization="KZ",
            expected=e,
            draft=e,
            actual=[dict(t, receipt="FI") for t in e],
        )
        self.assertTrue(evaluate("postingCheck", check)["ready"])
        check["actual"].pop()
        check["actual"][0].update(temporary=True, source="other", center="other")
        check["actual"].append(check["actual"][1])
        r = evaluate("postingCheck", check)
        self.assertTrue({"V020", "V022", "PCC09", "KZ21"} <= codes(r))
        self.assertTrue({"source", "center"} <= {i["field"] for i in r["issues"]})
        q["mappings"].append(q["mappings"][2])
        self.assertIn("C018", codes(evaluate("postingDraft", q)))

    def test_cost_scope_unallocated_and_technical(self):
        part = dict(person="A", contract="C", department="D", gross=400000)
        rule = dict(
            person="A",
            contract="C",
            department="D",
            targets=[
                dict(project="X", cost="sales", bp=6000),
                dict(project="Y", cost="admin", bp=3500),
            ],
        )
        q = dict(balances=[part], rules=[rule])
        x = evaluate("costScope", q)
        self.assertEqual(x["issues"][0]["remaining"], 20000)
        self.assertEqual(x["issues"][0]["bp"], 9500)
        rule["targets"][1].update(bp=4000, project="")
        self.assertIn("C018", codes(evaluate("costScope", q)))
        rule["targets"][1]["project"] = "Y"
        self.assertTrue(evaluate("costScope", q)["ready"])

    def test_fund_penalty_delta_and_settlement_account(self):
        item = dict(
            person="A",
            period=202412,
            month=202412,
            fund="opvr",
            amount=1000000,
            events=[
                event("p", "pay", 1000000, 20250131),
                event("pen", "penaltyPay", 100, 20250131),
            ],
        )
        q = dict(
            month=202501,
            ledger=dict(mode="funds", asOf=20250131, items=[item]),
            penaltyAccount="3390",
            expense="7470",
            document="fees",
            prior=[],
        )
        x = evaluate("fundPostings", q)
        self.assertEqual(
            [(i["debit"], i["credit"]) for i in x["entries"]],
            [("3250", "1030"), ("3390", "1030"), ("7470", "3390")],
        )
        self.assertEqual(x["entries"][-1]["amount"], x["items"][0]["penalty"])
        q["prior"] = [
            dict(
                person="A",
                month=202412,
                period=202412,
                fund="opvr",
                amount=x["items"][0]["penalty"],
            )
        ]
        self.assertEqual(len(evaluate("fundPostings", q)["entries"]), 2)
        del q["penaltyAccount"]
        with self.assertRaises(ValueError):
            evaluate("fundPostings", q)


def report(script, q, *args, rc=0):
    p = subprocess.run(
        [sys.executable, ROOT / "app" / (script + ".py"), *args],
        input=json.dumps(q),
        text=True,
        capture_output=True,
        timeout=30,
    )
    if p.returncode != rc:
        raise AssertionError((p.returncode, p.stdout[:1000], p.stderr[:400]))
    return json.loads(p.stdout)


def source(ym=202305):
    from test_register import person

    a = person("P", 30000000)
    a["ledger"]["months"] = [dict(a["ledger"]["months"][0], month=ym)]
    return dict(organization="ORG", employees=[a])


def payout(year=2023):
    return dict(
        register=source(year * 100 + 5),
        **batch(
            month=year * 100 + 5,
            date=year * 10000 + 605,
            asOf=year * 10000 + 604,
            day=10,
            limit=100000000,
            people=[dict(person="P", parts=[instruction()], events=[])],
        ),
    )


class Reports(unittest.TestCase):
    def test_preview_and_confirmation_use_recalculated_register(self):
        q = payout()
        x = report("disbursement", q)
        row = x["file"][0]
        self.assertEqual(row["amount"], 23760000)
        self.assertTrue(x["ready"])
        q.update(stage="reconcile", asOf=20230606)
        q["people"][0].update(
            events=[
                event(
                    "bank", "credit", row["amount"], part="p", receipt="stmt", account=A
                )
            ]
        )
        result = report("disbursement", q)
        self.assertEqual(result["archive"][0]["debt"], 0)
        self.assertEqual(result["file"], [])
        q["register"]["employees"][0]["ledger"]["months"][0]["gross"] += 100000
        x = report("disbursement", q, rc=1)
        self.assertIn("V024", codes(x))
        q["people"][0]["net"] = 123
        self.assertIn("error", report("disbursement", q, rc=2))

    def test_authorized_local_file_and_cross_version_duplicate(self):
        import tempfile
        from pathlib import Path

        with tempfile.TemporaryDirectory() as folder:
            db = str(Path(folder) / "bank.db")
            q = payout()
            x = report("disbursement", q)
            self.assertIn(
                "error", report("disbursement", q, "--db", db, "--export", rc=2)
            )
            q["approval"] = dict(checksum=x["checksum"], actor="A", document="S")
            out = report("disbursement", q, "--db", db, "--export")
            self.assertEqual(out["export"]["bank"][0]["amount"], 23760000)
            self.assertIn(
                "error", report("disbursement", q, "--db", db, "--export", rc=2)
            )
            q.update(version="v2", run="renamed")
            q["people"][0]["parts"][0].update(id="renamed", account=B, approved=B)
            self.assertIn(
                "error", report("disbursement", q, "--db", db, "--export", rc=2)
            )
            q["approval"]["checksum"] = report("disbursement", q)["checksum"]
            self.assertIn(
                "error", report("disbursement", q, "--db", db, "--export", rc=2)
            )

    def test_reissue_only_against_same_order_and_return(self):
        import tempfile
        from pathlib import Path

        with tempfile.TemporaryDirectory() as folder:
            db = str(Path(folder) / "orders.db")
            q = payout()

            def send(rc=0):
                q["approval"] = dict(
                    checksum=report("disbursement", q)["checksum"],
                    actor="A",
                    document="sign",
                )
                return report("disbursement", q, "--db", db, "--export", rc=rc)

            first = send()
            order = first["export"]["bank"][0]["order"]
            restored = report("disbursement", {}, "--db", db, "--read", first["packet"])
            self.assertEqual(restored["export"], first["export"])
            q.update(asOf=20230607, date=20230608, version="v2", prior=first["packet"])
            row = q["people"][0]
            row["parts"][0].update(issued=order, sent=20230605, retryApproval="R")
            row["events"] = [
                event(
                    "B",
                    "credit",
                    23760000,
                    part="p",
                    order=order,
                    receipt="S",
                    account=A,
                ),
                event(
                    "R",
                    "return",
                    10000,
                    20230606,
                    reference="B",
                    part="p",
                    receipt="S2",
                ),
            ]
            self.assertEqual(send()["export"]["bank"][0]["amount"], 10000)
            q["version"] = "v3"
            self.assertIn("error", send(rc=2))
            row["parts"][0]["issued"] = row["events"][0]["order"] = "forged"
            row["events"][1]["receipt"] = "other"
            self.assertIn("error", send(rc=2))

    def test_postings_from_one_payroll_and_actual(self):
        import tempfile
        from pathlib import Path

        pay = payout()
        pay.update(stage="reconcile", asOf=20230606)
        pay["people"][0]["events"] = [
            event("bank", "credit", 23760000, part="p", receipt="stmt", account=A)
        ]
        accounting = dict(
            register=source(202306),
            month=202306,
            document="J",
            rules=[
                dict(
                    person="P",
                    contract="CP",
                    department="D",
                    targets=[dict(project="office", cost="admin", bp=10000)],
                )
            ],
        )
        data = dict(accounting=accounting, disbursements=[pay])
        x = report("postings", data)
        self.assertEqual(x["status"], "draft")
        self.assertFalse(x["reconciled"])
        entries = x["entries"]
        self.assertEqual(
            [
                (e["document"], e["amount"])
                for e in entries
                if e["kind"] == "payment:credit"
            ],
            [("stmt", 23760000)],
        )
        data.update(draft=entries, actual=[dict(e, receipt="FI") for e in entries])
        x = report("postings", data)
        self.assertTrue(x["reconciled"], x)
        data["actual"].pop()
        x = report("postings", data, rc=1)
        self.assertEqual(codes(x), {"V020"})
        self.assertEqual(len(x["pending"]), 1)
        with tempfile.TemporaryDirectory() as folder:
            db = str(Path(folder) / "posting.db")
            data["approval"] = dict(checksum=x["checksum"], actor="A", document="OK")
            out = report("postings", data, "--export", "--db", db)
            self.assertEqual(out["export"], x["pending"])
            self.assertIn(
                "error", report("postings", data, "--export", "--db", db, rc=2)
            )
        data["draft"][0].update(temporary=True)
        self.assertFalse(report("postings", data, rc=1)["pending"])
        accounting["rules"][0]["targets"][0]["bp"] = 9500
        x = report("postings", data, rc=1)
        self.assertIn("V021", codes(x))
        self.assertFalse(x["entries"])

    def test_card_and_offcycle_accumulators(self):
        q = batch(
            month=202606,
            day=10,
            date=20260703,
            asOf=20260702,
            limit=100000000,
            people=[dict(person="A", parts=[instruction()], events=[])],
        )
        q["timecard"] = json.loads((ROOT / "examples/pay-terms.json").read_text())
        x = report("disbursement", q)
        self.assertEqual(x["file"][0]["amount"], 7462400)
        q = payout()
        q["cycle"] = "adjustment"
        self.assertIn("PCC08", codes(report("disbursement", q, rc=1)))
        check = dict(gross=30000000, net=23760000, ipn=2640000)
        q["people"][0]["control"] = dict(
            month=check, year=check, reason="ADJ", fromMonth=202305
        )
        self.assertTrue(report("disbursement", q)["ready"])
        q["people"][0]["control"]["year"] = dict(check, net=23760001)
        self.assertIn("PCC08", codes(report("disbursement", q, rc=1)))

    def test_special_reserve_separate_from_leave(self):
        source_record = dict(
            person="P",
            contract="CA",
            project="Office",
            document="MED",
            kind="wellness",
            basis="agreement",
            date=20251231,
            opening=40000,
            used=10000,
            target=50000,
            expense="7210",
            liability="3430",
            usage="V1",
        )
        q = dict(accounting=json.loads((ROOT / "examples/accounting.json").read_text()))
        source_record["person"] = "A"
        q["supplements"] = [
            source_record,
            dict(
                source_record,
                kind="retirementService",
                document="RET",
                target=25000,
                retirement="confirmation",
            ),
        ]
        x = report("postings", q)
        extra = [
            (e["kind"], e["amount"]) for e in x["entries"] if "special:" in e["kind"]
        ]
        self.assertEqual(
            extra,
            [
                ("special:wellness:use", 10000),
                ("special:wellness:increase", 20000),
                ("special:retirementService:use", 10000),
                ("special:retirementService:release", 5000),
            ],
        )
        del q["supplements"][1]["retirement"]
        self.assertIn("F105", codes(report("postings", q, rc=1)))

    def test_advance_only_then_remaining_salary(self):
        q = payout()
        q.update(cycle="advance", asOf=20230512, date=20230515)
        expected = dict(gross=30000000, net=23760000, ipn=2640000)
        r = q["people"][0]
        r.update(
            control=dict(
                month=expected, year=expected, reason="request", fromMonth=202305
            )
        )
        self.assertIn("F028", codes(report("disbursement", q, rc=1)))
        r["installment"] = 10000000
        x = report("disbursement", q)
        self.assertEqual(x["file"][0]["amount"], 10000000)
        r["installment"] = 30000000
        self.assertIn("F028", codes(report("disbursement", q, rc=1)))
        regular = worker(net=23760000)
        regular.update(
            paid=10000000,
            events=[
                event(
                    "A",
                    "advance",
                    10000000,
                    20230515,
                    receipt="advance",
                    ledgerAccount="1030",
                )
            ],
        )
        x = evaluate("payRun", batch(limit=50000000, people=[regular]))
        self.assertEqual(x["file"][0]["amount"], 13760000)

    def test_archive_advance_credits_regular_once(self):
        import tempfile
        from pathlib import Path

        with tempfile.TemporaryDirectory() as folder:
            db = str(Path(folder) / "archive.db")
            q = payout()
            q.update(cycle="advance", asOf=20230512, date=20230515)
            expected = dict(gross=30000000, net=23760000, ipn=2640000)
            q["people"][0].update(
                installment=10000000,
                control=dict(
                    month=expected, year=expected, reason="A", fromMonth=202305
                ),
            )

            def send(data, rc=0):
                check = report("disbursement", data, "--db", db)["checksum"]
                data["approval"] = dict(checksum=check, actor="A", document="OK")
                return report("disbursement", data, "--db", db, "--export", rc=rc)

            early = send(q)
            final = payout()
            self.assertIn("error", send(final, rc=2))
            final.update(priorAdvance=early["packet"])
            advance = early["export"]["bank"][0]
            final["people"][0]["events"] = [
                event(
                    "A",
                    "advance",
                    10000000,
                    20230515,
                    order=advance["order"],
                    receipt="A1",
                    ledgerAccount="1030",
                    account=A,
                )
            ]
            self.assertEqual(send(final)["export"]["bank"][0]["amount"], 13760000)

    def test_dated_banks_and_cash_evidence_fail_closed(self):
        q = batch()
        q["people"][0]["parts"][0]["sent"] = 20230604
        q["people"][0]["parts"][0]["issued"] = "S"
        q["people"][0]["events"] = [
            event(
                "B",
                "credit",
                300,
                20230603,
                part="p",
                order="S",
                account=A,
                receipt="X",
            )
        ]
        self.assertIn("C011", codes(evaluate("payRun", q)))
        q = batch()
        r = q["people"][0]
        r["events"] = [event("C", "cash", 300, 20230603, part="p", receipt="K")]
        with self.assertRaisesRegex(ValueError, "cashSignature"):
            evaluate("payRun", q)
        r["events"][0].update(signed=True, agent="D")
        with self.assertRaises(ValueError):
            evaluate("payRun", q)
        r["events"][0]["agentReport"] = "cashbook"
        self.assertIn("V024", codes(evaluate("payRun", q)))
        r["parts"] = [dict(id="p", channel="cash", rest=True)]
        self.assertTrue(evaluate("payRun", q)["ready"])
        q = batch()
        q["people"][0]["parts"][0]["orderDate"] = 20230606
        self.assertIn("C011", codes(evaluate("payRun", q)))
        q = batch()
        q["people"][0]["events"] = [
            event("extra", "credit", 1, 20230603, part="p", account=A, receipt="X")
        ]
        self.assertFalse(evaluate("payRun", q)["file"])

    def test_recovery_from_worker_cannot_become_another_wage(self):
        r = worker()
        r.update(
            employeeDebts=[
                dict(document="debt", opening=110, account="1250", basis="balance")
            ],
            collections=[
                event(
                    "back",
                    "repay",
                    100,
                    document="debt",
                    ledgerAccount="1010",
                    receipt="PKO",
                )
            ],
        )
        q = batch(people=[r], asOf=20230605)
        x = evaluate("payRun", q)
        self.assertEqual(x["archive"][0]["employeeDebts"][0]["remaining"], 10)
        self.assertEqual(x["file"][0]["amount"], 300)
        r["collections"][0]["amount"] = 111
        with self.assertRaises(ValueError):
            evaluate("payRun", q)
        r["collections"][0]["amount"] = 110
        x = evaluate(
            "postingDraft",
            dict(
                organization="ORG",
                month=202306,
                entries=[],
                payments=[
                    dict(e, person="P")
                    for e in evaluate("payRun", q)["archive"][0]["collections"]
                ],
            ),
        )
        self.assertEqual(
            (x["entries"][0]["debit"], x["entries"][0]["credit"]), ("1010", "1250")
        )


class Editions(unittest.TestCase):
    def test_payroll_and_accounting_across_all_editions(self):
        for year, opvr, admin, sales in [
            (2023, None, "7210", "7110"),
            (2024, "3220", "7210", "7110"),
            (2025, "3250", "7210", "7110"),
            (2026, "3250", "7210", "7110"),
            (2027, "3250", "7030", "7020"),
        ]:
            with self.subTest(year=year):
                pay = payout(year)
                pay["date"] = year * 10000 + 604
                x = report("disbursement", pay)
                amount = x["file"][0]["amount"]
                pay.update(stage="reconcile")
                pay["people"][0]["events"] = [
                    event(
                        "bank",
                        "credit",
                        amount,
                        pay["date"],
                        part="p",
                        receipt="RC",
                        account=A,
                    )
                ]
                acc = dict(
                    register=source(year * 100 + 6),
                    month=year * 100 + 6,
                    document="accrual",
                    rules=[
                        dict(
                            person="P",
                            contract="CP",
                            department="D",
                            targets=[
                                dict(project="East", cost="admin", bp=5000),
                                dict(project="West", cost="sales", bp=5000),
                            ],
                        )
                    ],
                )
                data = dict(accounting=acc, disbursements=[pay])
                entries = report("postings", data)["entries"]
                self.assertEqual(
                    {e["debit"] for e in entries if e["kind"] == "gross"},
                    {admin, sales},
                )
                self.assertEqual(
                    {e["credit"] for e in entries if e["kind"] == "opvr"},
                    {opvr} if opvr else set(),
                )
                self.assertEqual(
                    [e["amount"] for e in entries if e["kind"] == "payment:credit"],
                    [amount],
                )
                data.update(
                    draft=entries,
                    actual=[dict(e, receipt="FI-1") for e in reversed(entries)],
                )
                self.assertTrue(report("postings", data)["reconciled"])
                data["actual"][0]["organization"] = "other"
                self.assertIn("KZ21", codes(report("postings", data, rc=1)))

    def test_contract_deadlines_against_independent_month_scan(self):
        from datetime import date, timedelta

        calendar = {}
        for y in range(2023, 2028):
            cal = compute(dict(mode="calendar", year=y, week=5, hours=40))
            calendar.update({x["date"]: x["minutes"] for x in cal["days"]})
        queries = []
        results = []
        for index in range(59):
            year, month = divmod(index, 12)
            for dom in (1, 5, 10):
                d = date(2023 + year + (month == 11), (month + 1) % 12 + 1, dom)
                while not calendar[int(d.strftime("%Y%m%d"))]:
                    d -= timedelta(days=1)
                queries.append(
                    dict(
                        mode="rules",
                        op="payDeadline",
                        data=dict(month=(2023 + year) * 100 + month + 1, day=dom),
                    )
                )
                results.append(dict(result=int(d.strftime("%Y%m%d"))))
        p = subprocess.run(
            [ROOT / ".lake/build/bin/payroll", "--lines"],
            text=True,
            input="".join(json.dumps(q) + "\n" for q in queries),
            capture_output=True,
            check=True,
            timeout=25,
        )
        self.assertEqual([json.loads(line) for line in p.stdout.splitlines()], results)

    def test_rejected_bank_does_not_create_spurious_cash_turnover(self):
        r = worker()
        r["parts"][0].update(issued="O", sent=20230602)
        r["events"] = [
            event(
                "refusal",
                "rejected",
                300,
                20230603,
                part="p",
                order="O",
                account=A,
                receipt="X",
            )
        ]
        q = batch(people=[r])
        x = evaluate("payRun", q)
        self.assertEqual(
            (x["archive"][0]["debt"], x["archive"][0]["settled"]), (300, 0)
        )
        self.assertFalse(x["file"])
        r["parts"][0]["retryApproval"] = "decision"
        self.assertEqual(evaluate("payRun", q)["file"][0]["amount"], 300)
        r["events"].append(
            event(
                "success",
                "credit",
                300,
                20230604,
                part="p",
                order="O",
                account=A,
                receipt="Y",
            )
        )
        self.assertIn("KZ20", codes(evaluate("payRun", q)))

    def test_domestic_alphabet_even_with_valid_mod97(self):
        for a in (
            "KZ69123I000000000001",
            "KZ36123Q000000000001",
            "KZ20123O000000000001",
            "KZ05123A000000000001",
            "KZ11123Z000000000001",
        ):
            with self.subTest(a=a):
                self.assertEqual(
                    int(
                        "".join(
                            c if c.isdigit() else str(ord(c) - 55)
                            for c in a[4:] + a[:4]
                        )
                    )
                    % 97,
                    1,
                )
                q = dict(
                    date=20231005, amount=1, parts=[instruction(account=a, approved=a)]
                )
                self.assertEqual("V028" in codes(evaluate("payPlan", q)), a[7] in "IQO")

    def test_waiting_and_contract_dates_not_the_same_as_execution(self):
        regular = worker()
        other = worker("other")
        other.update(week=6, day=10)
        q = batch(stage="reconcile", people=[regular, other], asOf=20230603)
        result = evaluate("payRun", q)
        self.assertEqual(
            [(x["due"], x["state"]) for x in result["archive"]],
            [(20230605, "waiting"), (20230610, "waiting")],
        )
        regular["events"] = [
            event("bank", "credit", 300, 20230603, part="p", receipt="R", account=A)
        ]
        other["parts"][0].update(issued="issue", sent=20230603)
        rows = evaluate("payRun", q)["archive"]
        self.assertEqual(
            [x["state"] for x in rows], ["settled", "awaitingConfirmation"]
        )

    def test_loan_limit_across_two_documents_one_tiyn(self):
        for extra in (0, 1):
            r = worker(net=50000 - extra)
            r.update(
                withheld=50000 + extra,
                gross=100000,
                obligations=[
                    dict(
                        document="D1",
                        kind="loan",
                        opening=30000,
                        taken=30000,
                        closing=0,
                        planned=30000,
                        consent="A",
                    ),
                    dict(
                        document="D2",
                        kind="loan",
                        opening=30000,
                        taken=20000 + extra,
                        closing=10000 - extra,
                        planned=20000 + extra,
                        consent="B",
                    ),
                ],
            )
            result = evaluate("payRun", batch(people=[r], limit=200000))
            self.assertEqual("V041" in codes(result), bool(extra))
