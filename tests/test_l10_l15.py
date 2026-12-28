"""L10–15. Behaviour at the public JSON and application boundaries."""

import unittest

from test_payroll import compute
import test_timecard


def rule(operation, **data):
    r = compute(dict(mode="rules", op=operation, data=data))
    if "error" in r:
        raise ValueError(r["error"])
    return r["result"]


class Migration(unittest.TestCase):
    def test_blocked_contract_never_produces_a_payslip(self):
        for signed, code in [
            (20260607, "contractReview"),
            (20260608, "employmentRequired"),
        ]:
            for staff in (False, True):
                c = test_timecard.Card()
                c.setUp()
                p = c.tax()
                if not staff:
                    c.data["rows"] = []
                    p.update(
                        applications=[],
                        policy=dict(serviceAct=dict(signedOn=20260630, document="A")),
                    )
                p["service"] = dict(
                    schedule="monthly",
                    review="S",
                    facts=dict(
                        signedOn=signed,
                        jobFunction=True,
                        personalSubordination=False,
                        wage=False,
                    ),
                    acts=[dict(id="A", month=202606, amount=5000000)],
                )
                r = c.call()
                self.assertFalse(r["ready"])
                self.assertNotIn("slip", r["payroll"][0])
                self.assertEqual(r["payroll"][0]["error"], code)

    def test_agent_order(self):
        profile = dict(regime="company", status="ordinary", basic=True, gross=150)
        other = dict(
            regime="company",
            status="ordinary",
            basic=False,
            contracts=[dict(gross=70), dict(gross=5)],
        )

        def agents(*items):
            return rule(
                "agentBases",
                order=["B", "A", "C"],
                agents=dict(A=items[0], B=items[1], C=dict(other)),
            )

        self.assertEqual(agents(profile, other), {"A": 75, "B": 0, "C": 225})
        with self.assertRaisesRegex(ValueError, "duplicateBasic"):
            agents(profile, dict(other, basic=True))

    def test_concurrent_bases(self):
        rows = [
            dict(
                person="P", contract=k, minutes=60, norm=90, gross=201, averageBase=101
            )
            for k in "AB"
        ]
        rows[1]["manualAverage"] = dict(order="x", amount=299, minutes=120)
        pool = dict(
            id="joint",
            person="P",
            contracts=["A", "B"],
            mode="parallel",
            basis="agreement",
        )
        r = rule("payBases", rows=rows, pools=[pool])
        self.assertEqual(r["totals"]["P"], dict(gross=402, minutes=120, norm=180))
        self.assertEqual(r["pooled"][0]["hourly"], 133)
        self.assertEqual(r["averageSources"][1]["manualOrder"], "x")

    def test_fund_distribution(self):
        key = dict(person="P", period=202301, month=202301)
        opening = dict(key, fund="ipn", amount=50)
        current = dict(key, period=202302, month=202302)
        offset = dict(
            id="D",
            date=20230301,
            kind="offset",
            fund="ipn",
            source=key,
            target=current,
            amount=10,
        )
        query = dict(
            opening=[opening],
            obligations=[dict(current, fund="ipn", amount=70)],
            asOf=20230305,
            first=202302,
            seen=[],
            transfers=[offset],
        )
        result = rule("distributeFunds", **query)
        self.assertEqual(
            [r["events"][0]["kind"] for r in result], ["offsetIn", "offsetOut"]
        )
        pay = dict(
            id="P",
            date=20230301,
            kind="pay",
            fund="ipn",
            parts=[dict(key, amount=20), dict(current, amount=21)],
            amount=40,
        )
        query["transfers"] = [pay]
        with self.assertRaisesRegex(ValueError, "unbalancedFundDocument"):
            rule("distributeFunds", **query)

    def test_restate(self):
        paid = dict(
            id="T",
            person="x",
            period="2023-01",
            date=20230203,
            kind="payment",
            amount=80,
            paidIncome=100,
            opv=10,
            ipn=10,
        )

        def rev(date, gross, new):
            return dict(
                id=str(date),
                date=date,
                person="x",
                changes=[
                    dict(
                        period="2023-01",
                        before=dict(gross=gross, net=80, opv=10, ipn=10),
                        after=dict(gross=new, net=60, opv=8, ipn=7),
                    )
                ],
            )

        versions = [rev(20230204, 100, 90), rev(20230205, 90, 75)]
        r = rule("fundProjection", events=[paid], versions=versions)
        self.assertEqual(r["events"][0]["paidIncome"], 75)
        self.assertEqual(r["log"][0]["corrections"], ["20230204", "20230205"])
        self.assertFalse(
            rule(
                "fundProjection",
                events=[paid, dict(paid, kind="return")],
                versions=versions,
            )["log"]
        )

    def test_reversal(self):
        a = dict(id="a", person="A", date=20230301)
        b = dict(a, id="b")
        q = dict(
            target="a", date=20230302, closed="2023-02", asOf=20230301, active=[a, b]
        )
        with self.assertRaisesRegex(ValueError, "reverseLaterFirst"):
            rule("reversePermission", **q)
        q["target"] = "b"
        self.assertFalse(rule("reversePermission", **q)["bank"])
        q["closed"] = "2023-03"
        with self.assertRaisesRegex(ValueError, "closedDocument"):
            rule("reversePermission", **q)

    def test_ipn_dates(self):
        pay = dict(id="tx", kind="pay", amount=120, date=20240212)
        row = dict(
            month=202401,
            fund="ipn",
            events=[pay, dict(pay, id="ret", kind="refund", amount=5)],
        )
        out = rule(
            "ipnReconcile",
            cash={"2024-01": dict(ipn=100, remitted=0)},
            recognized={"2024-01": dict(ipn=90)},
            remittedByDate={},
            items=[row],
            warnings=[],
            journal=[],
        )
        self.assertEqual(out["cash"]["2024-01"]["excess"], 15)
        self.assertEqual(out["recognized"]["2024-01"]["excess"], 25)
        self.assertEqual(out["remittedByDate"], {"2024-02": 120})

    def test_correction_origin(self):
        q = dict(
            months=[dict(month=202401, gross=500)],
            date=20240210,
            month=202401,
            amount=-101,
        )
        self.assertEqual(rule("correctGross", **q)[0]["gross"], 399)
        q["date"] = 20231231
        with self.assertRaisesRegex(ValueError, "futureCorrection"):
            rule("correctGross", **q)

    def test_gph_dictionary(self):
        choice = dict(
            organization="Z",
            quarter="2026-Q1",
            revisionUid="u",
            source="dictionary",
            code="12",
            dictionaryDate=20260106,
            basis="v",
        )
        q = dict(
            organization="Z",
            quarter="2026-Q1",
            revisionUid="u",
            year=2026,
            through=20260331,
            choice=choice,
            payments=[
                dict(date=20260101, accrual="2025-12"),
                dict(date=20260107, accrual="2026-01"),
            ],
        )
        with self.assertRaisesRegex(ValueError, "gphDecisionConflict"):
            rule("gphStatus", **q)
        choice["dictionaryDate"] = 20260107
        r = rule("gphStatus", **q)
        self.assertEqual(r["warnings"], ["gphCarryReview", "gphJanuaryGap"])
        self.assertEqual(
            [x["dictionaryAtPayment"] for x in r["payments"]], ["gap", "services"]
        )

    def test_filing_window(self):
        early = rule("filingWindow", year=2025, quarter=2, asOf=20250630)
        self.assertEqual(early["details"], {"200.02": "2025-04", "200.06": "2025-04"})
        close = rule(
            "filingWindow", year=2025, quarter=2, asOf=20250630, liquidation=20250531
        )
        self.assertEqual(close["start"], "2025-01")
        self.assertEqual(close["details"]["200.05"], "2025-01")
        with self.assertRaisesRegex(ValueError, "incompleteQuarter"):
            rule("filingWindow", year=2025, quarter=2, asOf=20250629)

    def test_branch_return(self):
        data = dict(
            months=["2026-01", "2026-02", "2026-03"],
            through=20260331,
            mapping={"pay": "west"},
            departments={"west": "B"},
            org="H",
            start="2026-01",
            accounts=[
                dict(
                    person="P",
                    period="2026-01",
                    balances={"B": {"amount": 90, "ipn": 10}},
                    origin="company",
                )
            ],
        )
        pay = dict(
            id="pay",
            kind="payment",
            date=20260201,
            amount=90,
            ipn=10,
            opv=0,
            person="P",
            period="2026-01",
        )
        ret = dict(
            pay,
            id="ret",
            kind="return",
            reference="pay",
            date=20260301,
            amount=9,
            ipn=1,
            treatment="original",
        )
        data.update(
            events=[pay, ret],
            recognized=[
                dict(executed="2026-02", taxPeriod="2026-02"),
                dict(executed="2026-03", taxPeriod="2026-02"),
            ],
        )
        r = rule("branchMovements", **data)
        self.assertEqual(
            [(a["unit"], a["amount"], a["ipn"]) for a in r],
            [("B", 90, 10), ("B", -9, -1)],
        )
        pay["amount"] = 91
        with self.assertRaisesRegex(ValueError, "paymentExceedsBranch"):
            rule("branchMovements", **data)

    def test_single_statement(self):
        r = dict(gross=100, ipn=5, opv=7, so=3, oosms=1, vosms=2, opvr=0)
        q = dict(
            row=2,
            status="ordinary",
            year=2026,
            branch=False,
            ledger=dict(r, single=dict(due=16, excess=2)),
            item=dict(r, transferred=18, returned=1, categories=[]),
        )
        result = rule("singleControl", **q)
        self.assertEqual(result["line"], "200.00.015")
        self.assertEqual(
            result["differences"], [dict(row=2, field="unsettled", delta=1)]
        )
        q["item"]["categories"] = [11]
        with self.assertRaisesRegex(ValueError, "singleCategoryConflict"):
            rule("singleControl", **q)

    def test_special_tax(self):
        worker = dict(
            person="P",
            slot=0,
            gross=20000,
            sn=101,
            base=150,
            tax=8,
            rate=[5, 1],
            regime="company",
            citizenship="KZ",
            sector=False,
            services=False,
            through=20260131,
        )
        q = dict(
            year=2026,
            kind="psa",
            signed=20081231,
            stableSN=True,
            method="replace",
            workers=[worker],
            base=[150, 0, 0],
            special=[8, 0, 0],
        )
        self.assertEqual(rule("contractScope", **q)["deltas"], [699])
        q["signed"] = 20090101
        with self.assertRaisesRegex(ValueError, "contractEligibility"):
            rule("contractScope", **q)

    def test_leave_route(self):
        dims = dict(department="branch", grade="A", cost="K")
        data = dict(
            request=dict(status="approved", person="E", actor="D", order="O"),
            days=[dict(dims, date=d) for d in (20231231, 20240101)],
            routes=[
                dict(dims, owner="D", end=20231231),
                dict(dims, owner="F", start=20240101),
            ],
        )
        self.assertEqual(rule("leaveRoute", **data)["code"], "routeChanged")
        data["request"]["actor"] = "E"
        self.assertEqual(rule("leaveRoute", **data)["code"], "approvalRequired")
        data["request"].update(status="rejected", attendanceRestored=True)
        self.assertTrue(rule("leaveRoute", **data)["skip"])

    def test_versions(self):
        data = dict(
            version=2,
            asOf=20241231,
            checksum="V",
            prior=dict(version=2, asOf=20241231, checksum="K"),
            blocked=False,
        )
        self.assertEqual(rule("importDecision", **data)["code"], "versionConflict")
        data.update(checksum="K")
        self.assertTrue(rule("importDecision", **data)["replay"])
        data.update(version=3, asOf=20241230)
        self.assertEqual(rule("importDecision", **data)["code"], "staleCutoff")
        self.assertEqual(
            rule("waiverCheck", priority="P2", locked=False, until=2, today=3),
            "expired",
        )
        self.assertEqual(
            rule("waiverCheck", priority="P1", locked=False, until=2, today=2),
            "nonWaivable",
        )

    def test_scope(self):
        a = dict(role="payroll", scope=["A"], department="A", person="E")
        self.assertEqual(
            rule("ownerVisibility", assignments=[a, dict(a, department="B")]),
            {"E": False},
        )
        self.assertTrue(
            rule(
                "absenceConflict",
                orderUsed=False,
                dates=[20240601, 20240602],
                occupied=[20240602],
            )
        )
        self.assertTrue(
            rule("absenceConflict", orderUsed=True, dates=[20240603], occupied=[])
        )

    def test_chain(self):
        p = dict(
            payroll="matched",
            summary="matched",
            declaration="matchedCells",
            carry="noEvidence",
            payrollCount=3,
            summaryCount=1,
            unchecked=[],
            requiredMetrics=["so"],
            movements=True,
            coverage={"00": "matchedCells"},
            required=["00", "05"],
            sourceIssues=False,
            unsupported=False,
            missing=False,
            missingSections=False,
            conflicts=False,
            unconfirmed=False,
            warnings=[],
        )
        self.assertFalse(rule("chainMatch", **p)["endToEnd"])
        p["coverage"]["05"] = "matchedCells"
        self.assertTrue(rule("chainMatch", **p)["endToEnd"])
        p["unconfirmed"] = True
        self.assertFalse(rule("chainMatch", **p)["endToEnd"])
        p["carry"] = "different"
        self.assertEqual(rule("chainMatch", **p)["status"], "different")

    def test_zup(self):
        key = dict(organization="O", department="D", contract="C", period="2023-01")
        a, b = [
            dict(key, person=k, gross=20, services={"totalSO": 1}) for k in ("A", "B")
        ]
        data = dict(
            actual=[b, a],
            external=[dict(b, gross=19, totalSO=1), dict(a, gross=21, totalSO=1)],
            labels=["gross", "totalSO"],
            fields=["gross", "totalSO"],
            core=["gross"],
            trip=[],
        )
        out = rule("zupMatch", **data)
        self.assertEqual(
            [(r["person"], r["delta"]) for r in out["differences"]],
            [("A", 1), ("B", -1)],
        )
        data.update(external=[a, b], fields=["gross"])
        self.assertEqual(rule("zupMatch", **data)["status"], "partial")
        data["actual"] = [a, a]
        with self.assertRaisesRegex(ValueError, "duplicateLean"):
            rule("zupMatch", **data)

    def test_sono_eval(self):
        zero = dict(text="0", ratio=[0, 1], decimal=True)
        num = dict(text="-1.005", ratio=[-201, 200], decimal=True)
        bad = dict(error="taxpayerDirectory")
        batches = [
            dict(condition=dict(op="*", a=zero, b=bad), yes=bad, no=num, scale=2),
            dict(yes=dict(op="/", a=num, b=zero)),
            dict(
                condition=dict(
                    op="=", a=dict(text="01"), b=dict(text="1"), strings=True
                ),
                yes=bad,
            ),
        ]
        self.assertEqual(
            rule("sonoEval", items=batches),
            [{"scaled": -101}, {"error": "numericType"}, None],
        )

    def test_sono_period(self):
        data = dict(
            year=2023,
            quarter=1,
            final=False,
            forms=["00", "06"],
            opvr=["00", "06"],
            single=False,
        )
        a = rule("sonoPeriod", **data)
        self.assertEqual(a["warnings"], ["firstSingleEditionReview"])
        self.assertEqual([e["form"] for e in a["errors"]], ["00", "06"])
        data.update(year=2026)
        self.assertEqual(
            rule("sonoPeriod", **data)["errors"], [{"form": "06", "rule": "annualOnly"}]
        )

    def test_dispatch(self):
        p = dict(kind="pay", previous="A", priorAdvance="B")
        with self.assertRaisesRegex(ValueError, "existingSalaryOrAdvance"):
            rule("dispatchPolicy", **p)
        p["priorAdvance"] = "A"
        self.assertTrue(rule("dispatchPolicy", **p))
        p["kind"] = "advance"
        with self.assertRaisesRegex(ValueError, "existingSalaryOrAdvance"):
            rule("dispatchPolicy", **p)
        self.assertEqual(
            rule("pendingIndexes", statuses=["pending", None, "accepted", "pending"]),
            [0, 3],
        )
        with self.assertRaisesRegex(ValueError, "staleVersion"):
            rule("bookAccess", op="receive", target={}, archive=None)

    def test_contract_worker(self):
        worker = dict(
            person="P",
            slot=0,
            gross=20000,
            sn=101,
            base=150,
            tax=8,
            rate=[5, 1],
            regime="company",
            citizenship="KZ",
            sector=False,
            services=True,
            through=20260331,
        )
        q = dict(
            year=2026,
            kind="psa",
            signed=20081231,
            stableSN=True,
            method="replace",
            workers=[worker],
            base=[150, 0, 0],
            special=[8, 0, 0],
        )
        with self.assertRaisesRegex(ValueError, "contractWorkerEligibility"):
            rule("contractScope", **q)

    def test_two_simultaneous_issues_and_stale_receipt(self):
        from concurrent.futures import ThreadPoolExecutor
        from threading import Barrier
        import test_p41_p42 as gateway

        f = gateway.Fixture()
        self.addCleanup(f.doCleanups)
        f.setUp()
        source = gateway.packet()
        scope = f.freeze(source)
        address = dict(**scope, person="A", channel="bot")
        start = Barrier(2, timeout=10)

        def issue(_):
            start.wait()
            try:
                return f.staff("generate", **address)["status"]
            except ValueError as exc:
                return str(exc)

        with ThreadPoolExecutor(max_workers=2) as pool:
            self.assertCountEqual(
                list(pool.map(issue, range(2))), ["generated", "duplicateSlip"]
            )
        f.staff("publish", **address)
        ack = dict(
            **address,
            digest=f.a("read", **address, lang="ru")["digest"],
            receipt="first",
        )
        f.a("receive", **ack)
        source["version"] = 2
        f.freeze(source)
        with self.assertRaisesRegex(ValueError, "staleVersion"):
            f.a("receive", **ack)

    def test_sono_package_cannot_override_revision(self):
        import os
        import test_sono

        path = os.environ.get("SONO_200_PACKAGE")
        if not path:
            self.skipTest("Local SONO template archive")
        revision = int(path.split("_r")[-1].split(".")[0])
        other = {141: 142, 142: 141}[revision]
        result = test_sono.report(
            dict(test_sono.complete(), revision=other), "--package", path, rc=2
        )
        self.assertEqual(result["error"], "unknownPackage")

    def test_substitution(self):
        row = dict(slot=1, base=149, delta=1)
        data = dict(line=[4, 1, 2, 7], changes=[row])
        self.assertEqual(rule("substituteSN", **data), [4, 2, 2, 8])
        with self.assertRaisesRegex(ValueError, "contractOriginalMismatch"):
            rule("substituteSN", line=[3, 2, 2, 7], changes=[row])
        with self.assertRaisesRegex(ValueError, "duplicateTaxSlot"):
            rule("substituteSN", line=data["line"], changes=[row, row])
