"""Public JSON parity tests for the Lean payroll rules."""

import unittest

from test_payroll import compute


def kernel(op, data):
    response = compute(dict(mode="rules", op=op, data=data))
    if "error" in response:
        raise ValueError(response["error"])
    return response["result"]


class Rules(unittest.TestCase):
    def test_attendance(self):
        shift = dict(
            id="N",
            date=20260607,
            start=1320,
            end=1800,
            breaks=[[1500, 1515], [1410, 1440]],
        )
        row = dict(
            month=202606,
            first=20260601,
            last=20260630,
            plan=[shift],
            actual=[shift, dict(shift, id="dup")],
            inferred=True,
            absent=[dict(date=20260608, start=0, end=90)],
        )
        x = kernel("attendance", row)
        self.assertEqual(x["norm"], 360)
        self.assertEqual([p["night"] for p in x["lines"]], [90, 270])
        self.assertEqual(x["shifts"][0]["breaks"], [[1410, 1530]])
        self.assertEqual(x["duplicates"], [0, 360])
        self.assertEqual(x["deviation"], 0)
        with self.assertRaisesRegex(ValueError, "invalidBreak"):
            kernel(
                "attendance",
                dict(row, plan=[dict(shift, breaks=[[1400, 1450], [1440, 1460]])]),
            )

    def test_price(self):
        part = dict(rate=dict(hour=30), item={}, minutes=1, special=1, night=1)
        x = kernel("price", [part, part])
        self.assertEqual([(p["base"], p["premium"]) for p in x], [(1, 1), (0, 1)])
        with self.assertRaises(ValueError):
            kernel("price", [dict(part, rate=dict(daily=10, standard=0))])

    def test_awards(self):
        a = dict(
            id="A",
            kind="bonus",
            order="order",
            average=True,
            units=12,
            plan=4,
            tiers=[dict(after=0, price=5), dict(after=6, price=8)],
        )
        data = dict(
            month=202301,
            salary=50,
            lines=[dict(date=20230101, base=40)],
            awards=[a, dict(id="B", kind="reserve", order="B", average=False, mrp=1)],
        )
        x = kernel("awards", data)
        self.assertEqual((x["gross"], x["averageBase"], x["reserve"]), (96, 96, 345000))
        self.assertEqual(x["awards"][0]["basis"], 40)

    def test_cashflow(self):
        p = dict(
            kind="payment",
            amount=100,
            id="P",
            date=20230104,
            paidIncome=120,
            opv=10,
            ipn=10,
        )
        r = dict(kind="return", amount=1, id="R", reference="P", date=20230201)
        data = dict(net=100, opv=10, ipn=10, events=[p, r])
        x = kernel("cashflow", data)
        self.assertEqual((x["account"]["due"], x["balances"]), (1, [0, 1]))
        with self.assertRaisesRegex(ValueError, "returnExceedsPayment"):
            kernel("cashflow", dict(data, events=[p, r, dict(r, id="X", amount=100)]))

    def test_journal(self):
        x = kernel("journalSplit", dict(amount=-5, weights=[1, 1, 1]))
        self.assertEqual(x, [-2, -2, -1])
        y = kernel(
            "trial",
            dict(opening=20, entries=[dict(debit="3430", credit="3350", amount=5)]),
        )
        self.assertEqual(y["3430"]["creditBalance"], 15)
        self.assertEqual(y["3350"]["creditBalance"], 5)

    def test_presence(self):
        q = dict(stays=[[20230228, 20240229]], year=2024, cutoff=20240229)
        self.assertEqual(kernel("presenceDays", q), 366)
        with self.assertRaisesRegex(ValueError, "invalidPresence"):
            kernel(
                "presenceDays",
                dict(q, stays=[[20240201, 20240202], [20240202, 20240203]]),
            )
        change = dict(
            previous="resident",
            crossBorder=dict(tax="nonresident"),
            fromMonth=202501,
            throughMonth=202501,
        )
        m = [dict(month=ym, regime="company") for ym in (202501, 202502)]
        out = kernel(
            "reclassify",
            dict(months=m, event=dict(date=20250301, id="X", residence=change)),
        )
        self.assertEqual(out[1]["residenceChange"]["previous"], "nonresident")

    def test_form(self):
        data = dict(
            year=2026,
            monthly={"200.00.001": [-50, 50, 50], "200.00.015": [1, 2, 3]},
            before=[[1, 9]],
            outstanding=[[-1, 0], [152, 50]],
        )
        x = kernel("formTotals", data)
        self.assertEqual(x["lines"]["200.00.001"], [-1, 1, 1, 1])
        self.assertEqual(x["lines"]["200.01.004"], 2)
        self.assertEqual(x["exact"]["200.00.015"], [1, 2, 3, 6])
        self.assertTrue(x["review"])

    def test_service(self):
        period = dict(start=19991231, end=20000101, profession="A")
        job = dict(
            id="D",
            person="P",
            contract="C",
            date=20230101,
            through=20230131,
            allowances=[dict(kind="X")],
        )
        x = kernel(
            "service", dict(asOf=20230131, previous=[period, period], career=[job])
        )
        self.assertEqual(x["total"], 33)
        self.assertEqual(x["professional"], {"A": 2})
        self.assertEqual(x["issues"][0]["start"], 20230101)

    def test_leave_rights(self):
        x = dict(
            kind="annual",
            start=20240506,
            end=20240510,
            recall=dict(
                date=20240508,
                need="n",
                consent="c",
                order="o",
                decision="pay",
                agreement="a",
            ),
        )
        q = dict(
            request=x,
            asOf=20240531,
            profile=dict(birth=20060508),
            role={},
            secondary=False,
        )
        result = kernel("leaveRights", q)
        self.assertEqual((result["dates"], result["compensation"]), ([20240506], 2))
        self.assertEqual(
            kernel("leaveRights", dict(q, role=dict(heavy=True)))["warning"],
            "recallForbidden",
        )

    def test_thresholds(self):
        q = dict(
            config=dict(limits=dict(C035=1000, V012=5)),
            entry=dict(prior=dict(supplement=10)),
            required=[],
            fact=dict(
                money=dict(gross=100), metrics=dict(overtimePay=10, supplement=5)
            ),
        )
        self.assertEqual([i["rule"] for i in kernel("thresholds", q)], ["V012"])
        q["fact"]["money"]["gross"] = 0
        self.assertEqual(kernel("thresholds", q)[0]["kind"], "zeroBase")
        a = dict(
            stages=["x", "x"],
            decisions=[dict(actor="x", date=20240101)] * 2,
            deadline=20240102,
        )
        self.assertFalse(kernel("approve", a))

    def test_kz23(self):
        data = dict(
            month=202512,
            intervals=[
                [20251231, 1380, 1440],
                [20260101, 0, 10],
                [20251231, 1439, 1440],
            ],
        )
        r = kernel("controlSpans", data)
        self.assertFalse(r["outside"])
        self.assertEqual(r["duplicate"], 1)
        self.assertEqual(r["merged"][0][1] - r["merged"][0][0], 70)
        self.assertTrue(
            kernel("controlSpans", dict(data, intervals=data["intervals"][1:2]))[
                "outside"
            ]
        )

    def test_allocation(self):
        wage = dict(
            gross=100,
            net=90,
            ipn=10,
            opv=0,
            services=dict(fee=30, opv=0, ipn=3, so=0, vosms=0),
        )
        p = dict(
            date=20231101,
            kind="payment",
            amount=27,
            ipn=3,
            opv=0,
            paidIncome=30,
            incomeType="contract",
        )
        data = dict(row=wage, regime="company", events=[p])
        x = kernel("incomeLots", data)
        self.assertEqual((x["wage"]["amount"], x["contract"]["amount"]), (63, 0))
        with self.assertRaisesRegex(ValueError, "splitExceedsAccrual"):
            kernel("incomeLots", dict(data, events=[dict(p, amount=28)]))

    def test_replay_lean(self):
        from test_replay import journal

        q = journal()
        q["corrections"] *= 2
        x = compute(dict(mode="replay", **q))
        self.assertEqual(x["duplicates"], ["A1"])
        self.assertEqual(x["versions"][1]["quarters"], ["2027-Q1", "2027-Q2"])

    def test_unit_totals(self):
        data = dict(
            year=2026,
            units=[{"200.00.001": [50, 0, 0]}] * 2,
            expected={"200.00.001": [100, 0, 0]},
        )
        r = kernel("unitTotals", data)
        self.assertEqual((r["gaps"][0]["byUnit"], r["gaps"][0]["consolidated"]), (2, 1))
        self.assertEqual(kernel("contractRate", dict(base=[-5, 1], rate=[10, 1])), -1)

    def test_payments(self):
        data = dict(
            lines=[
                dict(
                    shift="N", date=20230701, minutes=30, night=30, base=5, monthly=True
                )
            ],
            advance=dict(minutes=29, hour=30),
            paid=[dict(shift="N", amount=4, kind="base")] * 2,
        )
        issues = kernel("paymentControls", data)
        self.assertEqual(
            [(x["rule"], x["amount"]) for x in issues],
            [("V043", -1), ("V051", -1), ("V050", 4)],
        )

    def test_claims(self):
        claim = dict(id="A", kind="basic", start=20230101, agent="E", revoked=20230402)
        q = dict(month=202304, org="E", tax=dict(applications=[claim]))
        x = kernel("claims", q)
        self.assertFalse(x["active"])
        self.assertEqual(x["issues"][0]["code"], "midMonthWithdrawal")
        rows = [
            dict(
                kind="union",
                id=str(i),
                input=60,
                posted=-60,
                year=2023,
                cap=100,
                used=0,
                consent="s",
            )
            for i in range(2)
        ]
        result = kernel(
            "withholdings", dict(month=202304, gross=150, tax=dict(deductions=rows))
        )
        self.assertEqual(result["issues"][0]["closing"], 120)

    def test_month_check(self):
        q = dict(
            clock=dict(
                norm=480, coverage=[[1, 480]], deviation=0, norms=[[20240101, 480]]
            ),
            expectedMinutes=480,
            planned=True,
            lines=[],
            orders=[["x", "annual"]],
            paidAbsences=[dict(order="x", kind="annual", unit="hours", value=7)],
        )
        r = kernel("timeTotals", q)
        self.assertEqual(r["issues"][0]["minutes"], -60)
        self.assertEqual(r["shortfall"], 480)
        self.assertEqual(r["base"], 0)

    def test_journal_checks(self):
        q = dict(
            month=202701,
            people=[
                dict(
                    person="P",
                    contract="C",
                    department="D",
                    gross=10,
                    net=8,
                    withheld=2,
                    opv=1,
                    ipn=1,
                    vosms=0,
                )
            ],
        )
        x = kernel("journalBasis", q)
        self.assertEqual(x["chart"]["opvr"], "3250")
        self.assertEqual(x["costs"]["admin"], "7030")
        self.assertEqual(x["balances"][0]["gross"], 10)
        with self.assertRaisesRegex(ValueError, "withholdingMismatch"):
            kernel("journalBasis", dict(q, people=[dict(q["people"][0], withheld=1)]))

    def test_leave_recovery(self):
        claim = dict(
            paidNet=300, revisedNet=210, contract="C", event="leave", payment="P"
        )
        data = dict(
            payments={"P": dict(person="M", amount=300, period="2023-05")},
            replay=[
                dict(document="X", person="M", period="2023-05", netBeforeOrders=-110)
            ],
            reductions=[
                dict(
                    document="X",
                    person="M",
                    period="2023-05",
                    contract="C",
                    event="leave",
                    netLimit=89,
                )
            ],
            corrections=[dict(person="M", supersedes="X", recover=[claim])],
        )
        with self.assertRaisesRegex(ValueError, "leaveNetSourceReview"):
            kernel("recoveryLimits", data)
        data["reductions"][0]["netLimit"] = 90
        self.assertTrue(kernel("recoveryLimits", data))

    def test_change_evidence(self):
        data = dict(
            entry=dict(month=202401, changes=[dict(id="c", first=202312)]),
            fact=dict(effects=[dict(id="c", delta=0, months=[202401])]),
            seen=[],
            row=dict(oppv=0, controlSource=dict(status="ordinary", basic=False)),
        )
        r = kernel("evidenceCheck", data)
        self.assertEqual([x["rule"] for x in r], ["V008", "V009"])
        self.assertEqual(r[0]["missing"], [202312])

    def test_fund_lots(self):
        row = dict(
            gross=100, ipn=10, opv=10, so=3, sn=1, vosms=2, oosms=0, opvr=0, oppv=0
        )
        p = dict(id="x", kind="payment", date=20230331, paidIncome=100, ipn=10, opv=10)
        r = dict(
            id="y",
            kind="return",
            reference="x",
            date=20230401,
            paidIncome=50,
            ipn=5,
            opv=5,
            allocation=dict(vosms=1),
        )
        x = kernel("fundLots", dict(row=row, month=202302, events=[p, r]))
        self.assertEqual(x["pending"], dict(ipn=5, opv=5, vosms=1))
        self.assertEqual(
            [e["month"] for e in x["entries"] if e["fund"] == "opv"], [202303, 202303]
        )
        self.assertEqual(sum(e["amount"] for e in x["entries"] if e["fund"] == "so"), 3)

    def test_marks(self):
        m = dict(
            id="n",
            qr="q",
            profile="P",
            date=20230101,
            start=1320,
            end=1560,
            distance=0,
            channel="mobile",
        )
        q = dict(
            tickets={"q": dict(person="P", date=m["date"], start=1200, end=1440)},
            plan={"n": m},
            person="P",
            radius=0,
            marks=[m, dict(m, id="d")],
        )
        result = kernel("clockMarks", q)
        self.assertEqual(result["actual"], [m])
        self.assertEqual(result["issues"][0]["code"], "qrRejected")

    def test_register(self):
        row = dict(
            person="P", period="2023-01", organization="O", warnings=[], gross=40
        )
        x = dict(department="A", contract="C", gross=20)
        data = dict(rows=[dict(row, allocations=[x, x])], fields=["gross"])
        result = kernel("registerTotals", data)
        self.assertEqual(result["byDepartment"]["A"]["gross"], 40)
        self.assertEqual(result["contracts"][0]["gross"], 40)
        self.assertEqual(len(result["contracts"]), 1)
        data["rows"][0]["gross"] = 41
        with self.assertRaisesRegex(ValueError, "allocationMismatch"):
            kernel("registerTotals", data)

    def test_declaration_lots(self):
        row = dict(net=500, ipn=100)
        a = dict(
            person="A",
            form="200.05",
            category="1",
            period="2022-12",
            opening=True,
            row=row,
        )
        b = dict(a, person="B")
        e = dict(
            date=20230131,
            kind="payment",
            amount=700,
            ipn=100,
            opv=0,
            paidIncome=800,
            source=0,
        )
        q = dict(
            months=["2023-01", "2023-02", "2023-03"],
            year=2023,
            quarter=1,
            annual=False,
            obligations=[a, b],
            events=[e],
        )
        result = kernel("formLedger", q)
        self.assertEqual(result["lines"]["200.01.004"], 5)
        self.assertEqual(result["lines"]["200.01.005"], 2)
        self.assertIn("balanceReview", result["warnings"])

    def test_disabled_coverage(self):
        q = dict(
            policy=dict(checks=["KZ07", "KZ23", "V009"], disabled=["KZ07"]),
            entry=dict(changes=[{}]),
            hasTime=False,
            hasBases=True,
            issues=[dict(rule="V001", kind="disabled", field="KZ07")],
        )
        x = kernel("coverage", q)
        self.assertEqual(
            x["ruleCoverage"], dict(missing=["KZ07", "KZ23"], required=3, executed=1)
        )
        self.assertEqual(x["checks"]["V009"], "passed")

    def test_statement_rounding_order(self):
        from test_settlement import year_data, pay, result

        for year in range(2023, 2028):
            data = year_data(year)
            data["forms"] = [dict(quarter=f"{year}-Q4", confirmed=True)]
            data["events"] = [
                pay(
                    period=f"{year}-12",
                    date=year * 10000 + 1231,
                    amount=50001,
                    ipn=2345,
                    opv=13000,
                    paidIncome=110050,
                )
            ]
            rows = result(data)["forms"][0]["roundingAudit"]
            self.assertEqual(
                [r["slot"] for r in rows if r["line"] == "200.05"],
                ["S", "T", "R"] if year < 2026 else ["Q", "R", "P"],
            )

    def test_leave_net_is_bounded_by_both_reversals(self):
        m = dict(leave=-100, sickness=25, compensation=10)
        x = dict(movement=m, corrected=dict(net=17, collection=dict(total=1)))
        self.assertEqual(kernel("leaveNet", x), dict(restore=65))
        for net, limit in [(15, 0), (82, 64), (85, 65)]:
            self.assertEqual(
                kernel("leaveNet", dict(x, restored=dict(net=net))), dict(limit=limit)
            )
        for leave in [0, -35, 1]:
            self.assertEqual(
                kernel("leaveNet", dict(x, movement=dict(m, leave=leave))),
                dict(restore=0),
            )

    def test_writ_cap_fractional_tiyn_and_duplicate_evidence(self):
        q = dict(
            base=101,
            capBP=5000,
            documents=["a", "b"],
            deductions=[["a", 26], ["b", 25]],
        )
        self.assertEqual(kernel("writCap", q), dict(maximum=50, total=51, matched=True))
        self.assertFalse(
            kernel("writCap", dict(q, deductions=[["a", 26], ["a", 25]]))["matched"]
        )
        with self.assertRaises(ValueError):
            kernel("writCap", dict(q, capBP=10001))

    def test_leave_schedule_crosses_year(self):
        q = dict(
            start=20231231,
            end=20240105,
            asOf=20240104,
            dates=[20231230, 20240103, 20240103],
        )
        self.assertEqual(
            kernel("leaveSchedule", q),
            dict(planned=4, taken=2, deferred=2, upcoming=1, outside=1),
        )

    def test_staffing_uses_signed_vacancy(self):
        q = dict(
            positions=[dict(id="A", capacity=10000), dict(id="B", capacity=2000)],
            active=[dict(position="A", fte=7000), dict(position="A", fte=3001)],
        )
        self.assertEqual(
            kernel("staffing", q),
            [dict(occupied=10001, vacant=-1), dict(occupied=0, vacant=2000)],
        )

    def test_benefits_excluded_from_average_and_next_month(self):
        data = dict(
            month=202301,
            lines=[dict(date=20230101, base=40, premium=10)],
            awards=[],
            benefits=[
                dict(
                    lines=[dict(month=202301, amount=11), dict(month=202302, amount=50)]
                )
            ],
        )
        for query, base in [(data, 50), (dict(data, salary=0), 0)]:
            x = kernel("awards", query)
            self.assertEqual((x["gross"], x["averageBase"]), (base + 11, base))
