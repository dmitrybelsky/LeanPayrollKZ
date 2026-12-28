"""Q18. A change in terms during interrupted leave, amounts in tiyn."""

import json
import unittest

from test_benefits import leave, row, sick
from test_leave_changes import revised, raise_on
from test_payroll import compute
from test_report import report


def interrupted():
    q = revised(raise_on(loadBP=2500))
    for job in (q["main"], q["secondary"]):
        job["benefits"]["events"].append(sick(20261218, 4))
        job["transfer"] = dict(kind="sick", request="R", date=20261219, order="T")
    q["secondary"]["benefits"]["leaveChange"]["decision"] = dict(
        method="effective", document="ADD", expected=5600000
    )
    return q


class SickAmendment(unittest.TestCase):
    def test_same_order_different_contracts_raise_inside_certificate(self):
        q = interrupted()
        r = compute(q)
        a, b = r["jobs"]
        self.assertEqual([j["event"]["gross"] for j in (a, b)], [8000000, 4500000])
        # Fri 18 = 5,000, Mon 21 = 6,000. A change in load alone is not an index.
        self.assertEqual(
            [j["sickness"][0]["gross"] for j in (a, b)], [2000000, 1100000]
        )
        self.assertEqual(r["months"][0]["gross"], 15600000)
        self.assertEqual(b["adjustment"]["deferred"], 4)
        self.assertEqual(
            [p["index"] for p in b["sickness"][0]["sickIndex"]], [[1, 1], [6, 5]]
        )
        self.assertIn("Повышение при расчёте пособия", report(json.dumps(q)).stdout)

    def test_salary_change_during_sick_shift_uses_roster_once_before_monthly_cap(self):
        for year in range(2023, 2028):
            with self.subTest(year=year):
                day = year * 10000 + 215
                q = revised(raise_on(day + 1), basis="summed")
                job = q["secondary"]
                b = job["benefits"]
                b.update(
                    hired=year * 100 + 1,
                    history=[row(year * 100 + 1, 10000000, 4800, 4800)],
                    events=[
                        leave(day, 14),
                        sick(day, 2, missed=[[day + 1, 240], [day, 120]]),
                    ],
                )
                b["used"] = [
                    [
                        year * 100 + 2,
                        {
                            2023: 4475000,
                            2024: 8530000,
                            2025: 9130000,
                            2026: 10112500,
                            2027: 11032500,
                        }[year],
                    ]
                ]  # 7,000 KZT left
                if year >= 2024:
                    b["usedMinutes"] = [[year * 100 + 2, 2400]]
                job["transfer"] = dict(kind="sick", request="R", date=day, order="T")
                if year == 2023:
                    b["historical"] = dict(
                        method="roster",
                        document="A",
                        rosters=[["L", [[day + i, 240] for i in range(14)]]],
                    )
                    b["sickReviews"] = [
                        dict(
                            id="S",
                            start=day,
                            last=day + 1,
                            certificate="doc-S",
                            document="S",
                            amount=700000,
                            minutes=360,
                        )
                    ]
                r = compute(dict(mode="singleLeave", job=job))
                part = r["jobs"][0]["sickness"][0]
                self.assertEqual(
                    part["lines"][0],
                    dict(
                        month=day // 100, units=360, beforeLimit=850000, amount=700000
                    ),
                )
                self.assertEqual([x["date"] for x in part["sickIndex"]], [day, day + 1])
                self.assertNotIn("previews", r)


class LeaveJournal(unittest.TestCase):
    def test_equal_cash_changes_leave_balances_without_opening_a_tax_quarter(self):
        from copy import deepcopy
        from test_p24_p25 import vacation
        from test_settlement import invoke, result

        q = vacation()
        changed = interrupted()
        original = deepcopy(changed)
        for job in (original["main"], original["secondary"]):
            del job["transfer"]
            job["benefits"]["events"].pop()
        q["leaves"][0]["leave"] = original
        q["corrections"][0]["leave"] = changed
        r = result(q)
        self.assertEqual(r["missingCorrectionQuarters"], [])
        self.assertEqual(
            [r["taxReplay"][0][k] for k in ("gross", "ipn", "net")], [0] * 3
        )
        rows = r["versions"][0]["leaveChanges"]
        self.assertEqual(
            [
                (x["contract"], x["leave"], x["sickness"], x["releasedDays"])
                for x in rows
            ],
            [("C1", -2000000, 2000000, 4), ("C2", -1100000, 1100000, 4)],
        )
        self.assertIn("Движение отпуска", invoke(q, "--html").stdout)
        q["corrections"][0]["leave"] = original
        self.assertEqual(json.loads(invoke(q).stdout), {"error": "emptyCorrection"})

    def test_one_order_two_recalls_and_two_sick_days_reused_once(self):
        for year in range(2023, 2028):
            q = repeated(year)
            r = compute(q)
            self.assertIn("jobs", r)
            for job in r["jobs"]:
                a = job["orderBalance"]
                self.assertEqual(
                    [a[k] for k in ("granted", "used", "deferred", "compensated")],
                    [14, 12, 2, 0],
                )
                self.assertEqual(job["book"]["used"], a["used"])
                self.assertEqual(
                    sum(
                        x["leave"] + x["sickness"] + x["compensation"]
                        for x in a["parts"]
                    ),
                    sum(
                        c["gross"]
                        for m in r["months"]
                        for c in m["contracts"]
                        if c["contract"] == job["contract"]
                    ),
                )
            self.assertEqual(
                r["jobs"][1]["event"]["revision"]["segments"][-1]["index"], [3, 2]
            )
            self.assertIn("Остаток по приказу", report(json.dumps(q)).stdout)


def repeated(year):
    from copy import deepcopy
    from test_concurrent_leave import pair
    from test_leave_breaks import recall
    from test_p20_21 import book

    y = year * 10000
    q = pair()
    for j in (q["main"], q["secondary"]):
        j["book"] = book(y + 101, y + 531)
        b = j["benefits"]
        gross = b["history"][0]["gross"]
        b.update(
            hired=year * 100 + 1,
            history=[row(year * 100 + 1, gross)],
            events=[leave(y + 201, 14)],
        )
        j["recall"] = recall(date=y + 208)
        j["chain"] = []
        for parent, event, start, days in [
            ("L", "B", 306, 5),
            ("B", "C", 401, 3),
            ("C", "D", 504, 2),
        ]:
            n = deepcopy(b)
            n.update(
                history=[row(year * 100 + m, gross) for m in range(1, start // 100)],
                events=[
                    dict(leave=dict(id=event, start=y + start, days=days, granted=0))
                ],
            )
            j["chain"].append(dict(parent=parent, order="O-" + event, benefits=n))
        j["chain"][0]["recall"] = recall(date=y + 309, order="RB")
        c = j["chain"][1]
        c["benefits"]["events"].append(sick(y + 401, 2))
        c["transfer"] = dict(kind="sick", date=y + 401, order="TC", request="R")
    side = q["secondary"]["benefits"]
    side["leaveChange"] = dict(
        event="L", fullSalary=20000000, changes=[raise_on(y + 205, 30000000)]
    )
    for step in q["secondary"]["chain"]:
        step["benefits"]["salary"] = 15000000
    return q


def recovered():
    from test_p24_p25 import vacation
    from test_leave_chain import claim
    from test_settlement import pay

    q = vacation()
    q["asOf"] = 20270131
    ledger = q["register"]["employees"][0]["ledger"]
    ledger["months"].append(dict(ledger["months"][0], month=202701, gross=4000000))
    q["events"] = [
        pay(
            id=key,
            date=20261209,
            period="2026-12",
            amount=gross * 792 // 1000,
            ipn=gross * 88 // 1000,
            opv=gross // 10,
            paidIncome=gross,
        )
        for key, gross in [("P1", 10000000), ("P2", 5000000), ("salary", 30000000)]
    ] + [
        dict(
            id="return",
            kind="return",
            date=20261230,
            period="2026-12",
            person="A",
            reference="P2",
            amount=1000000,
            paidIncome=0,
            opv=0,
            ipn=0,
        )
    ]
    claims = [
        claim(
            id="D1",
            contract="C1",
            expectedGross=6000000,
            paidNet=7920000,
            revisedNet=3168000,
            payment="P1",
            date=20270106,
            act="A1",
            notice="N1",
        ),
        claim(paidNet=3960000, revisedNet=1584000, returned=1000000, date=20270106),
    ]
    q["corrections"].append(
        dict(
            person="A",
            id="H",
            date=20270106,
            reason="act",
            leaveId="O1",
            supersedes="R",
            recover=claims,
        )
    )
    return q


class Recovery(unittest.TestCase):
    def test_bank_return_first_and_one_employer_cap(self):
        from test_settlement import result

        q = recovered()
        for _ in range(2):
            r = result(q)
            dec, jan = r["accounts"]
            self.assertEqual(r["taxReplay"][0]["netBeforeOrders"], -7128000)
            self.assertEqual(
                [dec[k] for k in ("returned", "claimed", "recovered", "overpaid")],
                [1000000, 6128000, 1584000, 4544000],
            )
            self.assertEqual(jan["collection"]["total"], 1584000)
            q["corrections"][1]["recover"].reverse()

    def test_return_after_act_cannot_be_used_as_evidence_on_that_date(self):
        from test_settlement import invoke

        q = recovered()
        q["events"][-1]["date"] = 20270107
        self.assertEqual(
            json.loads(invoke(q).stdout).get("error"), "leaveReturnTimingReview"
        )


class SickBoundaries(unittest.TestCase):
    def test_summed_alternate_observes_new_load_without_scaling_roster(self):
        for salary, expected in [(True, 800000), (False, 750000)]:
            q = revised(
                raise_on(loadBP=2500)
                if salary
                else dict(loadBP=2500, date=20261221, document="A"),
                basis="summed",
            )
            j = q["secondary"]
            b = j["benefits"]
            b["events"].append(
                sick(
                    20261218,
                    4,
                    missed=[
                        [20261218, 240],
                        [20261219, 0],
                        [20261220, 0],
                        [20261221, 240],
                    ],
                )
            )
            j["transfer"] = dict(kind="sick", order="T", date=20261218, request="R")
            src = dict(mode="singleLeave", job=j)
            amount = compute(src)["jobs"][0]["event"]["revision"]["effective"]
            # Decision covers the whole initial order, including subsequently moved days.
            from copy import deepcopy

            full = deepcopy(src)
            del full["job"]["transfer"]
            total = compute(full)["jobs"][0]["event"]["revision"]["effective"]
            self.assertLess(amount, total)
            b["leaveChange"]["decision"] = dict(
                method="effective", document="A", expected=total
            )
            e = compute(src)["jobs"][0]["sickness"][0]
            t = e["sickBasis"][0]
            self.assertEqual((t["weekMinutes"], t["weekAmount"]), (360, expected))
            self.assertEqual(
                (t["rosterMinutes"], e["gross"]), (480, 1100000 if salary else 1000000)
            )

    def test_two_raises_and_no_early_rounding(self):
        q = revised(raise_on(20261220), raise_on(20261222, 30000000))
        j = q["secondary"]
        b = j["benefits"]
        b["history"][0].update(gross=10000009)
        b["events"].append(sick(20261218, 5))
        j["transfer"] = dict(kind="sick", order="T", date=20261218, request="R")
        e = compute(dict(mode="singleLeave", job=j))["jobs"][0]["sickness"][0]
        self.assertEqual([x["index"] for x in e["sickIndex"]], [[1, 1], [6, 5], [3, 2]])
        self.assertEqual(e["gross"], 1850002)
        self.assertEqual(e["gross"], sum(x["beforeLimit"] for x in e["sickIndex"]))

    def test_annual_boundary_keeps_raise_but_restarts_monthly_limit(self):
        q = revised(raise_on(20261231))
        j = q["secondary"]
        b = j["benefits"]
        b["events"] = [leave(20261228, 14), sick(20261230, 8)]
        j["transfer"] = dict(kind="sick", order="T", date=20261230, request="R")
        b["used"] = [[202612, 10012500]]
        src = dict(mode="singleLeave", job=j)
        e = compute(src)["jobs"][0]["sickness"][0]
        self.assertEqual(e["lines"][0]["beforeLimit"], 1100000)
        self.assertEqual(e["lines"][0]["amount"], 800000)
        self.assertEqual(e["lines"][1]["amount"], 1200000)
        b["history"].append(row(202612, 10000000))
        b["events"][1] = sick(20270105, 1)
        j["transfer"]["date"] = 20270105
        self.assertEqual(compute(src), {"error": "sickSalaryHistoryReview"})


class DebtSource(unittest.TestCase):
    def test_unrelated_contract_reduction_cannot_fund_an_old_claim(self):
        from test_leave_breaks import approve, recall
        from test_settlement import invoke

        q = recovered()
        original = q["leaves"][0]["leave"]
        original["secondary"]["recall"] = recall()
        approve(original)
        # Only C1 changed, but C2 has a historic reduction and an excess payment.
        q["corrections"][1]["recover"].pop(0)
        self.assertEqual(json.loads(invoke(q).stdout).get("error"), "leaveDebtSource")

    def test_contract_cannot_borrow_another_contracts_tax_delta(self):
        from test_settlement import invoke, result

        q = recovered()
        claims = q["corrections"][1]["recover"]
        claims.pop()
        # Claiming the entire 60,000 gross reduction would use tax relief on C2.
        claims[0]["revisedNet"] = 1920000
        self.assertEqual(
            json.loads(invoke(q).stdout).get("error"), "leaveNetSourceReview"
        )
        claims[0]["revisedNet"] = 3168000
        moved = result(q)["versions"][0]["leaveChanges"]
        self.assertEqual([c["netLimit"] for c in moved], [4752000, 2376000])
