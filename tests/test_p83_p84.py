"""Independent FI journal and workforce reconstruction through the public contracts."""

from copy import deepcopy
import unittest

from test_p45_p57 import rule
from test_p67_p68 import trial


def journal(t):
    year = t["month"] // 100
    return dict(
        month=t["month"],
        organization=t["organization"],
        chart=[
            dict(a, start=year * 10000 + 101, end=year * 10000 + 1231)
            for a in t["plan"]
        ],
        documents=deepcopy(t["movements"]),
        history=[],
        changes=[],
    )


def posted(year=2023):
    q = trial(year)
    q["journal"] = journal(q["trial"])
    q["journal"]["changes"] = [
        dict(liability="3430", opening=100, closing=260, ids=["L"])
    ]
    return q


class Journal(unittest.TestCase):
    def test_separate_source_and_zero_account(self):
        for y in range(2023, 2028):
            q = posted(y)
            self.assertTrue(rule("postingCheck", **q)["journalVerified"])
            for field in ("source", "center", "program", "project"):
                bad = deepcopy(q)
                for rows in [bad[k] for k in ("expected", "draft", "actual")] + [
                    bad["trial"]["movements"]
                ]:
                    rows[0][field] = "X"
                r = rule("postingCheck", **bad)
                self.assertFalse(r["ready"], field)
                fault = r["issues"][0]
                self.assertEqual(
                    [fault[k] for k in ("person", "document", "field")],
                    ["P", "V", field],
                )
                self.assertFalse(r["pending"])
            q["trial"]["plan"].pop()
            q["trial"]["balances"].pop()
            with self.assertRaisesRegex(ValueError, "chartMismatch"):
                rule("postingCheck", **q)

    def test_reversal_and_correction_preserve_gross_turnovers(self):
        for year in range(2023, 2028):
            q = posted(year)
            t, j = q["trial"], q["journal"]
            current = q["actual"][0]
            old = dict(current, id="old", receipt="initial", center="old")
            undo = dict(
                old,
                id="undo",
                receipt="cancel",
                debit="3430",
                credit="7210",
                reverses="old",
            )
            j.update(history=[dict(old)], documents=[old, undo, current])
            t["movements"] = deepcopy(j["documents"])
            t["balances"][0].update(debit=320, credit=160)
            t["balances"][1].update(credit=320, debit=160)
            for _ in range(2):
                r = rule("postingCheck", **q)
                self.assertTrue(r["journalVerified"], r)
                self.assertEqual(r["pending"], [])
            for field, value, reason in [
                ("reverses", "L", "invalidReversal"),
                ("center", "CC", "invalidReversal"),
                ("line", "01", "duplicateDocumentLine"),
            ]:
                bad = deepcopy(q)
                reversal = bad["journal"]["documents"][1]
                reversal[field] = value
                if field == "line":
                    reversal["receipt"] = "initial"
                with self.assertRaisesRegex(ValueError, reason):
                    rule("postingCheck", **bad)
            j["history"][0]["amount"] += 1
            with self.assertRaisesRegex(ValueError, "journalHistory"):
                rule("postingCheck", **q)

    def test_account_dates_and_reserve_delta(self):
        q = posted()
        j = q["journal"]
        j["changes"][0]["closing"] += 1
        with self.assertRaisesRegex(ValueError, "liabilityChange"):
            rule("postingCheck", **q)
        j["changes"].clear()
        with self.assertRaisesRegex(ValueError, "missingLiability"):
            rule("postingCheck", **q)
        j["chart"][0]["end"] = 20230227
        with self.assertRaisesRegex(ValueError, "accountDate"):
            rule("postingCheck", **q)

    def test_penalty_recognition_and_ambiguous_payment(self):
        q = posted()
        e = q["expected"][0]
        for row in [
            e,
            q["draft"][0],
            q["actual"][0],
            q["trial"]["movements"][0],
            q["journal"]["documents"][0],
        ]:
            row.update(
                kind="penalty", sourceLine="9", operation="opv", origin="202212/202212"
            )
        self.assertTrue(rule("postingCheck", **q)["ready"])
        q["journal"]["documents"][0]["sourceLine"] = "8"
        self.assertFalse(rule("postingCheck", **q)["ready"])
        q["journal"]["documents"][0].pop("sourceLine")
        self.assertIn(
            "missingRecognition",
            [i["code"] for i in rule("postingCheck", **q)["issues"]],
        )
        q = posted()
        for row in [
            q["expected"][0],
            q["draft"][0],
            q["actual"][0],
            q["trial"]["movements"][0],
            q["journal"]["documents"][0],
        ]:
            row.update(kind="payment:pay", operation="opv")
            row.pop("date")
        with self.assertRaisesRegex(ValueError, "paymentDate"):
            rule("postingCheck", **q)

    def test_replay_and_partial_dispatch(self):
        q = trial()
        q.pop("trial")
        q["expected"].append(
            dict(q["expected"][0], id="payment", kind="payment:pay", document="cash")
        )
        q["draft"] = deepcopy(q["expected"])
        self.assertEqual(rule("postingCheck", **q)["pending"], q["expected"][1:])
        q["actual"][0]["center"] = "other"
        self.assertEqual(rule("postingCheck", **q)["pending"], [])


def workforce(year=2026):
    from test_p69_p70 import budget

    w = budget(year)
    periods = dict(start=year * 10000 + 101, end=year * 10000 + 1231)
    positions = []
    for u, rate, free in zip(w["units"], [30_000_000, 25_000_000], [360000, 720000]):
        pos = u["plan"][0]
        scale = deepcopy(w["units"][0]["actual"][0])
        scale.update(fteBP=pos["slotsBP"], approvedSalary=rate, order=pos["order"])
        positions.append(
            dict(
                org=u["org"],
                program=u["program"],
                position=pos["position"],
                grade=pos["grade"],
                tariff=scale,
                charges=[
                    dict(code=code, numerator=n, denominator=30, **periods)
                    for code, n in [("tax", 2), ("fund", 1)]
                ],
                assignments=deepcopy(u["actual"]),
                vacancy=dict(
                    id=u["program"],
                    document="vacant-" + u["program"],
                    quantity=free,
                    **periods,
                ),
            )
        )
    w["basis"] = dict(
        parent=w["parent"], month=w["month"], document="scale-1", positions=positions
    )
    return w


class Workforce(unittest.TestCase):
    def test_n27_n44_common_errors_and_vacancy(self):
        for y in range(2023, 2028):
            q = workforce(y)
            r = rule("workforce", **q)
            self.assertTrue(r["basisVerified"], r)
            self.assertEqual(
                [p["vacancySaving"] for p in r["breakdown"]], [16500000, 27500000]
            )
            self.assertEqual([p["otherVariance"] for p in r["breakdown"]], [0, 0])
            bad = deepcopy(q)
            for a in [bad["units"][0], bad["staffing"]["sections"][0]]:
                a["plan"][0]["gross"] = 1
            bad["flows"][0].update(planGross=1, planCost=6000001)
            r = rule("workforce", **bad)
            self.assertFalse(r["costMatched"])
            self.assertEqual(r["issues"][0]["code"], "planRecalculation")
            for offset in (0, 1):
                bad = deepcopy(q)
                for k in ("control", "costLedger"):
                    row = bad["units"][0][k][0]
                    row["parts"]["tax"] += 1
                    row["parts"]["fund"] -= offset
                    row["employer"] += 1 - offset
                for k in ("employer", "cost"):
                    bad["flows"][0][k] += 1 - offset
                r = rule("workforce", **bad)
                self.assertFalse(r["basisVerified"])
                self.assertEqual(r["issues"][0]["code"], "chargeRecalculation")

    def test_dated_scale_and_allowance_only_on_eligible_days(self):
        for y in range(2023, 2028):
            w = workforce(y)
            row = w["basis"]["positions"][0]["tariff"]
            row["days"] = [
                dict(date=y * 10000 + d, plan=240, actual=240) for d in (214, 215)
            ]
            row["rateChanges"] = [
                dict(date=y * 10000 + 215, approvedSalary=32_000_000, authority="new")
            ]
            row["extras"] = [
                dict(
                    code="local",
                    document="HR",
                    start=y * 10000 + 215,
                    end=y * 10000 + 228,
                    salaryBP=1000,
                )
            ]
            r = rule("workforce", **w)
            self.assertFalse(r["basisVerified"])
            self.assertEqual(
                r["breakdown"][0]["salary"], dict(base=62_000_000, local=3_200_000)
            )
            row["rateChanges"] *= 2
            with self.assertRaisesRegex(ValueError, "rateDecision"):
                rule("workforce", **w)

    def test_tax_code_cannot_use_flat_budget_rate(self):
        w = workforce()
        w["basis"]["positions"][1]["charges"][0]["code"] = "opvr"
        with self.assertRaisesRegex(ValueError, "statutoryProfileRequired"):
            rule("workforce", **w)

    def test_vacancy_order_and_period(self):
        w = workforce()
        a, b = w["basis"]["positions"]
        for update in (
            dict(id=a["vacancy"]["id"]),
            dict(end=20260227),
            dict(quantity=0),
            dict(document="other"),
        ):
            v = b["vacancy"].copy()
            b["vacancy"].update(update)
            with self.assertRaisesRegex(ValueError, "vacancyScope"):
                rule("workforce", **w)
            b["vacancy"] = v

    def test_signed_controller_and_independent_approval(self):
        from test_p69_p70 import Evidence

        e = Evidence()
        e.setUp()
        self.addCleanup(e.doCleanups)
        f = e.f
        w = workforce()
        r = rule("workforce", **w)
        resp = dict(
            f.s, flows=w["flows"], purpose="workforce", signer="epm", signedOn=20260301
        )
        e.sign("P55", w, resp, r)
        self.assertIn("P84", f.check(True)["blocked"])
        f.policy["workforceBasis"] = w["basis"]
        self.assertIn("P84", f.check(True)["blocked"])
        resp["breakdown"] = deepcopy(r["breakdown"])
        e.sign("P55", w, resp, r)
        out = f.check(True)
        self.assertIn("P55", out["reproduced"])
        self.assertNotIn("P84", out["blocked"])
        resp["breakdown"][0]["vacancySaving"] -= 1
        e.sign("P55", w, resp, r)
        self.assertIn("P84", f.check(True)["blocked"])

    def test_teacher_service_load_and_category_same_date(self):
        r = dict(
            id="t",
            org="S",
            person="P",
            contract="C",
            position="math",
            order="O",
            profile="teacher",
            grade="B2-1",
            serviceFrom=20230116,
            norm=960,
            days=[dict(date=d, plan=480, actual=480) for d in (20240115, 20240116)],
            weekly=960,
            loadType="math",
            council="C",
            category="expert",
            pupils=14,
            band="secondary",
            classLead=True,
            notebooks="science",
            curriculum="P",
            cabinet=True,
            changes=[dict(date=20240116, weekly=480, council="S", order="H")],
            categoryChanges=[dict(date=20240116, category="master", order="K")],
        )
        t = rule("tariffSheet", month=202401, rows=[r])["lines"][0]
        self.assertEqual([v["load"] for v in t["days"]], [960, 480])
        a, b = 17697 * 467 * 2, 17697 * 474 * 2
        self.assertEqual(
            t["parts"],
            dict(
                base=(2 * a + b + 2) // 4,
                category=(2 * a * 35 + b * 50 + 200) // 400,
                classLead=398183,
                notebooks=265455,
                cabinet=265455,
            ),
        )

    def test_statutory_employer_parts_per_planned_person(self):
        from test_taxes import ledger, row, compute

        for y, total in zip(
            range(2023, 2028), [5112000, 5787000, 6831000, 7326000, 7776000]
        ):
            w = workforce(y)
            u = w["units"][0]
            section = w["staffing"]["sections"][0]
            spec = w["basis"]["positions"][0]
            profile = dict(birthYear=1990, status="ordinary", employmentChange=False)
            spec.pop("charges")
            spec.update(
                planProfiles=[
                    dict(profile, quantity=1080000, vacant=False),
                    dict(profile, quantity=360000, vacant=True),
                ]
            )
            for r in (
                u["actual"][0],
                section["assignments"][0],
                spec["assignments"][0],
            ):
                r["payrollProfile"] = dict(profile)

            def parts(g):
                m = compute(ledger(row(w["month"], g)))["months"][0]
                return dict(
                    {k: m["slip"][k] for k in ("opvr", "oosms", "so", "sn")},
                    oppv=m["oppv"],
                )

            actual = parts(45_000_000)
            vacant = sum(parts(15_000_000).values())
            section["costCodes"] = list(actual)
            for k in ("control", "costLedger"):
                u[k][0].update(parts=actual, employer=total)
            for d in (u, section):
                d["plan"][0]["employer"] = total + vacant
            w["flows"][0].update(
                employer=total,
                cost=45_000_000 + total,
                planCost=60_000_000 + total + vacant,
            )
            r = rule("workforce", **w)
            self.assertTrue(r["basisVerified"], r)
            self.assertEqual(r["breakdown"][0]["vacancySaving"], 15_000_000 + vacant)
            spec["planProfiles"][1]["quantity"] -= 1
            with self.assertRaisesRegex(ValueError, "planProfiles"):
                rule("workforce", **w)

    def test_two_contracts_one_person_one_base(self):
        from test_p45_p57 import example

        w = example("workforce-basis")
        u = w["units"][0]
        s = w["staffing"]["sections"][0]
        b = w["basis"]["positions"][0]
        for rows in (u["actual"], s["assignments"], b["assignments"]):
            rows[0]["fteBP"] = 14000
            rows.append(dict(rows[0], id="L2", contract="S", fteBP=1000))
        for rows in (u["costLedger"], u["control"]):
            rows[0].update(
                employer=6837600,
                parts=dict(opvr=1470000, oosms=1260000, so=1890000, sn=2217600, oppv=0),
            )
            rows.append(
                dict(
                    rows[0],
                    id="L2",
                    contract="S",
                    employer=488400,
                    parts=dict(opvr=105000, oosms=90000, so=135000, sn=158400, oppv=0),
                )
            )
        u["control"][0]["gross"] = 42000000
        u["control"][1]["gross"] = 3000000
        r = rule("workforce", **w)
        self.assertTrue(r["basisVerified"], r)
        self.assertEqual(r["employer"], 7326000)
        self.assertEqual(r["people"], 1)
        b["assignments"][1]["payrollProfile"] = dict(
            b["assignments"][1]["payrollProfile"], birthYear=1960
        )
        with self.assertRaisesRegex(ValueError, "payrollProfileConflict"):
            rule("workforce", **w)
