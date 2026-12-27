"""Row 5 and employee-specific tax evidence through the public CLI."""

import unittest

from test_payroll import compute
from test_video200 import read, report


class RowFive(unittest.TestCase):
    def test_rounding_interval_and_missing_proof(self):
        r = report("zup")
        a = r["row5Audit"]
        self.assertEqual(a["status"], "unresolved")
        self.assertEqual(a["missing"], ["payslip", "application", "register"])
        self.assertEqual(a["taxDelta"], -904360)
        self.assertEqual(a["compatibleReduction"], [9043596, 9043605])
        self.assertEqual(a["compatibleScenarios"], ["sole2025Original"])
        self.assertEqual(a["amendedDelta"], -19660)
        self.assertEqual(a["scenarios"]["split2025Original"], 1512080)
        self.assertEqual(a["scenarios"]["split2025Amended"], 1521910)
        self.assertEqual(r["matched"], 29)
        obs = read("zup-observed")
        obs["rows"]["5"]["ipn"] += 1
        other = report("zup", obs)["row5Audit"]
        self.assertEqual(other["compatibleScenarios"], [])
        self.assertEqual(other["scenarios"], a["scenarios"])


def months(year, n=4, family="sole"):
    return [
        dict(month=year * 100 + i, gross=28800000, basic=True, family=family)
        for i in range(1, n + 1)
    ]


class DeductionHistory(unittest.TestCase):
    def test_separate_family_rules_and_carry_from_january(self):
        m = months(2025)
        q = dict(mode="deductions", months=m)
        r = compute(q)
        a = r["months"][-1]
        self.assertEqual(
            (a["original"]["ipn"], a["amended"]["ipn"]), (1079560, 1059900)
        )
        self.assertEqual(
            (a["original"]["family"], a["amended"]["family"]), (9043600, 9240200)
        )
        self.assertEqual(r["deltaIPN"], -78640)
        m[0]["gross"] = 10000000
        r = compute(q)
        self.assertEqual(r["months"][0]["amended"]["carry"], 5945000)
        self.assertEqual(r["months"][1]["deltaIPN"], -39320)
        self.assertEqual(r["deltaIPN"], -78640)
        q["months"] = months(2025, 1, "split")
        r = compute(q)
        self.assertEqual(
            (r["months"][0]["original"]["ipn"], r["deltaIPN"]), (1512080, 9830)
        )
        for y, basic in [
            (2023, 4830000),
            (2024, 5168800),
            (2026, 12975000),
            (2027, 14079000),
        ]:
            q["months"] = months(y, 1, "none")
            r = compute(q)
            self.assertEqual(
                (r["months"][0]["amended"]["basic"], r["deltaIPN"]), (basic, 0)
            )
            q["months"][0]["family"] = "sole"
            self.assertEqual(compute(q)["error"], "invalidClaimPeriod")
        for seq in [m[1:], m[:2] + m[3:], m + m[-1:], []]:
            self.assertEqual(
                compute(dict(q, months=seq))["error"], "missingDeductionMonth"
            )


def packet():
    def evidence(ref, **kw):
        return dict(
            video="vVX6H23zkqo", period=202504, row=5, person="P5", document=ref, **kw
        )

    return dict(
        payslip=evidence(
            "L",
            gross=28800000,
            opv=2880000,
            vosms=576000,
            basic=5504800,
            familyUsed=9043600,
            ipn=1079560,
        ),
        application=evidence(
            "A",
            family="sole",
            first=202501,
            standard=True,
            minorChildrenJan1=4,
            certificates="birth",
            otherParent="noClaim",
            onlyAgent=True,
        ),
        register=evidence(
            "R",
            months=[
                dict(
                    month=202500 + i,
                    gross=28800000,
                    basic=5504800,
                    familyUsed=9043600,
                    carry=0,
                    ipn=1079560,
                )
                for i in range(1, 5)
            ],
        ),
    )


class Evidence(unittest.TestCase):
    def test_independent_packet_ties_out_without_upgrading_video(self):
        f = read("zup-facts")
        f["row5Evidence"] = packet()
        r = report("zup", facts=f)
        a = r["row5Audit"]
        self.assertEqual(a["status"], "consistentDocuments")
        self.assertEqual(a["restatement"]["deltaIPN"], -78640)
        self.assertEqual(a["restatement"]["months"][3]["amended"]["net"], 24284100)
        self.assertEqual((r["matched"], r["filingVerified"]), (29, False))
        self.assertNotIn("P5", str(a))
        for key in ("application", "payslip", "register"):
            x = packet()
            del x[key]
            a = report("zup", facts=dict(f, row5Evidence=x))["row5Audit"]
            self.assertEqual(a["missing"], [key])
            self.assertNotIn("restatement", a)
            for patch in [
                dict(row=4),
                dict(person="P4"),
                dict(period=202503),
                dict(video="X"),
                dict(document=" "),
            ]:
                x = packet()
                x[key].update(patch)
                self.assertEqual(
                    report("zup", facts=dict(f, row5Evidence=x), rc=2)["error"],
                    "wrongDeductionEvidence",
                )
        for key, patch in [
            ("application", dict(minorChildrenJan1=3)),
            ("application", dict(otherParent="split")),
            ("payslip", dict(familyUsed=9240200)),
            ("payslip", dict(ipn=1079561)),
        ]:
            x = packet()
            x[key].update(patch)
            a = report("zup", facts=dict(f, row5Evidence=x))["row5Audit"]
            self.assertEqual(a["status"], "conflict")
            self.assertNotIn("restatement", a)
        x = packet()
        x["register"]["months"][0]["ipn"] -= 1
        self.assertEqual(
            report("zup", facts=dict(f, row5Evidence=x))["row5Audit"]["status"],
            "conflict",
        )
        del x["register"]["months"][0]
        self.assertEqual(
            report("zup", facts=dict(f, row5Evidence=x), rc=2)["error"],
            "missingDeductionMonth",
        )


class FamilyCap(unittest.TestCase):
    def test_both_parents_and_exact_annual_ceiling(self):
        q = dict(mode="deductions", months=months(2025, 12, "split"))
        a = compute(q)["annualCap"]
        self.assertEqual(a["status"], "unresolvedOtherParent")
        self.assertEqual(
            (a["originalUsed"], a["amendedUsed"]), (144 * 393200, 141 * 393200)
        )
        q["otherParent"] = dict(
            through=202512,
            originalUsed=144 * 393200,
            amendedUsed=141 * 393200,
            document="REG2",
        )
        a = compute(q)["annualCap"]
        self.assertEqual(a["status"], "exceeded")
        self.assertEqual((a["originalExcess"], a["amendedExcess"]), (6 * 393200, 0))
        q["otherParent"]["originalUsed"] = 138 * 393200
        self.assertEqual(compute(q)["annualCap"]["status"], "withinLimit")
        q["otherParent"]["amendedUsed"] += 1
        self.assertEqual(compute(q)["annualCap"]["amendedExcess"], 1)
        q["otherParent"]["through"] = 202511
        self.assertEqual(compute(q)["error"], "invalidOtherParent")


class Reports(unittest.TestCase):
    def test_open_observation_and_separate_year_to_date_simulation(self):
        import json
        import subprocess
        import sys

        from test_extended import report as render
        from test_video200 import ROOT, VIDEOS

        h = render(json.dumps(dict(mode="deductions", months=months(2025))))
        for s in ["Первоначальная редакция", "10 599", "786,40", "второго родителя"]:
            self.assertIn(s, h.stdout)
        p = subprocess.run(
            [
                sys.executable,
                ROOT / "app/video200.py",
                "--facts",
                VIDEOS / "zup-facts.json",
                "--html",
            ],
            input=json.dumps(read("zup-observed")),
            capture_output=True,
            text=True,
        )
        self.assertEqual(p.returncode, 1)
        for s in [
            "Строка 5",
            "Основание не установлено",
            "10 795,60",
            "90 435,96",
            "90 436,05",
            "19 839,20",
        ]:
            self.assertIn(s, p.stdout)
