"""P36 public reports. No employment or payment data from production."""

import json
import subprocess
import sys
import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[1]


def order(doc="H", kind="hire", on=20230101, contract="C", **extra):
    item = dict(id=doc, kind=kind, date=on, person="P", contract=contract)
    if kind != "exit":
        item.update(
            position="X",
            fte=10000,
            payFte=10000,
            salary=30000000,
            group="A",
            grade="1",
            cost="K",
        )
    item.update(extra)
    return item


def post(code="X", dept="D", start=20230101, **extra):
    return dict(
        id=code, department=dept, start=start, capacity=10000, salary=30000000, **extra
    )


class Personnel(unittest.TestCase):
    def setUp(self):
        self.data = dict(
            organization="KZ",
            asOf=20231231,
            people=[dict(id="P", birth=19900301)],
            positions=[post(), post("Y", "B")],
            orders=[order()],
        )

    def call(self):
        r = subprocess.run(
            [sys.executable, ROOT / "app/personnel.py"],
            input=json.dumps(self.data),
            text=True,
            capture_output=True,
        )
        self.assertTrue(r.stdout, r.stderr)
        data = json.loads(r.stdout)
        self.assertEqual(
            r.returncode, 2 if "error" in data else int(bool(data["issues"]))
        )
        return data

    def test_transfer_exit_rehire_archive_and_open_capacity(self):
        self.data["orders"] += [
            order(
                "T",
                "transfer",
                20230501,
                position="Y",
                group="B",
                fte=5000,
                payFte=5000,
            ),
            order("E", "exit", 20230831),
            order("R", "hire", 20230901, "C2"),
        ]
        self.data["asOf"] = 20230501
        r = self.call()
        self.assertEqual(r["active"][0]["department"], "B")
        self.assertEqual([p["vacant"] for p in r["staff"]], [10000, 5000])
        self.assertEqual(len(r["documents"]), 4)
        self.data["asOf"] = 20230831
        r = self.call()
        self.assertEqual(r["active"], [])
        self.assertEqual(r["archive"][0]["contract"], "C")
        self.data["asOf"] = 20230902
        r = self.call()
        self.assertEqual(
            [(a["contract"], a["start"]) for a in r["active"]], [("C2", 20230901)]
        )
        self.assertEqual(r["service"]["P"]["total"], 245)
        self.data["orders"][-1]["contract"] = "C"
        self.assertEqual(self.call()["error"], "invalidPersonnel")

    def test_assignment_rules_and_split_groups(self):
        self.data["required"] = {"bank": ["account", "citizenship"]}
        self.data["addressRequired"] = True
        self.data["orders"] += [
            order(
                "T",
                "transfer",
                20231215,
                position="Y",
                fte=5000,
                salary=0,
                otherPay=1,
                group="B",
                method="bank",
                portal=True,
            )
        ]
        self.data["technicalPositions"] = ["Y"]
        self.data["payments"] = [
            dict(person="P", contract="C", month=202312, group="A")
        ] * 2
        self.assertTrue(
            {"C001", "C002", "C005", "C008", "C013", "C014", "C016"}
            <= {i["rule"] for i in self.call()["issues"]}
        )
        self.data["people"][0].update(
            account="1", citizenship="KZ", address="City", externalLogin="SSO"
        )
        self.data["orders"][1].update(payFte=5000, piecework=True)
        self.data["technicalPositions"] = []
        self.data["payments"][1] = dict(self.data["payments"][0], group="B")
        r = self.call()
        self.assertEqual(r["issues"], [])
        self.assertEqual(r["active"][0]["salaryVariance"], -30000000)
        self.assertEqual(r["certificates"][0]["contract"], "C")
        self.data["orders"].append(order("H2", "hire", 20231216, "C2", position="Y"))
        self.assertIn("overCapacity", {i["code"] for i in self.call()["issues"]})

    def test_service_overlap_and_qualification_gap_not_automatic_deduction(self):
        self.data["people"][0].update(
            previous=[
                dict(start=20190615, end=20221231, profession="IT"),
                dict(start=20210101, end=20220101, profession="IT"),
            ],
            qualifications=[dict(kind="L", start=20230101, end=20240615, document="Q")],
        )
        self.data["orders"][0].update(
            profession="IT",
            allowances=[dict(kind="L", amount=5000)],
            scale=[dict(years=5, bp=1000, when="nextMonth")],
            appliedBP=0,
        )
        self.data["asOf"] = 20240630
        r = self.call()
        self.assertEqual(r["service"]["P"]["professional"]["IT"], 1843)
        self.assertEqual(r["upcoming"][0]["effective"], 20240701)
        self.assertEqual(
            [(i["rule"], i["start"], i["end"]) for i in r["issues"]],
            [("V057", 20240616, 20240630)],
        )
        self.data["people"][0]["qualifications"].append(
            dict(kind="L", start=20240616, end=20241231, document="Q2")
        )
        self.data["asOf"] = 20240701
        self.assertEqual([i["rule"] for i in self.call()["issues"]], ["V058"])
        self.data["orders"][0]["appliedBP"] = 1000
        self.assertEqual(self.call()["issues"], [])

    def leave(self, **kwargs):
        self.data.update(
            routes=[
                dict(department="D", grade="1", cost="K", owner="boss", deputy="other")
            ]
        )
        request = dict(
            id="R",
            person="P",
            contract="C",
            kind="annual",
            start=20230320,
            end=20230330,
            year=20230101,
            status="approved",
            actor="boss",
            order="V",
        )
        request.update(kwargs)
        self.data["requests"] = [request]
        self.data["balances"] = [
            dict(person="P", contract="C", kind="annual", year=20230101, opening=5)
        ]
        return request

    def test_approval_holidays_overdraw_authorised_advance(self):
        req = self.leave(status="pending")
        r = self.call()
        self.assertEqual(r["export"], [])
        self.assertEqual(
            (r["issues"][0]["rule"], r["issues"][0]["owner"]), ("V047", "boss")
        )
        req["status"] = "approved"
        r = self.call()
        self.assertEqual(r["export"], [])
        self.assertEqual(
            (r["issues"][0]["rule"], r["issues"][0]["excess"]), ("V053", 3)
        )
        req.update(advance="A1", actor="other")
        r = self.call()
        self.assertEqual(len(r["export"][0]["dates"]), 8)
        self.assertNotIn(20230321, r["export"][0]["dates"])
        self.assertEqual(r["balances"][0]["remaining"], -3)
        self.assertEqual(r["export"][0]["advance"], "A1")
        req["actor"] = "intruder"
        self.assertEqual(self.call()["export"], [])
        req.update(status="rejected", attendanceRestored=False)
        self.assertIn("restoreAttendance", [i["code"] for i in self.call()["issues"]])
        req["attendanceRestored"] = True
        self.assertEqual(self.call()["balances"][0]["remaining"], 5)

    def test_v056_missing_is_distinct_from_exhausted_v054_only_optional(self):
        self.leave()
        self.data["orders"][0]["entitlements"] = ["annual", "additional"]
        self.data["balances"][0]["opening"] = 0
        self.data["requests"] = []
        self.data["programs"] = [
            dict(
                person="P",
                contract="C",
                kind="training",
                year=2023,
                optional=True,
                limit=600,
                previous=600,
                minutes=120,
            ),
            dict(
                person="P",
                contract="C",
                kind="required",
                year=2023,
                optional=False,
                limit=600,
                previous=600,
                minutes=120,
            ),
        ]
        r = self.call()
        self.assertEqual(
            [(i["rule"], i["kind"]) for i in r["issues"]],
            [("V056", "additional"), ("V054", "training")],
        )
        self.assertEqual(r["issues"][1]["excess"], 120)
        self.assertTrue(r["programs"][0]["reached"])
        self.data["balances"].append(dict(self.data["balances"][0], kind="additional"))
        del self.data["programs"][0]["limit"]
        self.assertEqual(self.call()["issues"], [])

    def test_recall_schedule_return_and_rehire_no_carry(self):
        r = self.leave(
            recall=dict(
                date=20230327, consent="OK", need="N", order="R1", decision="carry"
            )
        )
        self.data["schedule"] = [
            dict(
                id="PLAN",
                person="P",
                contract="C",
                start=20230320,
                end=20230330,
                request="R",
                ack="SIGN",
            )
        ]
        self.data["orders"][0]["returnAfter"] = 4
        r["returned"] = dict(date=20230327, time=True, pay=False)
        out = self.call()
        self.assertEqual(out["balances"][0]["remaining"], 1)
        self.assertEqual(out["schedule"][0]["deferred"], 4)
        self.assertEqual(
            out["statistics"],
            [dict(department="D", worked=0, absenceDays={"annual": 4})],
        )
        self.assertEqual(out["notices"][0]["ack"], "SIGN")
        self.assertIn("C003", {i["rule"] for i in out["issues"]})
        r["returned"]["pay"] = True
        self.assertEqual(self.call()["issues"], [])
        self.data["orders"][0]["hazard"] = True
        self.assertIn("recallForbidden", [i["code"] for i in self.call()["issues"]])
        self.data["orders"][0].pop("hazard")
        self.data["orders"] += [
            order("E", "exit", 20230401),
            order("N", "hire", 20230402, "C2"),
        ]
        self.data["requests"].append(
            dict(
                r,
                id="NEW",
                contract="C2",
                order="V2",
                start=20230404,
                end=20230404,
                recall=None,
            )
        )
        self.assertIn("missingEntitlement", [i["code"] for i in self.call()["issues"]])

    def test_protected_absences_and_2024_cutover(self):
        self.data["asOf"] = 20241231
        r = self.leave(
            kind="shelter", start=20240615, end=20240616, notice="N", agreement="DOC"
        )
        self.assertEqual(self.call()["issues"][0]["code"], "outsideStatutoryWindow")
        r.update(start=20240616, end=20240715)
        self.assertEqual(len(self.call()["export"][0]["dates"]), 30)
        r["end"] = 20240716
        self.assertEqual(self.call()["export"], [])
        r.update(kind="care", birth=20210617, end=20240616, proof="B")
        self.assertEqual(self.call()["issues"], [])
        r.update(end=20240617)
        self.assertEqual(self.call()["issues"][0]["code"], "careAge")
        r.update(kind="screening", start=20240617, end=20240621)
        self.assertEqual(self.call()["issues"][0]["code"], "screeningLimit")
        r.update(start=20240619)
        self.assertEqual(len(self.call()["export"][0]["dates"]), 3)

    def test_overlap_blocks_double_use_and_statistics_separate_dates(self):
        r = self.leave(start=20230403, end=20230407)
        self.data["requests"].append(
            dict(r, id="R2", order="S", kind="sick", start=20230407, end=20230408)
        )
        out = self.call()
        self.assertIn("overlapReview", {i["code"] for i in out["issues"]})
        self.assertFalse(out["ready"])
        self.data["requests"][1]["start"] = 20230408
        self.data["time"] = [dict(person="P", contract="C", date=20230410, minutes=480)]
        out = self.call()
        self.assertEqual(
            out["statistics"],
            [dict(department="D", worked=480, absenceDays={"annual": 5, "sick": 1})],
        )
        self.assertTrue(out["ready"])
        self.data["time"][0]["date"] = 20230408
        self.assertEqual(self.call()["issues"][0]["code"], "workedDuringAbsence")
        self.data["requests"][1]["end"] = 20240103
        self.data["asOf"] = 20231231
        self.data["time"] = []
        self.assertEqual(self.call()["export"][1]["dates"][-1], 20231231)

    def test_annual_service_proration_holidays_all_supported_years(self):
        for y in range(2023, 2028):
            with self.subTest(year=y):
                self.data["asOf"] = 10000 * y + 1231
                first = y * 10000 + 101
                self.data["orders"][0]["date"] = first
                req = self.leave(
                    start=y * 10000 + 320,
                    end=y * 10000 + 330,
                    year=first,
                    status="pending",
                )
                self.data["balances"][0]["year"] = first
                out = self.call()
                self.assertEqual(out["balances"][0]["remaining"], 5)
                self.assertEqual(out["issues"][0]["rule"], "V047")
                req["status"] = "approved"
                self.assertEqual(self.call()["issues"][0]["excess"], 3)
                req["advance"] = "OK"
                self.assertEqual(self.call()["balances"][0]["remaining"], -3)
                del req["advance"]
                self.data["balances"][0].update(
                    opening=0,
                    year=first,
                    earn=dict(
                        annual=24, evidence="POL", rounding="nearest", absences=[]
                    ),
                )
                r = self.call()
                self.assertEqual(r["balances"][0]["remaining"], 16)
                self.assertEqual(r["balances"][0]["accrued"], 24)
                self.assertEqual(r["issues"], [])
                self.data["balances"][0]["earn"]["annual"] = 23
                self.assertIn("error", self.call())

    def test_gph_review_2026_and_dated_address(self):
        self.data["addressRequired"] = True
        self.data["people"][0]["addresses"] = [
            dict(start=20230101, end=20260607, address="A")
        ]
        self.data["civilContracts"] = [
            dict(
                person="P",
                contract="G",
                id="ACT",
                date=20260608,
                labourFunction=False,
                personalSubordination=True,
                wage=False,
            )
        ]
        self.data["asOf"] = 20260607
        self.assertEqual(self.call()["issues"], [])
        self.data["asOf"] = 20260608
        out = self.call()
        self.assertEqual(
            {i["code"] for i in out["issues"]},
            {"civilContractReview", "missingAddress"},
        )
        self.assertEqual(len(out["active"]), 1)
        self.data["civilContracts"][0]["personalSubordination"] = False
        self.assertEqual([i["rule"] for i in self.call()["issues"]], ["C008"])

    def test_no_annual_entitlement_on_secondary_before_main_document(self):
        self.data["orders"][0]["secondary"] = True
        self.leave(start=20230502, end=20230504)
        self.assertIn("mainLeaveEvidence", [i["code"] for i in self.call()["issues"]])
        self.data["requests"][0]["mainLeave"] = dict(
            start=20230502, end=20230505, document="M", unpaidRequested=True
        )
        r = self.call()
        self.assertEqual(r["unpaidRequested"][0]["dates"], [20230505])
        self.assertEqual(r["balances"][0]["remaining"], 2)
        self.data["requests"][0]["mainLeave"]["start"] = 20230503
        self.assertIn("mainLeaveEvidence", [i["code"] for i in self.call()["issues"]])

    def test_approval_uses_the_dated_post_and_catches_mid_leave_change(self):
        req = self.leave(start=20230313, end=20230315)
        self.data["positions"] = [post(end=20230315), post("X", "B", 20230316)]
        result = self.call()
        self.assertEqual(result["issues"], [])
        self.assertEqual(result["export"][0]["department"], "D")
        self.assertEqual(result["active"][0]["department"], "B")
        req["end"] = 20230316
        result = self.call()
        self.assertEqual(result["issues"][0]["code"], "routeChanged")
        self.assertEqual(result["balances"][0]["remaining"], 5)

    def test_personal_statement_has_only_bound_balances_and_notices(self):
        import hashlib
        import tempfile

        self.leave(start=20230313, end=20230315)
        self.data["people"].append(dict(id="FOREIGN"))
        self.data["orders"].append(order("FOREIGN_H", person="FOREIGN", position="Y"))
        self.data["balances"].append(dict(self.data["balances"][0], person="FOREIGN"))
        self.data["schedule"] = [
            dict(
                id="Q",
                person="P",
                contract="C",
                start=20230313,
                end=20230315,
                request="R",
                ack="Y",
            )
        ]
        with tempfile.TemporaryDirectory() as d:
            credential = Path(d) / "token"
            credential.write_text("a" * 32)
            access = Path(d) / "access"
            rules = dict(
                role="employee",
                start=20230101,
                end=20271231,
                decisionDate=self.data["asOf"],
                organization="KZ",
                person="P",
                digest=hashlib.sha256(credential.read_bytes()).hexdigest(),
            )

            def check():
                access.write_text(json.dumps({"user": rules}))
                return json.loads(
                    subprocess.run(
                        [
                            sys.executable,
                            ROOT / "app/personnel.py",
                            "--access",
                            access,
                            "--credential",
                            credential,
                        ],
                        input=json.dumps(self.data),
                        text=True,
                        capture_output=True,
                    ).stdout
                )

            out = check()
            self.assertNotIn("FOREIGN", str(out))
            self.assertNotIn("staff", out)
            self.assertEqual(out["balances"][0]["remaining"], 2)
            self.assertEqual(out["notices"][0]["schedule"], "Q")
            rules["organization"] = "OTHER"
            self.assertIn("error", check())

    def test_future_days_are_not_deferred_and_split_requires_long_part(self):
        req = self.leave(start=20230403, end=20230407)
        self.data.update(
            asOf=20230404,
            schedule=[
                dict(
                    id="S",
                    request="R",
                    person="P",
                    contract="C",
                    start=20230403,
                    end=20230407,
                    ack="A",
                )
            ],
        )
        s = self.call()["schedule"][0]
        self.assertEqual((s["deferred"], s["upcoming"]), (0, 3))
        self.data["asOf"] = 20231231
        self.data["balances"][0].update(opening=24, splitComplete=True)
        self.data["requests"].append(
            dict(req, id="R2", order="V2", start=20230601, end=20230613)
        )
        self.assertIn("shortSplit", [i["code"] for i in self.call()["issues"]])
        self.data["requests"][1]["end"] = 20230614
        self.assertEqual(self.call()["issues"], [])
        self.data["requests"][1].update(start=20230314, end=20230327)
        self.assertIn("shortSplit", [i["code"] for i in self.call()["issues"]])
        self.data["requests"][1]["end"] = 20230330
        self.assertEqual(self.call()["issues"], [])
