"""Synthetic RFP v6 HR and time acceptance tests through public reports and Lean."""

from copy import deepcopy
import unittest
from test_p45_p57 import cli, order, post, rule

YEARS = range(2023, 2028)


def hiring(y, other=False):
    start = y * 10000
    return dict(
        organization="KZ",
        asOf=start + 331,
        people=[dict(id="P", number="007"), dict(id="Q", number="007")],
        positions=[post(), post("Y", "B")],
        orders=[
            order(on=start + 101),
            order("E", "exit", start + 120),
            order("R", on=start + 123, person="Q" if other else "P", contract="D"),
            order("F", "exit", start + 310, person="Q" if other else "P", contract="D"),
        ],
    )


def hr(h):
    return cli(["app/personnel.py"], h)


def codes(r):
    return [i["code"] for i in r["issues"]]


class People(unittest.TestCase):
    def test_reassignment_after_retention_is_not_rehire(self):
        for y in YEARS:
            h = hiring(y, True)
            self.assertIn("archivedPersonnelNumber", codes(hr(h)))
            h["personnelPolicy"] = dict(numberHoldDays=3, decision="HR1")
            self.assertIn("archivedPersonnelNumber", codes(hr(h)))
            h["personnelPolicy"]["numberHoldDays"] = 2
            self.assertTrue(hr(h)["ready"])
            h["orders"][2]["date"] = y * 10000 + 120
            h["personnelPolicy"]["numberHoldDays"] = 0
            self.assertFalse(hr(h)["ready"])
            self.assertTrue(hr(hiring(y))["ready"])

    def test_transfer_and_exit_require_bound_act(self):
        for y in YEARS:
            h = hiring(y)
            first = h["orders"][0]
            first.update(material=True)
            tr = order(
                "TR",
                "transfer",
                y * 10000 + 115,
                position="Y",
                material=False,
                handover="A",
            )
            h["orders"].insert(1, tr)
            h["personnelPolicy"] = dict(decision="HR1", signers=["QA"])
            act = dict(
                id="A",
                organization="KZ",
                person="P",
                contract="C",
                order="TR",
                date=tr["date"],
                signer="QA",
                balance=0,
            )
            h["handovers"] = [act]
            self.assertTrue(hr(h)["ready"])
            for k, v in dict(
                organization="Z",
                person="Q",
                contract="D",
                order="E",
                date=tr["date"] + 1,
                signer="X",
                balance=1,
            ).items():
                bad = dict(h, handovers=[dict(act, **{k: v})])
                self.assertIn("handoverMismatch", codes(hr(bad)))
            tr.update(material=True)
            tr.pop("handover")
            h["orders"][2].update(handover="A")
            self.assertIn("handoverMismatch", codes(hr(h)))
            act.update(order="E", date=h["orders"][2]["date"])
            self.assertTrue(hr(h)["ready"])

    def test_restore_matches_every_archived_file_and_new_hire(self):
        for y in YEARS:
            h = dossier(y)
            r = hr(h)
            self.assertTrue(r["ready"], r)
            self.assertEqual([x["contract"] for x in r["history"]], ["C", "D"])
            for op in [
                "omit",
                "substitute",
                "duplicate",
                "wrongOwner",
                "dropRecord",
                "emptyManifest",
            ]:
                bad = deepcopy(h)
                checks = bad["fileChecks"]
                restored = checks[1]["files"]
                if op == "omit":
                    restored.pop(0)
                if op == "substitute":
                    restored[0]["sha256"] = "0" * 64
                if op == "duplicate":
                    restored.append(restored[0])
                if op == "wrongOwner":
                    checks[1]["contract"] = "C"
                if op == "dropRecord":
                    checks.pop(0)
                if op == "emptyManifest":
                    bad["personnelPolicy"]["files"] = []
                with self.subTest(y=y, op=op):
                    self.assertIn("caseFileMismatch", codes(hr(bad)))


def dossier(y):
    h = hiring(y)
    files = [
        dict(person="P", contract=c, id=i, sha256=d * 64)
        for c, i, d in [("C", "hire", "a"), ("C", "identity", "b"), ("D", "hire", "c")]
    ]
    h["personnelPolicy"] = dict(decision="HR", files=files)
    h["fileChecks"] = [
        dict(person="P", contract=c, order=o, files=deepcopy(files[:n]))
        for c, o, n in [("C", "E", 2), ("D", "R", 3), ("D", "F", 1)]
    ]
    h["fileChecks"][-1]["files"] = deepcopy(files[2:])
    return h


class Classifiers(unittest.TestCase):
    def test_effective_values_and_required_fields_in_history(self):
        for y in YEARS:
            h = hiring(y)
            h["people"][0].update(
                birth=19990301,
                sex="F",
                iin="900101300017",
                citizenship="KZ",
                identity="ID",
                identityIssued=20200101,
                identityIssuer="issuer",
                identityKind="id",
                identityUntil=y * 10000 + 331,
            )
            policy = h["personnelPolicy"] = dict(
                decision="D",
                requiredFields=["birth", "sex", "iin", "citizenship", "identity"],
                classifiers=[
                    dict(field=k, value=v, start=y * 10000 + 101, end=y * 10000 + 331)
                    for k, v in dict(
                        sex="F",
                        citizenship="KZ",
                        position="X",
                        grade="1",
                        department="D",
                        group="A",
                        cost="K",
                    ).items()
                ],
            )
            self.assertTrue(hr(h)["ready"])
            for field, code in [
                ("birth", "ZU03"),
                ("sex", "ZU05"),
                ("iin", "ZU04"),
                ("citizenship", "ZU06"),
                ("identity", "ZU07"),
            ]:
                bad = deepcopy(h)
                del bad["people"][0][field]
                self.assertIn(code, [i["rule"] for i in hr(bad)["issues"]])
            policy["classifiers"][-1]["start"] = y * 10000 + 102
            self.assertIn("classifierGap", codes(hr(h)))
            policy["classifiers"][-1]["start"] = y * 10000 + 101
            policy["classifiers"].append(deepcopy(policy["classifiers"][-1]))
            self.assertIn("classifierOverlap", codes(hr(h)))


def shift(y):
    key = dict(person="P", contract="C", department="D", shift="N")
    night = dict(key, date=y * 10000 + 607, start=1320, stop=1800)
    cuts = [y * 10000 + 607, y * 10000 + 630]
    return dict(
        version="V",
        approvedVersion="V",
        approved=[night],
        t13=[deepcopy(night)],
        absences=[],
        periodEnds=cuts,
        approvedPeriodEnds=cuts.copy(),
    )


class Time(unittest.TestCase):
    def test_no_acceptance_without_approved_cuts_even_if_minutes_match(self):
        for y in YEARS:
            q = shift(y)
            del q["approvedPeriodEnds"]
            r = rule("shiftAudit", **q)
            self.assertFalse(r["matched"])
            self.assertTrue(r["minutesMatched"])
            self.assertIn("periodApprovalRequired", codes(r))
            q["approvedPeriodEnds"] = q["periodEnds"][:]
            self.assertTrue(rule("shiftAudit", **q)["matched"])
            q["periodEnds"].pop(0)
            r = rule("shiftAudit", **q)
            self.assertFalse(r["periodsPinned"])
            self.assertFalse(r["matched"])

    def test_closed_run_revoked_for_any_changed_input(self):
        for y in YEARS:
            q = closed(y)
            result = rule("shiftAudit", **q)
            self.assertTrue(result["matched"], result)
            self.assertTrue(result["calculationCurrent"])
            for field in ["actual", "t13", "approved", "rotation"]:
                bad = deepcopy(q)
                bad[field][0]["stop"] -= 1
                r = rule("shiftAudit", **bad)
                self.assertFalse(r["matched"])
                self.assertEqual(r["revoked"], ["PAY", "OT"])
            for version in ["breaks", "premiums", "sickness", "terms"]:
                bad = deepcopy(q)
                bad["versions"][version] = "v2"
                self.assertFalse(rule("shiftAudit", **bad)["calculationCurrent"])
            q["absences"] = [
                dict(
                    person="P", contract="C", date=y * 10000 + 608, start=360, stop=480
                )
            ]
            self.assertIn("staleCalculation", codes(rule("shiftAudit", **q)))
            freeze(q)
            self.assertTrue(rule("shiftAudit", **q)["matched"])
            q["absences"][0]["start"] = 359
            freeze(q)
            self.assertIn("absenceOverlap", codes(rule("shiftAudit", **q)))


def freeze(q):
    q.pop("calculation", None)
    q["calculation"] = dict(ids=["PAY", "OT"], inputs=deepcopy(q))


def closed(y):
    q = shift(y)
    q.update(
        actual=deepcopy(q["t13"]),
        rotation=deepcopy(q["approved"]),
        versions=dict(breaks="b1", premiums="p1", sickness="s1", terms="t1"),
        terms=[
            dict(
                person="P",
                contract="C",
                department="D",
                date=y * 10000 + 101,
                through=y * 10000 + 630,
                position="X",
                group="A",
                grade="1",
                cost="K",
                id="H",
                fte=10000,
                payFte=10000,
                salary=30000000,
            )
        ],
        combinations=[],
        parallel=[],
    )
    freeze(q)
    return q


class Boundaries(unittest.TestCase):
    def test_assignment_after_midnight_and_after_exit(self):
        for y in YEARS:
            q = closed(y)
            q["terms"][0]["through"] = y * 10000 + 607
            freeze(q)
            self.assertIn("outsideContract", codes(rule("shiftAudit", **q)))
            q["terms"].append(
                dict(
                    q["terms"][0],
                    date=y * 10000 + 608,
                    through=y * 10000 + 630,
                    id="TR",
                    grade="2",
                )
            )
            freeze(q)
            r = rule("shiftAudit", **q)
            self.assertTrue(r["matched"])
            self.assertEqual(
                [(p["order"], p["grade"], p["night"]) for p in r["pieces"]],
                [("H", "1", 120), ("TR", "2", 360)],
            )
            self.assertEqual(
                [p["afterJuneChange"] for p in r["pieces"]], [y > 2026, y >= 2026]
            )
            q["terms"][0]["through"] += 1
            freeze(q)
            self.assertIn("ambiguousTerms", codes(rule("shiftAudit", **q)))
            q["terms"][0]["through"] -= 1
            q["terms"][1]["department"] = "B"
            freeze(q)
            self.assertIn("assignmentMismatch", codes(rule("shiftAudit", **q)))

    def test_combination_parallel_and_repeat_are_distinct(self):
        for y in YEARS:
            q = closed(y)
            d = y * 10000 + 607
            combo = dict(
                person="P",
                contract="C",
                shift="N",
                date=d,
                start=1330,
                stop=1360,
                document="COM",
                code="EXTRA",
                minutes=30,
            )
            q["combinations"] = [combo]
            freeze(q)
            r = rule("shiftAudit", **q)
            self.assertEqual(sum(p["minutes"] for p in r["pieces"]), 480)
            self.assertEqual(r["combinationMinutes"], 30)
            combo["start"] = 1319
            freeze(q)
            self.assertIn("combinationOutside", codes(rule("shiftAudit", **q)))
            combo["start"] = 1330
            q["terms"].append(dict(q["terms"][0], contract="D", id="HD"))
            for field in ["actual", "approved", "rotation", "t13"]:
                q[field].append(
                    dict(q[field][0], contract="D", shift="T", start=1310, stop=1320)
                )
            freeze(q)
            self.assertTrue(rule("shiftAudit", **q)["matched"])
            for field in ["actual", "approved", "rotation", "t13"]:
                q[field][1]["stop"] = 1321
            freeze(q)
            self.assertIn("contractOverlap", codes(rule("shiftAudit", **q)))
            q["parallel"] = [
                dict(
                    person="P",
                    contract="D",
                    otherContract="C",
                    date=d,
                    start=1320,
                    stop=1321,
                    document="AUTH",
                    shift="T",
                    otherShift="N",
                )
            ]
            freeze(q)
            self.assertTrue(rule("shiftAudit", **q)["matched"])
            q["parallel"][0]["stop"] = 1322
            freeze(q)
            self.assertFalse(rule("shiftAudit", **q)["matched"])
            q["t13"].append(q["t13"][0])
            with self.assertRaisesRegex(ValueError, "duplicateMinutes"):
                rule("shiftAudit", **q)


def attach_staff_time(gate, y, time):
    from hashlib import sha256

    folder = gate.r / "inputs/P46.files"
    folder.mkdir()
    raw = b"synthetic hire"
    (folder / "original-0").write_bytes(raw)
    who = gate.policy["roster"][0]
    first = y * 10000 + 201
    end = y * 10000 + (229 if y == 2024 else 228)
    policy = dict(
        decision="HR",
        signers=["QA"],
        eventControl=True,
        decisionDate=first,
        authorizedBy="staff",
        numberHoldDays=90,
        requiredFields=["birth", "iin", "sex", "identity", "citizenship"],
        files=[
            dict(person="A", contract="CA", id="hire", sha256=sha256(raw).hexdigest())
        ],
        classifiers=[
            dict(field=k, value=v, start=first, end=end)
            for k, v in dict(
                sex="F",
                citizenship="KZ",
                position="X",
                grade="1",
                group="A",
                cost="K",
                department="D",
            ).items()
        ],
    )
    data = dict(
        organization="KZ",
        asOf=end,
        people=[
            dict(
                id="A",
                birth=19900911,
                sex="F",
                number="01",
                iin="900101300017",
                identity="DOC",
                identityIssued=20200101,
                identityIssuer="issuer",
                identityKind="id",
                identityUntil=end,
                addresses=[dict(kind="primary", address="addr", start=first, end=end)],
                citizenship="KZ",
            )
        ],
        orders=[order(on=first, **who)],
        positions=[post()],
        personnelPolicy=policy,
        fileChecks=[],
        handovers=[],
    )
    gate.policy["access"].append(
        dict(
            subject="staff",
            role="hr",
            start=first,
            end=first,
            departments=["D"],
            organization="KZ",
        )
    )
    report = cli(["app/personnel.py", "--case-files", str(folder)], data)
    gate.assertTrue(report["ready"], report)
    gate.stage("P46", data, report)
    time.update(
        actual=deepcopy(time["t13"]),
        rotation=deepcopy(time["approved"]),
        versions=closed(y)["versions"],
        terms=report["history"],
        parallel=[],
        combinations=[],
    )
    freeze(time)
    gate.stage("P51", time, rule("shiftAudit", **time))
    gate.policy["approvedInputs"] = {
        k: gate.m["inputs"][k] for k in ("P46", "P48", "P51")
    }


class Revisions(unittest.TestCase):
    def test_cancelled_sick_and_ambiguous_event(self):
        q = closed(2026)
        q["absences"] = [
            dict(
                person="P",
                contract="C",
                date=20260608,
                start=359,
                stop=480,
                document="S",
                status="cancelled",
                version="s1",
            )
        ]
        freeze(q)
        self.assertTrue(rule("shiftAudit", **q)["matched"])
        for status, code in [
            ("pending", "unapprovedAbsence"),
            ("approved", "absenceOverlap"),
        ]:
            q["absences"][0]["status"] = status
            freeze(q)
            self.assertIn(code, codes(rule("shiftAudit", **q)))
        q["absences"][0].update(status="approved", start=360, version="s0")
        freeze(q)
        self.assertIn("absenceVersion", codes(rule("shiftAudit", **q)))
        q["absences"] = []
        q["actual"][0].update(sourceEventId="T")
        q["actual"].append(dict(q["actual"][0], start=1200, stop=1320))
        freeze(q)
        self.assertIn("duplicateAttendance", codes(rule("shiftAudit", **q)))

    def test_precise_boundary_without_closing_the_month(self):
        for y in YEARS:
            q = closed(y)
            for k in ["t13", "approved", "rotation", "actual"]:
                q[k][0].update(date=y * 10000 + 630, breaks=[[1425, 1455]])
            q["periodEnds"] = q["approvedPeriodEnds"] = [y * 10000 + 731]
            q["terms"].append(
                dict(
                    q["terms"][0],
                    date=y * 10000 + 701,
                    through=y * 10000 + 731,
                    id="NEXT",
                )
            )
            freeze(q)
            r = rule("shiftAudit", **q)
            self.assertTrue(r["matched"])
            self.assertEqual(
                [(p["minutes"], p["periodEnd"]) for p in r["pieces"]],
                [(105, y * 10000 + 731), (345, y * 10000 + 731)],
            )
            self.assertEqual(r["affectedMonths"], [y * 100 + 6, y * 100 + 7])

    def test_post_close_requires_approved_correction_and_replaced_dependencies(self):
        from test_p75_p76 import priced, calculate

        q = priced(2026)
        calculate(q)
        previous = q.pop("calculation")
        q["version"] = q["approvedVersion"] = "V2"
        for k in ["approved", "rotation", "t13", "actual"]:
            q[k][0]["stop"] += 1
        q["correction"] = dict(
            previous=previous,
            document="R",
            author="time",
            approvedBy="time",
            date=20260701,
            version="V2",
        )
        freeze(q)
        self.assertIn("unapprovedCorrection", codes(rule("shiftAudit", **q)))
        q["correction"]["approvedBy"] = "QA"
        freeze(q)
        self.assertFalse(rule("shiftAudit", **q)["matched"])
        q.pop("confirmation")
        calculate(q, ["PAY2", "OT2"])
        q["archive"] = dict(active=previous, used=previous["ids"])
        r = rule("shiftAudit", **q)
        self.assertTrue(r["matched"])
        self.assertEqual(r["revoked"], ["PAY", "OT"])
        self.assertEqual(r["pieces"][-1]["minutes"], 361)
        self.assertEqual(rule("shiftAudit", **q), r)

    def test_number_on_hire_survives_a_transfer(self):
        h = hiring(2026, True)
        h["people"][0]["number"] = "new"
        h["orders"][0]["number"] = "007"
        h["orders"].insert(1, order("TR", "transfer", 20260110, position="Y"))
        self.assertIn("archivedPersonnelNumber", codes(hr(h)))

    def test_old_number_is_not_erased_by_renumbering(self):
        h = hiring(2023, True)
        h["orders"][0]["number"] = "007"
        h["orders"].insert(
            1, order("TR", "transfer", 20230110, position="Y", number="008")
        )
        h["personnelPolicy"] = dict(decision="HR", numberHoldDays=14)
        self.assertIn("archivedPersonnelNumber", codes(hr(h)))
        h["personnelPolicy"]["numberHoldDays"] = 13
        self.assertTrue(hr(h)["ready"])

    def test_correction_cannot_replace_unrelated_employees(self):
        q = closed(2026)
        old = deepcopy(q["calculation"])
        for k in ["t13", "actual", "rotation", "approved"]:
            old["inputs"][k][0]["person"] = "OTHER"
        old["inputs"]["version"] = "V0"
        old["ids"] = ["OTHER1", "OTHER2"]
        q["correction"] = dict(
            previous=old,
            version="V",
            author="A",
            approvedBy="B",
            document="X",
            date=20260610,
        )
        freeze(q)
        self.assertIn("unapprovedCorrection", codes(rule("shiftAudit", **q)))

    def test_archive_expiry_is_measured_on_last_worked_day(self):
        h = hiring(2024)
        h["personnelPolicy"] = dict(requiredFields=["identity"])
        h["people"][0].update(
            identity="ID",
            identityIssued=20200101,
            identityIssuer="issuer",
            identityKind="id",
            identityUntil=20240310,
        )
        self.assertTrue(hr(h)["ready"])
        h["people"][0]["identityUntil"] = 20240309
        self.assertIn("expiredIdentity", codes(hr(h)))

    def test_duplicate_document_in_active_file_manifest_is_blocked(self):
        h = dossier(2025)
        h["asOf"] = 20250110
        h["fileChecks"] = []
        h["personnelPolicy"]["files"] = h["personnelPolicy"]["files"][:2]
        self.assertTrue(hr(h)["ready"])
        h["personnelPolicy"]["files"].append(h["personnelPolicy"]["files"][0])
        self.assertIn("caseFileMismatch", codes(hr(h)))
