"""Public payroll JSON and offline HR / archive reports. Synthetic inputs only."""

import hashlib
import json
import tempfile
import unittest
from copy import deepcopy
from pathlib import Path

from test_p45_p57 import cli, rule, order, post
from test_p60_p61 import YEARS, codes, dossier, closed, freeze, hr


class Dossiers(unittest.TestCase):
    def test_rehire_requires_bytes_of_all_files_including_prior_jobs(self):
        for y in YEARS:
            with tempfile.TemporaryDirectory() as tmp:
                h = dossier(y)
                folder = Path(tmp)
                groups = [("original", h["personnelPolicy"]["files"])]
                groups.extend(
                    (f"check-{i}", c["files"]) for i, c in enumerate(h["fileChecks"])
                )
                for group, files in groups:
                    for i, f in enumerate(files):
                        body = (f["contract"] + f["id"]).encode()
                        (folder / f"{group}-{i}").write_bytes(body)
                        f["sha256"] = hashlib.sha256(body).hexdigest()

                def report():
                    return cli(["app/personnel.py", "--case-files", tmp], h)

                self.assertTrue(report()["caseFilesVerified"])
                restored = folder / "check-1-1"
                old = restored.read_bytes()
                restored.unlink()
                self.assertFalse(report()["ready"])
                restored.write_bytes(b"wrong")
                self.assertFalse(report()["caseFilesVerified"])
                restored.write_bytes(old)
                (folder / "extra").write_bytes(old)
                self.assertFalse(report()["ready"])
                (folder / "extra").unlink()
                h["personnelPolicy"]["files"].append(dict(f, person="FOREIGN"))
                (folder / "original-3").write_bytes(body)
                self.assertIn("orphanCaseFile", codes(report()))


class Authority(unittest.TestCase):
    def test_external_role_is_checked_at_decision_and_never_leaks_other_pay(self):
        for y in YEARS:
            day = y * 10000 + 201
            h = dict(
                organization="KZ",
                asOf=day,
                people=[dict(id="P"), dict(id="OTHER")],
                positions=[post(), post("Y", "B")],
                orders=[
                    order(on=day),
                    order("E", on=day, person="OTHER", position="Y", salary=45678901),
                ],
            )
            with tempfile.TemporaryDirectory() as tmp:
                key = Path(tmp) / "key"
                key.write_bytes(b"a" * 32)
                access = Path(tmp) / "acl"
                grant = dict(
                    role="hr",
                    organization="KZ",
                    departments=["D"],
                    decisionDate=day + 1,
                    start=day + 1,
                    end=day + 1,
                    digest=hashlib.sha256(key.read_bytes()).hexdigest(),
                )

                def view(**change):
                    access.write_text(json.dumps({"op": dict(grant, **change)}))
                    return cli(
                        [
                            "app/personnel.py",
                            "--access",
                            str(access),
                            "--credential",
                            str(key),
                        ],
                        h,
                    )

                out = view()
                self.assertEqual(out["assignments"][0]["person"], "P")
                self.assertNotIn("salary", str(out))
                out = view(role="payroll")
                self.assertEqual(out["assignments"][0]["salary"], 30000000)
                self.assertNotIn("OTHER", str(out))
                self.assertNotIn("45678901", str(out))
                for edit in [
                    dict(revokedOn=day + 1),
                    dict(end=day),
                    dict(role="admin"),
                    dict(organization="OTHER"),
                    dict(start=day + 2),
                ]:
                    self.assertIn("error", view(**edit))


class Effective(unittest.TestCase):
    def test_number_hold_counts_year_transition_and_leap_day(self):
        for start, stop, rehire in [
            (20231201, 20231231, 20240102),
            (20240201, 20240228, 20240301),
        ]:
            h = dict(
                organization="KZ",
                asOf=rehire,
                people=[dict(id=k, number="same") for k in ("P", "Q")],
                positions=[post()],
                orders=[
                    order(on=start),
                    order("EX", "exit", stop),
                    order("R", on=rehire, person="Q"),
                ],
                personnelPolicy=dict(decision="hold", numberHoldDays=2),
            )
            self.assertIn("archivedPersonnelNumber", codes(hr(h)))
            h["personnelPolicy"]["numberHoldDays"] = 1
            self.assertTrue(hr(h)["ready"])

    def test_document_and_vacancy_on_order_date_even_after_exit(self):
        for y in YEARS:
            day = y * 10000 + 201
            profile = dict(
                id="P",
                identity="AB-123",
                identityKind="passport",
                identityIssuer="issuer",
                identityIssued=day,
                identityUntil=day + 3,
                addresses=[
                    dict(kind="primary", start=day, end=day + 3, address="addr")
                ],
            )
            h = dict(
                organization="KZ",
                asOf=day + 10,
                people=[profile],
                positions=[post()],
                personnelPolicy=dict(eventControl=True, requiredFields=["identity"]),
                orders=[order(on=day), order("EX", "exit", day + 3)],
            )
            self.assertTrue(hr(h)["ready"])
            for change, code in [
                (dict(identityIssued=day + 1), "identityEvidence"),
                (dict(identityIssuer=" "), "identityEvidence"),
                (dict(identity="?"), "identityEvidence"),
                (
                    dict(addresses=[dict(profile["addresses"][0], kind="mail")]),
                    "primaryAddress",
                ),
            ]:
                self.assertIn(
                    code, codes(hr(dict(h, people=[dict(profile, **change)])))
                )
            self.assertIn(
                "positionCapacity",
                codes(hr(dict(h, positions=[dict(post(), capacity=9999)]))),
            )
            h["orders"][0]["salary"] += 1
            self.assertIn("unexplainedSalary", codes(hr(h)))
            h["orders"][0]["salaryBasis"] = "order-02"
            self.assertTrue(hr(h)["ready"])


class Shifts(unittest.TestCase):
    def test_same_minutes_different_code_are_not_a_second_attendance(self):
        q = closed(2026)
        row = dict(
            person="P",
            contract="C",
            shift="N",
            date=20260607,
            start=1330,
            stop=1360,
            minutes=30,
            document="C1",
            code="extra",
        )
        q["combinations"] = [row, dict(row, code="extra2", document="C2")]
        freeze(q)
        result = rule("shiftAudit", **q)
        self.assertEqual(result["combinationMinutes"], 30)
        self.assertIn("duplicateCombination", codes(result))

    def test_fictional_dependencies_cannot_be_revoked(self):
        for y in YEARS:
            q = closed(y)
            old = q.pop("calculation")
            old["ids"] = ["unknown", "unknown2"]
            q["version"] = q["approvedVersion"] = "V2"
            q["correction"] = dict(
                previous=old,
                document="R",
                author="time",
                approvedBy="QA",
                date=y * 10000 + 701,
                version="V2",
            )
            freeze(q)
            out = rule("shiftAudit", **q)
            self.assertFalse(out["matched"])
            self.assertEqual(out["revoked"], [])


def window(first, end, norm, **more):
    return dict(
        person="P",
        contract="C",
        first=first,
        periodEnd=end,
        norm=norm,
        hour=6000,
        nightBP=15000,
        specialBP=15000,
        overtimeBP=15000,
        **more,
    )


def priced(y):
    q = closed(y)
    q["organization"] = "KZ"
    base = y * 10000 + 600
    q["windows"] = [window(base + 1, base + 7, 120), window(base + 8, base + 30, 360)]
    q["approvedNorms"] = deepcopy(q["windows"])
    q.pop("calculation")
    return q


def calculate(q, ids=("PAY", "OT")):
    q.pop("calculation", None)
    q.setdefault("confirmation", confirmed(q))
    lines = rule("shiftCharges", **q)
    q["calculation"] = dict(ids=list(ids), inputs=deepcopy(q), lines=lines)


class Charges(unittest.TestCase):
    def test_night_special_and_period_overtime_are_independent(self):
        for y in YEARS:
            q = priced(y)
            a, b = q["windows"]
            a.update(nightBP=20000, norm=100)
            b.update(offDays=[y * 10000 + 608], norm=330)
            q["approvedNorms"] = deepcopy(q["windows"])
            calculate(q)
            out = rule("shiftAudit", **q)
            self.assertTrue(out["matched"], out)
            left, right = out["charges"]
            self.assertEqual(
                (left["minutes"], left["night"], left["overtime"], left["amount"]),
                (120, 120, 20, 25000),
            )
            self.assertEqual(
                (
                    right["minutes"],
                    right["overlap"],
                    right["overtime"],
                    right["amount"],
                ),
                (360, 360, 0 if y >= 2026 else 30, 108000 if y >= 2026 else 109500),
            )
            q["calculation"]["lines"][0]["overtime"] -= 1
            self.assertIn("accrualMismatch", codes(rule("shiftAudit", **q)))


def correct(q, n):
    q = deepcopy(q)
    previous = q.pop("calculation")
    q["version"] = q["approvedVersion"] = f"V{n}"
    for k in ("actual", "rotation", "approved", "t13"):
        q[k][0]["stop"] += 1
    q["correction"] = dict(
        previous=previous,
        document=f"R{n}",
        author="time",
        approvedBy="QA",
        date=q["periodEnds"][-1] + 71,
        version=q["version"],
    )
    q["confirmation"] = confirmed(q)
    calculate(q, [f"PAY{n}", f"OT{n}"])
    return q


class Archive(unittest.TestCase):
    def test_atomic_replay_and_rejection_of_old_or_reused_ids(self):
        for y in YEARS:
            q = priced(y)
            calculate(q)
            q2 = correct(q, 2)
            with tempfile.TemporaryDirectory() as tmp:
                path = Path(tmp) / "archive.db"

                def submit(data):
                    return cli(["app/shift_archive.py", "--archive", str(path)], data)

                damaged = deepcopy(q)
                damaged["calculation"]["lines"][0]["amount"] += 1
                rejected = submit(damaged)
                self.assertFalse(rejected["matched"])
                self.assertEqual(rejected["revoked"], [])
                self.assertFalse(submit(q2)["matched"])
                self.assertTrue(submit(q)["matched"])
                unknown = deepcopy(q2)
                unknown["correction"]["previous"]["ids"] = ["X", "Y"]
                calculate(unknown, ["PAY2", "OT2"])
                self.assertFalse(submit(unknown)["matched"])
                out = submit(q2)
                self.assertTrue(out["matched"], out)
                self.assertEqual(out["revoked"], ["PAY", "OT"])
                self.assertEqual(out["charges"][-1]["overtime"], 1)
                self.assertEqual(submit(q2)["revoked"], [])
                self.assertFalse(submit(correct(q, 4))["matched"])
                q3 = correct(q2, 3)
                q3["calculation"]["ids"][0] = "PAY"
                self.assertFalse(submit(q3)["matched"])
                self.assertEqual(submit(correct(q2, 3))["revoked"], ["PAY2", "OT2"])


def confirmed(q):
    day = q.get("correction", {}).get("date", q["periodEnds"][-1])
    return dict(
        channel="manual",
        approvedOn=day,
        deadline=day,
        owner="time",
        approvedBy="QA",
        openRequests=[],
        attempts=[
            dict(
                receipt="ack-" + q["version"],
                version=q["version"],
                status="complete",
                errors=[],
                actual=deepcopy(q["actual"]),
                absences=deepcopy(q["absences"]),
            )
        ],
    )


class Receipts(unittest.TestCase):
    def test_fixes_need_a_distinct_final_receipt(self):
        q = priced(2026)
        q["confirmation"] = confirmed(q)
        x = q["confirmation"]
        a = x["attempts"][0]
        a["errors"] = ["PDC7"]
        calculate(q)
        self.assertIn("evaluationError", codes(rule("shiftAudit", **q)))
        a.update(status="pending")
        calculate(q)
        self.assertIn("transferPending", codes(rule("shiftAudit", **q)))
        b = dict(a, status="complete", errors=[])
        x["attempts"].append(b)
        calculate(q)
        self.assertIn("duplicateReceipt", codes(rule("shiftAudit", **q)))
        b.update(receipt="retry")
        calculate(q)
        self.assertTrue(rule("shiftAudit", **q)["matched"])
        b["absences"] = [dict(id="missing")]
        calculate(q)
        self.assertIn("sourceMismatch", codes(rule("shiftAudit", **q)))
        b["absences"] = []
        x["approvedOn"] = 20260701
        calculate(q)
        self.assertIn("timeApproval", codes(rule("shiftAudit", **q)))


class Transitions(unittest.TestCase):
    def test_rollback_and_new_year_have_distinct_closes(self):
        for d, next_day, extra in [(20231231, 20240101, 0), (20240229, 20240301, 60)]:
            q = priced(d // 10000)
            for k in ["approved", "rotation", "actual", "t13"]:
                q[k][0].update(date=d)
                if extra:
                    q[k][0]["rollbackMinutes"] = extra
            q["terms"][0].update(date=d, through=next_day)
            q["periodEnds"] = q["approvedPeriodEnds"] = [d, next_day]
            q["windows"] = [window(d, d, 120 + extra), window(next_day, next_day, 360)]
            q["approvedNorms"] = deepcopy(q["windows"])
            calculate(q)
            r = rule("shiftAudit", **q)
            self.assertTrue(r["matched"], r)
            left, right = r["charges"]
            self.assertEqual(
                (left["minutes"], left["overtime"], left["rollbackPremium"]),
                (120 + extra, extra, extra * 50),
            )
            self.assertEqual(right["overlap"], 0 if extra else 360)
            self.assertEqual(r["affectedMonths"], [d // 100, next_day // 100])

    def test_approval_for_ambiguous_close_and_both_overnight_editions(self):
        q = priced(2026)
        q["periodEnds"] = q["approvedPeriodEnds"] = [20260630]
        q["windows"] = [window(20260601, 20260630, 420, offDays=[20260607])]
        for k in ("approved", "rotation", "actual", "t13"):
            q[k][0].update(breaks=[[1425, 1455]])
        with self.assertRaises(ValueError):
            calculate(q)
        q["windows"][0].update(method="byDate", decision="act")
        calculate(q)
        line = rule("shiftAudit", **q)["charges"][0]
        self.assertEqual(
            [(p["minutes"], p["edition"]) for p in line["pieces"]],
            [(105, "preJune"), (345, "postJune")],
        )
        self.assertEqual(line["overtime"], 30)
        q["windows"][0].update(method="atClose")
        calculate(q)
        self.assertEqual(rule("shiftAudit", **q)["charges"][0]["overtime"], 0)

    def test_swapped_planned_department_not_hidden_by_identical_minutes(self):
        q = priced(2023)
        calculate(q)
        q["rotation"][0]["department"] = "another"
        q["calculation"]["inputs"]["rotation"][0]["department"] = "another"
        self.assertFalse(rule("shiftAudit", **q)["matched"])


class Connections(unittest.TestCase):
    def test_mobile_evidence_cannot_be_reused_or_from_wrong_location(self):
        q = priced(2026)
        c = q["confirmation"] = confirmed(q)
        c["channel"] = "device"
        mark = dict(
            id="N",
            date=20260607,
            start=1320,
            end=1800,
            channel="mobile",
            profile="P",
            qr="QR",
            distance=5,
        )
        c["clocks"] = [
            dict(
                person="P",
                contract="C",
                radius=5,
                tickets=dict(QR=dict(person="P", date=20260607, start=1319, end=1321)),
                plan=dict(N=dict(date=20260607, start=1320, end=1800)),
                marks=[mark],
            )
        ]
        calculate(q)
        self.assertTrue(rule("shiftAudit", **q)["matched"])
        mark["distance"] = 6
        calculate(q)
        self.assertFalse(rule("shiftAudit", **q)["matched"])
        mark["distance"] = 5
        c["clocks"] *= 2
        calculate(q)
        self.assertFalse(rule("shiftAudit", **q)["matched"])

    def test_absence_has_one_exact_receipt_and_approved_dates(self):
        row = dict(
            person="P",
            contract="C",
            request="R",
            order="O",
            department="D",
            dates=[20260608],
            kind="sick",
        )
        q = dict(export=[row], receipts=[dict(row, receipt="ack")])
        self.assertTrue(rule("absenceDelivery", **q)["matched"])
        for receipts in [
            [],
            q["receipts"] * 2,
            [dict(q["receipts"][0], dates=[20260609])],
        ]:
            self.assertFalse(
                rule("absenceDelivery", **dict(q, receipts=receipts))["matched"]
            )
