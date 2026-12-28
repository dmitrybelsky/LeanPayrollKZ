"""Public Lean and CLI contracts for accounting reconciliation and report delivery."""

import unittest
from copy import deepcopy
from test_p45_p57 import rule, cli, example


def reserve(year=2023):
    row = dict(
        id="L",
        organization="KZ",
        month=year * 100 + 2,
        person="P",
        contract="C",
        department="D",
        center="CC",
        project="East",
        program="A",
        source="Fund",
        document="V",
        kind="reserve",
        amount=160,
        debit="7210",
        credit="3430",
        date=year * 10000 + 228,
    )
    return dict(
        organization="KZ",
        month=row["month"],
        expected=[row],
        draft=[dict(row)],
        actual=[dict(row, receipt="FI")],
    )


class Ledger(unittest.TestCase):
    def test_b25_unrelated_account_cannot_confirm_reserve(self):
        for year in range(2023, 2028):
            q = reserve(year)
            q["rollforward"] = [
                dict(account="9999", normal="credit", opening=0, closing=0)
            ]
            r = rule("postingCheck", **q)
            self.assertFalse(r["ready"])
            self.assertEqual(r["issues"][0]["code"], "unexpectedAccount")
            self.assertFalse(r["pending"])

    def test_required_account_set_and_both_turnovers_even_if_net_unchanged(self):
        for y in range(2023, 2028):
            q = trial(y)
            self.assertTrue(rule("postingCheck", **q)["ready"])
            for change, reason in [
                (lambda t: t["balances"].pop(), "missingAccount"),
                (lambda t: t["balances"][0].update(debit=161, credit=1), "turnover"),
                (lambda t: t["balances"][1].update(opening=10, closing=170), "opening"),
                (
                    lambda t: t["balances"].append(
                        dict(t["balances"][-1], account="9999")
                    ),
                    "unexpectedAccount",
                ),
                (lambda t: t["plan"].pop(0), "unplannedAccount"),
            ]:
                case = deepcopy(q)
                change(case["trial"])
                result = rule("postingCheck", **case)
                self.assertFalse(result["ready"], reason)
                self.assertIn(reason, [i["code"] for i in result["issues"]])
                self.assertFalse(result["pending"])


def trial(y=2023):
    q = reserve(y)
    q["actual"][0]["line"] = "01"
    plan = [
        dict(account="7210", normal="debit", opening=0),
        dict(account="3430", normal="credit", opening=100),
        dict(account="3350", normal="credit", opening=0),
    ]
    q["trial"] = dict(
        organization="KZ",
        month=q["month"],
        plan=plan,
        balances=[
            dict(plan[0], debit=160, credit=0, closing=160),
            dict(plan[1], debit=0, credit=160, closing=260),
            dict(plan[2], debit=0, credit=0, closing=0),
        ],
        movements=deepcopy(q["actual"]),
    )
    return q


class Movements(unittest.TestCase):
    def test_funding_and_document_lines_must_survive_even_when_accounts_match(self):
        for key in [
            "source",
            "program",
            "center",
            "project",
            "department",
            "contract",
            "person",
            "date",
            "document",
            "receipt",
            "line",
        ]:
            q = trial()
            q["trial"]["movements"][0][key] = "other"
            r = rule("postingCheck", **q)
            self.assertFalse(r["ready"], key)
            self.assertEqual(r["issues"][0]["code"], "movementMismatch")
        q = trial()
        q["trial"]["movements"].append(dict(q["actual"][0], id="unmatched"))
        with self.assertRaisesRegex(ValueError, "duplicateDocumentLine"):
            rule("postingCheck", **q)
        q = trial()
        q["trial"]["movements"].clear()
        self.assertFalse(rule("postingCheck", **q)["ready"])
        q = trial()
        q["trial"]["required"] = [
            dict(kind="reserve", fields=["source", "program", "center"])
        ]
        for row in [
            q["expected"][0],
            q["actual"][0],
            q["draft"][0],
            q["trial"]["movements"][0],
        ]:
            del row["source"]
        self.assertEqual(
            rule("postingCheck", **q)["issues"][0]["code"], "missingDimension"
        )


class TrialCLI(unittest.TestCase):
    def test_independent_extract_and_gate_cannot_be_bypassed(self):
        from test_p58_p71 import SignedGate, put

        f = SignedGate()
        f.setUp()
        self.addCleanup(f.doCleanups)
        data = example("postings")
        entries = cli(["app/postings.py"], data)["entries"]
        actual = [dict(e, receipt="FI", line=str(i)) for i, e in enumerate(entries)]
        data.update(draft=entries, actual=actual)
        accounts = sorted({e[k] for e in entries for k in ("debit", "credit")})
        plan = [dict(account=k, normal="debit", opening=0) for k in accounts]
        balances = []
        for a in plan:
            d, c = [
                sum(e["amount"] for e in entries if e[k] == a["account"])
                for k in ("debit", "credit")
            ]
            balances.append(dict(a, debit=d, credit=c, closing=d - c))
        trial = dict(
            organization="ORG",
            month=202606,
            plan=plan,
            balances=balances,
            movements=actual,
        )
        p = f.r / "inputs" / "P52.trial"
        data["trialPin"] = put(p, trial)
        self.assertEqual(cli(["app/postings.py"], data), {"error": "missingTrial"})
        r = cli(["app/postings.py", "--trial", str(p)], data)
        self.assertTrue(r["trialVerified"])
        self.assertTrue(r["reconciled"])
        f.s.update(organization="ORG", month=202606)
        f.m.update(f.s)
        f.stage("P52", data, r)
        self.assertIn("P67", f.check(True)["blocked"])
        f.policy.update(
            approvedInputs=dict(P52=f.m["inputs"]["P52"]), trialPin=data["trialPin"]
        )
        out = f.check(True)
        self.assertIn("P52", out["reproduced"])
        self.assertNotIn("P67", out["blocked"])
        self.assertIn("P83", out["blocked"])
        from test_p83_p84 import journal

        path = f.r / "inputs" / "P52.journal"
        data["journalPin"] = put(path, journal(trial))
        args = ["app/postings.py", "--trial", str(p)]
        self.assertEqual(cli(args, data), {"error": "missingJournal"})
        args += ["--journal", str(path)]
        r = cli(args, data)
        self.assertTrue(r["journalVerified"], r)
        f.stage("P52", data, r)
        f.policy["approvedInputs"]["P52"] = f.m["inputs"]["P52"]
        self.assertIn("P83", f.check(True)["blocked"])
        f.policy["journalPin"] = data["journalPin"]
        self.assertNotIn("P83", f.check(True)["blocked"])
        put(path, {})
        self.assertEqual(f.check(True)["error"], "pinMismatch")
        data.pop("journalPin")
        put(p, {})
        self.assertEqual(
            cli(["app/postings.py", "--trial", str(p)], data), {"error": "pinMismatch"}
        )
        self.assertEqual(f.check(True)["error"], "pinMismatch")


class Recognition(unittest.TestCase):
    def test_december_contribution_two_january_recognitions_and_correction(self):
        key = dict(person="A", period=202412, month=202412, fund="opvr")
        item = dict(
            key,
            amount=1000000,
            events=[dict(id="p", date=20250131, amount=1000000, kind="pay")],
        )
        q = dict(
            month=202501,
            ledger=dict(mode="funds", asOf=20250131, items=[item]),
            penaltyAccount="3390",
            expense="7470",
            document="fees",
            prior=[],
            recognitions=[
                dict(key, document="J1", line="1", date=20250129, amount=1044),
                dict(key, document="J2", line="2", date=20250131, amount=1045),
            ],
        )
        r = rule("fundPostings", **q)
        self.assertEqual(
            [(e["document"], e["date"], e["amount"]) for e in r["entries"][1:]],
            [("J1", 20250129, 1044), ("J2", 20250131, 1045)],
        )
        for change in [
            dict(date=20241231),
            dict(amount=1043),
            dict(period=202411),
            dict(document="J2", line="2"),
        ]:
            case = deepcopy(q)
            case["recognitions"][0].update(change)
            with self.assertRaises(ValueError):
                rule("fundPostings", **case)
        q["prior"] = [dict(key, amount=2100)]
        q["recognitions"] = [
            dict(key, document="J3", line="1", date=20250131, amount=-11)
        ]
        e = rule("fundPostings", **q)["entries"][-1]
        self.assertEqual((e["debit"], e["credit"], e["amount"]), ("3390", "7470", 11))

    def test_document_line_is_stable_under_reorder_and_distinguishes_equal_parts(self):
        e = reserve()["expected"][0]
        a, b = dict(e, sourceLine="one"), dict(e, sourceLine="two")

        def run(rows):
            return rule("postingDraft", organization="KZ", month=202302, entries=rows)[
                "entries"
            ]

        self.assertEqual(run([a, b]), run([b, a])[::-1])
        with self.assertRaisesRegex(ValueError, "duplicateSourceLine"):
            run([a, dict(a, amount=1)])
        with self.assertRaisesRegex(ValueError, "duplicateSourceLine"):
            run([e, dict(e)])


def approval(y=2026):
    date = y * 10000 + 731
    p = dict(
        organization="KZ",
        month=y * 100 + 7,
        run="JUL-26",
        version=1,
        snapshot="S",
        release="v",
        revision=1,
        archive="a" * 64,
        approvedOn=date,
        items=[],
        catalog=[],
        mandates=[],
    )
    for kind, who, lang in [
        ("slip", "A", "ru"),
        ("income", "B", "kk"),
        ("sheet", "*", "ru"),
    ]:
        target = "cashier" if who == "*" else who
        line = dict(
            id=kind,
            template=kind,
            person=who,
            kind=kind,
            authority=kind,
            sent=date,
            edition=2,
            recipient=target,
            channel="mail",
            address=target + "@example.org",
            language=lang,
            attempt=1,
        )
        p["catalog"].append(
            dict(
                id=kind,
                kind=kind,
                language=lang,
                edition=2,
                start=date,
                end=date + 100,
                required=["gross", "net", "ipn", "opv", "vosms"],
            )
        )
        p["mandates"].append(
            dict(
                {
                    k: line[k]
                    for k in [
                        "id",
                        "person",
                        "recipient",
                        "channel",
                        "address",
                        "kind",
                        "language",
                    ]
                },
                start=date,
                end=date + 100,
            )
        )
        p["items"].append(line)
    return p


def book_input(y=2026):
    p = example("payslips")
    p.pop("memoDate")
    for profile in p["profiles"]:
        profile.pop("execution", None)
    p["month"] = y * 100 + 7
    for row in p["register"]["employees"]:
        row["ledger"]["months"][0]["month"] = p["month"]
    return p


class Forms(unittest.TestCase):
    def test_three_types_from_latest_book_require_real_values_and_permissions(self):
        for y in range(2023, 2028):
            b = cli(["app/payslips.py"], book_input(y))
            p = approval(y)

            def run():
                return rule("reportRelease", approval=p, book=b, archive="a" * 64)

            r = run()
            self.assertEqual(
                [i["kind"] for i in r["items"]], ["slip", "income", "sheet"]
            )
            self.assertIn("opvTransferred", r["items"][0]["fields"])
            for obj, k, v in [
                (p, "version", 2),
                (p, "archive", "b" * 64),
                (p["items"][1], "edition", 1),
                (p["items"][2], "address", "unknown"),
                (p["items"][2], "person", "A"),
                (p["catalog"][0], "required", ["unknown"]),
                (p["items"][0], "language", "kk"),
                (p["mandates"][1], "revokedOn", y * 10000 + 731),
                (b["slips"][0], "net", None),
                (b["slips"][1], "opvTransferred", None),
            ]:
                old = deepcopy(obj.get(k))
                obj[k] = v
                with self.subTest(k=k), self.assertRaises(ValueError):
                    run()
                if old is None:
                    del obj[k]
                else:
                    obj[k] = old


class ReportFiles(unittest.TestCase):
    def setUp(self):
        from test_p58_p71 import put
        from pathlib import Path
        from tempfile import TemporaryDirectory
        import json

        folder = TemporaryDirectory()
        self.addCleanup(folder.cleanup)
        root = self.root = Path(folder.name)
        p = self.policy = approval()
        p["archive"] = put(root / "archive.json", book_input())
        self.pin = put(root / "approval.json", p)
        self.prep = [
            "app/assurance.py",
            "prepare-reports",
            str(root),
            "--pin",
            self.pin,
        ]
        result = cli(self.prep, {})
        self.assertTrue(result.get("matched"), result)
        self.dispatch_pin = result["sha256"]
        self.dispatch = json.loads((root / "dispatch.json").read_bytes())

    def test_html_content_is_personal_scoped_and_versioned(self):
        from hashlib import sha256

        report = [(self.root / f"{i}.html").read_text() for i in range(3)]
        self.assertIn("Расчётный листок", report[0])
        self.assertIn("OPV-A", report[0])
        self.assertNotIn("OPV-B", report[0])
        self.assertIn('lang="kk"', report[1])
        self.assertIn("Demo A", report[1])
        self.assertNotIn("Demo B", report[1])
        self.assertIn("Demo A", report[2])
        self.assertIn("Demo B", report[2])
        self.assertNotIn("OPV-A", report[2])
        for i, entry in enumerate(self.dispatch["items"]):
            self.assertEqual(entry["digest"], sha256(report[i].encode()).hexdigest())
            self.assertIn('data-edition="2"', report[i])
        self.assertEqual(cli(self.prep, {}), {"error": "archiveExists"})

    def test_signed_gateway_answer_binds_received_file_authority_language_and_attempt(
        self,
    ):
        from test_p58_p71 import put, Ed25519PrivateKey

        p = self.root
        key = Ed25519PrivateKey.generate()
        fingerprint = put(p / "public", key.public_key().public_bytes_raw())
        scope = {
            k: self.policy[k]
            for k in ["organization", "snapshot", "release", "month", "revision"]
        }

        from test_p81_p82 import issue_for

        def verify(change=None, anchor=True, revoke=None, legacy=False, **policy):
            if not legacy:
                policy.setdefault("reportIssue", issue_for(self.dispatch))
            answers = [
                dict(e, receivedOn=20260801, status="received", receipt=str(i))
                for i, e in enumerate(self.dispatch["items"])
            ]
            if "reportIssue" in policy:
                for answer in answers:
                    answer["sentReceipt"] = "sent-" + answer["id"]
            if change:
                answers[0].update(change)
            resp = dict(
                scope,
                route="payslip",
                answers=answers,
                signedOn=20260802,
                signer="issuer",
                purpose="delivery",
            )
            payload = put(p / "response", resp)
            put(p / "signature", key.sign((p / "response").read_bytes()))
            grant = dict(
                scope=scope,
                key=fingerprint,
                payload=payload,
                manifest=self.dispatch_pin,
                role="gateway",
                purpose="delivery",
                signer="issuer",
                signedOn=20260802,
                revision=1,
                start=20260101,
                end=20261231,
            )
            pin = put(
                p / "trust",
                dict(
                    asOf=20260802,
                    environment="production",
                    grants=[grant] if anchor else [],
                    policy=dict(
                        **policy,
                        reportPin=self.pin,
                        reportRevocations=[]
                        if not revoke
                        else [dict(authority="slip", revokedOn=revoke)],
                    ),
                ),
            )
            return cli(
                [
                    "app/assurance.py",
                    "delivery",
                    str(p / "dispatch.json"),
                    "--pin",
                    self.dispatch_pin,
                    "--reports",
                    str(p),
                    "--report-pin",
                    self.pin,
                    "--response",
                    str(p / "response"),
                    "--public-key",
                    str(p / "public"),
                    "--signature",
                    str(p / "signature"),
                    "--as-of",
                    "20260802",
                    "--trust",
                    str(p / "trust"),
                    "--trust-pin",
                    pin,
                ],
                {},
            )

        self.assertTrue(verify()["issued"])
        self.assertFalse(verify(legacy=True)["issued"])
        issue = issue_for(self.dispatch)
        self.assertTrue(verify(reportIssue=issue)["issueVerified"])
        for group, k, v in [
            ("latest", "version", 2),
            ("latest", "archive", "f" * 64),
            ("catalog", "required", ["net"]),
            ("mandates", "address", "elsewhere"),
            ("dispatches", "sentReceipt", "0"),
            ("dispatches", "previous", "bogus"),
            ("dispatches", "sentReceipt", "sent-income"),
        ]:
            bad = deepcopy(issue)
            (bad[group] if group == "latest" else bad[group][0])[k] = v
            with self.subTest(group=group, k=k):
                self.assertFalse(verify(reportIssue=bad)["issued"])
        self.assertFalse(verify(dict(status="returned"), reportIssue=issue)["issued"])
        self.assertFalse(
            verify(dict(sentReceipt="unrelated"), reportIssue=issue)["issued"]
        )
        issue["dispatches"][0]["status"] = "returned"
        self.assertFalse(verify(reportIssue=issue)["issued"])
        self.assertFalse(verify(anchor=False)["issued"])
        self.assertFalse(verify(revoke=20260801)["issued"])
        self.assertTrue(verify(revoke=20260802)["issued"])
        for field, value in dict(
            language="kk",
            person="B",
            recipient="B",
            address="other",
            attempt=2,
            status="published",
            authority="other",
            sent=20260730,
            receivedOn=20260803,
            version=2,
            edition=3,
            archive="a" * 64,
            kind="income",
            digest="0" * 64,
        ).items():
            self.assertFalse(verify({field: value})["issued"], field)
        (p / "0.html").write_bytes(b"wrong")
        self.assertFalse(verify()["issued"])
        put(p / "archive.json", {})
        self.assertEqual(verify(), {"error": "pinMismatch"})

    def test_p53_rechecks_latest_pinned_layout_and_files_in_gate(self):
        from test_p58_p71 import SignedGate, put, Ed25519PrivateKey
        from shutil import copytree

        f = SignedGate()
        f.setUp()
        self.addCleanup(f.doCleanups)
        f.day = 20260803
        f.s.update(month=202607, snapshot="S", release="v")
        f.m.update(f.s)
        root = copytree(self.root, f.r / "reports")
        inputs = f.r / "inputs"
        answers = [
            dict(
                e,
                receivedOn=20260801,
                status="received",
                receipt=str(i),
                sentReceipt="sent-" + e["id"],
            )
            for i, e in enumerate(self.dispatch["items"])
        ]
        resp = dict(
            f.s,
            route="payslip",
            answers=answers,
            signedOn=20260802,
            signer="issuer",
            purpose="delivery",
        )
        key = Ed25519PrivateKey.generate()
        fingerprint = put(inputs / "P53.key", key.public_key().public_bytes_raw())
        payload = put(inputs / "P53.response", resp)
        put(inputs / "P53.sig", key.sign((inputs / "P53.response").read_bytes()))
        f.stage(
            "P53",
            dict(dispatch=self.dispatch, response=payload, reportPin=self.pin),
            dict(matched=True, issued=True, controlled=True, issues=[], retry=[]),
        )
        digest = f.m["inputs"]["P53"]
        f.others = [
            dict(
                scope=f.s,
                key=fingerprint,
                payload=payload,
                manifest=digest,
                role="gateway",
                purpose="delivery",
                signer="issuer",
                signedOn=20260802,
                revision=1,
                start=20260101,
                end=20261231,
            )
        ]
        f.policy.update(reportPin=self.pin, approvedInputs=dict(P53=digest))
        out = f.check(True)
        self.assertIn("P53", out["reproduced"], out["reasons"])
        self.assertNotIn("P68", out["blocked"])
        self.assertIn("P82", out["blocked"])
        from test_p81_p82 import issue_for

        f.policy["reportIssue"] = issue_for(self.dispatch)
        report = dict(
            matched=True,
            issued=True,
            controlled=True,
            issues=[],
            retry=[],
            issueVerified=True,
        )
        f.stage(
            "P53",
            dict(dispatch=self.dispatch, response=payload, reportPin=self.pin),
            report,
        )
        self.assertNotIn("P82", f.check(True)["blocked"])
        f.policy.pop("reportIssue")
        report.pop("issueVerified")
        f.stage(
            "P53",
            dict(dispatch=self.dispatch, response=payload, reportPin=self.pin),
            report,
        )
        f.policy["reportPin"] = "1" * 64
        self.assertIn("P68", f.check(True)["blocked"])
        f.policy["reportPin"] = self.pin
        (root / "1.html").write_bytes(b"bad")
        out = f.check(True)
        self.assertIn("P68", out["blocked"])
        self.assertIn("P53", out["blocked"])


class ReportDates(unittest.TestCase):
    def test_december_2027_report_can_be_delivered_in_january_without_extending_payroll(
        self,
    ):
        data = book_input(2027)
        data["month"] = 202712
        for emp in data["register"]["employees"]:
            emp["ledger"]["months"][0]["month"] = 202712
        b = cli(["app/payslips.py"], data)
        p = approval(2027)
        p.update(month=202712, approvedOn=20280102)
        for row in p["items"]:
            row["sent"] = 20280103
        for row in p["catalog"] + p["mandates"]:
            row["end"] = 20280104

        def release():
            return rule("reportRelease", approval=p, archive=p["archive"], book=b)

        src = release()
        ack = dict(
            src,
            signedOn=20280104,
            answers=[
                dict(r, digest="1" * 64, receipt=str(i), status="received")
                for i, r in enumerate(src["items"])
            ],
        )
        for r in src["items"]:
            r["digest"] = "1" * 64
        self.assertTrue(rule("deliveryCheck", dispatch=src, response=ack)["matched"])
        for key, val in [
            ("end", 20280102),
            ("revokedOn", 20280103),
            ("revokedOn", 20280231),
        ]:
            p["mandates"][0][key] = val
            with self.assertRaises(ValueError):
                release()
            p["mandates"][0].update(end=20280104, revokedOn=20280105)
        p["items"][0]["address"] = ""
        with self.assertRaises(ValueError):
            release()
