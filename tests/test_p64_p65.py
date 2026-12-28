"""TDD at the public JSON and CLI boundaries. Synthetic documents, money in tiyn."""

from copy import deepcopy
import unittest

from test_p45_p57 import rule


class Statements(unittest.TestCase):
    def test_d10_number_alone_cannot_prove_payment(self):
        for year in range(2023, 2028):
            day = year * 10000 + 220
            s = dict(
                id="S",
                month=day // 100,
                amount=100,
                project="Z",
                person="P",
                contract="C",
                sent=day,
            )
            e = dict(id="E", statement="S", amount=100, date=day, kind="credit")
            q = dict(
                statement=s,
                frozen=deepcopy(s),
                events=[e],
                date=day,
                policy="strict",
                net=100,
            )
            self.assertFalse(rule("statementCheck", **q)["matched"])
            e.update(person="P", contract="C")
            self.assertTrue(rule("statementCheck", **q)["matched"])
            s["line"] = q["frozen"]["line"] = "01"
            self.assertFalse(rule("statementCheck", **q)["matched"])


def batch(y=2025):
    start = y * 10000
    a = dict(
        person="P",
        contract="C",
        line="01",
        channel="bank",
        project="Z",
        account="KZ231230000000000001",
    )
    b = dict(person="Q", contract="D", line="02", channel="cash", till="T")
    scope = dict(organization="KZ", month=y * 100 + 2, revision=1)
    statement = dict(
        scope,
        id="S",
        sent=start + 220,
        lines=[
            dict(a, amount=100, due=start + 305),
            dict(b, amount=70, due=start + 305),
        ],
    )

    def action(part, uid, kind, day, amount, **extra):
        return dict(
            scope,
            **part,
            statement="S",
            id=uid,
            receipt="doc-" + uid,
            kind=kind,
            date=start + day,
            amount=amount,
            **extra,
        )

    events = [
        action(a, "A", "credit", 220, 60),
        action(b, "B", "cash", 221, 70, signed=True),
        action(a, "R", "return", 301, 20, reference="A"),
        action(a, "C", "credit", 302, 60, reference="R"),
    ]
    # Only 20 is a replacement. The other 40 settles the original shortfall.
    events[-1].pop("reference")
    return dict(
        statement=statement,
        frozen=deepcopy(statement),
        projects=[dict(id="Z", end=start + 220)],
        date=start + 304,
        events=events,
        bank=deepcopy([events[0], *events[2:]]),
        cash=[deepcopy(events[1])],
        balances=[
            dict(
                person="P",
                contract="C",
                net=100,
                paid=100,
                remaining=0,
                debt=0,
                deposited=0,
            ),
            dict(
                person="Q",
                contract="D",
                net=70,
                paid=70,
                remaining=0,
                debt=0,
                deposited=0,
            ),
        ],
    )


class PaymentLedger(unittest.TestCase):
    def test_two_recipients_reconcile_bank_cash_and_next_month_return(self):
        for y in range(2023, 2028):
            q = batch(y)
            r = rule("statementLedger", **q)
            self.assertTrue(r["matched"], r)
            self.assertEqual(
                [x["balance"] for x in r["lines"][0]["audit"]], [40, 60, 0]
            )
            self.assertEqual((r["bankNet"], r["cashNet"], r["returned"]), (100, 70, 20))
            q["events"][0].pop("person")
            with self.assertRaisesRegex(ValueError, "eventIdentity"):
                rule("statementLedger", **q)

    def test_disguised_duplicate_cross_contract_and_missing_cash(self):
        for edit, reason in [
            (
                lambda q: q["events"].insert(3, dict(q["events"][2], id="copy")),
                "duplicateExecution",
            ),
            (lambda q: q["events"][1].update(line="01"), "eventIdentity"),
            (lambda q: q["statement"].update(sent=20250221), "immutableStatement"),
            (
                lambda q: q["statement"]["lines"][0].update(project="Z2"),
                "immutableStatement",
            ),
            (lambda q: q["cash"].clear(), "paymentEvidence"),
            (lambda q: q["bank"][0].update(date=20250221), "paymentEvidence"),
            (lambda q: q["projects"][0].update(end=20250219), "inactiveProject"),
        ]:
            q = batch()
            edit(q)
            with (
                self.subTest(reason=reason),
                self.assertRaisesRegex(ValueError, reason),
            ):
                rule("statementLedger", **q)

    def test_credit_cannot_exceed_line_even_if_later_return_hides_it(self):
        q = batch()
        for a in (q["events"][0], q["bank"][0]):
            a["amount"] = 110
        for a in (q["events"][2], q["bank"][1]):
            a["amount"] = 70
        with self.assertRaisesRegex(ValueError, "excessCredit"):
            rule("statementLedger", **q)

    def test_archive_and_execution_are_loaded_independently(self):
        from pathlib import Path
        from tempfile import TemporaryDirectory
        from test_p45_p57 import cli
        from test_p58_p71 import put

        with TemporaryDirectory() as tmp:
            folder = Path(tmp)
            q = batch()
            frozen = {k: q.pop(k) for k in ("frozen", "projects")}
            control = {k: q.pop(k) for k in ("bank", "cash", "balances")}
            pin = put(folder / "archive", frozen)
            proof = put(folder / "execution", control)
            cmd = [
                "app/assurance.py",
                "statement",
                str(folder / "archive"),
                "--pin",
                pin,
                "--execution",
                str(folder / "execution"),
                "--execution-pin",
                proof,
            ]
            self.assertTrue(cli(cmd, q)["matched"])
            q["statement"]["revision"] = 2
            self.assertEqual(cli(cmd, q), {"error": "immutableStatement"})
            q["frozen"] = q["statement"]
            self.assertEqual(cli(cmd, q), {"error": "reservedField"})
            del q["frozen"]
            put(folder / "execution", {})
            self.assertEqual(cli(cmd, q), {"error": "pinMismatch"})

    def test_cash_deposit_and_release_do_not_settle_twice(self):
        q = batch()
        e = q["events"][1]
        e.update(kind="deposit")
        e.pop("signed")
        release = dict(
            e,
            id="D",
            receipt="release",
            kind="release",
            reference="B",
            signed=True,
            date=20250303,
        )
        q["events"].append(release)
        q["cash"] = [deepcopy(e), deepcopy(release)]
        self.assertTrue(rule("statementLedger", **q)["matched"])
        q["events"].pop()
        q["cash"].pop()
        q["balances"][1].update(paid=0, remaining=70, deposited=70)
        r = rule("statementLedger", **q)
        self.assertEqual((r["cashNet"], r["balances"][1]["remaining"]), (0, 70))
        self.assertEqual(r["automaticWithholding"], 0)


class RegisterComparison(unittest.TestCase):
    def test_two_missing_mandatory_values_are_not_a_match(self):
        for y in range(2023, 2028):
            line = dict(
                organization="A",
                person="P",
                contract="C",
                department="D",
                period=f"{y}-02",
            )
            q = dict(
                actual=[line],
                external=[line.copy()],
                labels=["gross"],
                fields=["gross"],
                core=["gross"],
                trip=[],
            )
            r = rule("zupMatch", **q)
            self.assertEqual((r["status"], r["compared"]), ("partial", 0))
            self.assertEqual(r["unchecked"], ["gross"])
            line["gross"] = q["external"][0]["gross"] = 0
            self.assertEqual(rule("zupMatch", **q)["status"], "matched")


class Receipts(unittest.TestCase):
    def test_b57_self_supplied_key_does_not_prove_acceptance(self):
        import test_p58_p71 as signed
        from test_p45_p57 import cli

        f = signed.Receipt()
        f.setUp()
        self.addCleanup(f.doCleanups)
        r = cli(f.args, {})
        self.assertFalse(r["receipt"]["accepted"])
        self.assertEqual(r["receipt"]["status"], "accepted")
        self.assertFalse(r["submissionVerified"])
        self.assertFalse(r["acceptanceVerified"])
        self.assertFalse(r["templateVerified"])
        self.assertFalse(r["endToEnd"])

    def test_independent_template_and_submission_revision(self):
        import json
        import test_p58_p71 as signed
        from test_p45_p57 import cli

        f = signed.Receipt()
        f.setUp()
        self.addCleanup(f.doCleanups)
        p = f.root
        doc = json.loads((p / "chain/declaration.json").read_text())
        template = {k: doc[k] for k in ("fnoYear", "revisionUid")}
        template["fnoContent"] = {
            k: [] for k in doc["fnoContent"] if k.startswith("application_")
        }
        template["fnoContent"]["type"] = "fno200"
        template["fnoContent"]["application_01"] = {}
        digest = signed.put(p / "template", template)
        anchor = dict(
            scope=f.receipt["scope"],
            revision=1,
            artifacts=f.receipt["artifacts"],
            template=dict(
                format="isna", edition=doc["revisionUid"], year=2026, sha256=digest
            ),
            start=20260101,
            end=20261231,
            confirmedOn=20260301,
            source="test-register",
        )

        def run():
            g = dict(
                scope=f.receipt["scope"],
                revision=f.receipt["revision"],
                manifest=f.receipt["manifest"],
                key=f.fingerprint,
                signer="issuer",
                role="filingService",
                purpose="filing",
                start=20260401,
                end=20260401,
                signedOn=20260401,
                payload=f.digest,
            )
            pin = signed.put(
                p / "trust",
                dict(
                    asOf=20260402,
                    environment="production",
                    grants=[g],
                    filings=[anchor],
                ),
            )
            return cli(
                f.args
                + [
                    "--trust",
                    str(p / "trust"),
                    "--trust-pin",
                    pin,
                    "--as-of",
                    "20260402",
                    "--template",
                    str(p / "template"),
                ],
                {},
            )

        r = run()
        self.assertIn("submissionVerified", r, r.get("error"))
        self.assertTrue(
            r["submissionVerified"]
            and r["acceptanceVerified"]
            and r["templateVerified"]
        )
        self.assertFalse(r["comparisonMatched"])
        self.assertFalse(r["reconciledAndAccepted"])
        for status in ("pending", "rejected"):
            f.receipt["status"] = status
            f.sign()
            r = run()
            self.assertIn("submissionVerified", r, r.get("error"))
            self.assertTrue(r["submissionVerified"])
            self.assertFalse(r["acceptanceVerified"])
        f.receipt.update(revision=2, status="accepted")
        f.sign()
        self.assertFalse(run()["filingVerified"])
        f.receipt.update(revision=1)
        f.sign()
        anchor["template"]["sha256"] = "0" * 64
        self.assertFalse(run()["templateVerified"])
        anchor["template"]["sha256"] = digest
        anchor["confirmedOn"] = 20260402
        self.assertFalse(run()["templateVerified"])


class Gate(unittest.TestCase):
    def test_p50_replays_pinned_cash_and_bank_and_checks_inventory(self):
        from test_p58_p71 import SignedGate, put

        f = SignedGate()
        f.setUp()
        self.addCleanup(f.doCleanups)
        q = batch(2026)
        q["date"] = 20260301
        q["events"][-1]["date"] = q["bank"][-1]["date"] = 20260301
        r = rule("statementLedger", **q)
        archive = put(
            f.r / "inputs" / "P50.archive",
            {k: q.pop(k) for k in ("frozen", "projects")},
        )
        execution = put(
            f.r / "inputs" / "P50.execution",
            {k: q.pop(k) for k in ("bank", "cash", "balances")},
        )
        f.stage("P50", dict(q, archive=archive, execution=execution), r)
        f.policy.update(
            approvedInputs=dict(P50=f.m["inputs"]["P50"]),
            inventory=dict(
                f.s,
                base="B",
                payroll=[
                    dict(person="P", contract="C", net=100),
                    dict(person="Q", contract="D", net=70),
                ],
            ),
        )
        out = f.check(True)
        self.assertIn("P50", out["reproduced"])
        self.assertNotIn("P64", out["blocked"])
        f.policy["inventory"]["payroll"][0]["net"] = 101
        self.assertIn("P64", f.check(True)["blocked"])
        put(f.r / "inputs" / "P50.execution", {})
        self.assertEqual(f.check(True)["error"], "pinMismatch")


class Bridge(unittest.TestCase):
    def test_payroll_to_statement_and_200_uses_same_people_not_just_totals(self):
        for y in range(2023, 2028):
            p = batch(y)
            period = f"{y}-02"
            payments = rule("statementLedger", **p)
            data = dict(
                organization="KZ",
                month=y * 100 + 2,
                balances=payments["balances"],
                payroll=[
                    dict(person="P", contract="C", department="D", gross=120, net=100),
                    dict(person="Q", contract="D", department="D", gross=80, net=70),
                ],
            )
            data["contracts"] = [
                dict(r, organization="KZ", period=period) for r in data["payroll"]
            ]
            data["accounts"] = [
                dict(
                    person="P",
                    period=period,
                    net=100,
                    paid=120,
                    returned=20,
                    due=0,
                    overpaid=0,
                ),
                dict(
                    person="Q",
                    period=period,
                    net=70,
                    paid=70,
                    returned=0,
                    due=0,
                    overpaid=0,
                ),
            ]
            self.assertTrue(rule("filingBridge", **data)["matched"])
            data["contracts"][0]["gross"] += 1
            data["contracts"][1]["gross"] -= 1
            self.assertFalse(rule("filingBridge", **data)["matched"])
            data["contracts"] = [
                dict(r, organization="KZ", period=period) for r in data["payroll"]
            ]
            data["accounts"][0]["paid"] -= 1
            data["accounts"][1]["paid"] += 1
            self.assertFalse(rule("filingBridge", **data)["matched"])
            data["accounts"].append(data["accounts"][1])
            with self.assertRaisesRegex(ValueError, "duplicateAccount"):
                rule("filingBridge", **data)

    def test_independent_declaration_replay_without_t13_source_is_not_complete(self):
        from test_p58_p71 import SignedGate
        from test_p45_p57 import ROOT, cli
        from shutil import copytree
        from hashlib import sha256
        import json

        f = SignedGate()
        f.setUp()
        self.addCleanup(f.doCleanups)
        path = (
            copytree(ROOT / "examples/chain200/2026", f.r / "chain200")
            / "manifest.json"
        )
        info = json.loads(path.read_bytes())["files"]["config"]["scope"]
        f.s.update({k: info[k] for k in ("organization", "snapshot", "release")})
        f.m.update(f.s)
        pin = sha256(path.read_bytes()).hexdigest()
        report = cli(["app/chain200.py", str(path), "--pin", pin], {})
        f.stage("P49", dict(manifest=pin), report)
        out = f.check(True)
        self.assertIn("P49", out["reproduced"])
        self.assertIn("P65", out["blocked"])
        self.assertIn("P81", out["blocked"])
        f.policy["filingDossier"] = {"scope": info}
        fake = dict(report, dossier=dict(verified=True))
        f.stage("P49", dict(manifest=pin), fake)
        out = f.check(True)
        self.assertIn("P81", out["blocked"])
        self.assertIn("P49", out["blocked"])
        (path.parent / "template").write_bytes(b"changed")
        f.stage("P49", dict(manifest=pin, template="a" * 64), report)
        self.assertEqual(f.check(True)["error"], "pinMismatch")


class Editions(unittest.TestCase):
    def test_wrong_revision_or_template_cannot_promote_an_amendment(self):
        for y in range(2023, 2028):
            scope = dict(
                organization="KZ",
                base="B",
                quarter=f"{y}-Q4",
                asOf=y * 10000 + 1231,
                release="3.1",
                snapshot="S",
            )
            day = (y + 1) * 10000 + 101
            uid = "00000000-0000-4000-8000-000000000001" if y >= 2026 else "33.142"
            template = dict(
                year=y,
                format="isna" if y >= 2026 else "sono",
                edition=uid,
                sha256="e" * 64,
            )
            artifacts = dict(declaration="a" * 64, additional1="b" * 64)
            manifest = "c" * 64
            msg = dict(
                scope=scope,
                revision=3,
                manifest=manifest,
                artifacts=artifacts,
                status="accepted",
                signer="issuer",
                purpose="filing",
                id="R",
                signedOn=day,
            )
            g = dict(
                scope=scope,
                revision=3,
                manifest=manifest,
                signer="issuer",
                role="filingService",
                purpose="filing",
                start=day,
                end=day,
                signedOn=day,
                key="d" * 64,
                payload="f" * 64,
            )
            entry = dict(
                scope=scope,
                revision=3,
                artifacts=artifacts,
                template=deepcopy(template),
                start=day,
                end=day,
                confirmedOn=day,
                source="approval",
            )
            trust = dict(
                key=g["key"],
                payload=g["payload"],
                asOf=day,
                registry=dict(
                    asOf=day, environment="production", grants=[g], filings=[entry]
                ),
            )
            data = dict(
                scope=scope,
                manifest=manifest,
                artifacts=artifacts,
                evidence="export",
                editions=dict.fromkeys(artifacts, uid),
                template=template,
                receipt=msg,
                authenticated=True,
                trust=trust,
            )

            def verified():
                return rule("filingReceipt", **data)["filingVerified"]

            self.assertTrue(verified())
            data["editions"]["additional1"] = "other"
            self.assertFalse(verified())
            data["editions"]["additional1"] = uid
            entry["revision"] = 4
            self.assertFalse(verified())
            entry["revision"] = 3
            template["year"] = entry["template"]["year"] = y - 1
            self.assertFalse(verified())

    def test_duplicate_200_05_even_when_control_total_unchanged(self):
        import json
        from test_chain200 import example, report

        for year in (2026, 2027):
            p = example(year)
            form = json.loads(p["declaration"])
            rows = form["fnoContent"]["application_05"]
            row = deepcopy(rows[0])
            for key, value in list(row.items()):
                if key not in ("A", "B", "C", "D", "G", "index") and type(value) in (
                    int,
                    float,
                ):
                    row[key] = 0
            row.update(A="2", index=2)
            rows.append(row)
            p["declaration"] = json.dumps(form).encode()
            self.assertEqual(report(p, rc=2)["error"], "ambiguousPerson")


class Boundaries(unittest.TestCase):
    def test_inactive_account_blocks_new_credit_but_allows_return(self):
        q = batch()
        for k in ("statement", "frozen"):
            q[k]["lines"][0]["end"] = 20250228
        with self.assertRaisesRegex(ValueError, "inactiveAccount"):
            rule("statementLedger", **q)
        q["events"].pop()
        q["bank"].pop()
        q["balances"][0].update(paid=40, remaining=60)
        r = rule("statementLedger", **q)
        self.assertEqual(r["bankNet"], 40)
        self.assertEqual([a["code"] for a in r["issues"]], ["unsettled"])

    def test_legacy_distinct_event_ids_cannot_repeat_one_receipt(self):
        q = batch()
        s = q["statement"]
        line = dict(
            s["lines"][0],
            id="S",
            month=s["month"],
            organization="KZ",
            revision=1,
            sent=s["sent"],
        )
        a, r = q["bank"][:2]
        with self.assertRaisesRegex(ValueError, "duplicateExecution"):
            rule(
                "statementCheck",
                date=q["date"],
                frozen=line,
                statement=line,
                events=[a, r, dict(r, id="refund2")],
                net=100,
                policy="strict",
            )

    def test_source_status_does_not_turn_partial_comparison_into_verified_filing(self):
        for matched, accepted, verified in [
            (True, True, True),
            (True, False, True),
            (True, True, False),
            (False, True, True),
        ]:
            result = rule(
                "filingOutcome",
                status="matched" if matched else "review",
                endToEnd=matched,
                receipt=dict(
                    accepted=accepted,
                    submitted=True,
                    trusted=True,
                    authenticated=True,
                    linked=True,
                    templateVerified=verified,
                    filingVerified=accepted,
                ),
            )
            self.assertEqual(
                result["reconciledAndAccepted"], matched and accepted and verified
            )
            self.assertEqual(result["comparisonMatched"], matched)
            self.assertEqual(result["endToEnd"], result["reconciledAndAccepted"])


class Freeze(unittest.TestCase):
    def test_archive_creation_validates_and_never_overwrites(self):
        from pathlib import Path
        from tempfile import TemporaryDirectory
        from test_p45_p57 import cli
        from hashlib import sha256
        import json

        with TemporaryDirectory() as tmp:
            archive = Path(tmp) / "original"
            cmd = ["app/assurance.py", "freeze-statement", str(archive)]
            q = batch()
            data = {k: q[k] for k in ("statement", "projects")}
            data["projects"][0]["end"] -= 1
            self.assertEqual(cli(cmd, data), {"error": "inactiveProject"})
            self.assertFalse(archive.exists())
            data["projects"][0]["end"] += 1
            pin = cli(cmd, data)["sha256"]
            self.assertEqual(sha256(archive.read_bytes()).hexdigest(), pin)
            data["statement"]["revision"] = 2
            self.assertEqual(cli(cmd, data), {"error": "archiveExists"})
            self.assertEqual(json.loads(archive.read_bytes())["frozen"], q["frozen"])


class YearBoundary(unittest.TestCase):
    def test_new_receipt_does_not_restore_an_exhausted_credit(self):
        for year in range(2023, 2027):
            q = batch(year)
            dec = year * 10000 + 1231
            jan = (year + 1) * 10000 + 100
            q["date"] = jan + 4
            q["projects"][0]["end"] = dec
            q["statement"].update(month=dec // 100, sent=dec)
            for row in q["statement"]["lines"]:
                row["due"] = jan + 5
            q["frozen"] = deepcopy(q["statement"])
            for event, date in zip(q["events"], [dec, dec, jan + 1, jan + 2]):
                event.update(date=date, month=dec // 100)
            q["bank"] = deepcopy([q["events"][0], *q["events"][2:]])
            q["cash"] = [deepcopy(q["events"][1])]
            first = rule("statementLedger", **q)
            self.assertTrue(first["matched"])
            self.assertEqual(first["lines"][0]["audit"][1]["date"], jan + 1)
            second = dict(
                q["events"][2],
                id="second",
                receipt="another-document",
                date=jan + 3,
                amount=41,
            )
            q["events"].append(second)
            q["bank"].append(deepcopy(second))
            with self.assertRaisesRegex(ValueError, "executionExhausted"):
                rule("statementLedger", **q)
            q["events"][-1]["amount"] = q["bank"][-1]["amount"] = 40
            q["balances"][0].update(remaining=40, paid=60)
            partial = rule("statementLedger", **q)
            self.assertFalse(partial["matched"])
            self.assertEqual(partial["balances"][0]["remaining"], 40)
            self.assertEqual([x["code"] for x in partial["issues"]], ["unsettled"])
