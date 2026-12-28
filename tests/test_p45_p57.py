"""P45–P57 public interfaces. All identities and control values are synthetic."""

import json
import subprocess
import sys
import unittest
from copy import deepcopy
from test_payroll import ROOT
from test_p43_p44 import rule
from test_personnel import order, post


def cli(cmd, data):
    p = subprocess.run(
        [sys.executable, *cmd],
        cwd=ROOT,
        input=json.dumps(data),
        text=True,
        capture_output=True,
    )
    return json.loads(p.stdout)


def example(name):
    return json.loads((ROOT / "examples" / (name + ".json")).read_text())


class Acceptance(unittest.TestCase):
    def test_p45_bound_parallel_run(self):
        def run(p):
            return cli(["app/rollout.py", "run"], p)

        data = example("rollout-pilot")
        self.assertTrue(run(data)["eligible"])
        for key in ("org", "law", "docs"):
            x = deepcopy(data)
            area = x["areas"][0]
            if key == "org":
                area["register"]["organization"] = "OTHER"
            elif key == "law":
                area["periods"][-1].update(law="x", targetLaw="x")
            else:
                x["evidence"] = dict.fromkeys(x["evidence"], "x")
            self.assertFalse(run(x)["eligible"], key)

    def test_p55_cost_coverage_and_employer(self):
        w = example("institutions")
        u = w["units"][0]
        u["control"][0]["employer"] += 1
        out = rule("workforce", **w)
        self.assertFalse(out["matched"])
        self.assertTrue(out["grossMatched"])
        self.assertFalse(out["costMatched"])
        u.update(actual=[], control=[])
        self.assertFalse(rule("workforce", **w)["coverageComplete"])
        u.update(costLedger=[], vacancy="vacancy-order")
        self.assertFalse(rule("workforce", **w)["costMatched"])
        u["vacancy"] = dict(
            {k: u[k] for k in ("org", "program", "source", "revision", "plan")},
            document="vacancy-order",
            month=w["month"],
        )
        self.assertTrue(rule("workforce", **w)["costMatched"])
        del u["costLedger"]
        self.assertFalse(rule("workforce", **w)["costMatched"])

    def test_p46_dated_hr(self):
        for year in range(2023, 2028):
            h = dict(
                organization="KZ",
                asOf=year * 10000 + 1231,
                people=[
                    dict(
                        id="P", number="007", iin="x", citizenship="???", identity=" "
                    ),
                    dict(id="Q", number="007"),
                ],
                positions=[post(), post("Y"), post("Z")],
                orders=[
                    order(),
                    order("H2", contract="C2", position="Y"),
                    dict(order("H3", contract="D", position="Z"), person="Q"),
                ],
            )

            def issues():
                return {v["rule"] for v in cli(["app/personnel.py"], h)["issues"]}

            self.assertEqual(issues(), {"ZU01", "ZU04", "ZU06", "ZU07", "ZU12"})
            h["people"][0].update(
                iin="900101300017",
                citizenship="KZ",
                identity="DOC",
                identityIssued=20200101,
                identityIssuer="issuer",
                identityKind="id",
                identityUntil=20271231,
            )
            h["people"][1]["number"] = "008"
            h["orders"][0].update(main=True, material=True)
            self.assertFalse(issues())
            h["orders"].append(order("EX", "exit", year * 10000 + 1231))
            self.assertIn("ZU23", issues())
            h["orders"][-1]["handover"] = "ACT"
            self.assertNotIn("ZU23", issues())

    def test_p47_snapshot_zu08(self):
        a = dict(person="A", contract="T", department="D")
        b = dict(a, person="B")
        j = dict(
            month=202301,
            organization="KZ",
            snapshot="S1",
            release="3.1",
            revision=1,
            roster=[a, b],
            documents=[
                dict(id="M", month=202301, posted=False, deleted=False),
                dict(id="N", month=202302, posted=False, deleted=False),
                dict(id="D", month=202301, posted=False, deleted=True),
            ],
        )

        def check():
            return rule(
                "snapshotCheck",
                source=j,
                target=dict(
                    month=202301,
                    organization="KZ",
                    snapshot="S1",
                    release="3.1",
                    revision=1,
                ),
                actual=[a],
                external=[a],
            )

        self.assertEqual(
            {v["code"] for v in check()["issues"]}, {"unposted", "missingBoth"}
        )
        j["documents"][0]["posted"] = True
        j["roster"] = [a]
        self.assertTrue(check()["matched"])
        j["revision"] = 2
        with self.assertRaisesRegex(ValueError, "scopeMismatch"):
            check()

    def test_p48_pinned_ledger(self):
        from hashlib import sha256
        from tempfile import TemporaryDirectory
        from pathlib import Path

        for y, opvr, so, sn, cost in [
            (2023, 0, 9450, 15630, 334080),
            (2024, 4500, 9450, 15630, 338580),
            (2025, 7500, 13500, 15540, 345540),
            (2026, 10500, 13500, 15840, 348840),
            (2027, 13500, 13500, 15840, 351840),
        ]:
            org = example("rollout-pilot")["areas"][0]["register"]
            ledger = org["employees"][0]["ledger"]
            m = y * 100 + 1
            ledger["months"] = [dict(ledger["months"][0], month=m)]
            scope = dict(
                month=m, organization="KZ", release="3.1", revision=1, snapshot="S1"
            )
            key = dict(person="A", contract="CA", department="D")
            row = dict(
                key,
                gross=30000000,
                opv=3000000,
                vosms=600000,
                ipn=2640000,
                net=23760000,
                opvr=opvr * 100,
                oppv=0,
                so=so * 100,
                sn=sn * 100,
                oosms=900000,
                gross_plus_employer=cost * 100,
                taxable=26400000,
                basic_deduction=0,
            )
            source = dict(
                scope, roster=[key], payroll=[row], rules=f"kz-{y}-v2",
                documents=[dict(id="M", month=scope["month"], posted=True, deleted=False)],
            )
            with TemporaryDirectory() as folder:
                f = Path(folder) / "source.json"
                f.write_text(json.dumps(source))
                args = [
                    "app/assurance.py",
                    "ledger",
                    str(f),
                    "--pin",
                    sha256(f.read_bytes()).hexdigest(),
                ]
                data = dict(scope=scope, register=org)
                out = cli(args, data)
                self.assertTrue(out["matched"], out)
                row["ipn"] += 1
                f.write_text(json.dumps(source))
                self.assertEqual(cli(args, data)["error"], "pinMismatch")
                args[-1] = sha256(f.read_bytes()).hexdigest()
                r = cli(args, data)
                self.assertFalse(r["matched"])
                self.assertEqual(r["issues"][0]["delta"], -1)

    def test_p49_receipt_bound_to_declared_package(self):
        from hashlib import sha256
        from tempfile import TemporaryDirectory
        from pathlib import Path

        f = ROOT / "examples/chain200/2024/manifest.json"
        info = json.loads(f.read_bytes())["files"]["declaration"]
        pin = sha256(f.read_bytes()).hexdigest()
        receipt = dict(
            scope=info["scope"],
            manifest=pin,
            id="R",
            status="accepted",
            artifacts={"declaration": info["sha256"]},
        )
        with TemporaryDirectory() as folder:
            p = Path(folder) / "r.json"

            def run():
                p.write_text(json.dumps(receipt))
                return cli(
                    [
                        "app/chain200.py",
                        str(f),
                        "--pin",
                        pin,
                        "--receipt",
                        str(p),
                        "--receipt-pin",
                        sha256(p.read_bytes()).hexdigest(),
                    ],
                    {},
                )

            out = run()
            self.assertTrue(out["receipt"]["linked"])
            self.assertFalse(out["filingVerified"])
            receipt["scope"]["snapshot"] = "WRONG"
            self.assertFalse(run()["receipt"]["linked"])
            receipt["scope"]["snapshot"] = "test-2024"
            receipt["artifacts"]["declaration"] = "0" * 64
            self.assertFalse(run()["receipt"]["linked"])

    def test_p50_frozen_statement_and_returns(self):
        a = dict(
            id="pay1",
            person="A",
            contract="T",
            project="BANK",
            month=202312,
            amount=100,
        )
        x = dict(
            date=20240102,
            net=100,
            projects=[dict(id="BANK", end=20231231)],
            statement=a,
            events=[],
            policy="strict",
        )

        def run():
            return rule("statementCheck", **x)

        self.assertEqual(run()["issues"][0]["rule"], "ZU25")
        x["date"] = 20231231
        self.assertTrue(run()["matched"])
        x["net"] = 99
        self.assertEqual(run()["issues"][0]["rule"], "ZU20")
        x.update(
            frozen=deepcopy(a),
            date=20240102,
            events=[
                dict(id="E", kind="credit", date=20240101, amount=100, statement="pay1")
            ],
        )
        self.assertEqual(run()["issues"][0]["rule"], "ZU21")
        x.update(policy="debt", basis="order-2")
        self.assertEqual(run()["debt"], 1)
        self.assertEqual(run()["automaticWithholding"], 0)
        x["events"].append(
            dict(
                id="R",
                kind="return",
                date=20240102,
                amount=1,
                reference="E",
                statement="pay1",
            )
        )
        self.assertEqual(run()["debt"], 0)
        a["amount"] = 99
        self.assertEqual(run()["issues"][0]["rule"], "ZU22")
        x["events"].append(dict(x["events"][-1]))
        with self.assertRaisesRegex(ValueError, "duplicateEvent"):
            run()

    def test_p51_midnight_and_sick(self):
        key = dict(person="A", contract="C", shift="N")
        approved = [
            dict(key, date=20260607, start=1320, stop=1890, breaks=[[1425, 1455]])
        ]
        t13 = [
            dict(key, date=20260607, start=1320, stop=1425),
            dict(key, date=20260608, start=15, stop=450),
        ]
        payload = dict(
            approved=approved,
            t13=t13,
            periodEnds=[20260607, 20260630],
            approvedPeriodEnds=[20260607, 20260630],
            version="V",
            approvedVersion="V",
            absences=[],
        )

        def run():
            return rule("shiftAudit", **payload)

        out = run()
        self.assertTrue(out["matched"], out)
        self.assertEqual(
            [(p["minutes"], p["night"], p["periodEnd"]) for p in out["pieces"]],
            [(105, 105, 20260607), (435, 345, 20260630)],
        )
        t13[1]["date"] = 20260609
        self.assertFalse(run()["matched"])
        t13[1]["date"] = 20260608
        payload["absences"] = [
            dict(person="A", contract="C", date=20260608, start=450, stop=900)
        ]
        self.assertTrue(run()["matched"])
        payload["absences"][0]["start"] = 449
        self.assertEqual(run()["issues"][0]["code"], "absenceOverlap")
        t13.append(dict(t13[1], shift="N2"))
        with self.assertRaisesRegex(ValueError, "duplicateMinutes"):
            run()

    def test_p52_pinned_postings_and_reserve_rollforward(self):
        r = dict(
            organization="O",
            month=202401,
            id="L",
            kind="reserve",
            amount=160,
            debit="7210",
            credit="3430",
            person="E",
            document="D",
            center="C",
        )
        q = dict(
            organization="O",
            month=202401,
            expected=[r],
            draft=[dict(r)],
            actual=[dict(r, receipt="ACK")],
            rollforward=[
                dict(account="3430", opening=100, closing=260, normal="credit")
            ],
        )

        def run():
            return rule("postingCheck", **q)

        self.assertTrue(run()["ready"])
        q["rollforward"][0]["closing"] -= 1
        self.assertFalse(run()["ready"])
        self.assertEqual(run()["issues"][0]["delta"], 1)
        q["rollforward"][0]["closing"] += 1
        q["actual"][0]["center"] = "OTHER"
        self.assertFalse(run()["ready"])
        self.assertEqual(run()["pending"], [])

    def test_p53_delivery_scope(self):
        scope = dict(
            organization="KZ", month=202401, revision=2, snapshot="S", release="3.1"
        )
        row = dict(
            id="1",
            recipient="E",
            channel="cabinet",
            digest="a" * 64,
            template="slip-ru",
        )
        src = dict(scope, route="payslip", items=[row], templates=["slip-ru"])
        ack = dict(
            scope, route="payslip", answers=[dict(row, status="received", receipt="R")]
        )

        def run():
            return rule("deliveryCheck", dispatch=src, response=ack)

        self.assertTrue(run()["matched"])
        ack["answers"][0]["recipient"] = "Q"
        self.assertFalse(run()["matched"])
        ack["answers"][0].update(recipient="E", status="published")
        self.assertFalse(run()["matched"])
        ack["revision"] = 1
        with self.assertRaisesRegex(ValueError, "deliveryScope"):
            run()

    def test_p54_signed_external_response(self):
        from tempfile import TemporaryDirectory
        from pathlib import Path
        from hashlib import sha256
        from cryptography.hazmat.primitives.asymmetric.ed25519 import Ed25519PrivateKey

        sk = Ed25519PrivateKey.generate()
        scope = dict(
            organization="KZ",
            month=202603,
            revision=2,
            snapshot="S",
            release="3.1",
            route="bus.accounting",
        )
        row = dict(
            id="1", recipient="O", channel="bus", digest="a" * 64, template="entries"
        )
        other = dict(row, id="2", digest="b" * 64)
        src = dict(scope, items=[row, other], templates=["entries"])
        ack = dict(
            scope,
            answers=[
                dict(row, status="accepted", receipt="A"),
                dict(other, status="retry", receipt="B"),
            ],
        )
        with TemporaryDirectory() as td:
            inbox, send, key, sig = [
                Path(td) / x for x in ("ack", "send", "key", "sig")
            ]
            send.write_text(json.dumps(src))
            inbox.write_text(json.dumps(ack))
            key.write_bytes(sk.public_key().public_bytes_raw())
            sig.write_bytes(sk.sign(inbox.read_bytes()))

            def run():
                return cli(
                    [
                        "app/assurance.py",
                        "delivery",
                        str(send),
                        "--pin",
                        sha256(send.read_bytes()).hexdigest(),
                        "--response",
                        str(inbox),
                        "--public-key",
                        str(key),
                        "--signature",
                        str(sig),
                    ],
                    {},
                )

            self.assertEqual(run()["retry"], ["2"])
            ack["answers"][1]["status"] = "accepted"
            inbox.write_text(json.dumps(ack))
            self.assertEqual(run()["error"], "invalidSignature")
            sig.write_bytes(sk.sign(inbox.read_bytes()))
            self.assertTrue(run()["matched"])
            other["attempt"] = 2
            send.write_text(json.dumps(src))
            self.assertFalse(run()["matched"])
            ack["answers"][1]["attempt"] = 2
            inbox.write_text(json.dumps(ack))
            sig.write_bytes(sk.sign(inbox.read_bytes()))
            self.assertTrue(run()["matched"])

    def test_p57_quality_excludes_open_and_reopens_p1(self):
        data = dict(
            month=202301,
            cases=[
                dict(
                    id=str(i),
                    actual=150,
                    history=[100] * 3,
                    reason="D",
                    outcome="confirmed"
                    if i == 0
                    else "explained"
                    if i == 1
                    else "open",
                )
                for i in range(22)
            ],
        )
        quality = rule("anomalyPilot", **data)["population"]
        self.assertEqual(
            quality, dict(closed=2, open=20, confirmed=1, confirmedBP=5000)
        )
        issue = dict(
            id="A",
            owner="analyst",
            priority="P1",
            revision=2,
            threshold=5000,
            lead=2,
            group="G",
            document="D",
        )
        q = dict(
            asOf=20240108,
            groups=[dict(id="G", close=20240109)],
            signals=[issue],
            decisions=[dict(issue, close=20240109, action="waive", author="reviewer", reason="act")],
        )
        self.assertTrue(rule("signalReview", **q)["matched"])
        issue["threshold"] = 5001
        r = rule("signalReview", **q)
        self.assertFalse(r["matched"])
        self.assertEqual(r["open"][0]["due"], 20240107)
        self.assertTrue(r["open"][0]["overdue"])
        q["groups"][0]["close"] = 20240111
        self.assertFalse(rule("signalReview", **q)["open"][0]["overdue"])

    def test_p56_signed_run_and_restore(self):
        from tempfile import TemporaryDirectory
        from pathlib import Path
        from hashlib import sha256
        from cryptography.hazmat.primitives.asymmetric.ed25519 import Ed25519PrivateKey

        sk = Ed25519PrivateKey.generate()
        with TemporaryDirectory() as td:
            root = Path(td)
            source, acts, key, sig, archive = [
                root / x
                for x in ("manifest", "approval", "public", "signature", "pilot.db")
            ]
            pin = cli(
                ["app/rollout.py", "run", "--archive", str(archive)],
                example("rollout-pilot"),
            )["pin"]
            scope = dict(
                organization="KZ",
                month=202602,
                snapshot="S1",
                release="3.1",
                revision=1,
            )
            manifest = dict(scope, archive=pin, profile="company", reports={})
            key.write_bytes(sk.public_key().public_bytes_raw())

            def check():
                source.write_text(json.dumps(manifest))
                ref = sha256(source.read_bytes()).hexdigest()
                acts.write_text(
                    json.dumps(dict(scope, manifest=ref, author="owner", reviewer="QA"))
                )
                sig.write_bytes(sk.sign(acts.read_bytes()))
                return cli(
                    [
                        "app/assurance.py",
                        "gate",
                        str(source),
                        "--pin",
                        ref,
                        "--response",
                        str(acts),
                        "--public-key",
                        str(key),
                        "--signature",
                        str(sig),
                    ],
                    {},
                )

            out = check()
            self.assertFalse(out["matched"])
            self.assertTrue(out["restored"])
            self.assertIn("P49", out["missing"])
            self.assertFalse(out["productionApproved"])
            for k in [46, 47, 48, 49, 50, 51, 52, 53, 54, 57]:
                f = root / f"P{k}.json"
                result = {
                    46: dict(ready=True, issues=[]),
                    47: dict(matched=True, issues=[], separateRoster=True),
                    49: dict(endToEnd=True, evidence="export", filingVerified=False),
                    52: dict(reconciled=True, issues=[]),
                }.get(k, dict(matched=True, issues=[], controlled=True))
                if k == 57:
                    result["issues"] = [dict(priority="P0")]
                f.write_text(json.dumps(dict(scope, stage=f"P{k}", result=result)))
                manifest["reports"][f"P{k}"] = sha256(f.read_bytes()).hexdigest()
            out = check()
            self.assertIn("P57", out["blocked"])
            self.assertIn("P49", out["blocked"])
            self.assertFalse(out["matched"])
            self.assertIn("P45", out["blocked"])
            pilot = example("rollout-pilot")
            pilot["scope"] = dict(scope, evidence="export")
            export = root / "export.db"
            manifest["archive"] = cli(
                ["app/rollout.py", "run", "--archive", str(export)], pilot
            )["pin"]
            export.replace(archive)
            self.assertIn("P45", check()["blocked"])
            store = root / "evidence"
            store.mkdir()
            refs = list(pilot["evidence"].values()) + [
                pilot["window"][k] for k in ("act", "exchange", "report")
            ]
            for area in pilot["areas"]:
                refs.extend([area["training"], area["decision"]])
                refs.extend(p["sourceDoc"] for p in area["periods"])
            manifest["proofs"] = {}
            for ref in set(refs):
                raw = ("synthetic proof " + ref).encode()
                digest = sha256(raw).hexdigest()
                manifest["proofs"][ref] = digest
                (store / digest).write_bytes(raw)
            self.assertNotIn("P45", check()["blocked"])
            (store / digest).write_bytes(b"changed")
            self.assertEqual(check()["error"], "evidenceMismatch")
            (store / digest).write_bytes(raw)
            (root / "P51.json").write_text("{}")
            self.assertEqual(check()["error"], "pinMismatch")

    def test_p46_secondary_checksum_and_shared_iin(self):
        h = dict(
            asOf=20250101,
            people=[dict(id="A", iin="900101304014"), dict(id="B", iin="900101304014")],
            active=[dict(person="A"), dict(person="B")],
            orders=[],
            archive=[],
        )

        def codes():
            return [r["code"] for r in rule("hrIntegrity", **h)]

        self.assertEqual(codes(), ["duplicateIin", "duplicateIin"])
        h["people"][1]["iin"] = "900101304015"
        self.assertEqual(codes(), ["invalidIin"])
        h["people"][1]["iin"] = "900101300017"
        self.assertEqual(codes(), [])

    def test_p45_upp_missing_kind_and_unproved_sap_cycle(self):
        x = example("rollout-pilot")
        cfg = x["policy"]
        cfg.update(
            projects=["UPP"],
            sources={"pay": "ZUP", "order": "UPP"},
            operations=[dict(kind="pay", id="1", origin="ZUP", channel="bus")],
        )
        self.assertIn("F058", rule("pilotPolicy", **cfg)["violations"])
        cfg.update(
            projects=["SAP"],
            interfaces=["JDE EnterpriseOne", "Workday", "DataLake"],
            cycles=["test", "X", "Y", "rehearsal", "production"],
        )
        x["evidence"].update(jdeTest="A", workdayTest="B", lakeTest="C")

        def run():
            return cli(["app/rollout.py", "run"], x)

        self.assertIn("F185", run()["violations"])
        cfg["cycleResults"] = [
            dict(cycle=c, result="passed", document="doc-" + c) for c in cfg["cycles"]
        ]
        self.assertTrue(run()["eligible"])
        cfg["cycleResults"][1]["document"] = "doc-Y"
        self.assertFalse(run()["eligible"])

    def test_p49_signed_synthetic_cannot_prove_filing(self):
        from tempfile import TemporaryDirectory
        from pathlib import Path
        from hashlib import sha256
        from cryptography.hazmat.primitives.asymmetric.ed25519 import Ed25519PrivateKey

        f = ROOT / "examples/chain200/2026/manifest.json"
        info = json.loads(f.read_bytes())["files"]["declaration"]
        pin = sha256(f.read_bytes()).hexdigest()
        with TemporaryDirectory() as td:
            r, key, sig = [Path(td) / x for x in ("r", "pub", "sig")]
            sk = Ed25519PrivateKey.generate()
            key.write_bytes(sk.public_key().public_bytes_raw())
            r.write_text(
                json.dumps(
                    dict(
                        scope=info["scope"],
                        manifest=pin,
                        id="receipt",
                        status="accepted",
                        artifacts={"declaration": info["sha256"]},
                    )
                )
            )
            sig.write_bytes(sk.sign(r.read_bytes()))

            def run():
                return cli(
                    [
                        "app/chain200.py",
                        str(f),
                        "--pin",
                        pin,
                        "--receipt",
                        str(r),
                        "--signature",
                        str(sig),
                        "--public-key",
                        str(key),
                    ],
                    {},
                )

            out = run()
            self.assertTrue(out["receipt"]["authenticated"])
            self.assertFalse(out["filingVerified"])
            sig.write_bytes(b"wrong")
            self.assertEqual(run()["error"], "invalidSignature")

    def test_p56_scoped_evidence(self):
        scope = dict(
            organization="KZ", month=202602, snapshot="S1", release="3.1", revision=1
        )
        manifest = dict(scope, profile="company", proofs={"r": "a" * 64})
        replay = dict(
            references=["r"],
            reproduced=True,
            eligible=True,
            lastMonth=202602,
            organizations=["KZ"],
            scope=dict(scope, evidence="export"),
        )
        approval = dict(scope, manifest="d" * 64, author="author", reviewer="QA")
        reports = {}
        for k in [46, 47, 48, 49, 50, 51, 52, 53, 54, 57]:
            result = {
                46: dict(ready=True, issues=[]),
                47: dict(matched=True, issues=[], separateRoster=True),
                49: dict(
                    endToEnd=True,
                    evidence="export",
                    filingVerified=True,
                    quarter="2026-Q1",
                    scope=dict(scope),
                    warnings=[],
                    receipt=dict(accepted=True, authenticated=True, linked=True),
                ),
                52: dict(reconciled=True, issues=[]),
            }.get(k, dict(matched=True, issues=[], controlled=True))
            reports[f"P{k}"] = dict(scope, stage=f"P{k}", result=result)

        def run():
            return rule(
                "acceptanceGate",
                manifest=manifest,
                approval=approval,
                reports=reports,
                pin=approval["manifest"],
                replay=replay,
            )

        # P58 requires the calculation, not just a collection of flags.
        self.assertFalse(run()["matched"])
        self.assertIn("P48", run()["blocked"])
        self.assertFalse(run()["productionApproved"])
        replay["scope"]["revision"] = 2
        self.assertIn("P45", run()["blocked"])
        replay["scope"]["revision"] = 1
        replay["scope"]["evidence"] = "synthetic"
        self.assertIn("P45", run()["blocked"])
        filing = reports["P49"]["result"]
        filing["quarter"] = "2026-Q2"
        self.assertIn("P49", run()["blocked"])
        filing.update(quarter="2026-Q1")
        filing["receipt"]["authenticated"] = False
        self.assertIn("P49", run()["blocked"])
        filing["receipt"]["authenticated"] = True
        filing["scope"]["snapshot"] = "OTHER"
        self.assertIn("P49", run()["blocked"])

    def test_p46_transfer_does_not_erase_responsibility(self):
        h = dict(
            organization="KZ",
            asOf=20231231,
            people=[dict(id="P")],
            positions=[post(), post("Y"), post("Z")],
            orders=[
                order(main=True, material=True),
                order("B", contract="C2", position="Z"),
                order("T", "transfer", 20230301, position="Y"),
            ],
        )

        def run():
            return cli(["app/personnel.py"], h)

        self.assertTrue(run()["ready"])
        h["orders"][1]["main"] = True
        self.assertIn("ZU01", [i["rule"] for i in run()["issues"]])
        h["orders"].append(order("EX", "exit", 20230531))
        self.assertIn("ZU23", [i["rule"] for i in run()["issues"]])
        h["orders"][-1]["handover"] = "DOC"
        h["orders"].append(
            order("H3", on=20230601, contract="C3", position="X", main=False)
        )
        self.assertTrue(run()["ready"])

    def test_p50_ambiguous_bank_project(self):
        a = dict(
            id="pay1",
            person="A",
            contract="T",
            project="BANK",
            month=202312,
            amount=100,
        )
        for state in (True, False):
            with self.assertRaisesRegex(ValueError, "ambiguousProject"):
                rule(
                    "statementCheck",
                    date=20240102,
                    net=100,
                    projects=[
                        dict(id="BANK", active=state),
                        dict(id="BANK", active=not state),
                    ],
                    statement=a,
                    events=[],
                    policy="strict",
                )

    def test_p47_independent_roster_and_mixed_scope(self):
        from tempfile import TemporaryDirectory
        from pathlib import Path
        from hashlib import sha256

        org = example("rollout-pilot")["areas"][0]["register"]
        scope = dict(
            organization="KZ", month=202601, snapshot="S", release="3.1", revision=1
        )
        a = dict(person="A", contract="CA", department="D")
        b = dict(a, person="B")
        control = dict(scope, roster=[a, b])
        src = dict(
            scope,
            documents=[],
            rules="kz-2026-v2",
            payroll=[
                dict(
                    a,
                    gross=30000000,
                    opv=3000000,
                    vosms=600000,
                    basic_deduction=0,
                    taxable=26400000,
                    ipn=2640000,
                    net=23760000,
                    opvr=1050000,
                    oppv=0,
                    oosms=900000,
                    so=1350000,
                    sn=1584000,
                    gross_plus_employer=34884000,
                )
            ],
        )
        with TemporaryDirectory() as td:
            external, hr = Path(td) / "ledger", Path(td) / "hr"

            def run():
                external.write_text(json.dumps(src))
                hr.write_text(json.dumps(control))
                return cli(
                    [
                        "app/assurance.py",
                        "ledger",
                        str(external),
                        "--pin",
                        sha256(external.read_bytes()).hexdigest(),
                        "--roster",
                        str(hr),
                        "--roster-pin",
                        sha256(hr.read_bytes()).hexdigest(),
                    ],
                    dict(scope=scope, register=org),
                )

            self.assertEqual(run()["issues"][0]["code"], "missingBoth")
            control["roster"].pop()
            self.assertTrue(run()["separateRoster"])
            control["snapshot"] = "other"
            self.assertEqual(run()["error"], "rosterScope")
            control["snapshot"] = "S"
            src["payroll"][0]["organization"] = "foreign"
            self.assertEqual(run()["error"], "lineScope")

    def test_p53_declared_template_and_authority(self):
        scope = dict(
            organization="KZ",
            month=202301,
            snapshot="S",
            release="3.1",
            revision=1,
            route="payslip",
        )
        item = dict(
            id="i",
            channel="cabinet",
            digest="a" * 64,
            recipient="P",
            template="ru-1",
            fields=["net", "gross"],
            authority="a",
            sent=20230201,
        )
        ack = dict(item, receipt="r", status="received")
        dispatch = dict(
            scope,
            templates=["ru-1"],
            items=[item],
            catalog=[
                dict(id="ru-1", required=["net", "gross"], start=20230101, end=20230201)
            ],
            mandates=[
                dict(
                    id="a",
                    channel="cabinet",
                    recipient="P",
                    start=20230101,
                    end=20230201,
                )
            ],
        )

        def run():
            return rule(
                "deliveryCheck", dispatch=dispatch, response=dict(scope, answers=[ack])
            )

        self.assertTrue(run()["matched"])
        item["fields"] = ["net"]
        self.assertFalse(run()["matched"])
        item["fields"] = ["net", "gross"]
        item["sent"] = 20230202
        self.assertEqual(
            {i["code"] for i in run()["issues"]}, {"invalidMandate", "invalidLayout"}
        )
        item["sent"] = 20230201
        dispatch["mandates"][0]["recipient"] = "B"
        self.assertEqual(run()["issues"][0]["code"], "invalidMandate")

    def test_p51_all_month_boundaries_and_exit(self):
        from calendar import monthrange

        approved = []
        actual = []
        cuts = []
        key = dict(person="P", contract="C", shift="N")
        for y in range(2023, 2028):
            for m in range(1, 13):
                last = y * 10000 + m * 100 + monthrange(y, m)[1]
                cuts.append(last)
                if last == 20271231:
                    continue
                first = (
                    (y + 1) * 10000 + 101 if m == 12 else y * 10000 + (m + 1) * 100 + 1
                )
                clock = {"rollbackMinutes": 0} if last == 20240229 else {}
                approved.append(dict(key, date=last, start=1320, stop=1800, **clock))
                actual.extend(
                    [
                        dict(key, date=last, start=1320, stop=1440, **clock),
                        dict(key, date=first, start=0, stop=360),
                    ]
                )
        x = dict(
            version="V",
            approvedVersion="V",
            approved=approved,
            t13=actual,
            periodEnds=cuts,
            approvedPeriodEnds=cuts,
            absences=[],
            contracts=[dict(person="P", contract="C", start=20230101, end=20271130)],
        )
        out = rule("shiftAudit", **x)
        self.assertFalse(out["matched"])
        self.assertEqual(
            [(v["rule"], v["date"]) for v in out["issues"]], [("V006", 20271201)]
        )
        self.assertEqual(len(out["pieces"]), 118)
        self.assertEqual(sum(p["night"] for p in out["pieces"]), 59 * 480)
        for p in out["pieces"]:
            if p["date"] % 10000 == 101:
                self.assertEqual(p["holidayNight"], 360)
                self.assertEqual(p["holidayMinutes"], 360)
        x["contracts"][0]["end"] = 20271201
        self.assertTrue(rule("shiftAudit", **x)["matched"])
        actual.append(dict(key, date=20271231, start=1320, stop=1800))
        with self.assertRaisesRegex(ValueError, "missingNextEdition"):
            rule("shiftAudit", **x)

    def test_p57_waiver_never_covers_changed_value_or_p0(self):
        s = dict(
            id="S",
            priority="P1",
            revision=1,
            threshold=500,
            actual=700,
            owner="maker",
            lead=0,
            group="G",
            document="D",
        )
        d = dict(s, close=20231231, action="waive", reason="Protocol", author="checker", until=20231231)

        def run(date=20231231):
            return rule(
                "signalReview",
                asOf=date,
                groups=[dict(id="G", close=20231231)],
                signals=[s],
                decisions=[d],
            )["matched"]

        self.assertTrue(run())
        self.assertFalse(run(20240101))
        s["actual"] += 1
        self.assertFalse(run())
        d.update(s, author="maker")
        self.assertFalse(run())
        s["priority"] = "P0"
        d.update(s, author="checker")
        self.assertFalse(run())
