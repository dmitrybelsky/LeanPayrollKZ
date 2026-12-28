"""Acceptance and issuer trust. Only synthetic data and ephemeral keys."""

import json
import unittest
from hashlib import sha256
from pathlib import Path
from shutil import copytree
from tempfile import TemporaryDirectory

from cryptography.hazmat.primitives.asymmetric.ed25519 import Ed25519PrivateKey
from primary_evidence import add_primary, set_mapping, certify
from test_p45_p57 import ROOT, cli, example, rule
from test_p59_p66 import attach_controls, scope
from test_p60_p61 import attach_staff_time, freeze


def package(y):
    s = scope(y)
    return dict(
        manifest=dict(s, profile="company", proofs={"r": "a" * 64}),
        pin="d" * 64,
        approval=dict(s, manifest="d" * 64, author="author", reviewer="QA"),
        reports={},
        replay=dict(
            references=["r"],
            reproduced=True,
            eligible=True,
            lastMonth=s["month"],
            organizations=["KZ"],
            scope=dict(s, evidence="export"),
        ),
    )


class Evidence(unittest.TestCase):
    def test_ledger_requires_a_real_period_and_calculation(self):
        for y in range(2023, 2028):
            data = package(y)
            for changes, code in [
                ({}, "missingResult"),
                (dict(period=""), "periodMismatch"),
                (dict(period=f"{y}-01"), "periodMismatch"),
                (dict(period=f"{y}-02", rows=-1), "invalidRows"),
                (dict(period=f"{y}-02", rows=0), "emptyCalculation"),
                (dict(period=f"{y}-02", rows=1, version="old"), "editionMismatch"),
            ]:
                with self.subTest(y=y, code=code):
                    data["reports"]["P48"] = dict(
                        scope(y),
                        stage="P48",
                        result=dict(matched=True, issues=[], **changes),
                    )
                    result = rule("acceptanceGate", **data)
                    self.assertIn("P48", result["blocked"])
                    self.assertEqual(result["reasons"]["P48"], code)


def put(path, value):
    raw = (
        value
        if isinstance(value, bytes)
        else json.dumps(value, sort_keys=True).encode()
    )
    path.write_bytes(raw)
    return sha256(raw).hexdigest()


class Receipt(unittest.TestCase):
    def setUp(self):
        tmp = TemporaryDirectory()
        self.addCleanup(tmp.cleanup)
        self.root = r = Path(tmp.name)
        f = copytree(ROOT / "examples/chain200/2026", r / "chain") / "manifest.json"
        m = json.loads(f.read_text())
        m["evidence"] = "export"
        pin = put(f, m)
        info = m["files"]["declaration"]
        self.key = Ed25519PrivateKey.generate()
        self.fingerprint = put(r / "key", self.key.public_key().public_bytes_raw())
        self.receipt = dict(
            scope=info["scope"],
            manifest=pin,
            status="accepted",
            id="R",
            artifacts=dict(declaration=info["sha256"]),
            purpose="filing",
            signer="issuer",
            signedOn=20260401,
            revision=1,
        )
        self.args = [
            "app/chain200.py",
            str(f),
            "--pin",
            pin,
            "--receipt",
            str(r / "receipt"),
            "--signature",
            str(r / "sig"),
            "--public-key",
            str(r / "key"),
        ]
        self.sign()

    def sign(self):
        self.digest = put(self.root / "receipt", self.receipt)
        put(self.root / "sig", self.key.sign((self.root / "receipt").read_bytes()))

    def test_b57_self_supplied_key_cannot_confirm_export(self):
        out = cli(self.args, {})
        self.assertTrue(out["receipt"]["authenticated"])
        self.assertFalse(out["filingVerified"])
        self.assertFalse(out["receipt"]["trusted"])

    def test_independent_filing_grant_and_revocation(self):
        g = dict(
            scope=self.receipt["scope"],
            revision=1,
            manifest=self.receipt["manifest"],
            key=self.fingerprint,
            signer="issuer",
            role="filingService",
            purpose="filing",
            start=20260401,
            end=20260401,
            signedOn=20260401,
            payload=self.digest,
        )
        trust = dict(asOf=20260402, environment="production", grants=[g])
        registry = self.root / "registry"

        def check():
            pin = put(registry, trust)
            return cli(
                self.args
                + ["--trust", str(registry), "--trust-pin", pin, "--as-of", "20260402"],
                {},
            )

        out = check()
        self.assertTrue(out["filingVerified"], out.get("error"))
        self.assertFalse(out["endToEnd"])  # receipt does not certify payroll
        for change in [
            dict(key="0" * 64),
            dict(role="tester"),
            dict(purpose="delivery"),
            dict(revokedOn=20260402),
            dict(start=20260402),
            dict(end=20260331),
            dict(scope=dict(g["scope"], snapshot="stale")),
            dict(revision=2),
            dict(signedOn=20260331),
            dict(payload="1" * 64),
        ]:
            with self.subTest(change=change):
                trust["grants"] = [dict(g, **change)]
                denied = check()
                self.assertFalse(denied["filingVerified"])
                self.assertFalse(denied["endToEnd"])
                self.assertNotIn("payroll", denied)
                self.assertNotIn("settlement", denied)
        trust["grants"] = [g, g]
        self.assertFalse(check()["filingVerified"])
        trust.update(environment="test", grants=[g])
        self.assertFalse(check()["filingVerified"])


class SignedGate(unittest.TestCase):
    def setUp(self):
        self.begin(2026)

    def begin(self, year):
        tmp = TemporaryDirectory()
        self.addCleanup(tmp.cleanup)
        self.r = r = Path(tmp.name)
        self.s = s = scope(year)
        self.day = year * 10000 + 301
        self.key = Ed25519PrivateKey.generate()
        self.fingerprint = put(r / "key", self.key.public_key().public_bytes_raw())
        (r / "inputs").mkdir()
        (r / "evidence").mkdir()
        pilot = dict(example("rollout-pilot"), scope=dict(s, evidence="export"))
        self.levies = {
            2023: (0, 9450, 15630, 334080),
            2024: (4500, 9450, 15630, 338580),
            2025: (7500, 13500, 15540, 345540),
            2026: (10500, 13500, 15840, 348840),
            2027: (13500, 13500, 15840, 351840),
        }[year]
        self.money = dict(
            zip(
                ["opvr", "so", "sn", "gross_plus_employer"],
                [v * 100 for v in self.levies],
            )
        )
        pilot = json.loads(json.dumps(pilot).replace("2026", str(year)))
        for period in pilot["areas"][0]["periods"]:
            for row in period["legacy"]:
                if row["kind"] in self.money:
                    row["amount"] = self.money[row["kind"]]
        archive = cli(
            ["app/rollout.py", "run", "--archive", str(r / "pilot.db")], pilot
        )
        refs = list(pilot["evidence"].values()) + [
            pilot["window"][k] for k in ("act", "exchange", "report")
        ]
        for a in pilot["areas"]:
            refs += [a["training"], a["decision"]] + [
                p["sourceDoc"] for p in a["periods"]
            ]
        self.policy = control_pair(year)["policy"]
        self.policy.update(
            protected=True,
            siteOnly=True,
            temporaryCopies="removed",
            access=[
                dict(
                    subject="QA",
                    role="reviewer",
                    departments=["D"],
                    start=20230101,
                    end=20271231,
                ),
                dict(
                    subject="author",
                    role="payroll",
                    departments=["D"],
                    start=20230101,
                    end=20271231,
                ),
            ],
        )
        self.m = dict(
            s,
            profile="company",
            archive=archive["pin"],
            reports={},
            inputs={},
            proofs={},
        )
        for ref in refs:
            body = dict(s, reference=ref, archive=archive["pin"], decision="approved")
            digest = put(r / "act", body)
            (r / "act").replace(r / "evidence" / digest)
            self.m["proofs"][ref] = digest

    def stage(self, k, data, result):
        digest = put(
            self.r / "inputs" / (k + ".json"),
            dict(self.s, stage=k, evidence="export", data=data),
        )
        self.m["inputs"][k] = digest
        self.m["reports"][k] = put(
            self.r / (k + ".json"), dict(self.s, stage=k, input=digest, result=result)
        )

    def check(self, anchored=False, **grant_changes):
        r = self.r
        pin = put(r / "manifest.json", self.m)
        answer = dict(
            self.s,
            author="author",
            reviewer="QA",
            signer="QA",
            signedOn=self.day,
            manifest=pin,
            purpose="acceptance",
        )
        payload = put(r / "approval", answer)
        put(r / "sig", self.key.sign((r / "approval").read_bytes()))
        flags = []
        if anchored:
            grant = dict(
                key=self.fingerprint,
                scope=self.s,
                manifest=pin,
                payload=payload,
                signedOn=self.day,
                start=20230101,
                end=20271231,
                purpose="acceptance",
                role="reviewer",
                signer="QA",
                revision=1,
            )
            grant.update(grant_changes)
            digest = put(
                r / "trust",
                dict(
                    asOf=self.day + 1,
                    environment="production",
                    policy=self.policy,
                    grants=[grant, *getattr(self, "others", [])],
                ),
            )
            flags = [
                "--trust",
                str(r / "trust"),
                "--trust-pin",
                digest,
                "--as-of",
                str(self.day + 1),
            ]
        return cli(
            [
                "app/assurance.py",
                "gate",
                str(r / "manifest.json"),
                "--pin",
                pin,
                "--response",
                str(r / "approval"),
                "--signature",
                str(r / "sig"),
                "--public-key",
                str(r / "key"),
                *flags,
            ],
            {},
        )

    def test_five_year_verified_replay_and_independent_completeness(self):
        for y, mrp, mzp, rate in [
            (2023, 3450, 70000, 0),
            (2024, 3692, 85000, 15),
            (2025, 3932, 85000, 25),
            (2026, 4325, 85000, 35),
            (2027, 4693, 110000, 45),
        ]:
            with self.subTest(year=y):
                self.begin(y)
                s = self.s
                source = dict(example("assurance/source"), **s)
                source["documents"][0]["month"] = s["month"]
                source["rules"] = f"kz-{y}-v2"
                source["payroll"][0].update(self.money)
                roster = dict(example("assurance/roster"), **s)
                register = example("assurance/request")["register"]
                register["employees"][0]["ledger"]["months"][0]["month"] = s["month"]
                self.stage(
                    "P48",
                    dict(register=register, source=source, control=roster),
                    dict(
                        matched=True,
                        issues=[],
                        version=source["rules"],
                        period=f"{y}-02",
                        mrp=mrp * 100,
                        mzp=mzp * 100,
                        opvrPermille=rate,
                        rows=1,
                        separateRoster=True,
                    ),
                )
                snap = dict(
                    source=source,
                    target=s,
                    control=roster,
                    actual=roster["roster"],
                    external=roster["roster"],
                )
                self.stage(
                    "P47", snap, dict(matched=True, issues=[], separateRoster=True)
                )
                shift = [
                    dict(
                        person="A",
                        contract="CA",
                        shift="N",
                        department="D",
                        date=y * 10000 + 210,
                        start=60,
                        stop=120,
                    )
                ]
                time = dict(
                    version="t1",
                    approvedVersion="t1",
                    approved=shift,
                    t13=shift,
                    absences=[],
                    periodEnds=[y * 10000 + 228],
                    approvedPeriodEnds=[y * 10000 + 228],
                )
                self.stage("P51", time, rule("shiftAudit", **time))
                controls = control_pair(y)["controls"]
                controls["executions"][0]["input"] = self.m["inputs"]["P48"]
                self.m["controls"] = controls
                out = self.check(True)
                self.assertEqual(out["reproduced"], ["P47", "P48", "P51"], out)
                self.assertIn("P59", out["blocked"], out)
                self.assertIn("P61", out["blocked"], out)
                self.assertTrue(out["replayMatched"])
                self.assertFalse(out["matched"])
                self.assertFalse(out["packageComplete"])
                self.assertFalse(out["productionApproved"])
                self.assertIn("P77", out["blocked"])
                self.assertIn("P78", out["blocked"])
                attach_controls(self, y, shift, snap)
                from test_p77_p78 import tax_control, control_month, empty_benefits

                proof = tax_control(
                    "A", register["employees"][0]["ledger"], [control_month(s["month"])]
                )
                self.policy["inventory"]["taxProfiles"] = [proof]
                self.policy["inventory"]["benefits"] = empty_benefits()
                attach_staff_time(self, y, time)
                for side in [self.policy["inventory"], *snap["inventory"].values()]:
                    add_primary(side)
                set_mapping(self.policy["inventory"])
                self.stage("P47", snap, rule("snapshotCheck", **snap))
                self.others = []
                self.assertIn("P76", self.check(True)["blocked"])
                from test_p75_p76 import window, calculate

                rate = dict(
                    window(y * 10000 + 201, y * 10000 + 228, 60),
                    person="A",
                    contract="CA",
                    hour=19999999,
                )
                time.update(organization="KZ", windows=[rate], approvedNorms=[rate.copy()])
                time_access = [
                    dict(
                        subject="time",
                        role="timekeeper",
                        organization="KZ",
                        departments=["D"],
                        start=rate["first"],
                        end=rate["periodEnd"],
                    ),
                    dict(
                        subject="QA",
                        role="timeApprover",
                        organization="KZ",
                        departments=["D"],
                        start=rate["first"],
                        end=rate["periodEnd"],
                    ),
                ]
                self.policy["approvedNorms"] = [rate.copy()]
                self.policy["timeAccess"] = time_access

                def stage_time():
                    calculate(time)
                    self.stage("P51", time, rule("shiftAudit", **time))
                    self.policy["approvedInputs"]["P51"] = self.m["inputs"]["P51"]

                stage_time()
                self.assertIn("P76", self.check(True)["blocked"])
                rate["hour"] += 1
                stage_time()
                self.assertIn("P74", self.check(True)["blocked"])
                certify(self)
                self.policy["inventory"]["previous"]["mapping"]["decision"] = "other"
                self.assertIn("P74", self.check(True)["blocked"])
                self.policy["inventory"]["previous"]["mapping"]["decision"] = (
                    "conversion 1"
                )
                req = self.policy["required"].pop(0)
                run = self.m["controls"]["executions"].pop(0)
                self.assertIn("P73", self.check(True)["blocked"])
                self.policy["required"].insert(0, req)
                self.m["controls"]["executions"].insert(0, run)
                self.m["controls"]["start"] += 1
                self.assertIn("P73", self.check(True)["blocked"])
                self.m["controls"]["start"] -= 1
                self.m["controls"]["leaveOrders"] = []
                self.assertIn("P73", self.check(True)["blocked"])
                self.m["controls"]["leaveOrders"] = [y * 10000 + 205]
                out = self.check(True)
                self.assertFalse(out["blocked"], out)
                self.assertIn("P57", out["reproduced"])
                self.assertFalse(out["productionApproved"])
                proof["expected"][0]["ytdTax"] += 1
                certify(self)
                self.assertIn("P77", self.check(True)["blocked"])
                proof["expected"][0]["ytdTax"] -= 1
                self.policy["inventory"]["benefits"]["payments"] = [
                    dict(id="unknown", reference="bank", date=self.day)
                ]
                certify(self)
                self.assertIn("P78", self.check(True)["blocked"])
                self.policy["inventory"]["benefits"] = empty_benefits()
                certify(self)
                time_access[1]["revokedOn"] = rate["periodEnd"]
                self.assertIn("P76", self.check(True)["blocked"])
                del time_access[1]["revokedOn"]
                credentials = self.policy["access"][-1]
                credentials["revokedOn"] = credentials["start"]
                self.assertIn("P75", self.check(True)["blocked"])
                del credentials["revokedOn"]
                archive = self.r / "inputs/P46.files/original-0"
                raw = archive.read_bytes()
                archive.unlink()
                self.assertIn("P75", self.check(True)["blocked"])
                archive.write_bytes(raw)
                # Replay a real previous run, then remove its external pin.
                from copy import deepcopy

                prior = deepcopy(time)
                prior["version"] = prior["approvedVersion"] = "t0"
                for bucket in ("t13", "actual", "rotation", "approved"):
                    prior[bucket][0]["stop"] = 119
                prior.pop("confirmation")
                calculate(prior, ["PAY0", "OT0"])
                change = deepcopy(time)
                change["correction"] = dict(
                    previous=prior["calculation"],
                    document="RC",
                    author="time",
                    approvedBy="QA",
                    version="t1",
                    date=rate["periodEnd"],
                )
                calculate(change)
                history = dict(history=[prior])
                result = rule("shiftJournal", **history, request=change)
                self.assertEqual(result["revoked"], ["PAY0", "OT0"])
                self.stage("P51", change, result)
                self.policy["approvedInputs"]["P51"] = self.m["inputs"]["P51"]
                certify(self)
                self.assertIn("P76", self.check(True)["blocked"])
                self.policy["shiftArchive"] = put(
                    self.r / "inputs/P51.archive", history
                )
                self.assertFalse(self.check(True)["blocked"])
                saved = self.policy["approvedInputs"]["P46"]
                self.policy["approvedInputs"]["P46"] = "0" * 64
                self.assertIn("P60", self.check(True)["blocked"])
                self.policy["approvedInputs"]["P46"] = saved
                time["terms"][0]["grade"] = "other"
                freeze(time)
                self.stage("P51", time, rule("shiftAudit", **time))
                self.assertIn("P61", self.check(True)["blocked"])
                self.policy["approvedInputs"]["P51"] = self.m["inputs"]["P51"]
                self.assertIn("P61", self.check(True)["blocked"])
                snap["inventory"]["repeat"]["documents"] = []
                self.stage("P47", snap, rule("snapshotCheck", **snap))
                self.assertIn("P59", self.check(True)["blocked"])
                self.policy["reviewPlan"]["checks"] = []
                self.assertIn("P66", self.check(True)["blocked"])
                self.policy["roster"].append(
                    dict(person="Z", contract="CZ", department="D")
                )
                self.assertIn("V002", self.check(True)["blocked"])

    def test_new_register_and_export_do_not_replace_restored_pilot(self):
        source = dict(example("assurance/source"), **self.s)
        roster = dict(example("assurance/roster"), **self.s)
        register = example("assurance/request")["register"]
        register["employees"][0]["ledger"]["months"][0].update(
            month=202602, gross=33000000
        )
        changed = cli(["app/register.py", "--by-contract"], register)["rows"][0]
        row = source["payroll"][0]
        row.update({k: changed[k] for k in row})
        data = dict(register=register, source=source, control=roster)
        self.stage(
            "P48",
            data,
            dict(
                matched=True,
                issues=[],
                period="2026-02",
                version="kz-2026-v2",
                mrp=432500,
                mzp=8500000,
                opvrPermille=35,
                rows=1,
                separateRoster=True,
            ),
        )
        out = self.check(True)
        self.assertEqual(out["reproduced"], ["P48"], out)
        self.assertEqual(out["reasons"]["P48"], "archiveConflict")

    def test_role_conflict_and_wrong_department_are_redacted(self):
        self.assertTrue(self.check(True)["authorityVerified"])
        self.policy["access"].append(dict(self.policy["access"][0], role="payroll"))
        self.assertFalse(self.check(True)["authorityVerified"])
        self.policy["access"].pop()
        self.policy["access"][0]["departments"] = ["secret-department"]
        out = self.check(True)
        self.assertIn("P71", out["blocked"])
        self.assertNotIn("secret-department", json.dumps(out))
        self.policy["access"][0]["departments"] = ["D"]
        self.policy["protected"] = False
        self.assertFalse(self.check(True)["authorityVerified"])

    def test_p48_pinned_register_replay_even_if_package_resigned(self):
        s = self.s
        source = dict(example("assurance/source"), **s)
        source["documents"][0]["month"] = s["month"]
        roster = dict(example("assurance/roster"), **s)
        register = example("assurance/request")["register"]
        register["employees"][0]["ledger"]["months"][0]["month"] = s["month"]
        data = dict(register=register, source=source, control=roster)
        result = dict(
            matched=True,
            issues=[],
            period="2026-02",
            version="kz-2026-v2",
            mrp=432500,
            mzp=8500000,
            opvrPermille=35,
            rows=1,
            separateRoster=True,
        )
        self.stage("P48", data, result)
        out = self.check()
        self.assertEqual(out["reproduced"], ["P48"], out)
        self.assertFalse(out["matched"])
        source["payroll"][0]["net"] += 1
        self.stage("P48", data, result)
        out = self.check()
        self.assertEqual(out["reasons"]["P48"], "replayMismatch")
        self.assertNotIn("30000000", json.dumps(out))
        (self.r / "inputs/P48.json").write_text("{}")
        self.assertEqual(self.check()["error"], "pinMismatch")

    def test_signed_decision_requires_approved_reviewer_and_bound_acts(self):
        self.assertIn("P71", self.check()["blocked"])
        ok = self.check(True)
        self.assertNotIn("P71", ok["blocked"], ok)
        self.assertTrue(ok["authorityVerified"])
        self.assertEqual(ok["audit"]["action"], "gate")
        self.assertEqual(ok["audit"]["key"], self.fingerprint)
        self.assertEqual(ok["audit"]["asOf"], 20260302)
        self.assertEqual(ok["audit"]["result"], "blocked")
        self.assertNotIn("QA", json.dumps(ok))
        self.assertFalse(ok["productionApproved"])
        for change in [
            dict(role="payroll"),
            dict(signer="author"),
            dict(revokedOn=20260301),
            dict(scope=dict(self.s, snapshot="S2")),
            dict(revision=2),
        ]:
            self.assertIn("P71", self.check(True, **change)["blocked"])
        a, b = list(self.m["proofs"])[:2]
        self.m["proofs"][a], self.m["proofs"][b] = (
            self.m["proofs"][b],
            self.m["proofs"][a],
        )
        self.assertIn("P71", self.check(True)["blocked"])

    def test_stage_specific_replay_and_conflicts(self):
        from test_personnel import order, post

        hr = dict(
            organization="KZ",
            asOf=20260228,
            people=[dict(id="P", birth=19900101)],
            positions=[post()],
            orders=[order()],
        )
        self.stage("P46", hr, cli(["app/personnel.py"], hr))
        people = [dict(person="P", contract="C", department="D")]
        snap = dict(
            source=dict(self.s, documents=[]),
            control=dict(self.s, roster=people),
            actual=people,
            external=people,
            target=self.s,
        )
        self.stage("P47", snap, rule("snapshotCheck", **snap))
        st = dict(
            id="L",
            person="P",
            contract="C",
            project="Z",
            month=202602,
            amount=100,
            sent=20260220,
        )
        payment = dict(
            statement=st,
            frozen=st,
            net=100,
            date=20260221,
            policy="strict",
            events=[
                dict(
                    id="E",
                    statement="L",
                    kind="credit",
                    amount=100,
                    date=20260220,
                    person="P",
                    contract="C",
                )
            ],
        )
        self.stage("P50", payment, rule("statementCheck", **payment))
        shift = [
            dict(
                person="P", contract="C", shift="N", date=20260210, start=100, stop=300
            )
        ]
        time = dict(
            version="v1",
            approvedVersion="v1",
            approved=shift,
            t13=shift,
            absences=[],
            periodEnds=[20260228],
            approvedPeriodEnds=[20260228],
        )
        self.stage("P51", time, rule("shiftAudit", **time))
        sig = dict(
            signals=[],
            decisions=[],
            asOf=20260228,
            groups=[dict(id="a", close=20260228)],
        )
        self.stage("P57", sig, rule("signalReview", **sig))
        out = self.check(True)
        self.assertEqual(out["reproduced"], ["P46", "P47", "P50", "P51", "P57"], out)
        self.assertNotIn("P51", out["blocked"])
        self.stage("P51", time, dict(rule("shiftAudit", **time), pieces=[]))
        snap["source"]["revision"] += 1
        self.stage("P47", snap, dict(matched=True, separateRoster=True, issues=[]))
        out = self.check(True)
        self.assertIn("P47", out["blocked"])
        self.assertEqual(out["reasons"]["P51"], "replayMismatch")

    def test_accounting_and_institutional_report_replay(self):
        register = example("assurance/request")["register"]
        register["employees"][0]["ledger"]["months"][0]["month"] = 202602
        data = dict(
            accounting=dict(
                register=register,
                month=202602,
                document="J",
                rules=[
                    dict(
                        person="A",
                        contract="CA",
                        department="D",
                        targets=[dict(project="office", cost="admin", bp=10000)],
                    )
                ],
            )
        )
        entries = cli(["app/postings.py"], data)["entries"]
        data.update(draft=entries, actual=[dict(e, receipt="FI") for e in entries])
        posting = cli(["app/postings.py"], data)
        self.assertTrue(posting["reconciled"])
        self.stage("P52", data, posting)
        self.m["profile"] = "institution"
        w = dict(
            json.loads(json.dumps(example("institutions")).replace("202302", "202602")),
            parent="KZ",
        )
        self.stage("P55", w, rule("workforce", **w))
        self.assertEqual(self.check(True)["reproduced"], ["P52", "P55"])
        data["actual"][0]["amount"] += 1
        self.stage("P52", data, posting)
        self.assertEqual(self.check(True)["reasons"]["P52"], "replayMismatch")

    def test_p49_foreign_revision_is_not_a_receipt_for_this_run(self):
        s = self.s
        result = dict(
            scope=dict(s, revision=99),
            quarter="2026-Q1",
            endToEnd=True,
            filingVerified=True,
            evidence="export",
            receipt=dict(accepted=True, authenticated=True, linked=True),
        )
        self.stage("P49", {}, result)
        self.assertEqual(self.check()["reasons"]["P49"], "revisionMismatch")

    def test_p49_repeats_chain_and_keeps_unconfirmed_cells_in_review(self):
        path = (
            copytree(ROOT / "examples/chain200/2026", self.r / "chain200")
            / "manifest.json"
        )
        m = json.loads(path.read_bytes())
        info = m["files"]["config"]["scope"]
        self.s.update({k: info[k] for k in ("organization", "snapshot", "release")})
        self.m.update(self.s)
        pin = sha256(path.read_bytes()).hexdigest()
        result = cli(["app/chain200.py", str(path), "--pin", pin], {})
        self.stage("P49", dict(manifest=pin), result)
        out = self.check()
        self.assertIn("P49", out["reproduced"], out)
        self.assertIn("P49", out["blocked"])
        result["endToEnd"] = True
        self.stage("P49", dict(manifest=pin), result)
        self.assertEqual(self.check()["reasons"]["P49"], "replayMismatch")

    def test_delivery_uses_issuer_for_exact_stage_date_and_authority(self):
        self.others = []
        for k, route, purpose in [
            ("P53", "payslip", "delivery"),
            ("P54", "entries", "exchange"),
        ]:
            row = dict(
                id="i",
                recipient="A",
                channel="cabinet",
                template="T",
                fields=["net"],
                authority="a",
                sent=20260224,
                digest="c" * 64,
            )
            src = dict(
                self.s,
                route=route,
                items=[row],
                templates=["T"],
                mandates=[dict(id="a", channel="cabinet", recipient="A")],
                catalog=[dict(id="T", required=["net"])],
            )
            ack = dict(
                self.s,
                route=route,
                signer="gateway",
                purpose=purpose,
                signedOn=20260225,
                answers=[
                    dict(
                        row,
                        receipt="R",
                        status="received" if k == "P53" else "accepted",
                    )
                ],
            )
            root = self.r / "inputs"
            key = Ed25519PrivateKey.generate()
            fingerprint = put(root / (k + ".key"), key.public_key().public_bytes_raw())
            payload = put(root / (k + ".response"), ack)
            put(root / (k + ".sig"), key.sign((root / (k + ".response")).read_bytes()))
            src["catalog"][0]["active"] = False
            disabled = rule("deliveryCheck", dispatch=src, response=ack)
            self.assertEqual([i["code"] for i in disabled["issues"]], ["invalidLayout"])
            src["catalog"][0]["active"] = True
            result = rule("deliveryCheck", dispatch=src, response=ack)
            self.stage(k, dict(dispatch=src, response=payload), result)
            self.others.append(
                dict(
                    key=fingerprint,
                    payload=payload,
                    scope=self.s,
                    purpose=purpose,
                    start=20260201,
                    end=20260228,
                    signedOn=20260225,
                    revision=1,
                    signer="gateway",
                    role="gateway",
                    manifest=self.m["inputs"][k],
                )
            )
        out = self.check(True)
        self.assertEqual(out["reproduced"], ["P53", "P54"], out)
        self.assertNotIn("P53", out["blocked"])
        self.others[1]["purpose"] = "delivery"
        self.assertIn("P54", self.check(True)["blocked"])
        row["sent"] -= 1
        self.assertFalse(rule("deliveryCheck", dispatch=src, response=ack)["matched"])


def control_pair(y):
    s = scope(y)
    law = f"kz-{y}-v2"
    first = y * 10000 + 201
    check = dict(
        version="v1",
        code="KZ01",
        stage="P48",
        thresholdKZT=0,
        owner="tax",
        source="ZUP",
    )
    policy = dict(
        s,
        version="c1",
        change="decision",
        start=first,
        required=[check],
        timeVersion="t1",
        departments=["D"],
        roster=[dict(person="A", contract="CA", department="D")],
    )
    run = dict(
        s,
        version="c1",
        law=law,
        targetLaw=law,
        timeVersion="t1",
        start=first,
        end=first + 3,
        leaveOrders=[first + 4],
        executions=[dict(check, status="executed", enabled=True, input="e" * 64)],
    )
    return dict(policy=policy, controls=run, manifest=dict(s, inputs={"P48": "e" * 64}))


class RunControls(unittest.TestCase):
    def test_checks_are_bound_to_edition_time_inputs_and_calculation_window(self):
        from copy import deepcopy

        for year in range(2023, 2028):
            q = control_pair(year)
            self.assertTrue(rule("runReadiness", **q)["ready"])
            for key, value, reason in [
                ("executions", [], "V001"),
                ("law", "old", "F183"),
                ("version", "old", "PCC01"),
                ("timeVersion", "t2", "PCC02"),
                ("leaveOrders", [year * 10000 + 204], "F022"),
            ]:
                x = deepcopy(q)
                x["controls"][key] = value
                self.assertIn(reason, rule("runReadiness", **x)["issues"])
            for key, value in [
                ("enabled", False),
                ("input", "0" * 64),
                ("status", "disabled"),
                ("thresholdKZT", 1),
                ("owner", "new"),
            ]:
                x = deepcopy(q)
                x["controls"]["executions"][0][key] = value
                self.assertFalse(rule("runReadiness", **x)["ready"])

    def test_document_identity_does_not_inherit_over_contradictory_values(self):
        for y in range(2023, 2028):
            s = scope(y)
            rows = [dict(person="A", contract="CA", department="D")]
            doc = dict(id="X", month=s["month"], posted=True, deleted=False)
            inputs = dict(
                target=s, actual=rows, external=rows, control=dict(s, roster=rows)
            )
            for key in ("organization", "release", "snapshot", "revision"):
                with self.subTest(y=y, key=key):
                    src = dict(s, documents=[dict(doc, **{key: "foreign"})])
                    with self.assertRaisesRegex(ValueError, "documentScope"):
                        rule("snapshotCheck", source=src, **inputs)

    def test_year_end_grants_fail_closed_on_revocation_and_conflicting_identity(self):
        for y in range(2023, 2028):
            s = dict(
                organization="KZ",
                release="3.1",
                base="B",
                snapshot="cut",
                quarter=f"{y}-Q4",
                asOf=y * 10000 + 1231,
            )
            day = (y + 1) * 10000 + 101
            data = dict(scope=s, manifest="a" * 64, artifacts={"declaration": "d" * 64})
            msg = dict(
                data,
                id="r",
                signer="issuer",
                revision=1,
                signedOn=day,
                purpose="filing",
                status="accepted",
            )
            grant = dict(
                scope=s,
                key="e" * 64,
                start=day,
                end=day,
                signedOn=day,
                manifest=data["manifest"],
                purpose="filing",
                signer="issuer",
                role="filingService",
                payload="f" * 64,
                revision=1,
            )

            def confirmed(grants, as_of=day + 1):
                trust = dict(
                    asOf=as_of,
                    key=grant["key"],
                    payload=grant["payload"],
                    registry=dict(
                        asOf=day + 1, environment="production", grants=grants
                    ),
                )
                return rule(
                    "filingReceipt",
                    **data,
                    authenticated=True,
                    evidence="export",
                    receipt=msg,
                    trust=trust,
                )["filingVerified"]

            self.assertTrue(confirmed([grant]))
            self.assertFalse(confirmed([grant], day + 2))
            self.assertFalse(confirmed([dict(grant, revokedOn=day + 1)]))
            self.assertFalse(
                confirmed(
                    [
                        grant,
                        dict(grant, purpose="acceptance", signer="QA", role="reviewer"),
                    ]
                )
            )
