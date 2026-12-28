"""P69–P70. Synthetic exchange and funded establishment controls, amounts in tiyn."""

import unittest
from test_p45_p57 import example, rule


class Staffing(unittest.TestCase):
    def test_audit_b32_b33(self):
        for y in range(2023, 2028):
            data = example("institutions")
            u = data["units"][0]
            data.update(month=y * 100 + 2, units=[u], expected=[u["org"]])
            for day in u["actual"][0]["days"]:
                day["date"] += (y - 2023) * 10000
            u["actual"][0]["serviceFrom"] = y * 10000 + 101
            u.pop("costLedger")
            u["control"][0]["employer"] += 1
            out = rule("workforce", **data)
            self.assertTrue(out["grossMatched"])
            self.assertFalse(out["matched"])
            self.assertIn("missingCoverage", [i["code"] for i in out["issues"]])
            u.update(actual=[], control=[], costLedger=[], vacancy="x")
            self.assertFalse(rule("workforce", **data)["costMatched"])

    def test_programs_vacancy_and_occupied_cost(self):
        for y in range(2023, 2028):
            data = budget(y)
            result = rule("workforce", **data)
            self.assertTrue(result["fundVerified"])
            self.assertEqual(
                (result["planGross"], result["gross"], result["cost"]),
                (85000000, 45000000, 49500000),
            )
            self.assertEqual(result["programs"]["B"]["planGross"], 25000000)
            self.assertEqual(result["flows"], data["flows"])
            self.assertEqual(result["people"], 1)

    def test_no_unapproved_omissions_and_no_offset(self):
        for mutate in [
            lambda d: d["units"].pop(),
            lambda d: d["units"][1].update(program="C"),
            lambda d: d["units"][1]["vacancy"].update(month=202601),
            lambda d: d["units"][0].update(revision=2),
            lambda d: d["units"][0]["actual"][0]["days"][0].update(plan=479),
            lambda d: d["units"][0]["plan"][0].update(gross=1),
            lambda d: d["units"][0]["costLedger"][0]["parts"].update(tax=3000001),
            lambda d: d["units"][0]["costLedger"][0]["parts"].update(
                tax=3000001, fund=1499999
            ),
            lambda d: d["units"][0]["costLedger"][0].pop("parts"),
            lambda d: d["units"][0].pop("costLedger"),
            lambda d: d["flows"][0].update(cost=49500001),
            lambda d: d["flows"].pop(),
            lambda d: d["flows"][0].update(source="Fusion"),
            lambda d: d["flows"][0].update(occupied=1080001),
            lambda d: d["flows"][0].update(people=2),
        ]:
            d = budget()
            mutate(d)
            with self.subTest(mutate=mutate):
                try:
                    result = rule("workforce", **d)
                except ValueError:
                    continue
                self.assertFalse(result["fundVerified"])


def budget(y=2026):
    from copy import deepcopy

    ym = y * 100 + 2
    data = dict(
        month=ym,
        parent="KZ",
        expected=["School"],
        units=[],
        flows=[],
        staffing=dict(month=ym, parent="KZ", document="approved", sections=[]),
    )
    for p, slots, salary in [("A", 20000, 60000000), ("B", 10000, 25000000)]:
        plan = dict(
            position="staff",
            grade="G",
            order="HR",
            slotsBP=slots,
            gross=salary,
            employer=salary // 10,
        )
        section = dict(
            org="School",
            program=p,
            revision=1,
            source="ZUP" if p == "A" else "Fusion",
            plan=[plan],
        )
        unit = dict(section, actual=[], control=[], costLedger=[])
        if p == "A":
            key = dict(id="L", person="P", contract="C")
            unit["actual"] = [
                dict(
                    key,
                    org="School",
                    position="staff",
                    grade="G",
                    order="O",
                    profile="state",
                    serviceFrom=20230101,
                    approvedSalary=30000000,
                    authority="scale",
                    fteBP=15000,
                    norm=480,
                    days=[dict(date=ym * 100 + 1, plan=480, actual=480)],
                )
            ]
            unit["control"] = [
                dict(
                    key,
                    gross=45000000,
                    employer=4500000,
                    parts=dict(tax=3000000, fund=1500000),
                )
            ]
            unit["costLedger"] = [
                dict(key, employer=4500000, parts=dict(tax=3000000, fund=1500000))
            ]
        else:
            unit["vacancy"] = dict(section, month=ym, document="vacant-B")
        data["units"].append(unit)
        data["staffing"]["sections"].append(
            deepcopy(
                dict(
                    section,
                    assignments=unit["actual"],
                    vacancy=unit.get("vacancy"),
                    costCodes=["tax", "fund"],
                )
            )
        )
        data["flows"].append(
            dict(
                org="School",
                program=p,
                position="staff",
                grade="G",
                source=unit["source"],
                revision=1,
                slotsBP=slots,
                occupied=1080000 if p == "A" else 0,
                people=int(p == "A"),
                planGross=salary,
                planCost=salary * 11 // 10,
                gross=45000000 if p == "A" else 0,
                employer=4500000 if p == "A" else 0,
                cost=49500000 if p == "A" else 0,
            )
        )
    return data


def exchange(year=2026):
    from test_p59_p66 import scope

    s = scope(year)
    day = year * 10000 + 202
    dispatch = dict(
        s,
        interfaces=[
            dict(
                route="bus.accounting",
                schema="kz/1",
                source="ZUP",
                recipient="Accounting",
                via="1C:Bus",
            ),
            dict(
                route="enbek",
                schema="kz/1",
                source="HR",
                recipient="ESUTD",
                via="gateway",
            ),
        ],
        items=[
            dict(
                id="a",
                route="bus.accounting",
                schema="kz/1",
                version=1,
                reference="J1",
                payload=dict(document="J1", debit="7210", credit="3350", amount=25000),
            ),
            dict(
                id="b",
                route="enbek",
                schema="kz/1",
                version=1,
                reference="hire",
                payload=dict(date=day, person="P", contract="C", action="hire"),
            ),
        ],
    )
    for spec in dispatch["interfaces"]:
        spec.update(authority="M")
    for row in dispatch["items"]:
        row.update(sent=day)
    from copy import deepcopy

    response = dict(
        s,
        purpose="exchange",
        signedOn=day + 2,
        signer="gateway",
        interfaces=deepcopy(dispatch["interfaces"]),
        answers=[
            dict(
                id=r["id"],
                item=deepcopy(r),
                history=[
                    dict(
                        authority="M",
                        attempt=1,
                        sent=day,
                        at=day,
                        receipt="receipt" + r["id"],
                        status="accepted" if i == 0 else "rejected",
                        code="" if i == 0 else "temporary",
                        previous="",
                    )
                ],
            )
            for i, r in enumerate(dispatch["items"])
        ],
    )
    return dict(dispatch=dispatch, response=response)


def retry(data):
    data["response"]["answers"][1]["history"].append(
        dict(
            authority="M",
            attempt=2,
            sent=data["response"]["signedOn"],
            at=data["response"]["signedOn"],
            receipt="R2",
            status="accepted",
            code="",
            previous="receiptb",
        )
    )


class Channels(unittest.TestCase):
    def test_replay_and_uncertainty(self):
        for year in range(2023, 2028):
            d = exchange(year)
            r = rule("channelTrial", **d)
            self.assertFalse(r["matched"])
            self.assertEqual(r["retry"], [dict(id="b", attempt=2, previous="receiptb")])
            retry(d)
            self.assertTrue(rule("channelTrial", **d)["matched"])
            d["response"]["answers"].pop()
            r = rule("channelTrial", **d)
            self.assertEqual(
                (r["matched"], r["retry"], r["unresolved"]), (False, [], ["b"])
            )

    def test_reject_stale_and_wrong_payload(self):
        for mutate in [
            lambda h: h[0].update(status="accepted", code=""),
            lambda h: h[0].update(code="permanent"),
            lambda h: h[0].update(at=20260205),
            lambda h: h[1].update(receipt="receipta"),
            lambda h: h[1].update(previous="fake"),
            lambda h: h[1].update(attempt=3),
            lambda h: h.pop(0),
        ]:
            d = exchange()
            retry(d)
            mutate(d["response"]["answers"][1]["history"])
            with self.assertRaises(ValueError):
                rule("channelTrial", **d)
        for mutate in [
            lambda d: d["dispatch"]["items"][0]["payload"].update(amount=123),
            lambda d: d["response"]["interfaces"][0].update(schema="v2"),
            lambda d: d["response"]["answers"][0].update(id="alien"),
        ]:
            d = exchange()
            mutate(d)
            with self.assertRaises(ValueError):
                rule("channelTrial", **d)
        for change in [
            dict(schema="v2"),
            dict(payload=dict(extra=True)),
            dict(version=0),
        ]:
            d = exchange()
            d["dispatch"]["items"][1].update(change)
            d["response"]["answers"][1]["item"].update(change)
            with self.assertRaises(ValueError):
                rule("channelTrial", **d)

    def test_last_valid_day_and_revocation(self):
        d = exchange()
        retry(d)
        day = d["response"]["signedOn"]
        for spec in (d["dispatch"], d["response"]):
            spec["interfaces"][1].update(end=day)
        self.assertTrue(rule("channelTrial", **d)["matched"])
        for spec in (d["dispatch"], d["response"]):
            spec["interfaces"][1].update(revokedOn=day)
        with self.assertRaisesRegex(ValueError, "mandate"):
            rule("channelTrial", **d)

    def test_first_send_must_be_the_one_approved(self):
        for patch in (dict(sent=20260203, at=20260203), dict(authority="revoked")):
            d = exchange()
            d["response"]["answers"][0]["history"][0].update(patch)
            with self.assertRaises(ValueError):
                rule("channelTrial", **d)

    def test_local_adapters_and_mobile_signature(self):
        from test_p41_p42 import ROUTES

        formats = dict(ROUTES)
        formats.update(
            {
                "bank": dict(document="J1", beneficiary="W", amount=220),
                "epm": dict(
                    unit="U",
                    program="B",
                    position="X",
                    grade="G",
                    headcount=1,
                    gross=100,
                    employer=9,
                ),
                "smartErg": dict(person="P", gross=100, withheld=20, net=80),
                "fiori": dict(person="P", language="kk", document="A"),
                "pcc": dict(control="check", group="A", status="closed"),
            }
        )
        for name in ("jde", "workday", "datalake"):
            formats[name] = dict(
                dataset="time", before="a" * 64, after="a" * 64, rows=34
            )
        for y in range(2023, 2028):
            for route, body in formats.items():
                d = exchange(y)
                s = d["dispatch"]["interfaces"][0]
                s.update(route=route, basis="mandate")
                d["response"]["interfaces"][0] = dict(s)
                day = y * 10000 + 202
                payload = {
                    k: day if k in ("date", "end") else v for k, v in body.items()
                }
                item = d["dispatch"]["items"][0]
                item.update(route=route, payload=payload, actor="director")
                d["response"]["answers"][0]["item"] = dict(item)
                if route == "bank":
                    proof = dict(
                        id="s",
                        signer="director",
                        certValid=True,
                        revoked=False,
                        authorized=True,
                        biometric=True,
                        method="eMobile",
                        signed=day,
                        validTo=20271231,
                        rootAuthority=True,
                    )
                    d["response"]["answers"][0]["history"][0]["signature"] = proof
                retry(d)
                with self.subTest(route=route, y=y):
                    self.assertTrue(rule("channelTrial", **d)["matched"])
                if route == "bank":
                    proof.update(revoked=True)
                    with self.assertRaises(ValueError):
                        rule("channelTrial", **d)
                if route == "workday":
                    payload["after"] = "b" * 64
                    with self.assertRaises(ValueError):
                        rule("channelTrial", **d)


class Evidence(unittest.TestCase):
    def setUp(self):
        from test_p58_p71 import SignedGate, Ed25519PrivateKey

        self.f = f = SignedGate()
        f.setUp()
        self.addCleanup(f.doCleanups)
        self.key = Ed25519PrivateKey.generate()
        f.m["profile"] = "institution"
        f.policy.update(approvedInputs={}, routes=["bus.accounting", "enbek"])
        f.others = []

    def sign(self, stage, data, resp, result):
        from test_p58_p71 import put

        f = self.f
        root = f.r / "inputs"
        key = put(root / (stage + ".key"), self.key.public_key().public_bytes_raw())
        payload = put(root / (stage + ".response"), resp)
        put(
            root / (stage + ".sig"),
            self.key.sign((root / (stage + ".response")).read_bytes()),
        )
        f.stage(stage, dict(data, response=payload), result)
        pin = f.m["inputs"][stage]
        f.policy["approvedInputs"][stage] = pin
        f.others = [g for g in f.others if g["purpose"] != resp["purpose"]]
        f.others.append(
            dict(
                scope=f.s,
                key=key,
                payload=payload,
                manifest=pin,
                purpose=resp["purpose"],
                role="gateway" if stage == "P54" else "controller",
                signer=resp["signer"],
                signedOn=resp["signedOn"],
                revision=1,
                start=20260101,
                end=20261231,
            )
        )
        return pin

    def test_signed_gate(self):
        f = self.f
        d = exchange()
        retry(d)
        self.sign(
            "P54",
            dict(dispatch=d["dispatch"]),
            d["response"],
            rule("channelTrial", **d),
        )
        from test_p58_p71 import Ed25519PrivateKey

        self.key = Ed25519PrivateKey.generate()
        w = budget()
        resp = dict(
            f.s, flows=w["flows"], purpose="workforce", signer="epm", signedOn=20260301
        )
        self.sign("P55", w, resp, rule("workforce", **w))
        out = f.check(True)
        self.assertEqual(out["reproduced"], ["P54", "P55"], out)
        for stage in ("P69", "P70"):
            self.assertNotIn(stage, out["blocked"])
        f.policy["routes"].append("bank")
        f.policy["approvedInputs"]["P55"] = "a" * 64
        out = f.check(True)
        self.assertTrue({"P69", "P70"}.issubset(out["blocked"]))
        f.policy["routes"].pop()
        resp["flows"] = [dict(w["flows"][0], cost=1), w["flows"][1]]
        self.sign("P55", w, resp, rule("workforce", **w))
        self.assertIn("P70", f.check(True)["blocked"])

    def journal(self, d, corrupt=False):
        from test_p58_p71 import put
        from test_p45_p57 import cli

        f = self.f
        pin = self.sign(
            "P54",
            dict(dispatch=d["dispatch"]),
            d["response"],
            rule("channelTrial", **d),
        )
        trust = put(
            f.r / "registry",
            dict(
                environment="production",
                asOf=20260302,
                grants=f.others,
                policy=f.policy,
            ),
        )
        root = f.r / "inputs"
        if corrupt:
            put(root / "P54.sig", b"bad")
        return cli(
            [
                "app/assurance.py",
                "channels",
                str(root / "P54.json"),
                "--pin",
                pin,
                "--journal",
                str(f.r / "channels.db"),
                "--response",
                str(root / "P54.response"),
                "--public-key",
                str(root / "P54.key"),
                "--signature",
                str(root / "P54.sig"),
                "--trust",
                str(f.r / "registry"),
                "--trust-pin",
                trust,
                "--as-of",
                "20260302",
            ],
            {},
        )

    def test_signed_retry_across_processes(self):
        d = exchange()
        self.assertEqual(self.journal(d, True)["error"], "invalidSignature")
        self.assertEqual(
            self.journal(d)["retry"], [dict(id="b", previous="receiptb", attempt=2)]
        )
        self.assertFalse(self.journal(d)["retry"])
        retry(d)
        self.assertTrue(self.journal(d)["matched"])
        self.assertIn("error", self.journal(exchange()))
        d["response"]["answers"][1]["history"][0]["receipt"] = "new"
        d["response"]["answers"][1]["history"][1]["previous"] = "new"
        self.assertIn("error", self.journal(d))

    def test_unknown_requires_status_enquiry_not_resend(self):
        d = exchange()
        h = d["response"]["answers"][1]["history"][0]
        h.update(status="unknown", code="")
        out = self.journal(d)
        self.assertEqual((out["unresolved"], out["retry"]), (["b"], []))
        h.update(status="accepted", at=20260203)
        self.assertTrue(self.journal(d)["matched"])
        self.assertIn("error", self.journal(exchange()))

    def test_journal_pins_original_route_and_operation(self):
        d = exchange()
        self.journal(d)
        retry(d)
        for side in d.values():
            side["interfaces"][1]["source"] = "external"
        self.assertIn("error", self.journal(d))

    def test_independent_keys_and_signature_reuse(self):
        d = exchange()
        self.journal(d)
        d["dispatch"]["items"][0]["reference"] = "other"
        d["response"]["answers"][0]["item"]["reference"] = "other"
        self.assertEqual(self.journal(d)["error"], "reusedReceipt")
