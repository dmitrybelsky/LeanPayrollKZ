"""Synthetic examples for payslips and the local integration API."""

from test_payroll import compute, ROOT
from test_register import org
import unittest
import sys
import tempfile
import hashlib
from pathlib import Path

sys.path.insert(0, str(ROOT / "app"))


def evaluate(op, **data):
    result = compute(dict(mode="rules", op=op, data=data))
    if "error" in result:
        raise ValueError(result["error"])
    return result["result"]


class Exchange(unittest.TestCase):
    def test_partial(self):
        batch = [dict(id=k, digest=k * 64, version=1) for k in "abc"]

        def ack(i, status):
            return dict(
                **batch[i],
                attempt=1,
                status=status,
                receipt=str(i),
                code="temporary" if status == "rejected" else "",
            )

        first = evaluate("exchangeRows", batch=batch, prior=[], answers=[])
        self.assertEqual(first["send"], ["a", "b", "c"])
        result = evaluate(
            "exchangeRows",
            batch=batch,
            prior=first["rows"],
            answers=[ack(0, "accepted"), ack(1, "rejected")],
        )
        self.assertEqual(
            [r["status"] for r in result["rows"]], ["accepted", "rejected", "pending"]
        )
        self.assertEqual(result["send"], [])
        again = evaluate("exchangeRows", batch=batch, prior=result["rows"], answers=[])
        self.assertEqual(again["send"], ["b"])
        self.assertEqual(again["rows"][1]["attempt"], 2)


def packet(month=202601):
    reg = org()
    for e in reg["employees"]:
        e["ledger"]["months"][0]["month"] = month
    return dict(
        register=reg,
        month=month,
        run="jan",
        version=1,
        profiles=[
            dict(
                person=e["person"],
                name=n,
                category="admin",
                military=False,
                minutes=480,
                funding="own",
                title="Engineer",
                hired=20230101,
                opvTransfer=dict(amount=0, document="ENPF-register"),
                items=[
                    dict(
                        kind="base",
                        amount=e["ledger"]["months"][0]["gross"],
                        account="7210",
                        document="sheet",
                    )
                ],
            )
            for e, n in zip(reg["employees"], ["Zulu", "Alpha"])
        ],
    )


class Reports(unittest.TestCase):
    def test_detail(self):
        from register import payroll

        x = packet()
        x["payroll"] = payroll(x.pop("register"))
        r = evaluate("reportBook", organization="KZ", **x)
        self.assertEqual([a["person"] for a in r["slips"]], ["B", "A"])
        self.assertEqual(r["totals"]["net"], 55440000)
        self.assertEqual(r["totals"]["opvTransferred"], 0)
        self.assertEqual(r["totals"]["opv"], 7000000)
        x["profiles"][0]["items"][0]["amount"] -= 1
        with self.assertRaisesRegex(ValueError, "componentMismatch"):
            evaluate("reportBook", organization="KZ", **x)

    def test_forms(self):
        from payslips import book, render

        x = packet()
        a = x["profiles"][0]
        a.update(category="other", military=True, name="<X>")
        a["items"][0]["amount"] -= 201
        a["items"].append(dict(kind="sick", amount=201, account="8110", document="S1"))
        out = book(x)
        self.assertEqual(out["sick"][0]["document"], "S1")
        self.assertEqual(out["military"][0]["person"], "A")
        self.assertEqual(len(out["groups"]), 2)
        self.assertEqual(len(out["accounts"]), 4)
        self.assertEqual(sum(r["amount"] for r in out["memo5"]), 70000000)
        for lang in ["ru", "kk"]:
            html = render(out, lang)
            for label in [
                "300000.00",
                "2.01",
                "&lt;X&gt;",
                "S1",
                "7210",
                "8110",
                "№ 5",
            ]:
                self.assertIn(label, html)
            self.assertNotIn("<X>", html)


class Correlation(unittest.TestCase):
    def test_answer_for_another_payload(self):
        row = dict(id="abc", digest="a" * 64, version=1)
        old = dict(**row, status="pending", attempt=1, receipt="")
        ack = dict(old, status="accepted", receipt="R")
        for change in [dict(version=2), dict(digest="b" * 64)]:
            with self.assertRaisesRegex(ValueError, "batchMismatch"):
                evaluate(
                    "exchangeRows",
                    batch=[dict(row, **change)],
                    prior=[old],
                    answers=[ack],
                )
        with self.assertRaisesRegex(ValueError, "invalidVersion"):
            evaluate("exchangeRows", batch=[dict(row, version=3)], prior=[], answers=[])


class Archive(unittest.TestCase):
    def test_period_law(self):
        from payslips import book, render

        for month, legal in [
            (202301, "pension"),
            (202306, "pension"),
            (202307, "social"),
            (202401, "social"),
            (202501, "social"),
            (202601, "social"),
            (202701, "social"),
        ]:
            b = book(packet(month))
            a = b["slips"][0]
            self.assertEqual(a["grounds"]["opv"], legal)
            self.assertEqual(a["opvr"] > 0, month >= 202401)
            for lang in ["ru", "kk", "en"]:
                html = render(b, lang, a)
                self.assertIn("400000.00", html)
                self.assertNotIn("Zulu", html)

    def test_v018_v019(self):
        scope = dict(
            organization="KZ", month=202501, run="salary", version=2, checksum="x"
        )
        people = list(map(str, range(100)))
        issued = [dict(person=p, status="published", **scope) for p in people[:-1]]
        issued[0]["status"] = "generated"

        def run(archive):
            return evaluate(
                "slipAudit",
                target=scope,
                archive=archive,
                expected=people,
                issued=issued,
            )

        self.assertEqual(
            run(dict(scope, version=1))["issues"],
            [{"rule": "V018", "code": "archiveMismatch"}],
        )
        r = run(scope)
        self.assertEqual(
            [(x["person"], x["code"]) for x in r["issues"]],
            [("0", "unpublished"), ("99", "missing")],
        )
        self.assertEqual(r["awaitingReceipt"], people[1:-1])
        issued[1]["run"] = "foreign"
        with self.assertRaisesRegex(ValueError, "wrongIssue"):
            run(scope)


class Fixture(unittest.TestCase):
    def setUp(self):
        from payroll_api import Gateway

        td = tempfile.TemporaryDirectory()
        self.addCleanup(td.cleanup)
        self.path = Path(td.name) / "test.db"
        self.acl = {}
        self.api = Gateway(self.path, self.acl, clock=lambda: 20261228)
        self.staff = self.allow(
            "payroll", ["archive", "generate", "publish", "audit", "history"]
        )
        self.a = self.allow("alice", ["read", "receive"], person="A")
        self.b = self.allow("bob", ["read", "receive"], person="B")

    def allow(self, actor, scopes, **kw):
        token = hashlib.sha256(actor.encode()).hexdigest()
        self.acl[actor] = dict(
            digest=hashlib.sha256(token.encode()).hexdigest(),
            organization="KZ",
            scopes=scopes,
            until=20271231,
            **kw,
        )
        return lambda op, **q: self.api.request(
            token, dict({"op": op, "organization": "KZ", "month": 202601}, **q)
        )

    def freeze(self, data):
        from payslips import book
        from control_journal import fingerprint

        scope = dict(
            run=data["run"], version=data["version"], checksum=fingerprint(book(data))
        )
        self.staff("archive", **scope, source=data, reason="salary amendment")
        return scope


class Service(Fixture):
    def test_reissue(self):
        x = packet()
        scope = self.freeze(x)
        address = dict(**scope, person="A", channel="bot")
        self.staff("generate", **address)
        with self.assertRaises(ValueError):
            self.a("read", **address, lang="ru")
        notice = self.staff("publish", **address)
        self.assertNotIn("Zulu", str(notice))
        with self.assertRaises(PermissionError):
            self.b("read", **address, lang="ru")
        view = self.a("read", **address, lang="en")
        self.assertIn("Zulu", view["html"])
        ack = dict(**address, digest=view["digest"], receipt="first")
        self.a("receive", **ack)
        self.assertEqual(self.staff("audit", **scope)["awaitingReceipt"], [])
        with self.assertRaises(ValueError):
            self.freeze(x)
        x["version"] = 2
        x["profiles"][0]["opvTransfer"]["amount"] = 3000000
        latest = self.freeze(x)
        self.assertEqual(len(self.staff("audit", **latest)["issues"]), 2)
        with self.assertRaises(ValueError):
            self.a("receive", **ack)
        with self.assertRaises(ValueError):
            self.a("read", **address, lang="kk")
        self.assertEqual(
            self.staff("history", **scope)["issued"][0]["status"], "received"
        )
        self.assertEqual(self.staff("audit", **scope)["issues"][0]["rule"], "V018")

    def test_ack(self):
        send = self.allow("HR", ["send/hcm.time"])
        peer = self.allow("HCM", ["answer/hcm.time", "inbox/hcm.time"])
        rows = [
            dict(id=p, version=1, payload=dict(person=p, date=20260105, minutes=480))
            for p in "AB"
        ]
        q = dict(route="hcm.time", rows=rows)
        with self.assertRaises(PermissionError):
            send("send", **q, organization="other")
        with self.assertRaises(PermissionError):
            send("send", route="bank", rows=rows)
        first = send("send", **q)
        self.assertEqual(first["send"], ["A", "B"])
        self.assertEqual(send("send", **q)["send"], [])
        msg = peer("inbox", route="hcm.time", ids=["A", "B"])["messages"]
        self.assertEqual(msg[0]["payload"], rows[0]["payload"])

        def answer(client, *values):
            return client("answer", route="hcm.time", answers=list(values))

        accepted = dict(first["rows"][0], status="accepted", receipt="1")
        rejected = dict(
            first["rows"][1], status="rejected", receipt="2", code="temporary"
        )
        with self.assertRaises(PermissionError):
            answer(send, accepted)
        with self.assertRaisesRegex(ValueError, "answerMismatch"):
            answer(peer, dict(accepted, digest="a" * 64))
        answer(peer, accepted, rejected)
        answer(peer, accepted)
        self.assertEqual(send("send", **q)["send"], ["B"])
        with self.assertRaisesRegex(ValueError, "staleAttempt"):
            answer(peer, rejected)
        with self.assertRaisesRegex(ValueError, "usedReceipt"):
            answer(peer, dict(rejected, attempt=2, status="accepted", code=""))
        answer(peer, dict(rejected, attempt=2, status="accepted", code="", receipt="3"))
        self.assertEqual(send("send", **q)["send"], [])
        rows[0]["payload"]["minutes"] = 1
        with self.assertRaisesRegex(ValueError, "conflictingDigest"):
            send("send", **q)
        rows[0]["version"] = 2
        self.assertEqual(send("send", **q)["send"], ["A"])

    def test_minimal_payload(self):
        for route, body in ROUTES.items():
            send = self.allow("HR", ["send/" + route], basis="Agreement")

            def push(body):
                return send(
                    "send", route=route, rows=[dict(id="a", version=1, payload=body)]
                )

            with self.subTest(route=route):
                with self.assertRaisesRegex(ValueError, "payloadFields"):
                    push(dict(body, diagnosis="private"))
                self.assertEqual(push(body)["send"], ["a"])

    def test_access_expired(self):
        send = self.allow("expired", ["send/minhealth"])
        self.acl["expired"]["until"] = 20250101
        with self.assertRaises(PermissionError):
            send("send", route="minhealth")
        self.acl["expired"]["until"] = 20271231
        with self.assertRaisesRegex(ValueError, "basisRequired"):
            send(
                "send",
                route="minhealth",
                rows=[dict(id="X", version=1, payload=ROUTES["minhealth"])],
            )


ROUTES = {
    "bus.accounting": dict(document="D", debit="7210", credit="3350", amount=100),
    "docs.request": dict(document="D", person="P", kind="trip"),
    "docs.result": dict(document="D", decision="approved"),
    "minhealth": dict(person="P", certificate="CERT", date=20260131, end=20260202),
    "education": dict(person="P", present=True),
    "eks": dict(person="P", unit="U", position="X"),
    "hcm.unit": dict(unit="X", parent="Y"),
    "hcm.schedule": dict(person="P", date=20260105, minutes=480),
    "hcm.attendance": dict(person="P", date=20260105, minutes=450),
    "hcm.absence": dict(person="P", date=20260105, kind="sick"),
    "hcm.time": dict(person="P", date=20260105, minutes=450),
    "sap.center": dict(center="C", name="name"),
    "sap.order": dict(order="O", center="C"),
    "sap.vendor": dict(person="P", contract="TD", date=20260105),
    "sap.finance": dict(person="P", document="D", kind="withheld", amount=100),
    "meals": dict(person="P", date=20260105, amount=100),
    "bank.statement": dict(document="D", result="returned", amount=100),
    "warehouse": dict(unit="U", headcount=5, gross=30000000),
}


class Integration(Fixture):
    def test_enbek(self):
        client = self.allow("EK", ["send/enbek", "compare/enbek"])
        for action, limit in [
            ("hire", 20260113),
            ("terminate", 20260109),
            ("amend", 20260120),
            ("extend", 20260127),
            ("careLeave", None),
        ]:
            row = dict(
                id=action,
                version=1,
                payload=dict(person="A", contract="TD", date=20260105, action=action),
            )
            result = client("send", route="enbek", rows=[row])
            self.assertEqual(result["deadlines"][0]["due"], limit)
        row["payload"]["action"] = "delete"
        with self.assertRaisesRegex(ValueError, "payloadKind"):
            client("send", route="enbek", rows=[row])

        def entry(c, state="active"):
            return dict(
                organization="KZ", month=202601, person="A", contract=c, state=state
            )

        local = [entry("1"), entry("2"), entry("3", "closed")]
        remote = [entry("2", "closed"), entry("3"), entry("4")]
        r = client("compare", route="enbek", local=local, remote=remote)
        self.assertEqual(
            {x["contract"]: x["action"] for x in r["differences"]},
            {
                "1": "confirmResubmit",
                "2": "reviewTermination",
                "3": "reviewTermination",
                "4": "restoreCandidate",
            },
        )
        self.assertEqual(r["restore"], [entry("4")])
        remote[0]["organization"] = "other"
        with self.assertRaisesRegex(ValueError, "contractScope"):
            client("compare", route="enbek", local=local, remote=remote)

    def test_payment(self):
        from payroll_api import signature_key

        send = self.allow("director", ["send/bank"])
        peer = self.allow("bank", ["answer/bank"])
        row = dict(
            id="x",
            version=1,
            payload=dict(document="pay", beneficiary="employee", amount=100),
        )

        def pay():
            return send("send", route="bank", rows=[row])

        key = signature_key("KZ", 202601, row, 1)
        base = dict(
            id="s1",
            signer="director",
            certValid=True,
            revoked=False,
            authorized=True,
            biometric=True,
            method="eMobile",
            signed=20260712,
            validTo=20271231,
            rootAuthority=True,
        )
        self.api.evidence = {key: dict(base, revoked=True)}
        with self.assertRaisesRegex(ValueError, "invalidSignature"):
            pay()
        self.api.evidence[key] = base
        msg = pay()["rows"][0]
        peer(
            "answer",
            route="bank",
            answers=[dict(msg, status="rejected", receipt="R", code="temporary")],
        )
        with self.assertRaisesRegex(ValueError, "signatureRequired"):
            pay()
        self.api.evidence[signature_key("KZ", 202601, row, 2)] = dict(base, id="s2")
        self.assertEqual(pay()["rows"][0]["attempt"], 2)

    def test_signature_change(self):
        s = dict(
            id="s1",
            signer="director",
            certValid=True,
            revoked=False,
            authorized=True,
            biometric=True,
            method="eMobile",
            signed=20260711,
            validTo=20261231,
            rootAuthority=False,
        )

        def check(**kw):
            return evaluate(
                "signatureCheck",
                actor="director",
                evidence=dict(s, **kw),
                today=20261201,
            )

        self.assertEqual(check()["law"], "370")
        self.assertEqual(check(signed=20260712, rootAuthority=True)["law"], "255")
        for case in [
            dict(signed=20260712),
            dict(biometric=False),
            dict(validTo=20261130),
            dict(authorized=False),
            dict(signer="delegate"),
        ]:
            with self.assertRaisesRegex(ValueError, "invalidSignature"):
                check(**case)


class Deductions(unittest.TestCase):
    def test_enforcement_and_partial(self):
        from test_extras import collect, line
        from payslips import book, render

        x = packet()
        x["register"]["employees"][0]["ledger"]["months"][0]["collection"] = collect(
            line("A", "alimony", children=1)
        )
        fact = dict(
            id="pay",
            kind="external",
            part="1",
            amount=10000000,
            date=20260203,
            receipt="doc",
        )
        x["profiles"][0]["execution"] = dict(
            day=5,
            asOf=20260205,
            events=[
                fact,
                dict(
                    fact,
                    id="return",
                    kind="return",
                    reference="pay",
                    amount=2000000,
                    receipt="r",
                ),
            ],
        )
        b = book(x)
        row = b["slips"][1]
        self.assertEqual(
            (row["net"], row["paid"], row["balance"]), (17820000, 8000000, 9820000)
        )
        html = render(b, "ru", row)
        self.assertIn("ref-A", html)
        self.assertIn("59400.00", html)
        self.assertEqual(b["totals"]["balance"], 41500000)
        x["profiles"][1]["execution"] = x["profiles"][0]["execution"]
        with self.assertRaisesRegex(ValueError, "duplicateExecution"):
            book(x)


class HTTP(Fixture):
    def test_wire(self):
        import io
        import json
        from wsgiref.util import setup_testing_defaults

        self.allow("hr", ["send/hcm.time"])
        token = hashlib.sha256(b"hr").hexdigest()
        data = json.dumps(
            dict(
                op="send",
                organization="KZ",
                month=202601,
                route="hcm.time",
                rows=[dict(id="1", version=1, payload=ROUTES["hcm.time"])],
            )
        )

        def post(body, credential):
            env = {}
            setup_testing_defaults(env)
            env.update(
                PATH_INFO="/v1/payroll",
                REQUEST_METHOD="POST",
                HTTP_AUTHORIZATION="Bearer " + credential,
                CONTENT_TYPE="application/json",
                CONTENT_LENGTH=str(len(body)),
                **{"wsgi.input": io.BytesIO(body.encode())},
            )
            results = []
            raw = b"".join(self.api(env, lambda s, h: results.append((s, dict(h)))))
            self.assertEqual(results[0][1]["Cache-Control"], "no-store")
            self.assertNotIn(token, raw.decode())
            return results[0][0][:3], json.loads(raw)

        self.assertEqual(post(data, "wrong")[0], "403")
        self.assertEqual(post('{"op":"send","op":"answer"}', token)[0], "400")
        self.assertEqual(post(data, token)[1]["send"], ["1"])
        self.assertEqual(post(data, token)[1]["send"], [])
        self.assertNotIn(token.encode(), self.path.read_bytes())


class PublicInstitution(unittest.TestCase):
    def test_form_405(self):
        from payslips import book, render

        for day, edition in [
            (20230131, "390"),
            (20240806, "390"),
            (20240807, "474"),
            (20250508, "474"),
            (20250509, "187"),
            (20260630, "187"),
            (20260701, "386"),
        ]:
            data = packet(day // 100)
            data["memoDate"] = day
            b = book(data)
            memo = b["form405"]
            self.assertEqual(memo["edition"], edition)
            pairs = {(x["debit"], x["credit"]): x["amount"] for x in memo["lines"]}
            self.assertEqual(pairs["7010", "3241"], 70000000)
            self.assertEqual(pairs["3241", "3142"], 7000000)
            self.assertEqual(
                pairs.get(("7032", "3144"), 0),
                0 if edition == "390" else b["totals"]["opvr"],
            )
            self.assertEqual(bool(memo["unmapped"]), day == 20240806)
            self.assertIn("3241", render(b, "kk"))


class Demo(unittest.TestCase):
    def test_demo(self):
        import json
        import subprocess

        result = json.loads(
            subprocess.check_output([sys.executable, ROOT / "examples/gateway_demo.py"])
        )
        self.assertEqual(result["balance"], 45440000)
        self.assertTrue(result["issued"])
        self.assertEqual(result["resend"], ["B"])
        self.assertEqual(result["edition"], "386")


class Editions(unittest.TestCase):
    def test_every_month_and_language(self):
        import calendar
        import re
        from payslips import book, render
        from lean_bridge import rule

        for year in range(2023, 2028):
            for month in range(1, 13):
                ym = year * 100 + month
                with self.subTest(month=ym):
                    data = packet(ym)
                    data["memoDate"] = ym * 100 + calendar.monthrange(year, month)[1]
                    result = book(data)
                    total = result["totals"]
                    self.assertEqual(total["gross"], 70000000)
                    self.assertEqual(total["gross"] - total["withheld"], total["net"])
                    self.assertEqual(total["balance"] + total["paid"], total["net"])
                    for scope in [None, *result["slips"]]:
                        amounts = [
                            re.findall(
                                r"<td>(-?\d+\.\d\d)</td>", render(result, lang, scope)
                            )
                            for lang in ("ru", "kk", "en")
                        ]
                        self.assertTrue(amounts[0])
                        self.assertEqual(amounts[0], amounts[1])
                        self.assertEqual(amounts[0], amounts[2])
                    payload = dict(person="P", date=ym * 100 + 1, minutes=480)
                    checks = rule(
                        "routeCheck",
                        dict(route="hcm.time", month=ym, rows=[dict(payload=payload)]),
                    )
                    self.assertEqual(checks["deadlines"], [])

    def test_reject_before_start(self):
        from payslips import book

        with self.assertRaises(ValueError):
            book(packet(202212))
        with self.assertRaises(ValueError):
            evaluate("routeCheck", route="hcm.time", month=202212, rows=[])
