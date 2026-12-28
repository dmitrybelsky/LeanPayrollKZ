"""P81–P82 through public rules and signed package interfaces."""

import unittest
from test_p45_p57 import cli, rule
from test_p67_p68 import approval, book_input


class ReportHistory(unittest.TestCase):
    def test_first_issue_is_one_even_on_replacement_address(self):
        for y in range(2023, 2028):
            a = approval(y)
            b = cli(["app/payslips.py"], book_input(y))
            i = a["items"][0]
            i.update(attempt=456)
            with self.assertRaisesRegex(ValueError, "reportAttempt"):
                rule("reportRelease", approval=a, book=b, archive=a["archive"])
            i.update(attempt=1)
            a["mandates"][0].update(revokedOn=i["sent"])
            with self.assertRaisesRegex(ValueError, "invalidMandate"):
                rule("reportRelease", approval=a, book=b, archive=a["archive"])

    def test_only_a_returned_attempt_allows_another(self):
        for y in range(2023, 2028):
            a = approval(y)
            b = cli(["app/payslips.py"], book_input(y))

            def release():
                return rule("reportRelease", approval=a, book=b, archive=a["archive"])

            for i in a["items"][:2]:
                previous = dict(
                    attempt=1,
                    sent=i["sent"],
                    returnedOn=i["sent"],
                    status="returned",
                    previous="",
                    receipt="bounce-" + i["id"],
                    sentReceipt="send-" + i["id"],
                    authority=i["authority"],
                    address=i["address"],
                    channel=i["channel"],
                    recipient=i["recipient"],
                )
                i.update(history=[previous], attempt=2)
            self.assertEqual(release()["items"][0]["attempt"], 2)
            for change in [
                dict(attempt=3),
                dict(receipt="bounce-slip"),
                dict(sentReceipt="bounce-income"),
                dict(address="other"),
                dict(returnedOn=y * 10000 + 801),
                dict(status="received"),
                dict(previous="bad"),
            ]:
                i["history"] = [dict(previous, **change)]
                with self.subTest(year=y, change=change), self.assertRaises(ValueError):
                    release()

    def test_bounced_slip_can_change_address_on_revocation_day_only_with_new_grant(
        self,
    ):
        a = approval()
        b = cli(["app/payslips.py"], book_input())
        i = a["items"][0]
        old = a["mandates"][0]
        previous = dict(
            attempt=1,
            sent=20260731,
            returnedOn=20260801,
            status="returned",
            previous="",
            sentReceipt="S1",
            receipt="R1",
            authority=old["id"],
            address=i["address"],
            channel=i["channel"],
            recipient=i["recipient"],
        )
        new = dict(old, id="new", address="replacement@example.org", start=20260801)
        a["mandates"].append(new)
        old["revokedOn"] = 20260801
        i.update(attempt=2, history=[previous], sent=20260801)

        def release():
            return rule("reportRelease", approval=a, book=b, archive=a["archive"])

        with self.assertRaisesRegex(ValueError, "invalidMandate"):
            release()
        i.update(authority="new", address=new["address"])
        self.assertEqual(release()["items"][0]["address"], new["address"])
        a["catalog"][0]["required"].append("gross")
        with self.assertRaisesRegex(ValueError, "invalidLayout"):
            release()


def issue_for(dispatch):
    from copy import deepcopy

    latest = {
        k: dispatch[k]
        for k in [
            "organization",
            "month",
            "run",
            "version",
            "archive",
            "snapshot",
            "release",
            "revision",
        ]
    }
    return deepcopy(
        dict(
            latest=latest,
            prior=[],
            catalog=dispatch["catalog"],
            mandates=dispatch["mandates"],
            dispatches=[
                dict(item=i, sentReceipt="sent-" + i["id"], previous="")
                for i in dispatch["items"]
            ],
        )
    )


def quarter(y):
    from copy import deepcopy

    scope = dict(
        organization="KZ",
        base="BASE",
        snapshot="S",
        release="3",
        quarter=f"{y}-Q4",
        asOf=y * 10000 + 1231,
    )
    artifacts = {
        v: k * 64
        for k, v in zip(
            "abcdef",
            [
                "config",
                "snapshot",
                "payments",
                "balances",
                "declaration",
                "additional1",
            ],
        )
    }
    template = dict(
        year=y,
        format="sono" if y < 2026 else "isna",
        edition="33.142" if y < 2026 else f"schema-{y}",
        sha256="1" * 64,
    )
    cells = {
        f"200.0{i}": [dict(line=f"200.0{i}.001", slot="I", value="0")] for i in range(7)
    }
    for code, slot in [("200.02", "Z"), ("200.05", "H"), ("200.06", "E")]:
        cells[code] = [dict(line=code, row=1, slot=slot, value="0")]
    cells["200.00"][0]["value"] = "12"
    coverage = {
        k: dict(
            compared=1, missing=0, different=0, unsupported=0, status="matchedCells"
        )
        for k in cells
    }
    app = dict(
        required=list(cells),
        outsidePeriod=[],
        notApplicable=[],
        conflicts=[],
        missingRequired=[],
        incompleteRequired=[],
        unconfirmed=[],
    )
    versions = [
        dict(
            role=name,
            sha256=artifacts[name],
            previous=prev,
            receipt=str(n),
            status="accepted",
            signedOn=(y + 1) * 10000 + 101,
        )
        for n, (name, prev) in enumerate(
            [("declaration", ""), ("additional1", artifacts["declaration"])]
        )
    ]
    proof = dict(
        scope=scope,
        manifest="0" * 64,
        revision=2,
        artifacts=artifacts,
        template=template,
        cells=cells,
        applicability=app,
        submissions=versions,
    )
    if y == 2027:
        proof["priorTemplate"] = dict(
            year=2026, format="isna", edition="schema-2026", sha256="2" * 64
        )
    report = dict(
        status="review",
        scope=scope,
        manifestSHA256="0" * 64,
        artifacts=artifacts,
        evidence="export",
        acceptanceVerified=True,
        templateVerified=True,
        applicableSectionsMatch=True,
        payroll=dict(status="matched"),
        settlement=dict(status="matched"),
        carry=dict(status="noEvidence"),
        warnings=["additionalReturnReview"],
        declaration=dict(
            coverage=coverage,
            applicability=app,
            compared=7,
            amendments=[dict(revision=1, cells=1)],
            status="review",
        ),
    )
    receipt = dict(
        id="1",
        revision=2,
        signedOn=(y + 1) * 10000 + 101,
        submissions=versions,
        status="accepted",
    )
    proof["months"] = []
    bridge = dict(
        cells=cells, computedCells=deepcopy(cells), contracts=[], accounts=[], request=dict(quarter=scope["quarter"])
    )
    for m in [10, 11, 12]:
        wage = dict(person="A", contract="C", department="D", gross=120, net=100)
        paid = dict(person="A", contract="C", net=100, paid=95, returned=5)
        proof["months"].append(dict(month=y * 100 + m, payroll=[wage], balances=[paid]))
        bridge["contracts"].append(dict(wage, organization="KZ", period=f"{y}-{m}"))
        bridge["accounts"].append(
            dict(
                person="A",
                period=f"{y}-{m}",
                net=100,
                paid=100,
                returned=5,
                due=5,
                overpaid=0,
            )
        )
    return dict(
        report=report,
        receipt=receipt,
        template=template,
        bridge=bridge,
        dossier=deepcopy(proof),
    )


class Filing(unittest.TestCase):
    def test_six_annexes_zero_and_independent_receipt(self):
        for y in range(2023, 2028):
            d = quarter(y)
            r = rule("filingDossier", **d)
            self.assertTrue(r["verified"], r)
            self.assertEqual(r["cells"], 7)
            self.assertEqual(r["resolvedWarnings"], ["additionalReturnReview"])
            d["bridge"]["cells"]["200.05"].clear()
            self.assertFalse(rule("filingDossier", **d)["verified"])

    def test_zero_correction_needs_full_sequence_and_own_template(self):
        for change in [
            "draft",
            "unsigned",
            "older",
            "year",
            "sameUid",
            "sameBytes",
            "format",
            "base",
            "rev",
            "version",
            "file",
            "chain",
            "parent",
            "duplicate",
            "rejected",
            "notClosed",
            "unsignedPayment",
            "synthetic",
        ]:
            d = quarter(2027)
            p, r = d["dossier"], d["report"]
            if change == "draft":
                r["warnings"].append("unverifiedCorrections")
            if change == "synthetic":
                r["evidence"] = "synthetic"
            if change == "unsigned":
                r["acceptanceVerified"] = False
            if change == "older":
                r["templateVerified"] = False
            if change == "year":
                p["template"]["year"] = 2026
            if change == "sameUid":
                p["priorTemplate"]["edition"] = "schema-2027"
            if change == "sameBytes":
                p["priorTemplate"]["sha256"] = "1" * 64
            if change == "format":
                p["template"]["format"] = d["template"]["format"] = "sono"
            if change == "base":
                p["scope"]["base"] = "other"
            if change == "rev":
                p["revision"] += 1
            if change == "version":
                d["receipt"]["revision"] += 1
            if change == "file":
                p["artifacts"]["snapshot"] = "9" * 64
            if change == "chain":
                d["receipt"]["submissions"].pop()
            if change == "parent":
                for x in [p, d["receipt"]]:
                    x["submissions"][1]["previous"] = "3" * 64
            if change == "duplicate":
                for x in [p, d["receipt"]]:
                    x["submissions"][0]["receipt"] = "1"
            if change == "rejected":
                d["receipt"]["status"] = "rejected"
            if change == "notClosed":
                r["settlement"]["status"] = "different"
            if change == "unsignedPayment":
                r["applicableSectionsMatch"] = False
            with self.subTest(change=change):
                self.assertFalse(rule("filingDossier", **d)["verified"])

    def test_wrong_person_or_month_before_current_cannot_pass(self):
        for change in [
            "person",
            "month",
            "return",
            "contract",
            "missing",
            "duplicate",
            "period",
            "cutoff",
        ]:
            d = quarter(2023)
            months = d["dossier"]["months"]
            b = d["bridge"]
            if change == "person":
                b["accounts"][0]["person"] = "B"
            if change == "month":
                months[1]["month"] = 202301
            if change == "return":
                months[0]["balances"][0]["returned"] = 0
            if change == "contract":
                b["contracts"][0]["contract"] = "X"
            if change == "missing":
                months.pop(0)
            if change == "duplicate":
                months.append(months[1])
            if change == "period":
                b["request"]["quarter"] = "2023-Q1"
            if change == "cutoff":
                for k in ["report", "dossier"]:
                    d[k]["scope"]["asOf"] = 20231230
            with self.subTest(change=change):
                self.assertFalse(rule("filingDossier", **d)["verified"])

    def test_no_promotion_after_mixed_sources_or_unexplained_gap(self):
        for case in [
            "annex",
            "unused",
            "conflict",
            "carry",
            "different",
            "unauthorized",
            "amendment",
            "zeroKey",
        ]:
            d = quarter(2026)
            r = d["report"]
            if case == "annex":
                r["declaration"]["coverage"]["200.05"]["different"] = 1
            if case == "unused":
                r["warnings"].append("incompleteSectionCoverage")
            if case == "conflict":
                r["declaration"]["applicability"]["unconfirmed"] = ["200.05"]
            if case == "carry":
                r["carry"]["status"] = "different"
            if case == "different":
                r["status"] = "different"
            if case == "unauthorized":
                r["declaration"]["sourceIssues"] = ["invalid"]
            if case == "amendment":
                r["declaration"]["amendments"][0]["cells"] = 0
            if case == "zeroKey":
                d["dossier"]["cells"]["200.06"][0]["slot"] = "III"
            with self.subTest(case=case):
                self.assertFalse(rule("filingDossier", **d)["verified"])

    def test_future_layout_is_not_confirmed_by_relabelling_the_year(self):
        d = quarter(2027)
        d["report"]["warnings"].append("transitional2027Using2026Layout")
        self.assertFalse(rule("filingDossier", **d)["verified"])

    def test_missing_section_needs_independent_exclusion(self):
        d = quarter(2024)
        r = d["report"]
        r["warnings"].append("incompleteSectionCoverage")
        r["declaration"]["compared"] -= 1
        r["declaration"]["coverage"]["200.04"].update(compared=0, status="noEvidence")
        d["dossier"]["cells"]["200.04"] = []
        d["bridge"]["cells"]["200.04"] = []
        d["bridge"]["computedCells"]["200.04"] = []
        self.assertFalse(rule("filingDossier", **d)["verified"])
        for a in [d["dossier"], r["declaration"]]:
            a["applicability"]["required"].remove("200.04")
            a["applicability"]["notApplicable"].append("200.04")
        result = rule("filingDossier", **d)
        self.assertTrue(result["verified"], result)
        self.assertTrue(result["decision"]["endToEnd"])
        self.assertEqual(result["decision"]["warnings"], [])
        self.assertIn("incompleteSectionCoverage", result["resolvedWarnings"])
        for entry in [d["receipt"], d["dossier"]]:
            entry["submissions"][0]["signedOn"] = 20240101
        self.assertFalse(rule("filingDossier", **d)["verified"])

    def test_public_chain_observes_every_annex_without_accepting_demo(self):
        from hashlib import sha256
        from test_payroll import ROOT

        for y, count in [
            (2023, 123),
            (2024, 134),
            (2025, 134),
            (2026, 134),
            (2027, 134),
        ]:
            path = ROOT / f"examples/chain200/{y}/manifest.json"
            r = cli(
                [
                    "app/chain200.py",
                    str(path),
                    "--pin",
                    sha256(path.read_bytes()).hexdigest(),
                    "--dossier",
                ],
                {},
            )
            self.assertEqual(r["dossier"]["cells"], count)
            self.assertEqual(len(r["dossier"]["sections"]), 7)
            self.assertFalse(r["dossier"]["verified"])
            self.assertFalse(r["endToEnd"])
            self.assertEqual(r["dossier"]["reason"], "missingDossier")


class Preflight(unittest.TestCase):
    def test_prepare_checks_last_version_and_address_before_writing(self):
        from tempfile import TemporaryDirectory
        from pathlib import Path
        from test_p58_p71 import put

        for case in ["stale", "revoked", "address", "history", "ok"]:
            with self.subTest(case=case), TemporaryDirectory() as folder:
                p = Path(folder)
                a = approval()
                a["archive"] = put(p / "archive.json", book_input())
                pin = put(p / "approval.json", a)
                issue = issue_for(a)
                issue.pop("dispatches")
                issue["prior"] = []
                policy = dict(reportPin=pin, reportIssue=issue)
                if case == "stale":
                    issue["latest"]["version"] = 2
                if case == "revoked":
                    policy["reportRevocations"] = [
                        dict(authority="income", revokedOn=a["approvedOn"])
                    ]
                if case == "address":
                    issue["mandates"][1]["address"] = "other"
                if case == "history":
                    issue["prior"] = [
                        dict(
                            kind="income",
                            person="B",
                            recipient="B",
                            language="kk",
                            receipt="already",
                        )
                    ]
                anchor = put(
                    p / "trust",
                    dict(asOf=20260731, environment="production", policy=policy),
                )
                result = cli(
                    [
                        "app/assurance.py",
                        "prepare-reports",
                        str(p),
                        "--pin",
                        pin,
                        "--trust",
                        str(p / "trust"),
                        "--trust-pin",
                        anchor,
                        "--as-of",
                        "20260731",
                    ],
                    {},
                )
                if case == "ok":
                    self.assertTrue(result["matched"], result)
                else:
                    self.assertIn("error", result)
                self.assertEqual((p / "0.html").exists(), case == "ok")
