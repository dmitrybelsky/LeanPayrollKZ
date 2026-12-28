"""Local ZUP replay via the public JSON and CSV reports."""

from shutil import copytree
from test_treaty_cash import SAMPLE, act, split
from test_zup_v4 import Period, edit


def service(scope, doc):
    return next(x for x in scope["unified"]["services"] if x["document"] == doc)


def payment(events, key):
    return next(x for x in events["payments"] if x["id"] == key)


def treaty(flows, doc):
    return next(x for x in flows["services"] if x["act"]["document"] == doc)["terms"][
        "treaty"
    ]


def renew(root, y):
    def first(f):
        treaty(f, f"E{y}").update(validThrough=y * 10000 + 630)

    def second(s):
        service(s, f"E{y}")["certificates"] = [
            dict(
                certificate=f"EXT{y}",
                country="UZ",
                validFrom=y * 10000 + 701,
                validThrough=y * 10000 + 1231,
                received=y * 10000 + 705,
                review="decision-R",
            )
        ]

    edit(root, "flows", first)
    edit(root, "scope", second)


class Profile(Period):
    def setUp(self):
        super().setUp()
        copytree(SAMPLE, self.root, dirs_exist_ok=True)
        for y in [2025, 2026]:
            split(self.root, y)
            renew(self.root, y)

    def test_renewal_for_second_payment(self):
        r = self.check()
        self.assertEqual(
            r.get("status"), "matched", str(r.get("cashDifferences", r))[:220]
        )
        for y in [2025, 2026]:
            legs = act(r, f"E{y}")["cashTax"]["entries"]
            self.assertEqual([x["certificate"] for x in legs], ["CERT", f"EXT{y}"])
            self.assertEqual([x["ipn"] for x in legs], [0, 0])

    def test_overlapping_certificates_require_reference(self):
        edit(
            self.root,
            "flows",
            lambda f: treaty(f, "E2026").update(validThrough=20260715),
        )
        self.assertIn("ambiguousCertificate", self.check()["error"])
        edit(
            self.root,
            "events",
            lambda e: payment(e, "B2026").update(certificateRef="EXT2026"),
        )
        self.assertEqual(self.check()["status"], "matched")
        edit(
            self.root,
            "events",
            lambda e: payment(e, "A2026").update(certificateRef="EXT2026"),
        )
        self.assertIn("certificateReference", self.check()["error"])

    def test_late_renewal_not_original_controls_relief(self):
        edit(
            self.root,
            "scope",
            lambda s: service(s, "E2025")["certificates"][0].update(received=20250720),
        )
        edit(
            self.root,
            "events",
            lambda e: payment(e, "B2025").update(ipn=1200000, amount=4800000),
        )
        a = act(self.check(), "E2025")
        self.assertEqual((a["ipn"], a["cashTax"]["pendingRelief"]), (1200000, 1200000))
        edit(
            self.root,
            "events",
            lambda e: e.update(
                ipnAdjustments=[
                    dict(
                        act="E2025",
                        id="L",
                        date=20250719,
                        minute=700,
                        original="B2025",
                        action="relief",
                        ipn=-1200000,
                        document="D",
                        reason="certificate",
                        approvedBy="M",
                    )
                ]
            ),
        )
        self.assertIn("invalidTaxDecision", self.check()["error"])
        edit(
            self.root, "events", lambda e: e["ipnAdjustments"][0].update(date=20250720)
        )
        self.assertEqual(act(self.check(), "E2025")["balance"], 1200000)

    def test_third_certificate_at_year_boundary(self):
        def add(s):
            service(s, "E2025")["certificates"].append(
                dict(
                    certificate="NEXT",
                    country="UZ",
                    validFrom=20260101,
                    validThrough=20261231,
                    received=20260101,
                    review="new",
                )
            )

        edit(self.root, "scope", add)
        edit(self.root, "events", lambda e: payment(e, "B2025").update(date=20260101))
        r = self.check()
        self.assertEqual(r.get("status"), "matched", str(r)[:100])
        self.assertEqual(
            act(r, "E2025")["cashTax"]["entries"][-1]["certificate"], "NEXT"
        )

    def test_country_switch_does_not_inherit_benefits(self):
        edit(
            self.root,
            "scope",
            lambda s: service(s, "E2025")["certificates"][0].update(country="CN"),
        )
        self.assertIn("invalidCertificate", self.check()["error"])


def periods(root, y, opening=0, back=False):
    start = y * 10000
    segments = [
        dict(
            first=start + 101, last=start + 630, tax="nonresident", document=f"NR-{y}"
        ),
        dict(
            first=start + 701,
            last=start + (731 if back else 1231),
            tax="resident",
            document=f"R-{y}",
            priorBase=opening,
        ),
    ]
    if back:
        segments.append(
            dict(
                first=start + 801,
                last=start + 1231,
                tax="nonresident",
                document=f"NR2-{y}",
            )
        )
    for r in segments:
        r.update(person=f"N{y}", approvedBy="M", confirmedOn=r["first"])
    edit(
        root,
        "scope",
        lambda s: s["unified"].setdefault("residencePeriods", []).extend(segments),
    )


class Residence(Period):
    def setUp(self):
        super().setUp()
        copytree(SAMPLE, self.root, dirs_exist_ok=True)
        for y in (2025, 2026):
            split(self.root, y)

    def test_status_is_person_wide_and_preserves_wages(self):
        for y in (2025, 2026):
            periods(self.root, y)
            edit(
                self.root,
                "events",
                lambda e: payment(e, f"B{y}").update(amount=5400000, ipn=600000),
            )
            edit(
                self.root,
                "events",
                lambda e: payment(e, f"D{y}").update(amount=3600000, ipn=400000),
            )
        r = self.check()
        self.assertEqual(r.get("cashDifferences"), [], str(r)[:140])
        for y in (2025, 2026):
            a = act(r, f"E{y}")
            f = act(r, f"F{y}")
            self.assertEqual(
                (a["ipn"], f["ipn"], a["balance"], f["balance"]), (600000, 800000, 0, 0)
            )
            self.assertEqual(f["cashTax"]["entries"][1]["priorBase"], 6000000)
            self.assertEqual(f["cashTax"]["entries"][1]["residence"], "resident")
        self.assertEqual(
            next(x for x in r["rows"] if x["contract"] == "EMP")["ipn"], 3000000
        )

    def test_2026_threshold_carries_across_acts(self):
        periods(self.root, 2026, 3676250000 - 3000000)
        edit(
            self.root,
            "events",
            lambda e: payment(e, "B2026").update(amount=5250000, ipn=750000),
        )
        edit(
            self.root,
            "events",
            lambda e: payment(e, "D2026").update(amount=3400000, ipn=600000),
        )
        r = self.check()
        self.assertEqual(r["cashDifferences"], [])
        self.assertEqual(act(r, "E2026")["ipn"], 750000)
        self.assertEqual(act(r, "F2026")["ipn"], 1000000)

    def test_nonresident_returns_at_boundary(self):
        periods(self.root, 2025, back=True)
        edit(
            self.root,
            "events",
            lambda e: payment(e, "B2025").update(amount=5400000, ipn=600000),
        )
        r = self.check()
        self.assertEqual(r["cashDifferences"], [])
        self.assertEqual(
            act(r, "F2025")["cashTax"]["entries"][-1]["residence"], "nonresident"
        )

    def test_other_income_and_deduction_require_evidence(self):
        periods(self.root, 2026, 3676250000 - 3000000)
        edit(
            self.root,
            "events",
            lambda e: payment(e, "B2026").update(
                externalBase=3000000, deduction=1000000, ipn=750000, amount=5250000
            ),
        )
        self.assertIn("baseEvidence", self.check()["error"])
        edit(
            self.root, "events", lambda e: payment(e, "B2026").update(baseEvidence="D")
        )
        r = self.check()
        self.assertEqual(act(r, "E2026")["ipn"], 750000)
        self.assertEqual(
            act(r, "F2026")["cashTax"]["entries"][-1]["priorBase"], 3681250000
        )

    def test_period_gap_and_overlap(self):
        periods(self.root, 2026)
        edit(
            self.root,
            "scope",
            lambda s: s["unified"]["residencePeriods"][-1].update(first=20260716),
        )
        self.assertEqual(self.check()["error"], "residenceGap")
        edit(
            self.root,
            "scope",
            lambda s: s["unified"]["residencePeriods"][-1].update(first=20260630),
        )
        self.assertEqual(self.check()["error"], "residenceOverlap")


def rate(code, day, kind, n, currency="USD", nominal=1):
    return dict(
        id=code,
        currency=currency,
        date=day,
        kind=kind,
        numerator=n,
        denominator=1,
        nominal=nominal,
        source="synthetic",
    )


def forex(root, y):
    d = y * 10000

    def scope(s):
        u = s["unified"]
        service(s, f"F{y}")["foreignFee"] = dict(
            currency="USD", scale=100, minor=12000, bookRate=f"BOOK{y}"
        )
        kind = "market" if y == 2025 else "official"
        u.setdefault("fxRates", []).extend(
            [
                rate(f"BOOK{y}", d + 612, "book", 500),
                rate(f"C{y}", d + (627 if y == 2025 else 628), kind, 510),
                rate(f"D{y}", d + (731 if y == 2025 else 801), kind, 490),
            ]
        )

    edit(root, "scope", scope)

    def events(e):
        payment(e, f"C{y}").update(
            currency="USD",
            foreignGross=4000,
            foreignNet=3200,
            amount=1632000,
            ipn=408000,
        )
        payment(e, f"D{y}").update(
            currency="USD",
            foreignGross=8000,
            foreignNet=6400,
            amount=3136000,
            ipn=784000,
        )

    edit(root, "events", events)


class Currency(Period):
    def setUp(self):
        super().setUp()
        copytree(SAMPLE, self.root, dirs_exist_ok=True)
        for y in [2025, 2026]:
            split(self.root, y)
            forex(self.root, y)

    def test_2025_last_workday_2026_payment_day(self):
        r = self.check()
        self.assertIn("rows", r, str(r)[:180])
        self.assertEqual(r["cashDifferences"], [])
        for y in (2025, 2026):
            a = act(r, f"F{y}")
            self.assertEqual(
                (a["gross"], a["taxable"], a["ipn"], a["paid"], a["balance"]),
                (6000000, 5960000, 1192000, 4768000, 0),
            )
            self.assertEqual(a["fxDifference"], -40000)
            legs = a["cashTax"]["entries"]
            self.assertEqual(
                [x["fx"]["date"] for x in legs],
                [20250627, 20250731] if y == 2025 else [20260628, 20260801],
            )
        self.assertEqual(
            (r["totals"]["fxDifference"], r["totals"]["closing"]), (-80000, 0)
        )

    def test_january_payment_uses_new_year_rule_for_old_act(self):
        edit(
            self.root,
            "scope",
            lambda s: next(
                q for q in s["unified"]["fxRates"] if q["id"] == "D2025"
            ).update(kind="official", date=20260101),
        )
        edit(self.root, "events", lambda e: payment(e, "D2025").update(date=20260101))
        r = self.check()
        self.assertEqual(r.get("cashDifferences"), [], str(r)[:120])
        self.assertEqual(
            act(r, "F2025")["cashTax"]["entries"][-1]["fx"]["kind"], "official"
        )

    def test_invalid_and_duplicate_quotes(self):
        edit(
            self.root,
            "scope",
            lambda s: s["unified"]["fxRates"].append(
                dict(s["unified"]["fxRates"][0], id="new")
            ),
        )
        self.assertEqual(self.check()["error"], "duplicateQuote")
        edit(
            self.root,
            "scope",
            lambda s: s["unified"]["fxRates"][-1].update(denominator=0),
        )
        self.assertEqual(self.check()["error"], "invalidQuote")

    def test_rate_must_match_calendar_and_kind(self):
        edit(
            self.root,
            "scope",
            lambda s: next(
                q for q in s["unified"]["fxRates"] if q["id"] == "C2025"
            ).update(date=20250628),
        )
        self.assertIn("missingQuote USD 20250627", self.check()["error"])

    def test_rational_nominal(self):
        edit(
            self.root,
            "scope",
            lambda s: [
                q.update(numerator=q["numerator"] * 300, nominal=100, denominator=3)
                for q in s["unified"]["fxRates"]
            ],
        )
        r = self.check()
        self.assertEqual(act(r, "F2026")["taxable"], 5960000)
        self.assertEqual(r["cashDifferences"], [])

    def test_wrong_book_rate(self):
        edit(
            self.root,
            "scope",
            lambda s: s["unified"]["fxRates"][0].update(numerator=501),
        )
        self.assertEqual(self.check()["error"], "fxAgreement")

    def test_prior_rate_not_silently_replaced(self):
        pin = self.run_cli("--inventory")["sha256"]
        before = self.root / "prior"
        copytree(self.root, before, ignore=lambda *_: ["prior"])
        for k in ["scope", "bank", "registers", "flows"]:
            edit(self.root, k, lambda x: x.update(snapshot="S2", revision=2))
        edit(
            self.root,
            "scope",
            lambda s: s["unified"]["fxRates"][1].update(source="changed"),
        )
        self.assertEqual(
            self.check("--prior", str(before), "--prior-pin", pin).get("error"),
            "changedCashEvidence",
        )

    def test_foreign_return_and_reissue_have_own_rates(self):
        def rates(s):
            s["unified"]["fxRates"] += [
                rate("RET", 20260804, "official", 520),
                rate("SEND", 20260805, "official", 530),
            ]

        edit(self.root, "scope", rates)

        def add(e):
            e["payments"].append(
                dict(
                    person="N2026",
                    contract="H2026",
                    month=202606,
                    act="F2026",
                    id="RET",
                    operation="RT",
                    date=20260804,
                    minute=600,
                    kind="return",
                    amount=832000,
                    foreignNet=1600,
                    currency="USD",
                    original="D2026",
                )
            )

        edit(self.root, "events", add)
        r = self.check()
        self.assertIn("rows", r, str(r)[:100])
        a = act(r, "F2026")
        self.assertEqual(
            (a["balance"], a["ipn"], a["fxDifference"]), (784000, 1192000, -88000)
        )
        edit(
            self.root,
            "events",
            lambda e: e["payments"].append(
                dict(
                    person="N2026",
                    contract="H2026",
                    month=202606,
                    act="F2026",
                    id="AGAIN",
                    operation="AG",
                    date=20260805,
                    minute=600,
                    kind="credit",
                    amount=848000,
                    foreignNet=1600,
                    currency="USD",
                    reissueOf="RET",
                )
            ),
        )
        a = act(self.check(), "F2026")
        self.assertEqual(
            (a["balance"], a["ipn"], a["fxDifference"]), (0, 1192000, -24000)
        )

    def test_resident_fx_requires_approved_basis(self):
        periods(self.root, 2026)
        self.assertEqual(self.check().get("error"), "residentFxReview")
        edit(
            self.root,
            "scope",
            lambda s: s["unified"]["residencePeriods"][-1].update(
                fxBasis="book", fxDecision="DEC"
            ),
        )
        edit(
            self.root,
            "events",
            lambda e: payment(e, "D2026").update(
                amount=3520000, foreignNet=7184, ipn=400000
            ),
        )
        self.assertEqual(self.check().get("error"), "fxTransfer")

    def test_resident_fx_approved_book_base_differs_from_transfer(self):
        periods(self.root, 2026)

        def approve(s):
            u = s["unified"]
            u["residencePeriods"][-1].update(fxBasis="book", fxDecision="DEC")
            next(q for q in u["fxRates"] if q["id"] == "D2026").update(numerator=400)

        def pay(e):
            payment(e, "B2026").update(amount=5400000, ipn=600000)
            payment(e, "D2026").update(amount=2800000, foreignNet=7000, ipn=400000)

        edit(self.root, "scope", approve)
        edit(self.root, "events", pay)
        r = self.check()
        self.assertEqual(r.get("cashDifferences"), [], str(r)[:180])
        f = act(r, "F2026")
        self.assertEqual(
            (f["taxable"], f["ipn"], f["fxDifference"], f["balance"]),
            (6040000, 808000, -760000, 0),
        )

    def test_repeated_return_of_reissued_kzt(self):
        def cycle(e):
            for i, kind, amount, extra in [
                ("R", "return", 1000000, dict(original="B2025")),
                ("RE", "credit", 1000000, dict(reissueOf="R")),
                ("R2", "return", 300000, dict(original="RE")),
            ]:
                e["payments"].append(
                    dict(
                        person="N2025",
                        contract="H2025",
                        month=202506,
                        act="E2025",
                        id=i,
                        operation=i,
                        date=20250809,
                        minute=600 + len(e["payments"]),
                        kind=kind,
                        amount=amount,
                        **extra,
                    )
                )

        edit(self.root, "events", cycle)
        r = self.check()
        self.assertIn("rows", r, str(r)[:140])
        self.assertEqual(act(r, "E2025")["balance"], 300000)


def international_example(root):
    for y in (2025, 2026):
        split(root, y)
        renew(root, y)
        forex(root, y)
    periods(root, 2026, back=True)
    edit(
        root, "events", lambda e: payment(e, "B2026").update(amount=5400000, ipn=600000)
    )
    controls = root / "control.csv"
    text = controls.read_text()
    for year, ipn, net, base, paid in [
        (2025, 19920, 180080, 99600, 179680),
        (2026, 25920, 174080, 159600, 173680),
    ]:
        start = f"KZ;D;N{year};H{year};{year}-06;"
        text = text.replace(
            start
            + "200000;0;0;20000;180000;0;0;0;0;0;200000;0;100000;20000;0;180000;0;0;0",
            start
            + f"200000;0;0;{ipn};{net};0;0;0;0;0;200000;0;{base};{ipn};0;{paid};0;0;0",
        )
    controls.write_text(text)
    components = root / "components.csv"
    text = components.read_text()
    for year in (2025, 2026):
        text = text.replace(
            f";F{year};1;act.ipn;12000", f";F{year};1;act.ipn;11920"
        ).replace(f";F{year};1;act.net;48000", f";F{year};1;act.net;48080")
    text = text.replace(";E2026;1;act.ipn;0", ";E2026;1;act.ipn;6000").replace(
        ";E2026;1;act.net;100000", ";E2026;1;act.net;94000"
    )
    components.write_text(text)


class Full(Period):
    def test_combined_csv_evidence(self):
        import subprocess
        import sys

        copytree(SAMPLE, self.root, dirs_exist_ok=True)
        international_example(self.root)
        r = self.check()
        self.assertEqual(r.get("status"), "matched", str(r.get("differences", r))[:220])
        report = subprocess.check_output(
            [
                sys.executable,
                "app/zup_period.py",
                str(self.root),
                "--pin",
                r["sha256"],
                "--csv",
            ],
            cwd=SAMPLE.parents[1],
            text=True,
        )
        for marker in [
            "EXT2025",
            "NR2-2026",
            "R-2026",
            "USD",
            "20250627",
            "20260801",
            "Курсовая разница",
        ]:
            self.assertIn(marker, report)
