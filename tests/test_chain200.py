"""End-to-end report, through the CLI. All amounts in controls are literals."""

import json
import subprocess
import sys
import tempfile
import unittest
from hashlib import sha256
from pathlib import Path

from test_payroll import ROOT

EX = ROOT / "examples"
ORG = "990140000017"
PERSON = "900101300017"


def read(name):
    return json.loads((EX / name).read_text())


def package(year=2023):
    config = read("zup-adapter/config.json")
    config.update(organization=ORG, start=year * 100 + 1, stop=year * 100 + 3)
    emp = config["employees"][0]
    emp["person"] = PERSON
    template = emp["ledger"]["months"][0]
    emp["ledger"]["months"] = [dict(template, month=year * 100 + i) for i in (1, 2, 3)]
    source = read("zup-adapter/snapshot.json")
    doc, reg = source.values()
    opvr, sn, so = {
        2023: (0, 15630, 9450),
        2024: (4500, 15630, 9450),
        2025: (7500, 15540, 13500),
        2026: (10500, 15840, 13500),
        2027: (13500, 15840, 13500),
    }[year]
    for spec in config["sources"]:
        spec.update(expectedRows=3, expectedLines=6 if "table" in spec else 3)
    doc["value"] = [
        dict(doc["value"][0], Ref_Key=f"D{i}", МесяцНачисления=f"{year}-0{i}-01")
        for i in (1, 2, 3)
    ]
    reg["value"] = [
        dict(
            reg["value"][0],
            Recorder=f"D{i}",
            МесяцНачисления=f"{year}-0{i}-01",
            ОПВР=opvr,
            СН=sn,
            СО=so,
            Затраты=309000 + opvr + sn + so,
        )
        for i in (1, 2, 3)
    ]
    q = f"{year}-Q1"
    payments = dict(
        asOf=year * 10000 + 331,
        opening=[],
        corrections=[],
        forms=[dict(quarter=q, confirmed=True)],
        events=[
            dict(
                id=f"P{i}",
                kind="payment",
                date=year * 10000 + i * 100 + 20,
                person=PERSON,
                period=f"{year}-0{i}",
                amount=23760000,
                ipn=2640000,
                opv=3000000,
                paidIncome=30000000,
            )
            for i in (1, 2, 3)
        ],
    )
    balances = dict(
        accounts=[
            dict(
                person=PERSON,
                period=f"{year}-0{i}",
                net=23760000,
                paid=23760000,
                returned=0,
                due=0,
                overpaid=0,
                balance=0,
                ipnPaid=2640000,
                opvPaid=3000000,
                paidIncome=30000000,
            )
            for i in (1, 2, 3)
        ],
        cash={
            f"{year}-0{i}": dict(
                paid=23760000,
                returned=0,
                paidIncome=30000000,
                ipn=2640000,
                opv=3000000,
                remitted=0,
            )
            for i in (1, 2, 3)
        },
    )
    return dict(config=config, snapshot=source, payments=payments, balances=balances)


def bundle(folder, parts):
    config = parts["config"]
    scope = dict(
        base="DEMO",
        organization=config["organization"],
        quarter=parts["payments"]["forms"][0]["quarter"],
        snapshot=config["snapshot"],
        release=config["release"],
        asOf=parts["payments"]["asOf"],
    )
    files = {}
    for role, obj in parts.items():
        raw = (
            obj
            if isinstance(obj, bytes)
            else json.dumps(obj, ensure_ascii=False, indent=2).encode()
        )
        path = folder / (role + (".xml" if raw.startswith(b"<") else ".json"))
        path.write_bytes(raw)
        files[role] = dict(
            scope=scope.copy(), file=path.name, sha256=sha256(raw).hexdigest()
        )
    return dict(product="ZUP-KZ-3.1", evidence="synthetic", files=files)


def report(parts, change=None, rc=1, pinned=True, previous=None):
    with tempfile.TemporaryDirectory() as tmp:
        root = Path(tmp)
        manifest = bundle(root, parts)
        if change:
            change(manifest, root)
        path = root / "manifest.json"
        path.write_text(json.dumps(manifest))
        args = ["--pin", sha256(path.read_bytes()).hexdigest()] if pinned else []
        if previous:
            prev = root / "prior"
            prev.mkdir()
            prior = prev / "manifest.json"
            prior.write_text(json.dumps(bundle(prev, previous)))
            args.extend(
                [
                    "--previous",
                    prior,
                    "--previous-pin",
                    sha256(prior.read_bytes()).hexdigest(),
                ]
            )
        p = subprocess.run(
            [sys.executable, ROOT / "app/chain200.py", path, *args],
            capture_output=True,
            text=True,
            timeout=25,
        )
        if p.returncode != rc or p.stderr:
            raise AssertionError((p.returncode, p.stderr[:420], p.stdout[:440]))
        return json.loads(p.stdout)


def example(year):
    folder = EX / "chain200" / str(year)
    files = json.loads((folder / "manifest.json").read_text())["files"]
    return {
        role: (folder / entry["file"]).read_bytes()
        if role == "declaration"
        else json.loads((folder / entry["file"]).read_text())
        for role, entry in files.items()
    }


class Isna(unittest.TestCase):
    def test_gph_carry_needs_explicit_status_even_for_a_current_employee(self):
        p = example(2026)
        pay = p["payments"]
        pay["opening"].append(
            dict(
                person=PERSON,
                period="2025-12",
                net=23760000,
                opv=3000000,
                ipn=2640000,
                incomeType="contract",
            )
        )
        pay["events"].append(dict(pay["events"][0], id="prior", period="2025-12"))
        self.assertEqual(report(p, rc=2)["error"], "gphStatusRequiresConfirmation")
        self.assertEqual(
            report(p, lambda m, _: m.update(gphStatus="1"), rc=2)["error"],
            "invalidGphStatus",
        )
        for code in ("2", "12"):
            r = report(p, lambda m, _: m.update(gphStatus=code))
            self.assertIn("statusDictionaryReview", r["warnings"])
            self.assertIn(
                dict(line="200.05", status=code, reason="unmatchedPayrollPerson"),
                r["declaration"]["unsupported"],
            )
            self.assertFalse(r["computedCellsMatch"])

    def test_all_sections_with_payments_to_branch_staff(self):
        r = report(example(2026))
        self.assertEqual(r["payroll"]["differences"], [])
        self.assertIn("singleExcessReview", r["warnings"])
        self.assertEqual(r["settlement"]["status"], "matched")
        d = r["declaration"]
        self.assertEqual(d["compared"], 134)
        self.assertEqual(d["differences"], [])
        self.assertTrue(all(x["compared"] for x in d["coverage"].values()))
        self.assertEqual(d["sectionsWithoutEvidence"], [])
        self.assertFalse(r["endToEnd"])
        self.assertFalse(r["filingVerified"])


class Legacy(unittest.TestCase):
    def test_sono_all_six_annexes_with_exact_ep(self):
        p = example(2024)
        r = report(p)
        self.assertEqual(r["payroll"]["differences"], [])
        self.assertEqual(r["settlement"]["differences"], [])
        f = r["declaration"]
        self.assertEqual(f["sectionsWithoutEvidence"], [])
        self.assertEqual(
            f["missing"] + f["unsupported"] + f["differences"] + f["sourceIssues"], []
        )
        self.assertGreater(f["compared"], 120)
        p["declaration"] = p["declaration"].replace(b"89977.50", b"89977.51")
        self.assertEqual(
            str(report(p)["declaration"]["differences"][0]["delta"]), "0.01"
        )


def through(year, q):
    import calendar

    from test_isna import draft
    from test_sono import document, run

    p = package(year)
    count = 3 * q
    end = year * 100 + count
    config = p["config"]
    config["stop"] = end
    months = config["employees"][0]["ledger"]["months"]
    docs, regs = p["snapshot"].values()
    events = p["payments"]["events"]
    p["payments"].update(
        asOf=end * 100 + calendar.monthrange(year, count)[1],
        forms=[dict(quarter=f"{year}-Q{q}", confirmed=True)],
    )
    b = p["balances"]
    for m in range(4, count + 1):
        period = f"{year}-{m:02}"
        months.append(dict(months[0], month=year * 100 + m))
        docs["value"].append(
            dict(docs["value"][0], Ref_Key=f"D{m}", МесяцНачисления=period + "-01")
        )
        regs["value"].append(
            dict(regs["value"][0], Recorder=f"D{m}", МесяцНачисления=period + "-01")
        )
        events.append(
            dict(events[0], date=year * 10000 + m * 100 + 20, period=period, id=f"P{m}")
        )
        b["accounts"].append(dict(b["accounts"][0], period=period))
        b["cash"][period] = next(iter(b["cash"].values()))
    b["movements"] = [dict(e) for e in events]
    for spec in config["sources"]:
        spec.update(
            expectedRows=count, expectedLines=count * (2 if "table" in spec else 1)
        )
    if year < 2026:
        d = document(year, q)
        for code, line in [("00", "001"), ("01", "003")]:
            for i in (1, 2, 3):
                d["forms"][code][0]["fields"][f"field_200_{code}_{line}_{i}"] = 26400
        p["declaration"] = run(d, "--xml").stdout
    else:
        d = draft(year, q)
        d.update(periodType="QUARTER", currencyCode="KZT")
        cell = dict(I=26400, II=26400, III=26400, total=79200)
        d["fnoContent"].update(
            type="fno200",
            application_01={"_003": cell},
            calculatedIndicators={"_001": cell},
        )
        p["declaration"] = d
    return p


class History(unittest.TestCase):
    def test_december_obligation_paid_in_january(self):
        old = through(2025, 4)
        old["payments"]["events"].pop()
        control = old["balances"]
        control["movements"].pop()
        control["accounts"][-1].update(
            paid=0, due=23760000, balance=23760000, ipnPaid=0, opvPaid=0, paidIncome=0
        )
        del control["cash"]["2025-12"]
        now = through(2026, 1)
        debt = dict(
            person=PERSON,
            period="2025-12",
            net=23760000,
            opv=3000000,
            ipn=2640000,
            incomeType="wage",
        )
        now["payments"]["opening"] = [debt]
        pay = dict(
            now["payments"]["events"][0], date=20260105, id="debt", period="2025-12"
        )
        now["payments"]["events"].append(pay)
        now["balances"]["movements"].append(pay)
        now["balances"]["accounts"].append(
            dict(now["balances"]["accounts"][0], period="2025-12")
        )
        now["balances"]["cash"]["2026-01"].update(
            paid=47520000, ipn=5280000, opv=6000000, paidIncome=60000000
        )
        now["declaration"]["fnoContent"]["calculatedIndicators"]["_001"] = dict(
            I=52800, II=26400, III=26400, total=105600
        )
        r = report(now, previous=old)
        self.assertEqual(r["carry"]["status"], "matched")
        self.assertEqual(r["settlement"]["status"], "matched")
        self.assertEqual(r["declaration"]["differences"], [])
        for change in (
            dict(net=23760001),
            dict(incomeType="contract"),
            dict(opv=3000001),
        ):
            now["payments"]["opening"] = [dict(debt, **change)]
            r = report(now, previous=old)
            self.assertEqual(r["status"], "different")
            self.assertEqual(r["carry"]["status"], "different")
            self.assertNotIn(PERSON, json.dumps(r))

    def test_twenty_quarters_incomplete_evidence_is_not_zero(self):
        for y in range(2023, 2028):
            for q in range(1, 5):
                r = report(through(y, q))
                self.assertEqual(r["payroll"]["compared"], q * 3)
                self.assertEqual(r["settlement"]["status"], "matched")
                self.assertEqual(r["declaration"]["compared"], 8)
                self.assertFalse(r["computedCellsMatch"])
                self.assertEqual(r["declaration"]["differences"], [])
                state = r["declaration"]["coverage"]["200.05"]
                self.assertEqual(
                    state["status"], "review" if y < 2025 or q == 4 else "outsidePeriod"
                )


class Chain(unittest.TestCase):
    def test_payroll_and_balances_do_not_fill_in_missing_declaration(self):
        r = report(package())
        self.assertEqual(r["payroll"]["compared"], 3)
        self.assertEqual(r["payroll"]["status"], "matched")
        self.assertEqual(r["settlement"]["compared"], 45)
        self.assertEqual(r["settlement"]["status"], "matched")
        self.assertEqual(r["declaration"]["compared"], 0)
        self.assertFalse(r["endToEnd"])
        self.assertIn("missingDeclaration", r["warnings"])

    def test_snapshot_fingerprint_is_not_bypassed(self):
        p = package()
        p["config"]["expectedSHA256"] = "0" * 64
        self.assertEqual(report(p, rc=2)["error"], "snapshotChanged")

    def test_corrected_payroll_is_the_basis_of_the_whole_chain(self):
        p = package()
        p["payments"]["corrections"] = [
            dict(
                id="C",
                person=PERSON,
                month=202301,
                amount=10000000,
                reason="additional salary",
                date=20230201,
            )
        ]
        r = report(p)
        self.assertEqual(r["payroll"]["status"], "different")
        self.assertTrue(
            any(
                d["field"] == "gross" and d["delta"] == -10000000
                for d in r["payroll"]["differences"]
            )
        )
        self.assertEqual(r["settlement"]["totals"]["due"], 7920000)
        self.assertIn("unverifiedCorrections", r["warnings"])
        self.assertNotIn(PERSON, json.dumps(r))

    def test_mixed_or_stale_package_is_rejected_before_calculation(self):
        for field in ("base", "organization", "snapshot", "release", "quarter", "asOf"):
            r = report(
                package(),
                lambda m, p: m["files"]["balances"]["scope"].update({field: "other"}),
                2,
            )
            self.assertEqual(r["error"], "mixedScope")
        r = report(package(), lambda m, p: (p / "payments.json").write_text("{}"), 2)
        self.assertEqual(r["error"], "changedArtifact")
        r = report(
            package(), lambda m, p: m["files"]["snapshot"].update(file="../private"), 2
        )
        self.assertEqual(r["error"], "unsafeArtifact")
        self.assertIn("unpinnedManifest", report(package(), pinned=False)["warnings"])
        p = package()
        p["payments"]["events"].append(p["payments"]["events"][0])
        self.assertEqual(report(p, rc=2)["error"], "duplicatePayment")

    def test_payment_timing_and_one_tiyn_are_visible(self):
        p = package()
        p["payments"]["events"][0]["date"] = 20230201
        p["balances"]["accounts"][2]["balance"] = 1
        r = report(p)
        self.assertEqual(r["status"], "different")
        self.assertEqual(r["settlement"]["totals"]["balance"], 0)
        changes = r["settlement"]["differences"]
        self.assertTrue(
            any(d["field"] == "balance" and d["delta"] == 1 for d in changes)
        )
        self.assertTrue(
            any(
                d["period"] == "2023-02"
                and d["field"] == "paid"
                and d["delta"] == -23760000
                for d in changes
            )
        )
        self.assertNotIn(PERSON, json.dumps(r))

    def test_legacy_xml_keeps_missing_cells_and_separate_deltas(self):
        from test_sono import document, run

        for year in (2023, 2024, 2025):
            p = package(year)
            d = document(year)
            d["forms"]["00"][0]["fields"].update(
                field_200_00_001_1=26400,
                field_200_00_001_2=26400,
                field_200_00_001_3=26401,
            )
            p["declaration"] = run(d, "--xml").stdout
            r = report(p)
            self.assertEqual(r["status"], "different")
            f = r["declaration"]
            self.assertEqual(f["coverage"]["200.00"]["compared"], 4)
            self.assertTrue(f["missing"])
            self.assertEqual(
                [x["delta"] for x in f["differences"] if x["line"] == "200.00.001"],
                [1, 1],
            )
            self.assertIn("200.06", f["sectionsWithoutEvidence"])

    def test_same_month_payment_date_substitution_is_detected(self):
        p = package()
        p["balances"]["movements"] = [dict(row) for row in p["payments"]["events"]]
        p["payments"]["events"][0]["date"] = 20230121
        r = report(p)
        self.assertEqual(r["status"], "different")
        self.assertEqual(r["settlement"]["differences"][0]["field"], "date")
        self.assertEqual(r["settlement"]["movementRows"], 3)
        self.assertNotIn(PERSON, json.dumps(r))

    def test_intermediate_cash_and_unexpected_rate_total(self):
        p = example(2024)
        p["balances"]["movements"][0]["balance"] = 1
        r = report(p)
        self.assertEqual(r["status"], "different")
        self.assertFalse(r["computedCellsMatch"])
        p = example(2026)
        d = json.loads(p["declaration"])
        d["fnoContent"]["application_04"][0]["_002"]["total"] = 18
        p["declaration"] = d
        self.assertEqual(report(p, rc=2)["error"], "invalidBundle")

    def test_legacy_single_payment_owner_and_category_are_not_assumed_verified(self):
        r = report(example(2024))
        self.assertIn("singleOwnerReview", r["warnings"])
        self.assertIn("singleCategoryReview", r["warnings"])

    def test_legacy_branch_flag_must_be_checked(self):
        p = example(2024)
        p["declaration"] = p["declaration"].replace(b"_05_G>1<", b"_05_G>0<")
        r = report(p)
        self.assertEqual(r["status"], "different")
        diff = r["declaration"]["differences"][0]
        self.assertEqual((diff["line"], diff["slot"]), ("200.05", "G"))

    def test_archives_by_year_distinguish_numerical_match_from_acceptance(self):
        for year, expected in [
            (2023, 123),
            (2024, 134),
            (2025, 134),
            (2026, 134),
            (2027, 134),
        ]:
            path = EX / "chain200" / str(year) / "manifest.json"
            proc = subprocess.run(
                [
                    sys.executable,
                    ROOT / "app/chain200.py",
                    path,
                    "--pin",
                    sha256(path.read_bytes()).hexdigest(),
                ],
                text=True,
                capture_output=True,
                timeout=20,
            )
            self.assertEqual(proc.returncode, 1)
            r = json.loads(proc.stdout)
            self.assertTrue(r["computedCellsMatch"])
            self.assertFalse(r["endToEnd"])
            self.assertFalse(r["filingVerified"])
            self.assertEqual(r["declaration"]["compared"], expected)
            self.assertEqual(r["settlement"]["movementRows"], 3)
            self.assertEqual(r["settlement"]["compared"], 99)
            self.assertEqual(r["payroll"]["compared"], 9)
            self.assertIn("contractTaxScopeReview", r["warnings"])
            self.assertEqual(
                "transitional2027Using2026Layout" in r["warnings"], year == 2027
            )
