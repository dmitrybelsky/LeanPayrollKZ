"""Documented payroll allocations and return history, via public reports."""

import json
import unittest
from test_settlement import invoke, result, pay, year_data


def half(year=2026):
    d = year_data(year, 6)
    d["forms"].append(dict(quarter=f"{year}-Q2", confirmed=True))
    d["events"] = [
        pay(period=f"{year}-03", orderDate=year * 10000 + 331, date=year * 10000 + 402)
    ]
    return d


class Dates(unittest.TestCase):
    def test_order_execution_and_remittance_are_separate(self):
        for y in range(2023, 2028):
            d = half(y)
            d["events"].append(
                dict(
                    kind="remit",
                    id="T",
                    month=f"{y}-04",
                    orderDate=y * 10000 + 430,
                    date=y * 10000 + 503,
                    amount=1320000,
                )
            )
            r = result(d)
            a, b = [f["lines"] for f in r["forms"]]
            self.assertEqual(a["200.01.003"], [26400, 26400, 26400, 79200])
            self.assertEqual(a["200.00.001"], [0, 0, 0, 0])
            self.assertEqual(b["200.00.001"], [13200, 0, 0, 13200])
            self.assertEqual(b["200.00.002"], [15000, 0, 0, 15000])
            self.assertEqual(b["200.01.007"], [150000, 0, 0, 150000])
            self.assertEqual(r["remittedByDate"], {f"{y}-05": 1320000})
            self.assertEqual(r["journal"][0]["orderDate"], y * 10000 + 331)
            self.assertEqual(r["recognition"][0]["taxPeriod"], f"{y}-04")
            self.assertEqual(r["recognition"][1]["executed"], f"{y}-05")
            d["events"][0]["orderDate"] = y * 10000 + 403
            self.assertEqual(invoke(d).returncode, 2)


def mixed(y=2026):
    d = year_data(y, 3)
    d["forms"][0]["liquidation"] = y * 10000 + 331
    months = d["register"]["employees"][0]["ledger"]["months"]
    months[0].update(
        gross=10000000,
        services=dict(
            fee=6000000,
            review="ACT",
            independent=True,
            socialLimit="shared",
            facts=dict(
                signedOn=y * 10000 + 101,
                jobFunction=False,
                personalSubordination=False,
                wage=False,
            ),
        ),
    )
    p = f"{y}-01"
    d["events"] = [
        dict(
            id="B1",
            kind="payment",
            person="A",
            date=y * 10000 + 320,
            orderDate=y * 10000 + 319,
            basis="statement-1",
            amount=5560000,
            paidIncome=7000000,
            ipn=540000,
            opv=700000,
            parts=[
                dict(
                    id="salary",
                    period=p,
                    incomeType="wage",
                    amount=3960000,
                    paidIncome=5000000,
                    ipn=440000,
                    opv=500000,
                ),
                dict(
                    id="fee",
                    period=p,
                    incomeType="contract",
                    amount=1600000,
                    paidIncome=2000000,
                    ipn=100000,
                    opv=200000,
                ),
            ],
        )
    ]
    return d


class Allocation(unittest.TestCase):
    def test_single_bank_line_split_across_wage_and_contract(self):
        for y, debt in [
            (2023, 31520),
            (2024, 31520),
            (2025, 27695),
            (2026, 29090),
            (2027, 29090),
        ]:
            r = result(mixed(y))
            f = r["forms"][0]
            self.assertEqual(r["totals"]["paid"], 5560000)
            self.assertEqual(f["lines"]["200.01.007"], [0, 0, 70000, 70000])
            self.assertNotIn("splitPaymentReview", r["warnings"])
            self.assertEqual([x["bankId"] for x in r["journal"]], ["B1", "B1"])
            a, b = f["persons"]
            cols = "RSTU" if y < 2026 else "PQRS"
            self.assertEqual(
                [a["columns"][k] for k in cols], [514800, 50000, 4400, 5000]
            )
            self.assertEqual([b["columns"][k] for k in cols], [debt, 20000, 1000, 2000])
            self.assertEqual(r["incomeBalances"][1]["balance"], debt * 100)

    def test_partial_return_reopens_only_the_original_service_balance(self):
        d = mixed()
        d["events"].append(
            pay(
                id="back",
                kind="return",
                period="2026-01",
                date=20260323,
                reference="fee",
                amount=400000,
                ipn=0,
                opv=0,
                paidIncome=0,
            )
        )
        r = result(d)
        self.assertEqual(r["incomeBalances"][1]["balance"], 3309000)
        self.assertEqual(r["forms"][0]["persons"][1]["columns"]["Q"], 20000)
        self.assertEqual(r["forms"][0]["persons"][1]["columns"]["P"], 33090)
        self.assertEqual(r["journal"][-1]["incomeType"], "contract")
        d["events"][-1]["amount"] = 1600001
        self.assertEqual(invoke(d).returncode, 2)

    def test_split_rejects_cross_subsidy_and_unattributed_payments(self):
        d = mixed()
        doc = d["events"][0]
        doc["parts"][1]["incomeType"] = "other"
        self.assertIn("invalidIncomeType", invoke(d).stdout)
        doc["parts"][1]["incomeType"] = "contract"
        doc["parts"][1]["amount"] = 4600000
        doc["parts"][1]["paidIncome"] = 5000000
        doc["paidIncome"] = 10000000
        doc["amount"] = 8560000
        self.assertIn("splitExceedsAccrual", invoke(d).stdout)
        d = mixed()
        d["events"].append(pay(id="unassigned", period="2026-01", date=20260331))
        self.assertIn("incompleteSplit", invoke(d).stdout)


def reversal(year=2025):
    d = half(year)
    d["events"][0].update(orderDate=year * 10000 + 327, date=year * 10000 + 331)
    d["events"].append(
        pay(
            kind="return",
            id="ret",
            reference="p1",
            period=f"{year}-03",
            date=year * 10000 + 407,
            amount=3960000,
            paidIncome=5000000,
            ipn=440000,
            opv=500000,
            treatment="original",
            basis="BANK-ACT",
        )
    )
    return d


class Restatement(unittest.TestCase):
    def test_failed_tranche_revises_original_quarter_without_moving_bank_return(self):
        for y in range(2023, 2028):
            r = result(reversal(y))
            a, b = [f["lines"] for f in r["forms"]]
            self.assertEqual(a["200.00.001"], [0, 0, 8800, 8800])
            self.assertEqual(a["200.01.007"][-1], 100000)
            self.assertEqual(a["200.01.004"], 633600)
            self.assertEqual(b["200.01.005"], 70400)
            self.assertEqual(b["200.00.001"], [0, 0, 0, 0])
            self.assertEqual(r["cash"][f"{y}-04"]["returned"], 3960000)
            self.assertEqual(r["recognition"][1]["taxPeriod"], f"{y}-03")
            self.assertEqual(r["recognized"][f"{y}-03"]["ipn"], 880000)
            self.assertEqual(r["journal"][1]["date"], y * 10000 + 407)
            self.assertTrue(
                any(
                    x["line"] == "200.00.001" and x["delta"] == -4400
                    for x in r["adjustments"]
                )
            )
            self.assertIn("returnTaxReview", r["warnings"])

    def test_current_return_and_cash_only_have_distinct_consequences(self):
        d = reversal()
        back = d["events"][1]
        back.update(treatment="current")
        r = result(d)
        self.assertEqual(r["forms"][1]["lines"]["200.00.001"][0], -4400)
        self.assertEqual(r["forms"][0]["lines"]["200.00.001"][2], 13200)
        self.assertEqual(r["adjustments"], [])
        back["treatment"] = "cashOnly"
        self.assertEqual(invoke(d).returncode, 2)
        back.update(ipn=0, opv=0, paidIncome=0)
        r = result(d)
        self.assertEqual(r["forms"][1]["lines"]["200.00.001"][0], 0)
        self.assertIsNone(r["recognition"][1]["taxPeriod"])
        self.assertEqual(r["totals"]["returned"], 3960000)
        del back["basis"]
        self.assertEqual(invoke(d).returncode, 2)
        back.update(basis="R", treatment="original")
        self.assertEqual(invoke(d).returncode, 2)


class Declarations(unittest.TestCase):
    def test_original_two_signed_amendments_and_only_remaining_delta(self):
        from pathlib import Path
        from tempfile import TemporaryDirectory

        for year in range(2023, 2028):
            d = year_data(year, 3)
            raw = invoke(d, "--template").stdout
            edition = "39" if year < 2026 else "695"
            key = f"KZ;{year}-Q1;{edition};0;200.01.003;;;I;"
            first = key.replace(";0;", ";1;")
            second = key.replace(";0;", ";2;")
            with TemporaryDirectory() as tmp:
                path = Path(tmp) / "decl.csv"
                path.write_text(
                    raw.replace(key + "26400", key + "26410")
                    + second
                    + "3\n"
                    + first
                    + "-8\n"
                )
                r = json.loads(invoke(d, "--fno", path).stdout)
                self.assertEqual(
                    [x["after"] for x in r["revisionAudit"]], [26402, 26405]
                )
                self.assertEqual(r["additionalDraft"][0]["delta"], -5)
                self.assertEqual(r["additionalDraft"][0]["revision"], 3)
                self.assertFalse(r["filingVerified"])
                path.write_text(path.read_text() + key.replace(";0;", ";3;") + "-5\n")
                r = json.loads(invoke(d, "--fno", path).stdout)
                self.assertEqual(r["additionalDraft"], [])
                self.assertEqual(r["differences"], [])

    def test_signed_draft_round_trip_and_missing_zero_blocks_the_quarter(self):
        from pathlib import Path
        from tempfile import TemporaryDirectory

        d = reversal()
        raw = invoke(d, "--template").stdout
        base = "KZ;2025-Q1;39;0;200.00.001;;;III;"
        original = raw.replace(base + "8800", base + "13200")
        with TemporaryDirectory() as tmp:
            path = Path(tmp) / "controls.csv"
            path.write_text(original)
            p = invoke(d, "--fno", path, "--additional")
            self.assertEqual(p.returncode, 1, p.stderr)
            self.assertIn("KZ;2025-Q1;39;1;200.00.001;;;III;-4400", p.stdout)
            self.assertNotIn("2025-Q2", p.stdout)
            path.write_text(original.replace("KZ;2025-Q1;39;0;200.00.001;;;I;0\n", ""))
            r = json.loads(invoke(d, "--fno", path).stdout)
            self.assertEqual(r["blockedQuarters"], ["2025-Q1"])
            self.assertEqual(r["additionalDraft"], [])
            self.assertEqual(invoke(d, "--fno", path, "--additional").returncode, 2)


class BankHistory(unittest.TestCase):
    def test_one_statement_has_one_evidence_id_across_two_accrual_months(self):
        import tempfile
        from pathlib import Path

        d = mixed()
        bank = d["events"][0]
        bank.update(
            evidence="E1", amount=9520000, paidIncome=12000000, ipn=980000, opv=1200000
        )
        bank["parts"].append(dict(bank["parts"][0], id="feb", period="2026-02"))
        with tempfile.TemporaryDirectory() as tmp:
            request = dict(
                action="post", id="POST1", expectedRevision=0, organization="KZ", data=d
            )
            p = invoke(request, "--journal", Path(tmp) / "db")
            r = json.loads(p.stdout)
            self.assertEqual([e["evidence"] for e in r["journal"]], ["E1"] * 3)
            self.assertEqual([x["paid"] for x in r["accounts"]], [5560000, 3960000, 0])
            self.assertEqual(r["totals"]["paid"], 9520000)
            self.assertEqual(r["forms"][0]["persons"][0]["columns"]["Q"], 100000)
            self.assertEqual(r["forms"][0]["persons"][1]["columns"]["Q"], 20000)

    def test_paid_in_january_split_opening_requires_independent_december_balances(self):
        d = year_data(2026, 3)
        d["forms"][0]["liquidation"] = 20260331
        d["opening"] = [
            dict(
                person="A",
                period="2025-12",
                net=12289500,
                opv=1600000,
                ipn=1365500,
                incomeType="mixed",
                components=dict(
                    wage=dict(
                        amount=7920000, paidIncome=10000000, ipn=880000, opv=1000000
                    ),
                    contract=dict(
                        amount=4369500, paidIncome=6000000, ipn=485500, opv=600000
                    ),
                ),
            )
        ]
        d["events"] = mixed()["events"]
        d["events"][0].update(orderDate=20251231, date=20260105)
        for part in d["events"][0]["parts"]:
            part["period"] = "2025-12"
        r = result(d)
        self.assertEqual(r["incomeBalances"][1]["balance"], 2769500)
        self.assertEqual(r["forms"][0]["persons"][1]["columns"]["Q"], 20000)
        self.assertEqual(r["forms"][0]["lines"]["200.01.005"], 13655)
        d["opening"][0]["components"]["wage"]["amount"] += 1
        self.assertEqual(invoke(d).returncode, 2)


class SourceReturns(unittest.TestCase):
    def test_two_isna_amendments_in_number_order(self):
        from test_chain200 import standard_quarter, report
        from test_isna import draft

        p = standard_quarter()
        for revision, delta in [(2, 4), (1, -9)]:
            d = draft()
            d.update(
                periodType="QUARTER",
                currencyCode="KZT",
                declarationTypes=["ADDITIONAL"],
            )
            c = d["fnoContent"]
            c["type"] = "fno200"
            c["commonInfo"].update(
                _13=0, _14=0, _15=0, selectedApplications=["application_01"]
            )
            c["application_01"]["_003"] = dict(I=delta, total=delta)
            p[f"additional{revision}"] = d
        cell = p["declaration"]["fnoContent"]["application_01"]["_003"]
        cell.update(I=26405, total=79205)
        r = report(p)
        self.assertTrue(r["applicableSectionsMatch"])
        self.assertEqual([a["cells"] for a in r["declaration"]["amendments"]], [2, 2])
        self.assertIn("additionalReturnReview", r["warnings"])
        self.assertFalse(r["endToEnd"])
        p["additional2"]["fnoYear"] = 2027
        self.assertEqual(report(p, rc=2)["error"], "wrongAmendmentScope")
        del p["additional1"]
        self.assertEqual(report(p, rc=2)["error"], "amendmentGap")

    def test_signed_legacy_xml_and_original_period(self):
        from test_chain200 import standard_quarter, report
        from test_sono import document, run

        for y in range(2023, 2026):
            p = standard_quarter(y)
            d = document(y)
            header = d["forms"]["00"][0]["fields"]
            del header["dt_regular"]
            header.update(
                dt_additional=1,
                field_200_00_001_1=0,
                field_200_00_001_2=0,
                field_200_00_001_3=0,
            )
            d["forms"]["01"][0]["fields"] = dict(field_200_01_003_1=-3)
            p["additional1"] = run(d, "--xml").stdout
            p["declaration"] = (
                p["declaration"]
                .replace(b"01_003_1>26400<", b"01_003_1>26403<")
                .replace(b"01_003_4>79200<", b"01_003_4>79203<")
            )
            r = report(p)
            self.assertTrue(r["applicableSectionsMatch"])
            self.assertEqual(
                r["declaration"]["amendments"], [dict(revision=1, cells=6)]
            )
            self.assertFalse(r["endToEnd"])
            p["additional1"] = p["additional1"].replace(
                b"01_003_4>-3<", b"01_003_4>-1<"
            )
            self.assertEqual(report(p, rc=2)["error"], "invalidAmendment")

    def test_person_amendment_matches_status_and_iin_not_row_order(self):
        from test_chain200 import standard_quarter, report
        from test_isna import draft

        p = standard_quarter(2026, 4)
        d = draft(2026, 4)
        d.update(
            periodType="QUARTER", currencyCode="KZT", declarationTypes=["ADDITIONAL"]
        )
        c = d["fnoContent"]
        c["type"] = "fno200"
        c["commonInfo"].update(
            _13=0, _14=0, _15=0, selectedApplications=["application_05"]
        )
        original = p["declaration"]["fnoContent"]["application_05"][0]
        original["Q"] += 17
        c["application_05"] = [dict(B="Test", C=original["C"], D="1", Q=-17)]
        p["additional1"] = d
        self.assertTrue(report(p)["applicableSectionsMatch"])
        c["application_05"][0]["D"] = "2"
        self.assertEqual(report(p, rc=2)["error"], "missingOriginalRow")

    def test_legacy_branch_contract_and_single_tiyn(self):
        from test_chain200 import example, report
        from test_sono import document, run

        p = example(2024)
        d = document(2024)
        h = d["forms"]["00"][0]["fields"]
        del h["dt_regular"]
        h.update(
            dt_additional=1,
            field_200_00_001_1=0,
            field_200_00_001_2=0,
            field_200_00_001_3=0,
        )
        del d["forms"]["01"]
        d["forms"]["03"] = [
            dict(
                fields=dict(
                    dt_additional_ap2=1,
                    iin_fil="990140000027",
                    rating_auth_code_ap2="6001",
                    rating_auth_code_struct_ap2="6002",
                    field_200_03_001_1=-7,
                )
            )
        ]
        d["forms"]["04"] = [
            dict(
                fields=dict(
                    num_ap1="001",
                    date_ap1="01.02.2020",
                    field_200_04_001_1=100,
                    field_200_04_002_1=6,
                )
            )
        ]
        d["forms"]["06"] = [
            dict(fields={}, rows=[dict(B="Test", C="870101300019", D="1", H="0.01")])
        ]
        p["additional1"] = run(d, "--xml").stdout
        r = report(p)
        diffs = r["declaration"]["differences"]
        self.assertEqual(
            {(x["line"], str(x["delta"])) for x in diffs},
            {
                ("200.03.001", "-7"),
                ("200.04.001", "100"),
                ("200.04.003", "6"),
                ("200.06", "0.01"),
            },
        )
        d["forms"]["04"][0]["fields"]["field_200_04_002_1"] = 5
        p["additional1"] = run(d, "--xml").stdout
        self.assertEqual(report(p, rc=2)["error"], "contractRateChange")


class Controls(unittest.TestCase):
    def test_pure_contract_and_missing_allocation_do_not_assume_wage_or_zero(self):
        d = year_data(2025, 3)
        for m in d["register"]["employees"][0]["ledger"]["months"]:
            m.update(regime="contract")
        d["events"] = mixed(2025)["events"]
        doc = d["events"][0]
        doc["parts"] = [doc["parts"][1]]
        doc.update(amount=1600000, paidIncome=2000000, ipn=100000, opv=200000)
        self.assertEqual(result(d)["incomeBalances"][0]["incomeType"], "contract")
        doc["parts"][0]["incomeType"] = "wage"
        self.assertEqual(invoke(d).returncode, 2)
        d = half()
        for k in ("ipn", "opv", "paidIncome"):
            del d["events"][0][k]
        r = result(d)
        self.assertIsNone(r["recognized"]["2026-04"]["ipn"])
        self.assertIn("missingAllocation", r["warnings"])

    def test_html_explains_recognition_and_category_debt(self):
        html = invoke(mixed(), "--html").stdout
        self.assertIn("Дата поручения", html)
        self.assertIn("Остатки по видам дохода", html)
        self.assertIn("ГПХ", html)
        self.assertIn("B1", html)
        self.assertIn("BANK-ACT", invoke(reversal(), "--html").stdout)

    def test_return_reopens_previously_remitted_ipn_in_the_right_month(self):
        d = reversal()
        d["events"].append(
            dict(id="tax", kind="remit", month="2025-03", date=20250405, amount=1320000)
        )
        r = result(d)
        self.assertEqual(r["recognized"]["2025-03"]["excess"], 440000)
        self.assertEqual(r["recognized"]["2025-03"]["outstanding"], 0)
        self.assertNotIn("2025-04", r["recognized"])
        self.assertEqual(r["remittedByDate"], {"2025-04": 1320000})
        self.assertIn("remittanceReview", r["warnings"])
        d["events"].pop()
        r = result(d)
        self.assertEqual(r["recognized"]["2025-03"]["outstanding"], 880000)
        self.assertNotIn("remittanceReview", r["warnings"])

    def test_negative_intermediate_revision_cannot_be_hidden_by_later_delta(self):
        from pathlib import Path
        from tempfile import TemporaryDirectory

        d = year_data(2024, 3)
        raw = invoke(d, "--template").stdout
        with TemporaryDirectory() as tmp:
            file = Path(tmp) / "controls.csv"
            file.write_text(
                raw + "KZ;2024-Q1;39;1;200.00.001;;;I;-1\n"
                "KZ;2024-Q1;39;2;200.00.001;;;I;1\n"
            )
            r = json.loads(invoke(d, "--fno", file).stdout)
            self.assertEqual(r["status"], "review")
            self.assertIn("negativeRevisionReview", r["warnings"])
            self.assertEqual(r["blockedQuarters"], ["2024-Q1"])

    def test_prior_year_restatement_keeps_its_edition_and_reports_missing_quarters(
        self,
    ):
        from test_settlement import sample

        d = sample(tuple(202500 + i for i in range(1, 13)) + (202601, 202602, 202603))
        d["asOf"] = 20260331
        d["forms"] = [dict(quarter="2026-Q1", confirmed=True)]
        d["events"] = [
            pay(date=20251231),
            pay(
                id="return",
                reference="p1",
                kind="return",
                date=20260115,
                treatment="original",
                basis="REJECT-1",
            ),
        ]
        d["corrections"] = [
            dict(
                id="C",
                date=20260201,
                reason="bonus",
                person="A",
                month=202512,
                amount=1000000,
            )
        ]
        r = result(d)
        self.assertEqual(r["missingCorrectionQuarters"], ["2025-Q4"])
        self.assertIn("incompleteCorrectionHistory", r["warnings"])
        d["forms"].append(dict(quarter="2025-Q4", confirmed=True))
        r = result(d)
        self.assertEqual(r["missingCorrectionQuarters"], [])
        self.assertEqual([f["edition"] for f in r["forms"]], ["695", "39"])
        self.assertTrue(r["taxReplay"][0]["priorYearReview"])
        self.assertEqual(r["forms"][1]["lines"]["200.01.003"][2], 27280)
        self.assertEqual(r["forms"][0]["lines"]["200.00.001"], [0, 0, 0, 0])

    def test_pinned_controls_reject_compensating_substitution(self):
        from hashlib import sha256
        from pathlib import Path
        from tempfile import TemporaryDirectory

        d = year_data(2023, 3)
        with TemporaryDirectory() as tmp:
            path = Path(tmp) / "source.csv"
            raw = invoke(d, "--template").stdout
            path.write_text(raw)
            pin = sha256(path.read_bytes()).hexdigest()
            args = ["--fno", path, "--fno-pin", pin]
            self.assertEqual(invoke(d, *args).returncode, 0)
            key = "KZ;2023-Q1;39;0;200.01.003;;;I;"
            path.write_text(
                raw.replace(key + "26400", key + "26401")
                + key.replace(";0;", ";1;")
                + "-1\n"
            )
            self.assertEqual(
                json.loads(invoke(d, *args).stdout)["error"], "changedFnoControl"
            )

    def test_inconsistent_gross_and_duplicate_part_are_rejected(self):
        d = mixed()
        doc = d["events"][0]
        doc["parts"][1]["paidIncome"] = 100000
        doc["paidIncome"] = 5100000
        self.assertEqual(json.loads(invoke(d).stdout)["error"], "invalidSplitAmounts")
        d = mixed()
        d["events"][0]["parts"][1]["id"] = "salary"
        self.assertEqual(json.loads(invoke(d).stdout)["error"], "duplicateSplit")
        d = mixed()
        d["events"][0]["ipn"] += 1
        self.assertEqual(json.loads(invoke(d).stdout)["error"], "splitTotal")

    def test_advance_does_not_hold_tax_twice(self):
        d = half()
        d["events"] = [
            pay(
                date=20260310,
                period="2026-03",
                amount=5000000,
                ipn=0,
                opv=0,
                paidIncome=0,
            ),
            pay(
                id="balance",
                date=20260401,
                period="2026-03",
                amount=18760000,
                ipn=2640000,
                opv=3000000,
                paidIncome=30000000,
            ),
        ]
        r = result(d)
        self.assertEqual(r["forms"][0]["lines"]["200.00.001"][-1], 0)
        self.assertEqual(r["forms"][1]["lines"]["200.00.001"][-1], 26400)
        self.assertEqual(r["accounts"][2]["balance"], 0)
        self.assertIsNone(r["recognition"][0]["taxPeriod"])
        self.assertNotIn("2026-03", r["recognized"])
