"""Public Lean and settlement reports for P32 questions 9 and 10."""

import json
import tempfile
import unittest
from pathlib import Path

from test_extended import foreign
from test_payroll import compute
from test_taxes import ledger
from test_settlement import invoke, year_data, result, pay


class Precision(unittest.TestCase):
    def test_ep_csv_one_tiyn_then_signed_revision(self):
        for year, line, monthly in [(2024, "014", "194517.5"), (2026, "015", "229887")]:
            data = year_data(year, 3)
            data["forms"][0]["liquidation"] = year * 10000 + 330
            for m in data["register"]["employees"][0]["ledger"]["months"]:
                m.update(regime="single", evidence="EP", gross=100000000)
            q = f"{year}-Q1"
            prefix = f"200.00.{line};;;I;"
            csv = invoke(data, "--template").stdout
            self.assertIn(prefix + monthly + "\n", csv)
            with tempfile.TemporaryDirectory() as folder:
                path = Path(folder) / "form.csv"
                path.write_text(csv)
                args = ["--fno", str(path)]
                self.assertEqual(
                    json.loads(invoke(data, *args).stdout)["differences"], []
                )
                with path.open("a") as out:
                    out.write(f"KZ;{q};{39 if year < 2026 else 695};1;{prefix}0.01\n")
                r = json.loads(invoke(data, *args).stdout)
                self.assertEqual([i["delta"] for i in r["differences"]], [-0.01])
                self.assertIn(
                    prefix + "-0.01", invoke(data, *args, "--additional").stdout
                )
                for bad in (
                    csv.replace(prefix + monthly, prefix + "1.001"),
                    csv.replace("200.06;A;EP;E;3000000", "200.06;A;EP;E;1.01"),
                ):
                    path.write_text(bad)
                    self.assertEqual(invoke(data, *args).returncode, 2)

    def test_months_and_person_are_rounded_only_after_aggregation(self):
        from test_settlement import result

        d = year_data(2024, 3)
        for m, gross in zip(
            d["register"]["employees"][0]["ledger"]["months"],
            [30000049, 30000050, 30000050],
        ):
            m["gross"] = gross
        f = result(d)["forms"][0]
        self.assertEqual(f["lines"]["200.01.001"], [300000, 300001, 300001, 900002])
        self.assertEqual(f["persons"][0]["columns"]["H"], 900001)
        self.assertEqual(f["rounding"]["200.01.001"], 1)
        self.assertEqual(
            [
                (a["slot"], a["rawTiyn"], a["changeTiyn"])
                for a in f["roundingAudit"]
                if a["line"] == "200.01.001"
            ],
            [("I", 30000049, -49), ("II", 30000050, 50), ("III", 30000050, 50)],
        )
        self.assertIn(
            dict(
                line="200.05",
                slot="H",
                row=1,
                rawTiyn=90000149,
                shown=900001,
                changeTiyn=-49,
            ),
            f["roundingAudit"],
        )
        self.assertIn("До округления", invoke(d, "--html").stdout)

    def test_bin_residual_is_explicit(self):
        from test_routing import compare, transfer

        d, doc, plan = transfer()
        parts = d["register"]["employees"][0]["ledger"]["months"][0]["contracts"]
        for part, delta in zip(parts, (2500, 2500, -5000), strict=True):
            part["gross"] += delta
        r = compare(d, doc, plan=plan)
        changes = [
            a["changeTiyn"]
            for a in r["roundingAudit"]
            if a["line"] == "200.00.011" and a["slot"] == "I" and "unit" in a
        ]
        self.assertEqual(changes, [50, 50])


def switch(m, previous, day=1):
    date = m["month"] * 100 + day
    m["residenceChange"] = dict(
        previous=previous, effective=date, confirmedOn=date, document="certificate"
    )
    return m


class Residence(unittest.TestCase):
    def test_confirmed_change_keeps_ytd_at_the_progressive_threshold(self):
        first = foreign(202601, 3676250000, tax="resident")
        second = switch(foreign(202602), "resident")
        third = switch(foreign(202603, tax="resident"), "nonresident")
        r = compute(ledger(first, second, third))
        self.assertNotIn("error", r)
        self.assertEqual(
            [x["slip"]["ipn"] for x in r["months"]], [367625000, 4500000, 4500000]
        )
        self.assertIn("residenceScaleReview", r["months"][1]["warnings"])
        self.assertEqual(
            compute(ledger(first, foreign(202602)))["error"], "residenceYearReview"
        )
        for bad in [
            dict(previous="nonresident"),
            dict(effective=20260215),
            dict(document=""),
            dict(confirmedOn=20260230),
        ]:
            x = dict(second, residenceChange=dict(second["residenceChange"], **bad))
            self.assertEqual(
                compute(ledger(first, x))["error"], "invalidResidenceChange"
            )

    def test_month_controls_routing_not_latest_status_or_payment_date(self):
        for year in range(2023, 2027):
            d = history(year)
            f = result(d)["forms"][0]
            rows = {r["form"]: r["columns"] for r in f["persons"]}
            self.assertEqual(
                rows["200.02"]["P" if year < 2026 else "O"],
                900000 if year < 2026 else 600000,
            )
            if year == 2026:
                self.assertEqual(rows["200.05"]["H"], 300000)
                self.assertEqual(rows["200.05"]["Q"], 300000)
                self.assertEqual(rows["200.02"]["X"], 0)
            else:
                self.assertEqual(rows["200.02"]["AB"], 300000)
                self.assertNotIn("200.05", rows)
            audit = f["residenceAudit"]
            self.assertEqual(
                [a["tax"] for a in audit], ["resident", "nonresident", "nonresident"]
            )
            self.assertEqual(audit[1]["effective"], year * 10000 + 201)
            self.assertEqual(audit[0]["form"], "200.02" if year < 2026 else "200.05")
            self.assertEqual(audit[0]["recognized"], [year * 10000 + 311])
            self.assertIn("Статус и приложение", invoke(d, "--html").stdout)
            d["register"]["employees"][0]["ledger"]["months"][1]["residenceChange"][
                "confirmedOn"
            ] = 20270101
            self.assertEqual(invoke(d).returncode, 2)


def history(year):
    d = year_data(year, 3)
    if year >= 2025:
        d["forms"][0]["liquidation"] = year * 10000 + 330
    d["register"]["employees"][0]["ledger"]["months"] = [
        foreign(year * 100 + 1, tax="resident"),
        switch(foreign(year * 100 + 2), "resident"),
        foreign(year * 100 + 3),
    ]
    d["events"] = [
        pay(
            period=f"{year}-01",
            date=year * 10000 + 311,
            amount=27000000,
            paidIncome=30000000,
            ipn=3000000,
            opv=0,
        )
    ]
    return d


def correction(year):
    return dict(
        id="R1",
        date=year * 10000 + 320,
        person="A",
        reason="certificate",
        residence=dict(
            fromMonth=year * 100 + 1,
            throughMonth=year * 100 + 1,
            previous="nonresident",
            crossBorder=foreign(year * 100 + 1, tax="resident")["crossBorder"],
        ),
    )


class Reclassify(unittest.TestCase):
    def test_restatement_moves_cells_even_if_money_unchanged(self):
        for y in (2024, 2026):
            d = history(y)
            d["register"]["employees"][0]["ledger"]["months"] = [
                foreign(y * 100 + n) for n in (1, 2, 3)
            ]
            original = result(d)
            d["corrections"] = [correction(y)]
            r = result(d)
            self.assertEqual(r["cash"], original["cash"])
            self.assertEqual(r["taxReplay"][0]["ipn"], 0)
            self.assertEqual(
                r["versions"][0]["routes"],
                [
                    dict(
                        period=f"{y}-01",
                        before="200.02",
                        after="200.05" if y == 2026 else "200.02",
                    )
                ],
            )
            if y == 2026:
                deltas = {(x["line"], x["slot"]): x["delta"] for x in r["adjustments"]}
                self.assertEqual(deltas["200.02", "O"], -300000)
                self.assertEqual(deltas["200.02", "X"], -300000)
                self.assertEqual(r["forms"][0]["persons"][1]["columns"]["Q"], 300000)
            else:
                self.assertEqual(r["adjustments"], [])
            d["corrections"][0]["residence"]["previous"] = "resident"
            self.assertEqual(invoke(d).returncode, 2)

    def test_closed_accrual_payment_and_annual_routes_all_reopened(self):
        d = year_data(2026)
        d["register"]["employees"][0]["ledger"]["months"] = [
            foreign(202600 + i) for i in range(1, 13)
        ]
        d["events"] = [
            pay(
                period="2026-01",
                date=20260415,
                amount=27000000,
                paidIncome=30000000,
                ipn=3000000,
                opv=0,
            )
        ]
        d["corrections"] = [dict(correction(2026), date=20261220)]
        self.assertEqual(result(d)["missingCorrectionQuarters"], ["2026-Q2", "2026-Q4"])
        d["forms"].extend(dict(quarter=f"2026-Q{q}", confirmed=True) for q in (2, 4))
        r = result(d)
        self.assertEqual(r["missingCorrectionQuarters"], [])
        deltas = {
            (x["quarter"], x["line"], x["slot"]): x["delta"] for x in r["adjustments"]
        }
        self.assertEqual(deltas["2026-Q2", "200.02", "X"], -300000)
        self.assertEqual(deltas["2026-Q4", "200.05", "H"], 300000)
        self.assertEqual(deltas["2026-Q4", "200.05", "Q"], 300000)
        self.assertNotIn("200.00.001", [x["line"] for x in r["adjustments"]])

    def test_p32_accepts_evidence_only_and_detects_old_declaration(self):
        from test_chain200 import example, report

        p = example(2026)
        person = p["config"]["employees"][1]["person"]
        p["payments"]["corrections"] = [dict(correction(2026), person=person)]
        r = report(p)
        self.assertEqual(r["status"], "different")
        self.assertNotIn(person, json.dumps(r))
        self.assertEqual(
            [x["form"] for x in r["declaration"]["residenceAudit"]],
            ["200.05", "200.02", "200.02"],
        )
        self.assertTrue(
            any(
                x["line"] == "200.02" and x["slot"] == "O" and x["delta"] == 300000
                for x in r["declaration"]["differences"]
            )
        )
        p["payments"]["corrections"][0]["residence"]["gross"] = 1
        self.assertEqual(report(p, rc=2)["error"], "invalidResidenceCorrection")

    def test_treaty_relief_is_not_a_change_in_residency(self):
        from test_extended import agreement

        d = year_data(2026, 3)
        d["register"]["employees"][0]["ledger"]["months"] = [
            foreign(202600 + i) for i in (1, 2, 3)
        ]
        d["events"] = [
            pay(
                period="2026-01",
                date=20260131,
                amount=27000000,
                paidIncome=30000000,
                ipn=3000000,
                opv=0,
            )
        ]
        proof = agreement(
            "UZ", 20260131, workDay=20260101, received=20260301, paidOn=20260131
        )
        correction_doc = correction(2026)
        correction_doc["residence"]["crossBorder"].update(
            tax="nonresident", treaty=proof
        )
        d["corrections"] = [correction_doc]
        r = result(d)
        f = r["forms"][0]
        self.assertEqual(f["persons"][0]["form"], "200.02")
        self.assertEqual(f["residenceAudit"][0]["treaty"]["article"], 15)
        self.assertTrue(f["residenceAudit"][0]["treaty"]["exempt"])
        self.assertEqual(r["taxReplay"][0]["ipn"], -3000000)
        self.assertEqual(r["cash"]["2026-01"]["ipn"], 3000000)
        self.assertIn("lateCertificateReview", r["warnings"])
        d["events"][0]["date"] = 20260201
        self.assertIn("treatyPaymentReview", result(d)["warnings"])
        proof["received"] = 20260401
        self.assertEqual(invoke(d).returncode, 2)

    def test_opening_debt_tracks_origin_and_new_form_edition(self):
        d = year_data(2026, 3)
        d["forms"][0]["liquidation"] = 20260330
        d["opening"] = [
            dict(
                person="A",
                period="2025-12",
                incomeType="wage",
                net=27000000,
                ipn=3000000,
                opv=0,
                originStatus=dict(citizenship="UZ", tax="resident", basis="DEC"),
            )
        ]
        d["events"] = [pay(amount=27000000, ipn=3000000, opv=0, paidIncome=30000000)]
        f = result(d)["forms"][0]
        a = f["residenceAudit"][0]
        self.assertEqual(
            (a["originForm"], a["form"], a["recognized"]),
            ("200.02", "200.05", [20260108]),
        )
        self.assertIn("crossYearRoutingReview", f["warnings"])
        d["opening"][0]["originStatus"]["tax"] = "nonresident"
        self.assertEqual(invoke(d).returncode, 2)
        d["opening"][0]["incomeType"] = "nonresident"
        self.assertEqual(result(d)["forms"][0]["persons"][0]["columns"]["X"], 300000)

    def test_rollover_detects_citizenship_change_on_unchanged_amount(self):
        from test_chain200 import through, report, PERSON

        old, now = through(2025, 4), through(2026, 1)
        old["payments"]["events"].pop()
        old["config"]["employees"][0]["ledger"]["months"][-1]["crossBorder"] = foreign(
            202512, tax="resident", social="permanent"
        )["crossBorder"]
        debt = dict(
            person=PERSON,
            period="2025-12",
            net=23760000,
            ipn=2640000,
            opv=3000000,
            incomeType="wage",
            originStatus=dict(citizenship="UZ", tax="resident", basis="DEC"),
        )
        now["payments"]["opening"] = [debt]
        self.assertEqual(report(now, previous=old)["carry"]["status"], "matched")
        debt["originStatus"]["citizenship"] = "KZ"
        self.assertEqual(
            report(now, previous=old)["carry"]["differences"],
            [dict(row=1, period="2025-12", field="originStatus")],
        )


class Boundaries(unittest.TestCase):
    def test_basic_deduction_is_frozen_while_nonresident(self):
        x = dict(foreign(202601, tax="resident"), basic=True)
        y = switch(foreign(202602), "resident")
        z = dict(switch(foreign(202603, tax="resident"), "nonresident"), basic=True)
        r = compute(ledger(x, y, z))
        self.assertEqual(
            [m["slip"]["basic_deduction"] for m in r["months"]], [12975000, 0, 12975000]
        )
        self.assertEqual(r["nextOpening"]["basic"], 25950000)
        self.assertEqual(
            compute(ledger(x, dict(y, basic=True)))["error"], "nonresidentDeduction"
        )

    def test_equal_contract_remainders_and_reversed_input(self):
        for year in range(2023, 2027):
            d = year_data(year, 3)
            month = d["register"]["employees"][0]["ledger"]["months"][0]
            del month["gross"]
            month["contracts"] = [
                dict(contract=c, gross=15000005) for c in ("CB", "CA")
            ]
            a = result(d)["accounts"][0]
            self.assertEqual(
                [(part["contract"], part["opv"]) for part in a["allocations"]],
                [("CA", 1500001), ("CB", 1500000)],
            )
            month["contracts"].reverse()
            self.assertEqual(result(d)["accounts"][0]["allocations"], a["allocations"])

    def test_2024_ep_saved_reopened_and_compared(self):
        d = year_data(2024, 3)
        for m in d["register"]["employees"][0]["ledger"]["months"]:
            m.update(regime="single", evidence="EP", gross=100000000)
        post = dict(
            action="post", id="v1", organization="KZ", expectedRevision=0, data=d
        )
        with tempfile.TemporaryDirectory() as folder:
            args = ["--journal", str(Path(folder) / "journal.db")]
            for data in (post, post, dict(action="read", organization="KZ")):
                saved = json.loads(invoke(data, *args).stdout)
                self.assertEqual(saved["forms"][0]["lines"]["200.00.014"][3], 583552.5)

    def test_december_reclassification_removes_obsolete_january_transition(self):
        from test_settlement import sample

        d = sample()
        d["register"]["employees"][0]["ledger"]["months"] = [
            foreign(202512),
            switch(foreign(202601, tax="resident"), "nonresident"),
        ]
        change = correction(2025)
        change.update(date=20260215)
        change["residence"].update(fromMonth=202512, throughMonth=202512)
        d["corrections"] = [change]
        r = result(d)
        self.assertEqual(
            [a["originStatus"]["tax"] for a in r["accounts"]], ["resident", "resident"]
        )

    def test_replay_cannot_use_document_received_after_correction(self):
        d = history(2026)
        new = json.loads(json.dumps(d["register"]["employees"][0]["ledger"]))
        new["months"][1]["residenceChange"]["confirmedOn"] = 20260430
        new["months"][1]["gross"] += 100
        d["corrections"] = [
            dict(id="R", date=20260331, reason="revised", person="A", ledger=new)
        ]
        self.assertEqual(invoke(d).returncode, 2)

    def test_detail_requires_id_and_rounding_indices_restart_by_annex(self):
        d = history(2026)
        d["register"]["employees"][0]["ledger"]["months"][0]["gross"] += 50
        f = result(d)["forms"][0]
        self.assertEqual(
            [
                x["row"]
                for x in f["roundingAudit"]
                if x["line"] == "200.05" and x["slot"] == "H"
            ],
            [1],
        )
        control = invoke(d, "--template").stdout
        with tempfile.TemporaryDirectory() as folder:
            path = Path(folder) / "form.csv"
            for good, bad in (
                ("200.02;A;1;", "200.02;;;"),
                ("200.05;A;1;", "200.05;A;EP;"),
                ("200.01.001;;;", "200.01.001;A;1;"),
            ):
                self.assertIn(good, control)
                path.write_text(control.replace(good, bad))
                self.assertEqual(invoke(d, "--fno", str(path)).returncode, 2)

    def test_december_31_replay_preserves_settled_status_across_journal_reads(self):
        d = year_data(2026)
        d["register"]["employees"][0]["ledger"]["months"] = [
            foreign(202600 + i) for i in range(1, 13)
        ]
        d["events"] = [
            pay(
                period="2026-01",
                date=20260415,
                amount=27000000,
                paidIncome=30000000,
                ipn=3000000,
                opv=0,
            )
        ]
        d["corrections"] = [dict(correction(2026), date=20261231)]
        d["forms"].extend(dict(quarter=f"2026-Q{q}", confirmed=True) for q in (2, 4))
        post = dict(
            action="post", id="v1", organization="KZ", expectedRevision=0, data=d
        )
        expected = result(d)
        template = invoke(d, "--template").stdout
        d["events"][0]["evidence"] = "bank-line"
        with tempfile.TemporaryDirectory() as folder:
            args = ["--journal", str(Path(folder) / "journal.db")]
            for data in (post, post, dict(action="read", organization="KZ")):
                r = json.loads(invoke(data, *args).stdout)
                self.assertNotIn("error", r)
                self.assertEqual(r["adjustments"], expected["adjustments"])
                self.assertEqual(r["accounts"][0]["balance"], 0)
                self.assertEqual(r["forms"][-1]["persons"][-1]["columns"]["P"], 0)
                self.assertEqual(
                    invoke(
                        dict(action="read", organization="KZ"), *args, "--template"
                    ).stdout,
                    template,
                )
