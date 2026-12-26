"""KZ leave interruptions through concurrentLeave and printable reports. Tiyn."""

import unittest
from test_benefits import leave, row, sick
from test_concurrent_leave import pair
from test_p20_21 import book
from test_payroll import compute


def recall(decision="carry", **changes):
    return dict(
        dict(
            date=20261221,
            consent="C",
            order="O",
            decision=decision,
            necessity="N",
            age=35,
            pregnancyCertificate=False,
            hazardous=False,
        ),
        **changes,
    )


def jobs():
    q = pair()
    for job in (q["main"], q["secondary"]):
        job["book"] = book(20261101, 20270228)
    return q


def approve(q):
    r = compute(q)
    assert "alignmentReview" in r["warnings"]
    q["alignment"] = dict(document="checked", jobs=r["alignmentBasis"])


class Breaks(unittest.TestCase):
    def test_recall_only_on_second_contract(self):
        q = jobs()
        q["secondary"]["recall"] = recall()
        r = compute(q)
        self.assertIn("jobs", r)
        a, b = r["jobs"]
        self.assertEqual(
            (a["event"]["gross"], b["event"]["gross"]), (10000000, 2000000)
        )
        self.assertEqual((b["book"]["used"], b["book"]["deferred"]), (6, 8))
        self.assertEqual(
            (b["adjustment"]["delta"], b["event"]["last"]), (-3000000, 20261220)
        )
        self.assertIn("alignmentReview", r["warnings"])
        self.assertEqual(r["months"], [])
        approve(q)
        self.assertEqual(compute(q)["months"][0]["gross"], 12000000)

    def test_compensation_replaces_released_leave_and_never_duplicates_it(self):
        q = jobs()
        j = q["secondary"]
        j["recall"] = recall("pay")
        r = compute(q)
        self.assertIn("compensationReview", r["warnings"])
        self.assertEqual(r["months"], [])
        j["recall"]["settlement"] = dict(
            document="S", expected=3000000, credited=3000000
        )
        approve(q)
        result = compute(q)
        self.assertEqual(result["months"][0]["gross"], 15000000)
        x = result["jobs"][1]
        self.assertEqual(
            (x["book"]["used"], x["book"]["compensated"], x["book"]["deferred"]),
            (6, 8, 0),
        )
        self.assertEqual(
            (x["adjustment"]["compensation"], x["adjustment"]["toSettle"]), (3000000, 0)
        )
        j["recall"]["settlement"]["expected"] += 1
        self.assertEqual(compute(q), {"error": "invalidRecallSettlement"})

    def test_no_transfer_sick_only_after_leave_and_unpaid_gap(self):
        q = jobs()
        q["main"]["benefits"]["events"] = [leave(days=16)]
        q["unpaidRequest"] = "gap"
        q["secondary"]["benefits"]["events"].append(sick(20261228, 4))
        r = compute(q)
        self.assertIn("jobs", r)
        x = r["jobs"][1]
        self.assertEqual((x["event"]["gross"], x["book"]["used"]), (5000000, 14))
        self.assertEqual(
            x["sickness"][0]["excludedDates"], [20261228, 20261229, 20261230]
        )
        self.assertEqual(x["sickness"][0]["gross"], 500000)
        self.assertEqual(r["months"][0]["contracts"][1]["gross"], 5500000)

    def test_transfer_releases_only_authorized_days_for_sickness(self):
        q = jobs()
        for j in (q["main"], q["secondary"]):
            j["benefits"]["events"].append(sick(20261218, 4))
            j["transfer"] = dict(kind="sick", request="R", date=20261219, order="T")
        r = compute(q)
        self.assertIn("jobs", r)
        x = r["jobs"][1]
        self.assertEqual(
            (x["event"]["gross"], x["sickness"][0]["gross"]), (4000000, 1000000)
        )
        self.assertEqual((x["book"]["used"], x["book"]["deferred"]), (10, 4))
        self.assertEqual(
            x["adjustment"]["released"], [20261218, 20261219, 20261220, 20261221]
        )
        self.assertEqual(r["months"][0]["gross"], 15000000)
        q["secondary"]["transfer"]["dates"] = [20261221]
        r = compute(q)
        self.assertIn("alignmentReview", r["warnings"])
        self.assertEqual(r["jobs"][1]["sickness"][0]["gross"], 500000)
        self.assertEqual(r["jobs"][1]["book"]["used"], 13)
        q["secondary"]["transfer"]["date"] = 20261229
        self.assertEqual(compute(q), {"error": "invalidTransferRequest"})

    def test_carry_rebooked_next_month_uses_new_average_and_consumes_once(self):
        from copy import deepcopy

        q = jobs()
        j = q["secondary"]
        j["recall"] = recall()
        newer = deepcopy(j["benefits"])
        newer["events"] = [dict(leave=dict(id="R", start=20270111, days=8, granted=0))]
        newer["history"].append(row(202612, 14000000))
        j["replacement"] = dict(order="R", benefits=newer)
        approve(q)
        r = compute(q)
        self.assertIn("jobs", r)
        x = r["jobs"][1]
        self.assertEqual((x["book"]["used"], x["book"]["deferred"]), (14, 0))
        self.assertEqual([m["gross"] for m in r["months"]], [12000000, 3600000])
        self.assertEqual(x["replacement"]["average"]["rate"], 600000)
        self.assertEqual(x["adjustment"]["rebooked"], 8)
        newer["events"][0]["leave"]["days"] = 9
        self.assertEqual(compute(q), {"error": "invalidReplacement"})

    def test_notice_boundary_whole_shift_and_maternity(self):
        q = jobs()
        for j in (q["main"], q["secondary"]):
            j["transfer"] = dict(
                kind="schedule", date=20261130, order="T", request="notice"
            )
        r = compute(q)
        self.assertIn("jobs", r)
        self.assertEqual(r["jobs"][0]["book"]["deferred"], 14)
        self.assertEqual(r["jobs"][1]["event"]["gross"], 0)
        self.assertEqual(r["months"][0]["gross"], 0)
        q["main"]["transfer"]["date"] = 20261201
        self.assertEqual(compute(q), {"error": "invalidTransferRequest"})
        q["main"].pop("transfer")
        j["transfer"] = dict(
            kind="maternity",
            date=20261222,
            order="T",
            request="R",
            maternity=dict(start=20261221, end=20270220, document="M"),
        )
        x = compute(q)["jobs"][1]
        self.assertEqual((x["book"]["deferred"], x["event"]["gross"]), (8, 2000000))
        self.assertNotIn("sickness", x)

    def test_2023_roster_sickness_and_historical_confirmation(self):
        from test_payroll import facts

        b = facts("roster-2023")
        b["loadBP"] = 5000
        b["events"].append(sick(20230202, 2, missed=[[20230202, 660], [20230203, 660]]))
        q = dict(
            mode="concurrentLeave",
            main=dict(
                contract="M",
                employer="B",
                order=dict(start=20230201, days=14, document="M"),
            ),
            secondary=dict(
                contract="S",
                employer="A",
                benefits=b,
                transfer=dict(kind="sick", date=20230202, request="R", order="O"),
            ),
        )
        r = compute(q)
        self.assertIn("jobs", r)
        self.assertEqual(r["months"], [])
        x = r["jobs"][0]
        self.assertEqual(x["event"]["comparison"]["minutes"], 3300)
        self.assertEqual(x["event"]["gross"], 11000000)
        self.assertEqual(x["sickness"][0]["gross"], 4400000)
        approve(q)
        b["sickReviews"] = [
            dict(
                id="S",
                certificate="doc-S",
                start=20230202,
                last=20230203,
                minutes=1320,
                amount=4400000,
                document="proof",
            )
        ]
        self.assertEqual(compute(q)["months"][0]["gross"], 15400000)

    def test_raise_during_released_days_applies_to_subsequent_days(self):
        from test_leave_changes import revised, raise_on

        q = revised(raise_on(20261221))
        j = q["secondary"]
        j["benefits"]["events"].append(sick(20261218, 4))
        j["transfer"] = dict(kind="sick", date=20261219, request="R", order="T")
        r = compute(q)
        self.assertIn("jobs", r)
        x = r["jobs"][1]
        self.assertEqual(
            (x["event"]["gross"], x["adjustment"]["original"]), (4500000, 5600000)
        )
        self.assertEqual(
            [s["amount"] for s in x["event"]["revision"]["segments"]],
            [1500000, 3000000],
        )
        q = revised(raise_on(loadBP=2500), basis="hour")
        j = q["secondary"]
        j["benefits"]["leaveChange"]["decision"] = dict(
            method="effective", document="T", expected=3800000
        )
        j["recall"] = recall(date=20261222)
        x = compute(q)["jobs"][1]
        self.assertEqual(
            (x["event"]["gross"], x["event"]["lines"][0]["units"]), (2300000, 1080)
        )

    def test_per_contract_caps_2023_and_no_payment_without_transfer(self):
        q = pair()
        for j in (q["main"], q["secondary"]):
            b = j["benefits"]
            b.update(
                hired=202305,
                history=[row(202305, 60000000)],
                events=[leave(20230626, 14), sick(20230626, 14)],
            )
        r = compute(q)
        for job in r["jobs"]:
            self.assertEqual(job["sickness"][0]["gross"], 0)
        for j in (q["main"], q["secondary"]):
            j["transfer"] = dict(kind="sick", request="R", date=20230626, order="T")
        r = compute(q)
        self.assertEqual([m["gross"] for m in r["months"]], [10350000, 23250000])
        for x in r["jobs"]:
            self.assertEqual(x["event"]["gross"], 3000000)  # July 10 remains leave
            self.assertEqual(x["adjustment"]["deferred"], 13)
            self.assertEqual(x["sickness"][0]["gross"], 13800000)

    def test_hourly_leave_uses_separate_worked_days_for_sick_pay(self):
        q = jobs()
        j = q["secondary"]
        b = j["benefits"]
        b.update(basis="hour", history=[row(202611, 10000000, 4800, 4800)])
        b["events"].append(sick(20261218, 4))
        self.assertEqual(compute(q), {"error": "invalidBasis"})
        j["sickDays"] = [row(202611, 10000000, 16, 20)]
        j["transfer"] = dict(kind="sick", date=20261218, request="R", order="T")
        r = compute(q)
        self.assertIn("jobs", r)
        x = r["jobs"][1]
        self.assertEqual(
            (x["event"]["gross"], x["sickness"][0]["gross"]), (4000000, 1250000)
        )

    def test_conflicting_dates_and_protected_people(self):
        for patch in [
            dict(age=17),
            dict(hazardous=True),
            dict(pregnancyCertificate=True),
            dict(order=" "),
            dict(consent=""),
            dict(necessity=""),
        ]:
            q = jobs()
            q["secondary"]["recall"] = recall(**patch)
            self.assertEqual(compute(q), {"error": "recallForbidden"})
        q = jobs()
        j = q["secondary"]
        j["recall"] = recall()
        j["benefits"]["events"].append(sick(20261220, 3))
        self.assertEqual(compute(q), {"error": "recallDuringSickness"})

    def test_printable_distinguishes_leave_sickness_and_credit(self):
        from test_report import report
        import json

        q = jobs()
        j = q["secondary"]
        j["benefits"]["events"].append(sick(20261218, 4))
        j["transfer"] = dict(kind="sick", date=20261219, request="R", order="<T>")
        page = report(json.dumps(q)).stdout
        for part in [
            "Перенос",
            "&lt;T&gt;",
            "Больничный",
            "10 000",
            "40 000",
            "по договорам",
            "Предварительн",
        ]:
            self.assertIn(part, page)
        self.assertNotIn("<T>", page)
        j["benefits"]["events"].pop()
        del j["transfer"]
        j["recall"] = recall(
            "pay", settlement=dict(document="<P>", credited=1000000, expected=3000000)
        )
        page = report(json.dumps(q)).stdout
        for part in [
            "Отзыв",
            "&lt;P&gt;",
            "Компенсация",
            "30 000",
            "Осталось зачесть или выплатить · 20 000",
        ]:
            self.assertIn(part, page)

    def test_main_recall_cannot_leave_obsolete_unpaid_dates(self):
        q = jobs()
        q["main"]["benefits"]["events"] = [leave(days=20)]
        q["main"]["recall"] = recall()
        q["unpaidRequest"] = "original"
        self.assertEqual(compute(q), {"error": "unpaidDatesReview"})

    def test_changed_start_before_original_and_shifted_partial_overlap(self):
        from copy import deepcopy

        q = jobs()
        for j in (q["main"], q["secondary"]):
            j["transfer"] = dict(
                kind="agreement", date=20261201, order="T", request="agreement"
            )
            b = deepcopy(j["benefits"])
            b["events"] = [dict(leave=dict(id="R", start=20261210, days=14, granted=0))]
            j["replacement"] = dict(order="new", benefits=b)
        r = compute(q)
        self.assertIn("jobs", r)
        self.assertEqual(r["jobs"][1]["book"]["used"], 14)
        self.assertEqual(r["jobs"][1]["book"]["deferred"], 0)
        self.assertEqual(r["months"][0]["gross"], 15000000)

    def test_new_order_invalidates_alignment_and_same_settlement_needs_review(self):
        q = jobs()
        q["secondary"]["recall"] = recall()
        approve(q)
        q["secondary"]["recall"]["order"] = "reissued"
        self.assertEqual(compute(q), {"error": "invalidAlignment"})
        q = jobs()
        for key, value in [("main", 6000000), ("secondary", 3000000)]:
            q[key]["recall"] = recall(
                "pay", settlement=dict(document="same", expected=value, credited=value)
            )
        r = compute(q)
        self.assertEqual(r["months"], [])
        self.assertIn("duplicateSettlementReview", r["warnings"])

    def test_summed_sick_releases_hours_not_balance_2024_onward(self):
        # 1,250 KZT/hour, half load. A four-day certificate has 13 hours on the actual roster.
        for year, minutes, days in [
            (2024, 1992 * 60, 353),
            (2025, 1968 * 60, 352),
            (2026, 1976 * 60, 353),
            (2027, 1976 * 60, 352),
        ]:
            feb = year * 10000 + 200
            q = pair()
            for j in (q["main"], q["secondary"]):
                b = j["benefits"]
                b.update(
                    loadBP=5000,
                    basis="summed",
                    hired=year * 100 + 1,
                    history=[row(year * 100 + 1, 10000000, 4800, 4800)],
                    events=[
                        leave(feb + 1, 14),
                        sick(
                            feb + 5,
                            4,
                            missed=[
                                [feb + 5, 360],
                                [feb + 6, 0],
                                [feb + 7, 420],
                                [feb + 8, 0],
                            ],
                        ),
                    ],
                )
                j["transfer"] = dict(kind="sick", order="T", request="R", date=feb + 5)
            r = compute(q)
            self.assertIn("months", r)
            for j in r["jobs"]:
                self.assertEqual(j["sickness"][0]["gross"], 1625000)
                self.assertEqual(
                    j["event"]["gross"], round(125000 * minutes * 5 / (60 * days))
                )
            self.assertEqual(len(r["months"][0]["contracts"]), 2)

    def test_report_full_transfer_has_no_spurious_end_or_payment_deadline(self):
        from test_report import report
        import json

        q = jobs()
        for j in (q["main"], q["secondary"]):
            j["transfer"] = dict(
                kind="schedule", date=20261130, order="T", request="notice"
            )
        html = report(json.dumps(q)).stdout
        self.assertIn("Весь отпуск перенесён", html)
        self.assertNotIn("срок оплаты", html)
