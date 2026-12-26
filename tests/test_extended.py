"""Additional public JSON and report checks. All monetary values are tiyn."""

import calendar
import datetime as dt
import json
import random
import unittest

from test_payroll import compute
from test_taxes import ledger, row
from test_report import report
from test_replay import replay


def international(**kwargs):
    return dict(
        dict(
            tax="nonresident",
            citizenship="UZ",
            social="temporary",
            workCountry="KZ",
            taxProof="residence",
            socialProof="coverage",
        ),
        **kwargs,
    )


def foreign(ym=202601, amount=30000000, **kwargs):
    return row(ym, amount, basic=False, crossBorder=international(**kwargs))


class Extended(unittest.TestCase):
    def test_nonresident_is_separate_from_social_coverage(self):
        for ym in [202301, 202307, 202401, 202501, 202601, 202701]:
            with self.subTest(month=ym):
                x = foreign(ym)
                r = compute(ledger(x))
                self.assertNotIn("error", r)
                s = r["months"][0]["slip"]
                self.assertEqual(
                    [s[k] for k in ("ipn", "net", "opv", "opvr", "vosms", "oosms", "so")],
                    [3000000, 27000000, 0, 0, 0, 0, 0],
                )
                self.assertEqual(
                    s["sn"], 2850000 if ym < 202501 else 3300000 if ym < 202601 else 1800000
                )
                x["regime"] = "contract"
                c = compute(ledger(x))["months"][0]["slip"]
                self.assertEqual((c["ipn"], c["net"], c["sn"]), (6000000, 24000000, 0))
        x = foreign(social="permanent")
        s = compute(ledger(x))["months"][0]["slip"]
        self.assertEqual((s["ipn"], s["opv"], s["vosms"], s["so"]), (3000000, 3000000, 600000, 1350000))
        x = foreign(tax="resident")
        x["basic"] = True
        s = compute(ledger(x))["months"][0]["slip"]
        self.assertEqual((s["ipn"], s["opv"], s["sn"]), (1702500, 0, 1800000))

    def test_eaeu_and_progressive_income_require_separate_evidence(self):
        for country in ("RU", "BY", "KG", "AM"):
            x = foreign(citizenship=country, social="eaeu")
            s = compute(ledger(x))["months"][0]["slip"]
            self.assertEqual(
                (s["ipn"], s["opv"], s["opvr"], s["so"], s["vosms"], s["oosms"]),
                (3000000, 3000000, 1050000, 1350000, 600000, 900000),
            )
        for x in [
            foreign(citizenship="RU"),
            foreign(social="eaeu"),
            foreign(taxProof=" "),
            foreign(workCountry="DE"),
            foreign(socialProof=""),
            dict(foreign(), basic=True),
        ]:
            self.assertIn("error", compute(ledger(x)))
        a, b = compute(ledger(foreign(202601, 3676250000), foreign(202602, 10000000)))["months"]
        self.assertEqual((a["slip"]["ipn"], b["slip"]["ipn"]), (367625000, 1500000))
        self.assertIn("nonresidentScaleReview", b["warnings"])
        self.assertIn("error", compute(ledger(foreign(202601), row(202602))))
        self.assertEqual(compute(ledger(foreign(202501, 5000000)))["months"][0]["slip"]["ipn"], 500000)


def agreement(country="CN", end=20260702, **kwargs):
    return dict(
        dict(
            country=country,
            certificate="CERT",
            validFrom=20260101,
            validThrough=20261231,
            received=20261231,
            paidOn=20260731,
            review="DTT-26",
            complete=True,
            workDay=20260701,
            stays=[[20260101, end]],
            localEmployer=False,
            localCost=False,
            fixedBase=False,
            projectPE=False,
            related=False,
        ),
        **kwargs,
    )


def claim(country="CN", service=False, end=20260702, **kwargs):
    x = foreign(202607, treaty=agreement(country, end, **kwargs))
    if service:
        x["regime"] = "contract"
    return x


class Treaties(unittest.TestCase):
    def test_day_183_is_different_by_country_and_article(self):
        for country, service, end, days, tax in [
            ("CN", True, 20260701, 182, 0),
            ("CN", True, 20260702, 183, 6000000),
            ("CN", False, 20260702, 183, 0),
            ("CN", False, 20260703, 184, 3000000),
            ("UZ", True, 20260702, 183, 0),
            ("UZ", True, 20260703, 184, 6000000),
            ("RU", True, 20260703, 184, 0),
            ("RU", False, 20260703, 184, 3000000),
        ]:
            with self.subTest(country=country, service=service, end=end):
                out = compute(ledger(claim(country, service, end)))
                self.assertNotIn("error", out)
                a = out["months"][0]
                self.assertEqual(a["treaty"]["days"], days)
                self.assertEqual(a["treaty"]["article"], 14 if service else 15)
                self.assertEqual(a["slip"]["ipn"], tax)
                self.assertEqual(a["slip"]["net"], 30000000 - tax)
        for x in [claim(localEmployer=True), claim(localCost=True), claim("RU", True, fixedBase=True)]:
            r = compute(ledger(x))["months"][0]
            self.assertFalse(r["treaty"]["exempt"])
            self.assertGreater(r["slip"]["ipn"], 0)

    def test_rolling_twelve_months_can_start_mid_month(self):
        spans = [[20250717, 20251231], [20260701, 20260716]]
        for country, days, tax in [("RU", 184, 3000000), ("UZ", 184, 3000000), ("CN", 16, 0)]:
            m = compute(ledger(claim(country, stays=spans)))["months"][0]
            self.assertEqual((m["treaty"]["days"], m["slip"]["ipn"]), (days, tax))
        for y, days in [(2023, 365), (2024, 366), (2027, 365)]:
            x = foreign(
                y * 100 + 1,
                treaty=agreement(
                    "UZ",
                    workDay=y * 10000 + 101,
                    stays=[[(y - 1) * 10000 + 1231, y * 10000 + 1231]],
                    validFrom=y * 10000 + 101,
                    validThrough=y * 10000 + 1231,
                    received=y * 10000 + 131,
                    paidOn=y * 10000 + 131,
                ),
            )
            m = compute(ledger(x))["months"][0]
            self.assertEqual(m["treaty"]["days"], days)

    def test_treaty_evidence_and_earlier_audit_deadline(self):
        for options in [
            dict(received=20270401),
            dict(validThrough=20260630),
            dict(validFrom=20260702),
            dict(received=20260230),
            dict(auditEnd=20270115, received=20270109),
            dict(stays=[[20260101, 20260701], [20260701, 20260702]]),
            dict(stays=[]),
            dict(review=" "),
            dict(projectPE=True),
            dict(complete=False),
            dict(certificate=""),
            dict(related=True),
            dict(paidOn=20260700),
            dict(stays=[[20260230, 20260702]]),
        ]:
            with self.subTest(options=options):
                self.assertIn("error", compute(ledger(claim(**options))))
        for opts in [dict(received=20270331), dict(auditEnd=20270115, received=20270108)]:
            x = claim("RU", **opts)
            x["crossBorder"].update(citizenship="RU", social="eaeu")
            m = compute(ledger(x))["months"][0]
            self.assertEqual(
                (m["slip"]["ipn"], m["slip"]["opv"], m["slip"]["vosms"]), (0, 3000000, 600000)
            )
            self.assertIn("lateCertificateReview", m["warnings"])


def services(fee=6000000, **kw):
    return dict(dict(fee=fee, review="separate-scope", socialLimit="separate", independent=True), **kw)


class Combined(unittest.TestCase):
    def test_contract_deduction_and_one_annual_tax(self):
        for year, wbase, cbase, so, ipn in [
            (2023, 3970000, 5280000, 0, 925000),
            (2024, 3631200, 5280000, 0, 891120),
            (2025, 3295200, 4855000, 425000, 815020),
            (2026, 0, 835000, 270000, 83500),
        ]:
            with self.subTest(year=year):
                x = row(year * 100 + 1, 10000000, services=services())
                r = compute(ledger(x))
                self.assertNotIn("error", r)
                m = r["months"][0]
                s, c = m["slip"], m["services"]
                self.assertEqual(
                    [s["gross"], s["taxable"], s["ipn"], s["net"]],
                    [16000000, wbase + cbase, ipn, 14080000 - so - ipn],
                )
                self.assertEqual((c["taxable"], c["so"]), (cbase, so))
                self.assertEqual(s["gross_plus_employer"], 16000000 + m["employer"])
                self.assertEqual(
                    s["so"], compute(ledger(row(year * 100 + 1, 10000000)))["months"][0]["slip"]["so"]
                )
                self.assertEqual(s["closing"]["basic"], s["basic_deduction"])
        for bad in [services(independent=False), services(review=""), services(socialLimit="x")]:
            self.assertIn("error", compute(ledger(row(202601, services=bad))))

    def test_mixed_limit_conflict_is_visible_without_duplicate_caps(self):
        for policy, so in [("separate", 2975000), ("shared", 0)]:
            x = row(202601, 420000000, services=services(100000000, socialLimit=policy))
            m = compute(ledger(x))["months"][0]
            self.assertEqual(
                [m["slip"][k] for k in ("opv", "vosms", "oosms", "so")],
                [42500000, 3400000, 10200000, 2975000],
            )
            c = m["services"]
            self.assertEqual((c["opv"], c["vosms"], c["so"]), (500000, 0, so))
            self.assertEqual((c["sharedSO"], c["separateSO"]), (0, 2975000))
            self.assertIn("mixedLimitReview", m["warnings"])
        x = row(202601, 5000000, services=services(20000000))
        a = compute(ledger(x))["months"][0]
        self.assertEqual(a["services"]["basic"], 8575000)
        self.assertEqual(a["slip"]["basic_deduction"], 12975000)
        self.assertEqual(a["slip"]["ipn"], 812500)


def expense(day, amount, kind="domestic", **kw):
    return dict(dict(id=str(day), date=day, kind=kind, amount=amount, evidence="order"), **kw)


class Expenses(unittest.TestCase):
    def test_day_limits_and_taxable_excess(self):
        for y, mrp in [(2023, 345000), (2024, 369200), (2025, 393200), (2026, 432500)]:
            ym = y * 100 + 1
            first = (y - 1) * 10000 + 1201
            lines = [
                expense(ym * 100 + 9, 6 * mrp + 1, firstDay=first),
                expense(ym * 100 + 10, 500000, firstDay=first),
                expense(ym * 100 + 11, 9 * mrp, "abroad", firstDay=ym * 100 + 11),
            ]
            a = compute(ledger(row(ym, expenses=lines)))["months"][0]
            self.assertEqual([z["exempt"] for z in a["expenses"]], [6 * mrp, 0, 8 * mrp])
            base = compute(ledger(row(ym, 30000000 + 500001 + mrp)))["months"][0]["slip"]
            for key in ("gross", "net", "gross_plus_employer"):
                base[key] += 14 * mrp
            self.assertEqual(a["slip"], base)

    def test_evidence_and_field_allowance(self):
        for y, cap in [(2023, 690000), (2025, 786400), (2026, 2595000)]:
            day = y * 10000 + 101
            paid = [
                expense(day, 3000000, "field", **({"limit": 3500000} if y >= 2026 else {})),
                expense(day + 1, 500000, "itinerant", limit=350000),
            ]
            other = [expense(day, 500000, k, id=k) for k in ["fare", "lodging", "visa"]]
            m = compute(ledger(row(y * 100 + 1, 0, expenses=paid + other)))["months"][0]
            self.assertEqual([p["exempt"] for p in m["expenses"]], [cap, 350000] + [500000] * 3)
            m = compute(ledger(row(y * 100 + 1, 0, expenses=other)))["months"][0]
            self.assertEqual((m["slip"]["net"], m["employer"]), (1500000, 0))
        for bad in [
            [dict(other[0], evidence=" ")],
            [dict(other[0], kind="gift")],
            [dict(other[0], date=20260132)],
            other * 2,
            [paid[0], dict(paid[0], id="new")],
            [expense(day, 1000, firstDay=day + 1)],
            [expense(day, 1000, "field")],
        ]:
            self.assertIn("error", compute(ledger(row(202601, expenses=bad))))
        self.assertIn(
            "error",
            compute(
                ledger(
                    row(202601, expenses=other), row(202602, expenses=[dict(other[0], date=20260201)])
                )
            ),
        )


def split(ym=202601, stop=31, after="permanent12", first=9000000, last=21000000):
    return row(
        ym,
        first + last,
        status="split",
        evidence="payroll opinion",
        segments=[
            dict(
                start=ym * 100 + 1, stop=ym * 100 + 15, gross=first, status="ordinary", evidence="sheet"
            ),
            dict(start=ym * 100 + 16, stop=ym * 100 + stop, gross=last, status=after, evidence="proof"),
        ],
    )


class Changes(unittest.TestCase):
    def test_each_contribution_has_one_monthly_base(self):
        x = split()
        r = compute(ledger(x))
        self.assertNotIn("error", r)
        a = r["months"][0]
        self.assertIn("midMonthReview", a["warnings"])
        self.assertEqual(
            [a["slip"][k] for k in ("opv", "opvr", "vosms", "oosms", "so", "sn", "taxable", "ipn")],
            [900000, 315000, 180000, 270000, 1455000, 1735200, 15945000, 1594500],
        )
        x["segments"][1]["opvElection"] = True
        self.assertEqual(compute(ledger(x))["months"][0]["slip"]["opv"], 3000000)
        for ym, stop, so in [(202301, 31, 245000), (202402, 29, 297500), (202606, 30, 425000)]:
            x = split(ym, stop, "retired", first=1000000)
            a = compute(ledger(x, birth=ym // 100 - 63))["months"][0]
            self.assertEqual((a["slip"]["so"], a["slip"]["vosms"]), (so, 20000))
            x = split(ym, stop, "student", first=1000000, last=1000000)
            a = compute(ledger(x))["months"][0]["slip"]
            self.assertEqual((a["so"], a["vosms"], a["opv"]), (so, 20000, 200000))

    def test_verified_personal_deduction_and_invalid_allocations(self):
        x = dict(split(), personal=True)
        a = compute(ledger(x))["months"][0]
        self.assertEqual((a["personal"], a["slip"]["ipn"]), (15945000, 0))
        self.assertEqual(
            a["eligible"],
            dict(pension=9000000, employerPension=9000000, health=9000000, social=30000000),
        )
        for key, value in [
            ("start", 20260117),
            ("start", 20260115),
            ("stop", 20260130),
            ("stop", 20260201),
            ("gross", 0),
            ("evidence", " "),
            ("status", "bad"),
        ]:
            y = split()
            y["segments"][1][key] = value
            self.assertIn("error", compute(ledger(y)))
        for y in [
            dict(x, status="ordinary"),
            dict(x, evidence=""),
            dict(x, services=services()),
            dict(x, segments=[]),
            dict(split(after="student"), personal=True),
        ]:
            self.assertIn("error", compute(ledger(y)))


class History(unittest.TestCase):
    def test_two_half_tiyn_roundings_do_not_break_history(self):
        x = row(202301, 30000006, basic=False, services=services(6000006))
        r = compute(ledger(x, row(202302)))
        self.assertNotIn("error", r)
        self.assertEqual(r["months"][0]["slip"]["ipn"], 3168001)


class Reports(unittest.TestCase):
    def test_explanations_match_tax_bases(self):
        for x, labels in [
            (
                claim("UZ", certificate="<cert>"),
                ["Нерезидент", "ст. 15", "183", "&lt;cert&gt;", "после выплаты"],
            ),
            (foreign(amount=3700000000), ["8 500 МРП"]),
            (split(), ["20260116", "Смена статуса", "210 000"]),
            (row(202601, services=services(100000000)), ["СО исполнителя", "Общий предел", "ГПХ"]),
            (
                row(202601, expenses=[expense(20260101, 3000000, firstDay=20260101)]),
                ["Вне дохода", "25 950", "4 050"],
            ),
        ]:
            page = report(json.dumps(ledger(x)))
            self.assertEqual(page.returncode, 0, page.stderr)
            for label in labels:
                self.assertIn(label, page.stdout)
            self.assertNotIn("Уменьшение на 90%", page.stdout)
            self.assertNotIn("<cert>", page.stdout)

    def test_targeted_correction_and_replay(self):
        orig = ledger(row(202601, 10000000, services=services()), split(202602, 28))
        entry = dict(id="A", reason="акт", month=202601, serviceAmount=1000000)
        other = dict(id="B", reason="табель", month=202602, amount=1000000, segmentStart=20260216)
        journal = dict(original=orig, corrections=[entry, entry, other])
        r = replay(journal)
        self.assertNotIn("error", r)
        self.assertEqual(r["duplicates"], ["A"])
        first = r["versions"][1]["changes"][0]
        self.assertEqual((first["gross"], first["service_so"], first["so"]), (1000000, 45000, 0))
        second = r["versions"][2]["changes"][1]
        self.assertEqual((second["gross"], second["opv"], second["so"]), (1000000, 0, 50000))
        for bad in [
            dict(entry, month=202602),
            dict(other, segmentStart=20260212),
            dict(other, segmentStart=False),
            dict(entry, serviceAmount=-6000000),
        ]:
            self.assertIn("error", replay(dict(journal, corrections=[bad])))

    def test_audit_counterexamples_outside_interface(self):
        for x in [
            foreign(202812),
            row(202601, services=[services(), services()]),
            dict(split(), services=services()),
            row(202601, services=dict(services(), opv=0)),
        ]:
            self.assertIn("error", compute(ledger(x)))

    def test_one_complete_presence_record_for_year(self):
        first = claim("CN", end=20260801)
        second = claim("CN", end=20260801, workDay=20260801, paidOn=20260831)
        second["month"] = 202608
        self.assertNotIn("error", compute(ledger(first, second)))
        for z in [dict(country="RU"), dict(stays=[[20260801, 20260801]])]:
            x = claim("CN", end=20260801, workDay=20260801, paidOn=20260831)
            x["month"] = 202608
            x["crossBorder"]["treaty"].update(z)
            self.assertIn("error", compute(ledger(first, x)))

    def test_nonresident_travel_only_excess_is_income(self):
        for year, cap in [(2023, 2070000), (2026, 2595000)]:
            x = foreign(year * 100 + 1)
            day = year * 10000 + 101
            x["expenses"] = [expense(day, cap + 100000, firstDay=day)]
            a = compute(ledger(x))["months"][0]["slip"]
            self.assertEqual((a["ipn"], a["net"]), (3010000, 27090000 + cap))


class CalendarReference(unittest.TestCase):
    def test_unchanged_status_all_sixty_months(self):
        rng = random.Random(37)
        plain = []
        parts = []
        for y in range(2023, 2028):
            for m in range(1, 13):
                ym = 100 * y + m
                stop = calendar.monthrange(y, m)[1]
                a, b = rng.randrange(100000000), rng.randrange(100000000)
                plain.append(row(ym, a + b))
                parts.append(split(ym, stop, "ordinary", a, b))
        x, y = [compute(ledger(*z))["months"] for z in (plain, parts)]
        self.assertEqual(len(y), 60)
        self.assertEqual([r["slip"] for r in x], [r["slip"] for r in y])

    def test_rolling_windows_against_date_sets(self):
        rng = random.Random(137)

        def days(x):
            return int(x.strftime("%Y%m%d"))

        D = dt.date
        T = dt.timedelta
        for y in range(2023, 2028):
            for m in [1, 2, 3, 7, 12]:
                ym = 100 * y + m
                first = D(y, m, 1)
                last = D(y, m, calendar.monthrange(y, m)[1])
                R = {first + T(days=i) for i in range(-365, 366) if rng.random() < 0.49} | {first}
                intervals = []
                for date in sorted(R):
                    if intervals and date == intervals[-1][1] + T(days=1):
                        intervals[-1][1] = date
                    else:
                        intervals.append([date, date])

                def windows():
                    start = first - T(days=366)
                    while start <= last:
                        try:
                            end = start.replace(year=start.year + 1)
                        except ValueError:
                            end = D(start.year + 1, 3, 1)
                        if end > first:
                            yield sum(start <= q < end for q in R)
                        start += T(days=1)

                expect = max(windows())
                z = agreement(
                    "UZ",
                    workDay=days(first),
                    paidOn=days(last),
                    received=days(last),
                    validFrom=y * 10000 + 101,
                    validThrough=y * 10000 + 1231,
                    stays=[[days(a), days(b)] for a, b in intervals],
                )
                a = compute(ledger(foreign(ym, treaty=z)))["months"][0]
                self.assertEqual(expect, a["treaty"]["days"], ym)
