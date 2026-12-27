"""Selected FNO 200 control cells, not an XML declaration or filing client."""

import calendar
import re
from collections import defaultdict
from decimal import Decimal
from itertools import groupby

from cash import day, require
from recognition import allocated
from residence import annex, profile, audit_routes
from zup import total_so


def kzt(value):
    return (1 if value >= 0 else -1) * ((abs(value) + 50) // 100)


def displayed(audit, line, slot, value, **scope):
    shown = kzt(value)
    delta = shown * 100 - value
    if delta:
        audit.append(
            dict(
                line=line,
                slot=slot,
                rawTiyn=value,
                shown=shown,
                changeTiyn=delta,
                **scope,
            )
        )
    return shown


def month_end(label):
    year, m = map(int, label.split("-"))
    return year * 10000 + m * 100 + calendar.monthrange(year, m)[1]


def span(request, as_of):
    require(
        isinstance(request, dict)
        and set(request) in ({"quarter", "confirmed"}, {"quarter", "confirmed", "liquidation"})
        and request["confirmed"] is True,
        "unconfirmedHistory",
    )
    label = request["quarter"]
    require(re.fullmatch(r"202[3-7]-Q[1-4]", label), "invalidQuarter")
    year, q = int(label[:4]), int(label[-1])
    months = [f"{year}-{m:02}" for m in range(q * 3 - 2, q * 3 + 1)]
    last = request.get("liquidation", month_end(months[-1]))
    require(day(last) in months and last <= as_of, "incompleteQuarter")
    return year, q, months, last


def tax_rows(reg, rows):
    facts = {
        (emp["person"], f"{m['month'] // 100}-{m['month'] % 100:02}"): m
        for emp in reg["employees"]
        for m in emp["ledger"]["months"]
    }
    return {(r["person"], r["period"]): (r, facts[r["person"], r["period"]]) for r in rows}


FIELDS = "gross opv vosms ipn so sn oppv oosms opvr".split()
COLUMNS = {
    "200.02": ("P T U Z AI AJ AK AL AM", "O R S V AE AF AG AH AI"),
    "200.05": ("H K L Q Z AA AB AC AD", "H K L O W X Y Z AA"),
}
CASH_COLUMNS = {"200.02": ("AB AC AD", "X Y Z"), "200.05": ("S T U", "Q R S")}


def route(person, m, year):
    if m["regime"] == "single":
        return "200.06", person, "EP"
    return (annex(profile(m), year), person, "2" if m["regime"] == "contract" else "1")


def detail_accrual(persons, target, r, year):
    form, name, _ = target
    cells = persons[target]
    if form == "200.06":
        ep = r["single"]
        for col, value in zip(
            "EFGHIJKLM",
            (
                r["gross"],
                ep["full"],
                r["ipn"],
                r["opv"],
                r["vosms"],
                r["so"],
                r["oosms"],
                r["opvr"],
                ep["due"],
            ),
            strict=True,
        ):
            if year >= 2024 or col != "L":
                cells[col] += value
        return
    for col in CASH_COLUMNS[form][year >= 2026].split():
        cells.setdefault(col, 0)
    service = r.get("services")
    for k, col in zip(FIELDS, COLUMNS[form][year >= 2026].split(), strict=True):
        if year == 2023 and k == "opvr":
            continue
        other = service.get("fee" if k == "gross" else k, 0) if service else 0
        # The wage slip already excludes service SO, unlike gross and IPN.
        cells[col] += r[k] - (0 if k == "so" else other)
        if service:
            persons[form, name, "2"][col] += other


def build_form(request, as_of, reg, rows, opening, events, versions=()):
    year, q, months, last = span(request, as_of)
    end = day(last)
    initial = months[0]
    annual = year >= 2025 and (q == 4 or "liquidation" in request)
    start = f"{year}-01" if annual else initial
    facts = tax_rows(reg, rows)
    require(
        all(
            (emp["person"], f"{year}-{m:02}") in facts
            for emp in reg["employees"]
            for m in range(int(start[-2:]), int(end[-2:]) + 1)
        ),
        "incompleteHistory",
    )
    if "liquidation" in request:
        require(not any(p > end for _, p in facts), "postLiquidationAccrual")
    monthly = defaultdict(lambda: [0, 0, 0])

    def add(code, period, amount):
        monthly[code][months.index(period)] += amount

    # Balances belong to the original obligation. Never offset people or months.
    outstanding = {(r["person"], r["period"]): [r["net"], r["ipn"]] for r in opening}
    before = {k: v.copy() for k, v in outstanding.items()}
    persons = defaultdict(lambda: defaultdict(int))
    routes = {key: route(key[0], m, year) for key, (_, m) in facts.items()}

    def in_detail(target, p):
        if target[0] == "200.02":
            return p >= initial
        if target[0] == "200.06" and year == 2025:
            return p >= initial
        return (annual or year < 2025) and p >= start

    parts = allocated(rows, [e for e in events if e["date"] <= last], opening, reg, versions)
    warnings = set()
    service_payments = []
    split_people = set()
    unallocated = {}
    for entry in opening:
        name = entry["person"]
        key = name, entry["period"]
        kind = entry.get("incomeType")
        if "originStatus" in entry:
            routes[key] = (annex(entry["originStatus"], year), name, "1")
        elif kind == "single":
            routes[key] = ("200.06", name, "EP")
        elif kind == "nonresident":
            routes[key] = ("200.02", name, "1")
        else:
            routes[key] = ("200.05", name, "2" if kind == "contract" else "1")
            if kind in (None, "mixed") and key not in parts:
                unallocated[key] = "openingIncomeReview" if kind is None else "splitPaymentReview"
                warnings.add(unallocated[key])

    for key, (r, m) in facts.items():
        _, p = key
        if p > end:
            continue
        outstanding[key] = [r["net"], r["ipn"]]
        if p < initial:
            before[key] = outstanding[key].copy()
        if p < start:
            continue
        warnings.update(r["warnings"])
        regime = m["regime"]
        if regime != "company" or "sector" in m or "services" in m or "crossBorder" in m or r.get("expenses"):
            warnings.add("specialProfileReview")
        if p >= initial:
            add("200.00.003", p, r["oppv"])
            if regime == "single":
                if year == 2023 and q == 1:
                    warnings.add("firstSingleEditionReview")
                    continue
                add("200.00.015" if year >= 2026 else "200.00.014", p, r["single"]["due"])
            else:
                sn = {"agriculture": "006", "entrepreneur": "007", "farm": "007"}.get(regime, "005")
                if m.get("sector", {}).get("kind") == "agriculture":
                    split = r["sectorAudit"]
                    require(split["ordinaryTax"] + split["specialTax"] == r["sn"], "sectorMismatch")
                    add("200.00.005", p, split["ordinaryTax"])
                    add("200.00.006", p, split["specialTax"])
                else:
                    add("200.00." + sn, p, r["sn"])
                add("200.00.008", p, total_so(r))
                for code, field in [
                    ("200.01.001", "gross"),
                    ("200.01.003", "ipn"),
                    ("200.01.008", "taxable"),
                    ("200.00.010", "oosms"),
                    ("200.00.011", "vosms"),
                ]:
                    add(code, p, r[field])
                if year >= 2024:
                    add("200.00.013", p, r["opvr"])
        if in_detail(routes[key], p):
            detail_accrual(persons, routes[key], r, year)
            if r.get("services") and key not in parts:
                split_people.add(routes[key][:2])
    for e in events:
        if e["kind"] in ("remit", "collection") or e["date"] > last:
            continue
        p = day(e["date"])
        key = (e["person"], e["period"])
        sign = -1 if e["kind"] == "return" else 1
        require(key in outstanding, "missingObligation")
        if "ipn" not in e:
            warnings.add("missingAllocation")
        if sign < 0 and any(e.get(k) for k in ("ipn", "opv", "paidIncome")):
            warnings.add("returnTaxReview")
        for balances in (outstanding, before) if p < initial else (outstanding,):
            balances[key][0] -= sign * e["amount"]
            balances[key][1] -= sign * e.get("ipn", 0)
        target = routes[key]
        if target[0] == "200.06":
            continue
        if p >= initial:
            for code, field in [
                ("200.00.001", "ipn"),
                ("200.00.002", "opv"),
                ("200.01.007", "paidIncome"),
            ]:
                add(code, p, sign * e.get(field, 0))
        if in_detail(target, p):
            if key in unallocated:
                split_people.add(target[:2])
                if unallocated[key] == "openingIncomeReview":
                    split_people.add(("200.02", key[0]))
                continue
            if key in parts and e.get("incomeType") == "contract":
                target = (*target[:2], "2")
            if key not in parts and key in facts and "services" in facts[key][0]:
                split_people.add(target[:2])
                warnings.add("splitPaymentReview")
                continue
            if target[0] == "200.05" and target[2] == "2" and e["kind"] == "payment":
                service_payments.append(dict(accrual=key[1], date=e["date"]))
            cols = CASH_COLUMNS[target[0]][year >= 2026].split()
            for field, col in zip(("paidIncome", "ipn", "opv"), cols, strict=True):
                persons[target][col] += sign * e.get(field, 0)
    for key, (net, _) in outstanding.items():
        target = routes[key]
        if target[0] == "200.06" or not in_detail(target, key[1]):
            continue
        if key in parts and len(parts[key]) == 2:
            col = {"200.02": ("AA", "W"), "200.05": ("R", "P")}[target[0]][year >= 2026]
            for category, kind in (("1", "wage"), ("2", "contract")):
                persons[(*target[:2], category)][col] += max(0, parts[key][kind]["amount"])
            continue
        if key in unallocated or (key in facts and "services" in facts[key][0]):
            continue
        col = {"200.02": ("AA", "W"), "200.05": ("R", "P")}[target[0]][year >= 2026]
        persons[target][col] += max(net, 0)
    for net, tax in [*before.values(), *outstanding.values()]:
        if net < 0 or tax < 0 or (net == 0 and tax != 0):
            warnings.add("balanceReview")
    for k in ("200.00.001", "200.00.002", "200.00.008", "200.01.007"):
        monthly[k]
    lines = {}
    rounding = {}
    audit = []
    for code, values in sorted(monthly.items()):
        if code == ("200.00.015" if year >= 2026 else "200.00.014"):
            exact = [Decimal(n) / 100 for n in values]
            lines[code] = exact + [sum(exact)]
            continue
        rounded = [
            displayed(audit, code, slot, v)
            for slot, v in zip(("I", "II", "III"), values, strict=True)
        ]
        lines[code] = rounded + [sum(rounded)]
        gap = sum(rounded) - kzt(sum(values))
        if gap:
            rounding[code] = gap
    for key, target in routes.items():
        if target[0] == "200.06":
            before.pop(key, None)
            outstanding.pop(key, None)
    lines["200.01.004"] = displayed(
        audit, "200.01.004", "IV", sum(max(a, 0) for a, b in outstanding.values())
    )
    lines["200.01.005"] = displayed(
        audit, "200.01.005", "IV", sum(max(b, 0) for a, b in before.values())
    )
    lines["200.01.006"] = displayed(
        audit, "200.01.006", "IV", sum(max(b, 0) for a, b in outstanding.values())
    )
    # Without an allocation to each income type, the initial cash zero is
    # not an observation. Remove the entire affected slice, including partials.
    if split_people:
        warnings.add("splitPaymentReview")
        for (form, name, _), amounts in persons.items():
            if (form, name) in split_people:
                debt = {"200.02": ("AA", "W"), "200.05": ("R", "P")}[form][year >= 2026]
                for col in [debt, *CASH_COLUMNS[form][year >= 2026].split()]:
                    amounts.pop(col, None)
    detail = [
        dict(
            form=f,
            person=name,
            category=c,
            columns={
                k: Decimal(v) / 100
                if f == "200.06" and k in "FGHIJKLM"
                else displayed(audit, f, k, v, row=index)
                for k, v in x.items()
            },
        )
        for _, group in groupby(sorted(persons.items()), key=lambda item: item[0][0])
        for index, ((f, name, c), x) in enumerate(group, 1)
    ]
    return dict(
        quarter=request["quarter"],
        servicePayments=service_payments,
        residenceAudit=audit_routes(
            facts, opening, routes, events, start, end, year, in_detail, warnings
        ),
        through=last,
        rounding=rounding,
        roundingAudit=audit,
        lines=lines,
        persons=detail,
        warnings=sorted(warnings),
        edition="695" if year >= 2026 else "39",
    )
