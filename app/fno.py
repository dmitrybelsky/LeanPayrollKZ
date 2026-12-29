"""Selected FNO 200 control cells, not an XML declaration or filing client."""

import calendar
import re
from decimal import Decimal
from itertools import groupby
from lean_bridge import rule

from cash import day, require
from recognition import allocated
from residence import annex, profile, audit_routes


def kzt(value):
    return rule("round", [value, 100])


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


def window(request, as_of):
    require(
        isinstance(request, dict)
        and set(request)
        in ({"quarter", "confirmed"}, {"quarter", "confirmed", "liquidation"})
        and request["confirmed"] is True,
        "unconfirmedHistory",
    )
    label = request["quarter"]
    require(re.fullmatch(r"202[3-7]-Q[1-4]", label), "invalidQuarter")
    year, q = int(label[:4]), int(label[-1])
    return rule(
        "filingWindow",
        dict(
            year=year,
            quarter=q,
            asOf=as_of,
            **{k: request[k] for k in ("liquidation",) if k in request},
        ),
    )


def span(request, as_of):
    scope = window(request, as_of)
    return tuple(scope[k] for k in ("year", "quarter", "months", "last"))


def tax_rows(reg, rows):
    facts = {
        (emp["person"], f"{m['month'] // 100}-{m['month'] % 100:02}"): m
        for emp in reg["employees"]
        for m in emp["ledger"]["months"]
    }
    return {
        (r["person"], r["period"]): (r, facts[r["person"], r["period"]]) for r in rows
    }


def route(person, m, year):
    if m["regime"] == "single":
        return "200.06", person, "EP"
    return (annex(profile(m), year), person, "2" if m["regime"] == "contract" else "1")


def detail_accrual(persons, target, r, year, **options):
    result = rule("formAccrual", dict(year=year, form=target[0], row=r, **options))
    for col, value in result["detail"].items():
        persons[target][col] += value
    for col, value in result["services"].items():
        persons[(*target[:2], "2")][col] += value
    return result


def statement_columns(form, year, values):
    # The historic audit displays cash, then accruals, then outstanding debt.
    # JSON object key order is not a stable presentation order.
    order = {
        "200.02": (
            "AB AC AD P T U Z AI AJ AK AL AM AA",
            "X Y Z O R S V AE AF AG AH AI W",
        ),
        "200.05": ("S T U H K L Q Z AA AB AC AD R", "Q R S H K L O W X Y Z AA P"),
        "200.06": ("E F G H I J K L M", "E F G H I J K L M"),
    }[form][year >= 2026].split()
    for key in sorted(values, key=order.index):
        yield key, values[key]


def build_form(
    request,
    as_of,
    reg,
    rows,
    opening,
    events,
    versions=(),
    advance_plan=None,
    initial_advances=False,
    evidence=None,
):
    scope = window(request, as_of)
    year, q, months, last, start, annual = (
        scope[k] for k in ("year", "quarter", "months", "last", "start", "annual")
    )
    end = day(last)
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
    routes = {key: route(key[0], m, year) for key, (_, m) in facts.items()}

    def in_detail(target, p):
        return target[0] in scope["details"] and p >= scope["details"][target[0]]

    parts = allocated(
        rows, [e for e in events if e["date"] <= last], opening, reg, versions
    )
    ids = {}
    obligations = []

    def add(key, row, **attrs):
        ids[key] = len(obligations)
        form, name, category = routes[key]
        item = dict(
            form=form, person=name, category=category, period=key[1], row=row, **attrs
        )
        if key in parts:
            item["parts"] = parts[key]
        obligations.append(item)

    for entry in opening:
        name = entry["person"]
        key = name, entry["period"]
        kind = entry.get("incomeType")
        attrs = {}
        if "originStatus" in entry:
            routes[key] = (annex(entry["originStatus"], year), name, "1")
        elif kind == "single":
            routes[key] = ("200.06", name, "EP")
        elif kind == "nonresident":
            routes[key] = ("200.02", name, "1")
        else:
            routes[key] = ("200.05", name, "2" if kind == "contract" else "1")
            if kind in (None, "mixed") and key not in parts:
                attrs["unallocated"] = (
                    "openingIncomeReview" if kind is None else "splitPaymentReview"
                )
        add(key, entry, opening=True, **attrs)
    for key, (r, m) in facts.items():
        if key[1] <= end:
            add(key, r, terms=m)
    movements = []
    for e in events:
        if e["kind"] in ("remit", "collection") or e["date"] > last:
            continue
        key = e["person"], e["period"]
        require(key in ids, "missingObligation")
        movements.append(dict(e, source=ids[key]))
    extra = {}
    if advance_plan:
        extra = dict(
            advanceEntries=[
                a for a in advance_plan["entries"] if a["quarter"] == request["quarter"]
            ],
            initialAdvances=initial_advances,
        )
    ledger = dict(
        year=year,
        quarter=q,
        annual=annual,
        **{k: request[k] for k in ("liquidation",) if k in request},
        months=months,
        obligations=obligations,
        events=movements,
        **extra,
    )
    if evidence is not None:
        evidence[request["quarter"]] = ledger
    totals = rule("formLedger", ledger)
    warnings = set(totals["warnings"])
    service_payments = totals["servicePayments"]
    lines = totals["lines"]
    for code, values in totals["exact"].items():
        lines[code] = [Decimal(n) / 100 for n in values]
    rounding = totals["rounding"]
    audit = totals["audit"]
    detail = totals["persons"]
    for form, group in groupby(detail, key=lambda x: x["form"]):
        for index, item in enumerate(group, 1):
            item["columns"] = {
                k: Decimal(v) / 100
                if form == "200.06" and k in "FGHIJKLM"
                else displayed(audit, form, k, v, row=index)
                for k, v in statement_columns(form, year, item["columns"])
            }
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
        edition=totals["edition"],
    )
