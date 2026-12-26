"""Compare like periods in SONO, then test only a carry between periods."""

from collections import defaultdict
from decimal import Decimal

from cash import require
from isna_wire import check, prepare, EXTRA
from sono import normalize
from sono_checks import periods, kind
from sono_compare import compare
from sono_wire import read_xml


def legacy(path, revision, taxpayer):
    errors = []
    doc = normalize(read_xml(path.read_bytes(), revision), errors, True)
    warnings = periods(doc, errors)
    require(not errors, "invalidSonoControls")
    h = doc["forms"]["00"][0]["fields"]
    require(h["iin"] == taxpayer and h["currency_code"] == "KZT", "wrongSonoScope")
    return doc, warnings


def snapshot(doc, warnings):
    forms = doc["forms"]
    h = forms["00"][0]["fields"]
    flags = kind(h)
    income = forms.get("01", [{"fields": {}}])[0]["fields"]

    def value(field):
        return Decimal(income[field]) if income.get(field) else None

    return dict(
        quarter=doc["quarter"],
        format="SONO33",
        revision=doc["revision"],
        warnings=warnings,
        opening=value("field_200_01_005"),
        closing=value("field_200_01_006"),
        correction="additional" in flags,
        liquidation="final" in flags,
        singlePaymentLine="200.00.014",
        singlePayment=h.get("field_200_00_014_4") or None,
    )


def native(doc, quarter):
    c = doc["fnoContent"]
    income = c["application_01"]
    kinds = set(doc["declarationTypes"])
    return dict(
        quarter=quarter,
        format="ISNA",
        revision=doc["revisionUid"],
        opening=income["_005"],
        closing=income["_006"],
        correction=bool(kinds & EXTRA),
        liquidation="LIQUIDATION" in kinds,
        singlePaymentLine="200.00.015",
        singlePayment=c["calculatedIndicators"]["_015"]["total"],
    )


def link(a, b):
    def index(q):
        return int(q[:4]) * 4 + int(q[-1])

    delta = None
    if index(b["quarter"]) != index(a["quarter"]) + 1:
        status = "gap"
    elif a["correction"] or b["correction"] or a["liquidation"]:
        status = "requiresConsolidation"
    elif a["closing"] is None or b["opening"] is None:
        status = "missingBalance"
    else:
        delta = b["opening"] - a["closing"]
        status = "different" if delta else "equal"
    return dict(
        previous=a["quarter"],
        current=b["quarter"],
        closing006=a["closing"],
        opening005=b["opening"],
        delta=delta,
        status=status,
    )


def history(doc, quarter, args, read):
    taxpayer = doc["taxpayerCode"]
    old = {}
    rows = {quarter: native(doc, quarter)}
    for path in args.sono:
        source, warnings = legacy(path, args.revision, taxpayer)
        q = source["quarter"]
        require(q < quarter and q not in rows, "notUniquePreviousQuarter")
        rows[q] = snapshot(source, warnings)
        old[q] = source
    for path in args.previous:
        source = read(path.read_bytes())
        q = prepare(source, args.transitional)
        require(source["taxpayerCode"] == taxpayer, "wrongPreviousScope")
        require(q < quarter and q not in rows, "notUniquePreviousQuarter")
        check(source)
        rows[q] = native(source, q)
    zup = {}
    for path in args.zup_xml:
        control, _ = legacy(path, args.revision, taxpayer)
        q = control["quarter"]
        require(q in old and q not in zup, "missingOrDuplicateSonoPair")
        zup[q] = compare(old[q], control)
    chain = [rows[q] for q in sorted(rows)]
    links = [link(a, b) for a, b in zip(chain, chain[1:])]
    ok = all(v["status"] == "equal" for v in links) and all(
        v["status"] == "matched" for v in zup.values()
    )
    payroll = payroll_controls(old, args.past_payroll, taxpayer)
    ok = ok and not any(v["differences"] for v in payroll.values())
    return dict(
        payroll=payroll,
        scope="200.01.006->005",
        periods=chain,
        links=links,
        zup=zup,
        checksPassed=ok,
    )


def payroll_controls(old, paths, taxpayer):
    """Match only the historical cells actually computed by the local ledger."""
    from form_control import cells, compare as compare_cells
    from settlement import settle
    from replay import decode

    results = {}
    for path in paths:
        data = decode(path.read_bytes())
        report = settle(data)
        require(report["organization"] == taxpayer and report["forms"], "wrongPastPayrollScope")
        for request, form in zip(data["forms"], report["forms"], strict=True):
            q = form["quarter"]
            require(
                q in old and q not in results and form["edition"] == "39",
                "missingOrDuplicatePastQuarter",
            )
            sections = old[q]["forms"]
            flags = kind(sections["00"][0]["fields"])
            require(
                "additional" not in flags and ("liquidation" in request) == ("final" in flags),
                "pastPayrollKind",
            )
            require(not {"03", "04"} & sections.keys(), "pastPayrollRequiresAllocation")
            expected = cells(form)
            declared = {}
            people = defaultdict(list)
            for code in ("02", "05", "06"):
                for block in sections.get(code, []):
                    for row in block["rows"]:
                        people[code, row["C"], row.get("D") if code == "05" else None].append(row)
            used = set()
            for key in expected:
                _, line, person, status, slot = key
                code = line.split(".")[1]
                blocks = sections.get(code, [])
                if person:
                    matches = people[code, person, status if code == "05" else None]
                    require(len(matches) <= 1, "ambiguousPastPerson")
                    if matches:
                        used.add(id(matches[0]))
                    value = matches[0].get(slot) if matches else None
                else:
                    field = "field_" + line.replace(".", "_")
                    if isinstance(form["lines"][line], list):
                        field += "_" + str(("I", "II", "III", "IV").index(slot) + 1)
                    value = blocks[0]["fields"].get(field) if blocks else None
                if value:
                    declared[key] = Decimal(value)
            require(
                len(used)
                == sum(
                    len(b["rows"]) for code in ("02", "05", "06") for b in sections.get(code, [])
                ),
                "unmappedPastRows",
            )
            diff = compare_cells(expected, declared)
            results[q] = dict(compared=len(declared), differences=diff, warnings=report["warnings"])
    return results
