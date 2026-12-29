"""Reconcile original r142 XML and edition 695 JSON with one company ledger."""

import argparse
import json
import sys
from copy import deepcopy
from decimal import Decimal
from hashlib import sha256
from pathlib import Path
from xml.etree.ElementTree import ParseError

from cash import require
from form_control import reconcile as check_history
from isna import read
from isna_wire import MONTHS
from lean_bridge import rule
from mixed_scope import from_sono, integer
from money_json import encode
from replay import decode
from settlement import settle
from sono import normalize
from sono_chain import content
from sono_checks import periods
from sono_rules import execute
from sono_wire import read_xml
from zup200 import compare_content, reconcile_data


def supplemented(result, ledger, quarter, c):
    # Optional fields extend the comparison only when the original supplied them.
    # An entered zero is evidence. Once a line is present, compare every month.
    f = deepcopy(next(x for x in result["forms"] if x["quarter"] == quarter))
    extra = rule("mixedSupplement", ledger)
    for line, value in extra.get("lines", {}).items():
        _, _, number, *suffix = line.split(".")
        supplied = c.get("application_01", {}).get("_" + number) or {}
        slots = suffix or [*MONTHS, "total"]
        if any(supplied.get(k) is not None for k in slots):
            f["lines"][line] = value
    for person in f["persons"]:
        if person.get("incomeCode") == "1050":
            cols = extra.get("advance", {})
        elif person["form"] == "200.05" and person["category"] == "1":
            cols = extra.get("annual", {}).get(person["person"], {})
        else:
            continue
        people = c.get("application_" + person["form"][-2:], [])
        for k, v in cols.items():
            if any(
                r.get("C") == person["person"] and r.get(k) is not None for r in people
            ):
                person["columns"].setdefault(k, v)
    return f


def legacy(raw, inputs, result, data, args):
    doc = read_xml(raw)
    q = doc["quarter"]
    require(
        q.startswith("2025-") and q in inputs and doc["revision"] == 142, "wrongEdition"
    )
    faults = []
    normalize(doc, faults, True)
    forms = doc["forms"]
    h = forms["00"][0]["fields"]
    require(h["iin"] == result["organization"], "organizationMismatch")
    require(
        not any(h.get(k) == "1" for k in ("dt_additional", "dt_final", "dt_notice")),
        "wrongKind",
    )
    warnings = periods(doc, faults)
    template = execute(doc, args.package, faults, args.typenp_u)
    ledger = inputs[q]
    control = from_sono(doc, ledger, faults, template)
    c = content(forms, result["organization"], None, warnings)
    details = forms.get("01", [{"fields": {}}])[0]["fields"]
    for suffix in "ABCDE":
        val = details.get("field_200_01_001_" + suffix)
        if val:
            c.setdefault("application_01", {}).setdefault("_001", {})[suffix] = Decimal(
                val
            )
    f = supplemented(result, ledger, q, c)
    cells = compare_content(
        c,
        result["organization"],
        data,
        f,
        list(result["warnings"]) + warnings,
        [],
        None,
        None,
        False,
        ledger=result,
        legacy=True,
    )
    return dict(
        quarter=q,
        edition="39",
        cells=cells,
        control=control,
        package=dict(errors=faults, template=template),
    )


def native(raw, inputs, result, data):
    doc = read(raw)
    require(doc.get("fnoYear") == 2026, "wrongEdition")
    q = f"2026-Q{doc['periodValue']}"
    require(q in inputs, "wrongEdition")
    c = doc["fnoContent"]
    f = supplemented(result, inputs[q], q, c)
    cells = reconcile_data(doc, data, None, False, settled=dict(result, forms=[f]))
    amounts = {}
    for name, code in (("application_01", "01"), ("calculatedIndicators", "00")):
        for key, value in c.get(name, {}).items():
            if (
                isinstance(value, dict)
                and all(value.get(n) is not None for n in (*MONTHS, "total"))
                and key != "_015"
            ):
                amounts["200." + code + "." + key[1:]] = [
                    integer(value[n]) for n in (*MONTHS, "total")
                ]
    people = [
        dict(branch=row.get("M") is True)
        | {
            k: integer(row[k])
            for k in ("X", "Y", "Z", "AA", "AF", "O", "AE", "AH")
            if row.get(k) is not None
        }
        for row in c.get("application_02", [])
    ]
    control = rule(
        "mixedControl",
        dict(ledger=inputs[q], people=people, amounts=amounts, errors=[]),
    )
    return dict(quarter=q, edition="695", cells=cells, control=control)


def reconcile(args):
    source = args.payroll.read_bytes()
    data = decode(source)
    require(all("liquidation" not in f for f in data.get("forms", [])), "wrongKind")
    inputs = {}
    result = settle(data, args.advance_period, filing_inputs=inputs)
    quarters = {}
    for path in args.files:
        require(path.suffix.lower() in (".xml", ".json"), "wrongFileType")
        raw = path.read_bytes()
        row = (
            legacy(raw, inputs, result, data, args)
            if path.suffix.lower() == ".xml"
            else native(raw, inputs, result, data)
        )
        require(row["quarter"] not in quarters, "duplicateQuarter")
        quarters[row["quarter"]] = dict(row, sha256=sha256(raw).hexdigest())
    require(set(quarters) == set(inputs), "incompleteTwoYears")
    history = None
    if args.history:
        path, digest = args.history
        check_history(result, Path(path), digest)
        history = dict(
            sha256=digest,
            controls=result["controls"],
            changes=len(result["revisionAudit"]),
            differences=result["differences"],
        )
    return summarize(result, source, [quarters[q] for q in sorted(quarters)], history)


def summarize(result, source, quarters, history):
    observations = []
    for row in quarters:
        c = row["cells"]
        proof = row["control"]
        package = row.get("package", {})
        t = package.get("template", {})
        observations.append(
            dict(
                quarter=row["quarter"],
                edition=row["edition"],
                packageErrors=len(package.get("errors", [])),
                explained=len(proof["explained"]),
                bridge=proof["status"],
                compared=c["compared"],
                warnings=c["warnings"],
                **{
                    k: len(c[k])
                    for k in ("differences", "missing", "unsupported", "sourceIssues")
                },
                **{
                    k: len(t.get(k, []))
                    for k in ("unbound", "radioConflicts", "unresolved")
                },
            )
        )
    totals = rule(
        "mixedSummary",
        dict(
            quarters=observations,
            historyDifferences=len(history["differences"]) if history else 0,
        ),
    )
    return dict(
        totals,
        organization=result["organization"],
        payrollSHA256=sha256(source).hexdigest(),
        advanceSHA256=result.get("advancePlan", {}).get("sha256"),
        history=history,
        quarters=quarters,
    )


def main():
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("--payroll", type=Path, required=True)
    parser.add_argument("--advance-period", nargs=2, metavar=("ZUP_FOLDER", "SHA256"))
    parser.add_argument("--history", nargs=2, metavar=("CSV", "SHA256"))
    parser.add_argument("--package", type=Path, required=True)
    parser.add_argument("--typenp-u", action="store_true")
    parser.add_argument("files", type=Path, nargs="+")
    args = parser.parse_args()
    try:
        report = reconcile(args)
        print(encode(report))
        return int(
            report["status"] != "balanced"
            or not report["packagePassed"]
            or any(q["cells"]["warnings"] for q in report["quarters"])
        )
    except (
        ValueError,
        TypeError,
        KeyError,
        IndexError,
        AttributeError,
        ArithmeticError,
        ParseError,
        OSError,
    ) as exc:
        print(json.dumps(dict(error=str(exc), filingVerified=False)))
        return 2


if __name__ == "__main__":
    sys.exit(main())
