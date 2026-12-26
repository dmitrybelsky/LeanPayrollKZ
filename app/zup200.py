"""Independent ledger vs raw ISNA declaration. No completed control copy."""

from copy import deepcopy

from cash import require
from sono_checks import valid_id
from isna_layout import validate
from isna_wire import MONTHS, check, check_zup_rows, payroll_form, prepare


def reconcile(doc, path, gph_status, transitional):
    c = doc["fnoContent"]
    require(
        doc.get("currencyCode") == "KZT"
        and doc.get("periodType") == "QUARTER"
        and c.get("type") == "fno200",
        "incompleteZupScope",
    )
    quarter = prepare(doc, transitional)
    check_zup_rows(c)
    validate(doc)
    require(
        sorted(doc["declarationTypes"])
        in (["PRIORITY"], ["NEXT_PRIORITY"], ["LIQUIDATION"], ["LIQUIDATION", "PRIORITY"]),
        "wrongDeclarationKind",
    )
    # Derived fields from the structural check must never be evidence.
    source_issues = []
    try:
        check(deepcopy(doc))
    except (ValueError, KeyError, TypeError, AttributeError) as exc:
        source_issues.append(str(exc) if isinstance(exc, ValueError) else "incompleteSource")
    f, warnings = payroll_form(doc, quarter, path)
    differences, missing, unsupported = [], [], []
    compared = 0

    def compare(ref, expected, actual):
        nonlocal compared
        if actual is None:
            missing.append(ref)
        else:
            compared += 1
            if expected != actual:
                differences.append(
                    dict(ref, expected=expected, actual=actual, delta=actual - expected)
                )

    for line, numbers in f["lines"].items():
        _, code, n = line.split(".")
        section = c.get("calculatedIndicators" if code == "00" else "application_01", {})
        field = section.get("_" + n)
        if isinstance(numbers, list):
            for k, value in zip((*MONTHS, "total"), numbers, strict=True):
                compare(dict(line=line, slot=k), value, (field or {}).get(k))
        else:
            compare(dict(line=line, slot="value"), numbers, field)
    for code, name in [("00", "calculatedIndicators"), ("01", "application_01")]:
        for k, cell in c.get(name, {}).items():
            line = "200." + code + "." + k[1:]
            values = cell if isinstance(cell, dict) else {"value": cell}
            for slot, amount in values.items():
                if amount is not None and (
                    line not in f["lines"] or slot not in (*MONTHS, "total", "value")
                ):
                    unsupported.append(dict(line=line, slot=slot, reason="notComputed"))
    groups = {
        "200.02": c.get("application_02", []),
        "200.05": c.get("application_05", []),
        "200.06": [r for group in c.get("application_06", []) for r in group["table"]],
    }
    actual = {}
    for line, rows in groups.items():
        for index, row in enumerate(rows, 1):
            status = row.get("D") if line == "200.05" else None
            require(valid_id(row.get("C", "")), "missingPersonKey")
            key = line, row["C"], status
            require(key not in actual, "ambiguousPerson")
            actual[key] = (index, row)
    for item in f["persons"]:
        line = item["form"]
        status = item["category"] if line == "200.05" else None
        if status == "2":
            require(gph_status, "gphStatusRequiresConfirmation")
            status = gph_status
            warnings.append("statusDictionaryReview")
        key = line, item["person"], status
        index, row = actual.pop(key, (None, {}))
        if index is None:
            unsupported.append(dict(line=line, status=status, reason="unmatchedPayrollPerson"))
        for col, value in item["columns"].items():
            compare(dict(line=line, row=index, status=status, slot=col), value, row.get(col))
        for col, value in row.items():
            if (
                col not in item["columns"]
                and col != "index"
                and value is not None
                and type(value) not in (str, list, dict, bool)
            ):
                unsupported.append(dict(line=line, row=index, slot=col, reason="notComputed"))
    for (line, _, status), (index, _) in actual.items():
        unsupported.append(dict(line=line, row=index, status=status, reason="unmatchedZupPerson"))
    warnings = sorted(set(warnings))
    if doc["fnoYear"] == 2027:
        warnings.append("transitional2027Using2026Layout")
    review = bool(source_issues or not compared or missing or unsupported or warnings)
    status = "different" if differences else "review" if review else "matchedCells"
    return dict(
        quarter=quarter,
        scope="computedCells",
        reviewRequired=review,
        sourceIssues=source_issues,
        status=status,
        compared=compared,
        differences=differences,
        missing=missing,
        unsupported=unsupported,
        warnings=warnings,
        filingVerified=False,
    )
