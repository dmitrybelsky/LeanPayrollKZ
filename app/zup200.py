"""Independent ledger vs raw ISNA declaration. No completed control copy."""

from copy import deepcopy
from decimal import Decimal

from amendments import isna_changes, merge
from cash import require
from gph_status import resolve
from single_register import reconcile_single, category_value, source_category, split_units
from replay import decode
from isna_allocations import allocate
from sono_checks import valid_id
from isna_layout import validate
from isna_wire import (
    MONTHS,
    check,
    check_zup_rows,
    payroll_form,
    prepare,
    person_status,
)


def cell_text(value):
    # Legacy form amounts can carry insignificant fractional zeroes.
    if isinstance(value, Decimal):
        text = format(value, "f")
        return text.rstrip("0").rstrip(".") if "." in text else text
    return str(value)


class DuplicateDeclarationRow(ValueError):
    pass


class MissingGphStatus(ValueError):
    pass


def reconcile(
    doc,
    path,
    gph_status,
    transitional,
    plan=None,
    *,
    require_all=False,
    advance_period=None,
):
    return reconcile_data(
        doc,
        decode(path.read_bytes()),
        gph_status,
        transitional,
        plan,
        advance_period=advance_period,
        require_all=require_all,
    )


def reconcile_data(
    doc,
    data,
    gph_status,
    transitional,
    plan=None,
    *,
    require_all=False,
    additions=(),
    observations=None,
    advance_period=None,
    settled=None,
):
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
    common = c.get("commonInfo", {})
    if common.get("_11") and not c.get("application_03"):
        source_issues.append("missingBranchAllocation")
    for name in ("selectedApplications", "_13", "_14", "_15"):
        if common.get(name) is None:
            source_issues.append("missingSourceField " + name)
    try:
        check(deepcopy(doc))
    except (ValueError, KeyError, TypeError, AttributeError) as exc:
        source_issues.append(str(exc) if isinstance(exc, ValueError) else "incompleteSource")
    f, warnings, ledger = payroll_form(
        doc,
        quarter,
        data,
        allocated=plan is not None,
        advance_period=advance_period,
        settled=settled,
    )
    if doc["fnoYear"] == 2027:
        warnings.append("transitional2027Using2026Layout")
    if additions:
        c, audit = merge(c, isna_changes(doc, additions))
        check(deepcopy(dict(doc, fnoContent=c)))
        warnings.append("additionalReturnReview")
    gph_status, status_audit = resolve(doc, f, gph_status, warnings)
    report = compare_content(
        c,
        doc["taxpayerCode"],
        data,
        f,
        warnings,
        source_issues,
        plan,
        gph_status,
        require_all,
        ledger=ledger, observations=observations,
    )
    if status_audit:
        report["gphStatusAudit"] = status_audit
    if additions:
        report["amendments"] = audit
    signals = {
        "200.02": any((common.get("_10") or {}).get(k) for k in ("_4", "_5", "_6")),
        "200.03": common.get("_11") or common.get("_13") or branch_detail(c, doc["taxpayerCode"]),
        "200.04": common.get("_14"),
        "200.06": common.get("_15"),
    }
    selected = common.get("selectedApplications") or []
    report["indicatedSections"] = [
        f"200.{i:02}" for i in range(1, 7)
        if signals.get(f"200.{i:02}") or f"application_{i:02}" in selected
        or c.get(f"application_{i:02}")
    ]
    return report


def branch_detail(content, org):
    return any(row.get("G") for row in content.get("application_05", [])) or any(
        group["commonInfo"]["_3"] != org for group in content.get("application_06", [])
    )


def compare_content(
    c,
    org,
    data,
    f,
    warnings,
    source_issues,
    plan,
    gph_status,
    require_all,
    *,
    ledger,
    legacy=False,
    observations=None,
):
    quarter = f["quarter"]
    differences, missing, unsupported = [], [], []
    coverage = {
        f"200.0{i}": dict(compared=0, missing=0, unsupported=0, different=0) for i in range(7)
    }

    def compare(ref, expected, actual):
        if actual is None:
            missing.append(ref)
        else:
            code = ref["line"][:6]
            coverage[code]["compared"] += 1
            if observations is not None:
                observed, computed = observations
                observed[code].append(dict(ref, value=cell_text(actual)))
                computed[code].append(dict(ref, value=cell_text(expected)))
            if expected != actual:
                differences.append(
                    dict(
                        ref,
                        expected=expected,
                        actual=actual,
                        delta=None if isinstance(expected, str) else actual - expected,
                    )
                )

    if not c.get("application_03") and any(
        row.get("G") for row in c.get("application_05", [])
    ):
        source_issues.append("branchFlagWithoutSection")
    owners, units, flags = {}, {}, {}
    if plan is not None:
        owners, units, flags = allocate(
            data, plan, c, f, warnings, compare, unsupported, ledger
        )
    if plan and "routing" in plan:
        split_units(f, ledger, owners)
    single = {}
    if plan and "singleRegister" in plan:
        categories, single = reconcile_single(
            plan["singleRegister"], plan, f, ledger, owners, data["register"], warnings
        )
    elif any(p["form"] == "200.06" for p in f["persons"]):
        warnings.append("singleRegisterReview")
    for line, numbers in f["lines"].items():
        if line.startswith("200.01.001."):
            compare(
                dict(line=line, slot=line[-1]),
                numbers,
                c.get("application_01", {}).get("_001", {}).get(line[-1]),
            )
            continue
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
                if line + "." + slot in f["lines"]:
                    continue
                if amount is not None and (
                    line not in f["lines"] or slot not in (*MONTHS, "total", "value")
                ):
                    unsupported.append(dict(line=line, slot=slot, reason="notComputed"))
    actual = {}
    groups = [
        ("200.02", None, c.get("application_02", [])),
        ("200.05", None, c.get("application_05", [])),
    ]
    groups.extend(
        ("200.06", g["commonInfo"]["_3"], g["table"]) for g in c.get("application_06", [])
    )
    for line, unit, rows in groups:
        for index, row in enumerate(rows, 1):
            status = person_status(
                line, row, ledger and ledger.get("advancePlan"), legacy=legacy
            )
            require(valid_id(row.get("C", "")), "missingPersonKey")
            key = line, row["C"], status, unit
            if key in actual:
                raise DuplicateDeclarationRow("ambiguousPerson")
            actual[key] = (index, row)
    used = set()
    for item in f["persons"]:
        line = item["form"]
        status = item["category"] if line == "200.05" else item.get("incomeCode")
        if not legacy and status == "2":
            if not gph_status:
                raise MissingGphStatus("gphStatusRequiresConfirmation")
            status = gph_status
            warnings.append("statusDictionaryReview")
        owner = item.get("unit", owners.get(item["person"], org))
        key = line, item["person"], status, owner if line == "200.06" else None
        require(key not in used, "ambiguousPayrollPerson")
        used.add(key)
        index, row = actual.pop(key, (None, {}))
        if index is None:
            unsupported.append(dict(line=line, status=status, reason="unmatchedPayrollPerson"))
        membership = flags.get((item["person"], item["category"]), set())
        if index and line == "200.05" and units and len(membership) != 1:
            warnings.append("mixedBranchFlagReview")
            unsupported.append(
                dict(line=line, row=index, slot="G", reason="ambiguousBranchFlag")
            )
        elif index and line == "200.05" and c.get("application_03"):
            compare(
                dict(line=line, row=index, status=status, slot="G"),
                next(iter(membership)) if units else owner != org,
                row.get("G"),
            )
        if line == "200.06" and single and index:
            compare(
                dict(line=line, row=index, slot="D"),
                category_value(categories[item["person"], owner]),
                source_category(row.get("D")),
            )
        for col, value in (item["columns"] | item.get("attributes", {})).items():
            compare(
                dict(line=line, row=index, status=status, slot=col), value, row.get(col)
            )
        detail_fields = {
            "200.05": ("IJ", "MN", "OP", "E"),
            "200.06": () if single else ("D",),
        }
        for col in detail_fields.get(line, ()):
            if not legacy and row.get(col):
                unsupported.append(dict(line=line, row=index, slot=col, reason="notComputed"))
        for col, value in row.items():
            if (
                col not in item["columns"]
                and col not in item.get("attributes", {})
                and col != "index"
                and value is not None
                and type(value) not in (str, list, dict, bool)
            ):
                unsupported.append(dict(line=line, row=index, slot=col, reason="notComputed"))
    for (line, _, status, _), (index, _) in actual.items():
        unsupported.append(dict(line=line, row=index, status=status, reason="unmatchedZupPerson"))
    warnings = sorted(set(warnings))
    for name, entries in (
        ("different", differences),
        ("missing", missing),
        ("unsupported", unsupported),
    ):
        for entry in entries:
            coverage[entry["line"][:6]][name] += 1
    for section in coverage.values():
        section["status"] = (
            "different"
            if section["different"]
            else "review"
            if section["missing"] or section["unsupported"]
            else "matchedCells"
            if section["compared"]
            else "noEvidence"
        )
    absent = [name for name, row in coverage.items() if not row["compared"]]
    if require_all and absent:
        warnings.append("incompleteSectionCoverage")
    compared = sum(row["compared"] for row in coverage.values())
    review = bool(
        differences
        or source_issues
        or not compared
        or missing
        or unsupported
        or warnings
    )
    if single.get("differences"):
        review = True
    status = (
        "different"
        if differences or single.get("differences")
        else "review"
        if review
        else "matchedCells"
    )
    return dict(
        quarter=quarter,
        scope="computedCells",
        unitSchedule=list(units.values()),
        contractAudit=f.get("contractAudit", []),
        singleAudit=single,
        roundingAudit=f["roundingAudit"],
        residenceAudit=f["residenceAudit"],
        branchRounding=f.get("branchRounding", []),
        reviewRequired=review,
        sourceIssues=source_issues,
        status=status,
        compared=compared,
        coverage=coverage,
        hasComparedCellInEverySection=not absent,
        sectionsWithoutEvidence=absent,
        differences=differences,
        missing=missing,
        unsupported=unsupported,
        warnings=warnings,
        filingVerified=False,
    )
