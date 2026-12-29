"""KGD client-file layout. Build only derived cells, preserve source classifications."""

import re
from decimal import Decimal
from lean_bridge import contract_tax
from uuid import UUID

from cash import require
from gph_status import resolve
from isna_layout import validate
from replay import decode
from settlement import settle
from sono_checks import valid_id

APPS = [f"application_{i:02}" for i in range(1, 7)]
MONTHS = ("I", "II", "III")
EXTRA = {"ADDITIONAL", "ADDITIONAL_BY_NOTIFICATION"}


def put(obj, key, value):
    if obj.get(key) is not None:
        require(obj[key] == value and type(obj[key]) is not bool, "conflict " + key)
    obj[key] = value


def prepare(doc, transitional):
    year, q = doc["fnoYear"], doc["periodValue"]
    require(type(year) is int and year in (2026, 2027), "unsupportedYear")
    require(year != 2027 or transitional, "requiresTransitional2027")
    require(
        type(q) is int
        and q in range(1, 5)
        and doc.setdefault("periodType", "QUARTER") == "QUARTER",
        "badQuarter",
    )
    require(doc.setdefault("currencyCode", "KZT") == "KZT", "currency")
    require(
        str(UUID(doc["revisionUid"])) == doc["revisionUid"] and UUID(doc["revisionUid"]).int,
        "revisionUid",
    )
    for name in ("taxpayerCode", "creatorCode"):
        require(valid_id(doc[name]), "invalidId " + name)
    c = doc["fnoContent"]
    require(c.setdefault("type", "fno200") == "fno200", "wrongForm")
    return f"{year}-Q{q}"


def person_status(code, row, advance_period, *, legacy=False):
    if code == "200.05":
        return row["D"]
    if (
        advance_period
        and code == "200.02"
        and row.get("I" if legacy else "H") == "1050"
    ):
        return "1050"
    return None


def payroll_form(
    doc, quarter, data, *, allocated=False, advance_period=None, settled=None
):
    r = settled if settled is not None else settle(data, advance_period)
    require(r["organization"] == doc["taxpayerCode"], "organizationMismatch")
    f = next((v for v in r["forms"] if v["quarter"] == quarter), None)
    require(f, "missingPayrollQuarter")
    req = next(v for v in data["forms"] if v["quarter"] == quarter)
    kinds = set(doc["declarationTypes"])
    require(
        ("liquidation" in req) == ("LIQUIDATION" in kinds) and not EXTRA & kinds,
        "payrollKindMismatch",
    )
    c = doc["fnoContent"]
    require(
        allocated or not (c.get("application_03") or c.get("application_04")),
        "splitRequiresAllocation",
    )
    return f, r["warnings"], r


def fill(doc, quarter, path, gph_status, advance_period=None):
    f, warnings, _ = payroll_form(
        doc, quarter, decode(path.read_bytes()), advance_period=advance_period
    )
    gph_status, _ = resolve(doc, f, gph_status, warnings)
    require(gph_status != "12" or "gphJanuaryGap" not in warnings, "gphJanuaryGap")
    c = doc["fnoContent"]
    for line, value in f["lines"].items():
        if line == "200.01.001.E":
            put(c.setdefault("application_01", {}).setdefault("_001", {}), "E", value)
            continue
        _, code, n = line.split(".")
        section = c.setdefault("calculatedIndicators" if code == "00" else "application_01", {})
        if isinstance(value, list):
            cells = section.setdefault("_" + n, {})
            for key, amount in zip((*MONTHS, "total"), value, strict=True):
                put(cells, key, amount)
        else:
            put(section, "_" + n, value)
    require(
        all(b["commonInfo"]["_3"] == doc["taxpayerCode"] for b in c.get("application_06", [])),
        "unallocatedSingleGroup",
    )
    people = {
        "200.02": c.get("application_02", []),
        "200.05": c.get("application_05", []),
        "200.06": [row for b in c.get("application_06", []) for row in b["table"]],
    }
    remaining = {}
    for code, rows in people.items():
        for row in rows:
            key = (code, row["C"], person_status(code, row, advance_period))
            require(key not in remaining, "ambiguousPayrollPerson " + code)
            remaining[key] = row
    for item in f["persons"]:
        code = item["form"]
        status = item["category"]
        if code == "200.05" and status == "2":
            require(gph_status, "gphStatusRequiresConfirmation")
            status = gph_status
        key = (
            code,
            item["person"],
            status if code == "200.05" else item.get("incomeCode"),
        )
        require(key in remaining, "missingPayrollPerson " + code)
        row = remaining.pop(key)
        for col, amount in (item["columns"] | item.get("attributes", {})).items():
            put(row, col, amount)
    require(not remaining, "unmappedPayrollRows")
    return warnings


def present(obj):
    if isinstance(obj, dict):
        return any(map(present, obj.values()))
    return obj is not None


def totals(section):
    for key, line in section.items():
        if (
            re.fullmatch("_[0-9]{3}", key)
            and isinstance(line, dict)
            and "total" in line
            and present(line)
        ):
            require(any(line[k] is not None for k in MONTHS), "missingMonths " + key)
            put(line, "total", sum(line[k] or 0 for k in MONTHS))


def number_rows(rows, code):
    for i, row in enumerate(rows):
        put(row, "index", i)
        put(row, "A", f"{i + 1:06}")
        local_id = row.get("C") or ""
        foreign = code == "02" and not local_id and row.get("F") and row.get("H")
        require(row.get("B") and (valid_id(local_id) or foreign), "invalidPerson")
        if code == "05":
            require(re.fullmatch("[1-9]|1[0-4]", row.get("D") or ""), "status")
        if code == "02":
            require(all(row.get(k) for k in ("D", "E", "H")), "nonresidentClassification")
        for pair in ("IJ", "MN", "OP"):
            entries = row.get(pair, [])
            if not entries:
                continue
            for n, item in enumerate(entries):
                put(item, "index", n)
                require(
                    all(item.get(k) is not None and item[k] != "" for k in pair),
                    "missingDetail " + pair,
                )
            for k in pair:
                if k in ("I", "M"):
                    codes = [v[k] for v in entries]
                    require(len(codes) == len(set(codes)), "duplicateDetail " + pair)
                    put(row, k, ", ".join(codes))
                else:
                    put(row, k, sum(v[k] for v in entries))


def distinct(seq):
    require(len(seq) == len(set(seq)), "duplicateSection")


def check_zup_rows(content):
    # ZUP KZ 3.1.2.23 before the May patch could export G=0 on a blank row.
    # Report it instead of dropping the row or translating missing money to zero.
    for row in content.get("application_05", []):
        if row.get("G") in (0, "0") and all(
            value in (None, "", []) or (key == "F" and value is False)
            for key, value in row.items()
            if key not in ("A", "index", "G")
        ):
            raise ValueError("zupEmpty20005G")


def check(doc):
    check_zup_rows(doc["fnoContent"])
    kinds = set(doc["declarationTypes"])
    require(
        len(kinds) == len(doc["declarationTypes"])
        and kinds
        and kinds <= EXTRA | {"PRIORITY", "NEXT_PRIORITY", "LIQUIDATION"}
        and (
            len(kinds) == 1
            or kinds
            in ({"PRIORITY", "LIQUIDATION"}, {"NEXT_PRIORITY", "ADDITIONAL_BY_NOTIFICATION"}, EXTRA)
        ),
        "declarationTypes",
    )
    require(
        bool("ADDITIONAL_BY_NOTIFICATION" in kinds)
        == bool(doc.get("noticeNumber"))
        == bool(doc.get("noticeDate")),
        "notice",
    )
    for name in ("taxpayerNameRu", "creatorNameRu", "taxpayerType", "creatorType"):
        require(doc[name].strip(), "missing " + name)
    for name in ("ogdCodeByLocation", "ogdCodeByResidence"):
        require(re.fullmatch("[0-9]{4}", doc[name]), "ogdCode")
    c = doc["fnoContent"]
    common = c["commonInfo"]
    responsible = c["taxpayerResponsibility"]
    require(
        responsible["isResponsible"] is True and responsible["fullNameOfHead"].strip(),
        "responsibility",
    )
    require(common["_9"] and type(common["_11"]) is bool, "commonInfo")
    negative = bool(kinds & EXTRA)
    if not negative:
        require(all(common["_10"].get(k) is not None for k in ("_1", "_2", "_3")), "headcount")
    validate(doc, negative=negative)
    active = [a for a in APPS if (present(c.get(a)) if a == APPS[0] else c.get(a))]
    require(
        sorted(common.setdefault("selectedApplications", active)) == active, "selectionMismatch"
    )
    if doc["periodValue"] != 4 and "LIQUIDATION" not in kinds:
        require(not (set(active) & set(APPS[-2:])), "annualApplications")
    for k, a in zip(("_13", "_14", "_15"), (APPS[2], APPS[3], APPS[5]), strict=True):
        put(common, k, len(c.get(a, [])))
    require(not c.get("application_03") or common["_11"], "branchFlag")
    if not negative:
        for i in (1, 2, 3):
            require((common["_10"].get(f"_{i + 3}") or 0) <= common["_10"][f"_{i}"], "headcount")
    number_rows(c.get("application_02", []), "02")
    number_rows(c.get("application_05", []), "05")
    for group in c.get("application_06", []):
        require(group["table"], "emptySingle")
        number_rows(group["table"], "06")
    validate(doc, complete=True, negative=negative)
    totals(c["calculatedIndicators"])
    totals(c["application_01"])
    for b in c["application_03"]:
        require(valid_id(b["_7"]) and b["_8"] and b["_3"] and b["_9"] and b["_5"], "branch")
        totals(b)
    for b in c["application_04"]:
        require(b["_4"]["A"] and b["_4"]["B"], "contract")
        for m in MONTHS:
            base, rate, amount = (b[k][m] for k in ("_001", "_002", "_003"))
            if any(x is not None for x in (base, rate, amount)):
                require(base is not None and rate is not None, "contractRate")
                put(b["_003"], m, contract_tax(Decimal(base), rate))
        totals(b)
    for b in c["application_06"]:
        require(valid_id(b["commonInfo"]["_3"]), "singleBin")
    distinct([(r["C"], r["D"]) for r in c["application_05"]])
    for b in c["application_06"]:
        distinct([(r["C"], r["D"]) for r in b["table"]])
    distinct([b["_7"] for b in c["application_03"]])
    distinct([(b["_4"]["A"], b["_4"]["B"]) for b in c["application_04"]])
    distinct([b["commonInfo"]["_3"] for b in c["application_06"]])
    validate(doc, negative=negative)
