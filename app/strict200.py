"""Read original 200.00 documents. Never export, repair or submit them."""

import argparse
import json
import re
import sys
from copy import deepcopy
from decimal import Decimal
from hashlib import sha256
from pathlib import Path
from xml.etree.ElementTree import ParseError

from cash import require
from isna import read
from isna_layout import NONRES, RESIDENT, SINGLE
from isna_wire import MONTHS, check, prepare
from lean_bridge import rule
from sono import normalize
from sono_chain import amounts
from sono_checks import periods
from sono_rules import execute
from sono_schema import DIGEST
from sono_wire import PAGES, SCHEMA, read_xml


def money(x):
    value = Decimal(x) * 100
    require(value.is_finite() and value == int(value) and value >= 0, "invalidAmount")
    return int(value)


def section(j, code, block, counts=None):
    slots = []
    for key, row in block.items():
        if len(key) == 4 and key[1:].isdigit() and isinstance(row, dict):
            slots.extend(key[1:] + "." + m for m in MONTHS if row.get(m) is not None)
    if code in ("00", "01"):
        j["slots"].extend(code + "." + m for m in slots)
    elif counts is not None:
        keys = [str(i) for i, v in enumerate(counts, 1) if v not in (None, "")]
        if code == "03":
            j["branchFields"].append(keys + slots)
        if code == "04":
            j["contractFields"].append(
                keys
                + [
                    "base" + str(i)
                    for i, m in enumerate(MONTHS, 1)
                    if "001." + m in slots
                ]
            )
    totals = {}
    for key, row in block.items():
        if not isinstance(row, dict) or row.get("total") is None:
            continue
        line = code + "." + key[1:]
        total = money(row["total"])
        totals[key[1:]] = total
        j["local"].append(
            dict(
                line=line, total=total, months=[money(row.get(m) or 0) for m in MONTHS]
            )
        )
        if code in ("00", "01"):
            j["lines"][line] = total
    if code == "03":
        require(totals, "emptyBranch")
        j["branches"].append(totals)
    if code == "04":
        require("001" in totals and "003" in totals, "emptyContract")


def persons(j, code, records, spec, branch):
    for row in records:
        values = {k: money(row[k]) for k in spec if row.get(k) not in (None, "")}
        values["branch"] = row.get(branch) in (True, "1")
        values["present"] = [k for k, v in row.items() if v not in (None, "", [])]
        if isinstance(row.get("G"), dict):
            values["present"].extend(k for k, v in row["G"].items() if v)
        if code == "02" and j["year"] == 2025:
            values["resident"] = row.get("E") == "1"
        j[code].append(values)


def request(q, closing):
    return {
        "year": int(q[:4]),
        "period": int(q[-1]),
        "closing": closing,
        "slots": [],
        "contractFields": [],
        "branchFields": [],
        "lines": {},
        "local": [],
        "branches": [],
        "02": [],
        "05": [],
        "06": [],
    }


def legacy(raw, args):
    doc = read_xml(raw)
    q = doc["quarter"]
    require(q.startswith("2025-") and doc["revision"] == 142, "wrongEdition")
    require(args.package and args.typenp_u, "requirePackageAndTypeU")
    errors = []
    normalize(doc, errors, True)
    warnings = periods(doc, errors)
    template = execute(doc, args.package, errors, True)
    forms = doc["forms"]
    h = forms["00"][0]["fields"]
    require(h.get("dt_additional") != "1", "unsupportedAmendment")
    j = request(q, h.get("dt_final") == "1")
    for code, blocks in forms.items():
        for block in blocks:
            if code in ("02", "05", "06"):
                spec = {
                    k[13:]
                    for p in PAGES[code]
                    for k, t in SCHEMA[p]["row"].items()
                    if t[0] == "NUMERIC" and k[13:] not in ("A", "C", "D", "H_1")
                }
                if code == "02":
                    spec -= {"I", "J", "O"}
                persons(
                    j, code, block["rows"], spec, {"02": "N", "05": "G", "06": ""}[code]
                )
            else:
                fields = block["fields"]
                suffix = "_ap1" if code == "04" else ""
                section(
                    j,
                    code,
                    amounts(code, fields),
                    [fields.get(f"empl_{i}" + suffix) for i in (1, 2, 3)],
                )
    sono = dict(
        errors=errors,
        template=template,
        warnings=warnings,
        sha256=DIGEST[142],
        activePassed=not (errors or warnings or template["unresolved"]),
        coverageComplete=not (
            template["unbound"] or template["radioConflicts"] or template["unresolved"]
        ),
    )
    return h["iin"], j, dict(quarter=q, sono=sono, sections=sorted(forms))


def native(raw):
    source = read(raw)
    if source.get("fnoYear") == 2025:
        from isna25 import TABLES, verify

        verify(source)
        c = source["fnoContent"]
        q = "2025-Q" + str(source["periodValue"])
        j = request(q, False)
        section(j, "00", c["calculatedIndicators"])
        section(j, "01", c["application_01"])
        for code, layout in TABLES.items():
            people = c["application_" + code][1:]
            persons(
                j,
                code,
                [
                    {
                        ("H_" + k[1] if k in ("H1", "H2", "H3") else k): v
                        for k, v in r.items()
                    }
                    for r in people
                ],
                [k for k, t in layout.items() if t == "amount"],
                "N" if code == "02" else "G",
            )
            if code == "02":
                for person, row in zip(j[code], people, strict=True):
                    person["incomeCode"] = row["I"]
        return (
            source["taxpayerCode"],
            j,
            dict(
                quarter=q,
                sono=None,
                format="ISNA2025",
                sections=["00"]
                + sorted(a[-2:] for a in c["commonInfo"]["selectedApplications"]),
            ),
        )
    doc = deepcopy(source)
    q = prepare(doc, False)
    require(
        not any(t.startswith("ADDITIONAL") for t in doc["declarationTypes"]),
        "unsupportedAmendment",
    )
    check(doc)
    require(source == doc, "incompleteOriginal")
    c = source["fnoContent"]
    for row in c["application_02"]:
        require(len(row["H"]) == 4 and len(row["F"] or "") <= 18, "incomeOrForeignId")
        g = row["G"]
        require(
            (not g["G1"] or len(g["G1"]) == 2) and len(g["G2"] or "") <= 100,
            "documentCode",
        )
        require(
            len(row["J"] or "") <= 256 and (not row["I"] or len(row["I"]) == 2),
            "agreement",
        )
    for records, keys in [
        (c["application_02"], ("D", "E", "K")),
        (c["application_05"], ("AB",)),
        ([r for b in c["application_06"] for r in b["table"]], ("N",)),
    ]:
        for r in records:
            for k in keys:
                require(not r[k] or re.fullmatch("[A-Z]{2}", r[k]), "countryCode")
    j = request(q, "LIQUIDATION" in doc["declarationTypes"])
    section(j, "00", c["calculatedIndicators"])
    section(j, "01", c["application_01"])
    for code in ("03", "04"):
        for block in c["application_" + code]:
            counts = block["_10" if code == "03" else "_3"]
            section(j, code, block, [counts.get("_" + str(i)) for i in (1, 2, 3)])
    for code, records, layout, flag in [
        ("02", c["application_02"], NONRES, "M"),
        ("05", c["application_05"], RESIDENT, "G"),
        (
            "06",
            [r for b in c["application_06"] for r in b["table"]],
            SINGLE["table"][0],
            "",
        ),
    ]:
        persons(
            j,
            code,
            records,
            [k for k, t in layout.items() if t in ("amount", "money")],
            flag,
        )
    return (
        doc["taxpayerCode"],
        j,
        dict(
            quarter=q,
            sono=None,
            sections=["00"]
            + sorted(a[-2:] for a in c["commonInfo"]["selectedApplications"]),
        ),
    )


def audit(args):
    docs = {}
    if args.payroll or args.advance_period:
        require(
            args.payroll
            and args.year == 2025
            and all(f.suffix == ".json" for f in args.files),
            "requiresISNA2025Year",
        )
    statements = {}
    inputs = {}
    organizations = set()
    for file in args.files:
        raw = file.read_bytes()
        require(file.suffix in (".xml", ".json"), "wrongFileType")
        org, j, row = legacy(raw, args) if file.suffix == ".xml" else native(raw)
        q = row["quarter"]
        require(q not in inputs, "duplicateQuarter")
        if args.require_all_sections:
            require(row["sections"] == [f"0{i}" for i in range(7)], "missingSections")
        if args.payroll:
            docs[q] = read(raw)
        inputs[q] = j
        organizations.add(org)
        statements[q] = dict(
            row, sha256=sha256(raw).hexdigest(), controls=rule("strictQuarter", j)
        )
    require(len(organizations) == 1, "organizationMismatch")
    result = [statements[q] for q in sorted(inputs)]
    annual = []
    if args.two_years or args.year:
        years = (2025, 2026) if args.two_years else (args.year,)
        require(
            set(inputs) == {f"{y}-Q{n}" for y in years for n in range(1, 5)},
            "incompleteTwoYears" if args.two_years else "incompleteYear",
        )
        for year in years:
            qs = [inputs[f"{year}-Q{n}"] for n in range(1, 5)]
            annual.append(
                dict(year=year, **rule("strictAnnual", dict(year=year, quarters=qs)))
            )
    packages = [q["sono"] for q in result if q["sono"] is not None]
    report = dict(
        quarters=result,
        annual=annual,
        unit="tiyn",
        packageErrors=sum(len(p["errors"]) for p in packages),
        localPassed=all(p["activePassed"] for p in packages)
        and all(q["controls"]["passed"] for q in result)
        and all(a["passed"] for a in annual),
        filingVerified=False,
    )

    if args.payroll:
        from isna_evidence import evidence

        proof = evidence(args, next(iter(organizations)), docs, inputs)
        report["evidence"] = proof
        report["localPassed"] &= proof["ledgerPassed"] and not proof["issues"]
    return report


def main():
    parser = argparse.ArgumentParser()
    parser.add_argument("--package", type=Path)
    parser.add_argument("--payroll", type=Path)
    parser.add_argument("--advance-period", nargs=2, metavar=("ZUP_FOLDER", "SHA256"))
    parser.add_argument("--typenp-u", action="store_true")
    parser.add_argument("files", type=Path, nargs="+")
    parser.add_argument("--require-all-sections", action="store_true")
    scope = parser.add_mutually_exclusive_group()
    scope.add_argument("--year", type=int, choices=[2025, 2026])
    scope.add_argument("--two-years", action="store_true")
    args = parser.parse_args()
    try:
        report = audit(args)
        print(json.dumps(report))
        return 0 if report["localPassed"] else 1
    except (
        AttributeError,
        TypeError,
        KeyError,
        IndexError,
        ValueError,
        ArithmeticError,
        OSError,
        ParseError,
    ) as exc:
        print(json.dumps(dict(error=str(exc), localPassed=False, filingVerified=False)))
        return 2


if __name__ == "__main__":
    sys.exit(main())
