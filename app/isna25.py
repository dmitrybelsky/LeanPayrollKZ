"""Local 2025 client-file draft for ordinary head-office XML with 01, 02 and 05."""

import argparse
import json
import re
import sys
from copy import deepcopy
from decimal import Decimal
from pathlib import Path
from uuid import UUID
from xml.etree.ElementTree import ParseError

from cash import require
from isna import read
from isna_layout import LAYOUT, ROW, fields, lines, monthly, validate
from isna_wire import totals
from lean_bridge import rule
from money_json import encode
from sono import normalize
from sono_chain import amounts
from sono_checks import valid_id
from sono_wire import read_xml

FOREIGN = dict(
    ROW,
    **fields("E F G H1 H2 I J K L Q V X"),
    H3="date",
    O="rate",
    M="bool",
    N="bool",
    **fields("P R S T U W Y Z AA AB AC AD AE AF AG AH AI AJ AK AL AM", "amount"),
)
RESIDENT = dict(
    ROW,
    **fields("E I M O"),
    F="bool",
    G="bool",
    **fields("H J K L N P Q R S T U V W X Y Z AA AB AC AD", "amount"),
)
for layout, pairs in [(FOREIGN, ("QR", "VW", "XY")), (RESIDENT, ("IJ", "MN", "OP"))]:
    for pair in pairs:
        layout[pair] = [{pair[0]: "text", pair[1]: "amount", "index": "index"}]
TABLES = {"02": FOREIGN, "05": RESIDENT}
SPEC = deepcopy(LAYOUT)
SPEC["id"] = "unassigned"
SPEC["fnoContent"]["application_01"]["_002"] = {"manual": "bool", "value": "amount"}
SPEC["fnoContent"]["application_06"][0]["table"][0]["O"] = "bool"
SPEC["fnoContent"].update(
    calculatedIndicators=dict(lines(13), _014=monthly("money")),
    application_02=[FOREIGN],
    application_05=[RESIDENT],
)


def validate25(doc, complete=False):
    # An internal instance id is assigned by the recipient. Never reuse a sample id.
    require(doc.get("id") is None, "assignedId")
    validate(doc, SPEC, complete=complete)


def summary(code, details):
    totals25 = rule(
        "clientSummary25",
        dict(
            code=code,
            details=[
                {k: v for k, v in r.items() if TABLES[code][k] == "amount"}
                for r in details
            ],
        ),
    )
    row = dict(totals25, A="000001", index=0)
    for k, kind in TABLES[code].items():
        if kind == "bool":
            row[k] = False
    validate(row, TABLES[code], complete=True)
    return row


def verify(doc):
    validate25(doc)
    clone = deepcopy(doc)
    validate25(clone, True)
    require(doc == clone, "incompleteOriginal")
    require(
        doc["fnoYear"] == 2025
        and doc["periodType"] == "QUARTER"
        and doc["periodValue"] in range(1, 5)
        and doc["currencyCode"] == "KZT"
        and doc["declarationTypes"] == ["NEXT_PRIORITY"],
        "wrongEdition",
    )
    for k in ("taxpayerCode", "creatorCode", "headTaxpayerCode"):
        require(valid_id(doc[k]), "invalidId")
    require(
        UUID(doc["revisionUid"]).int
        and doc["taxpayerType"] == "UL"
        and doc["creatorType"] == "UL"
        and doc["taxpayerNameRu"].strip()
        and doc["creatorNameRu"].strip()
        and all(
            re.fullmatch("[0-9]{4}", doc[k])
            for k in ("ogdCodeByResidence", "ogdCodeByLocation")
        ),
        "header",
    )
    c = doc["fnoContent"]
    manual = c["application_01"]["_002"]
    require(
        type(manual["manual"]) is bool
        and (not manual["manual"] or manual["value"] is not None),
        "manualAmount",
    )
    h = c["commonInfo"]
    resp = c["taxpayerResponsibility"]
    require(
        c["type"] == "fno200"
        and resp["isResponsible"] is True
        and resp["fullNameOfHead"].strip()
        and not doc["noticeDate"]
        and not doc["noticeNumber"],
        "responsibility",
    )
    require(
        h["_9"] == "A"
        and h["_11"] is False
        and not any(h[k] for k in ("_13", "_14", "_15"))
        and not any(c["application_" + k] for k in ("03", "04", "06")),
        "unsupportedScope25",
    )
    for i in (1, 2, 3):
        require(
            h["_10"]["_" + str(i)] >= (h["_10"]["_" + str(i + 3)] or 0), "headcount"
        )
    active = ["application_01"]
    require(c["application_01"]["_001"]["total"] is not None, "missingIncome")
    require(not c["application_05"] or doc["periodValue"] == 4, "annualApplications")
    for key in ("calculatedIndicators", "application_01"):
        data = deepcopy(c[key])
        totals(data)
        require(data == c[key], "missingOriginalTotal")
    for code in TABLES:
        name = "application_" + code
        rows = c[name]
        if not rows:
            continue
        active.append(name)
        require(
            len(rows) > 1 and rows[0] == summary(code, rows[1:]),
            "invalidSummary:" + code,
        )
        seen = set()
        for i, r in enumerate(rows[1:], 1):
            require(
                r["A"] == f"{i + 1:06}"
                and r["index"] == i
                and r["B"].strip()
                and valid_id(r["C"]),
                "detailIdentity",
            )
            require(
                not any(r[k] for k, t in TABLES[code].items() if isinstance(t, list)),
                "nestedDetailReview",
            )
            if code == "02":
                require(
                    r["E"] in ("1", "2")
                    and not r["N"]
                    and re.fullmatch("[0-9]{4}", r["I"])
                    and (r["E"] != "1" or r["F"] == "KZ"),
                    "classification02",
                )
            else:
                require(
                    not r["G"] and re.fullmatch("[1-9]|1[0-4]", r["D"]),
                    "classification05",
                )
            key = (r["C"], r["I" if code == "02" else "D"])
            require(key not in seen, "duplicatePerson")
            seen.add(key)
    require(sorted(h["selectedApplications"]) == active, "selectionMismatch")


def detail(code, row, i):
    rec = {}
    for key, v in row.items():
        if key == "A" or v == "":
            continue
        key = key.replace("H_", "H")
        t = TABLES[code][key]
        rec[key] = (
            int(v)
            if t == "amount"
            else Decimal(v)
            if t == "rate"
            else v == "1"
            if t == "bool"
            else v
        )
    for key, t in TABLES[code].items():
        if t == "bool":
            rec.setdefault(key, False)
    return dict(rec, index=i, A=f"{i + 1:06}")


def draft(xml, meta):
    errors = []
    src = normalize(read_xml(xml), errors, True)
    require(not errors, "invalidSourceTotals")
    f = src["forms"]
    h = f["00"][0]["fields"]
    require(
        set(meta)
        == {
            "creatorCode",
            "creatorType",
            "taxpayerCode",
            "taxpayerType",
            "headTaxpayerCode",
            "revisionUid",
        }
        and meta["taxpayerCode"] == h["iin"] == meta["creatorCode"],
        "metadataMismatch",
    )
    require(
        src["quarter"].startswith("2025-")
        and src["revision"] == 142
        and h.get("dt_regular") == "1"
        and h.get("rezident") == "1"
        and h.get("Struct2") == "1"
        and set(f) <= {"00", "01", "02", "05"},
        "unsupportedScope25",
    )
    counts = {"_" + str(i): int(h["empl_" + str(i)]) for i in (1, 2, 3)}
    counts.update(
        {
            "_" + str(i + 3): int(h["empl_not_res_" + str(i)])
            for i in (1, 2, 3)
            if h.get("empl_not_res_" + str(i))
        }
    )
    common = dict(
        _9="A",
        _10=counts,
        _11=False,
        _13=0,
        _14=0,
        _15=0,
        selectedApplications=["application_" + k for k in sorted(f) if k != "00"],
    )
    resp = dict(
        isResponsible=True,
        fullNameOfHead=h["filler_name"],
        declarationDate=h["submit_date"],
    )
    c = dict(type="fno200", commonInfo=common, taxpayerResponsibility=resp)
    for code, name in [("00", "calculatedIndicators"), ("01", "application_01")]:
        block = f[code][0]["fields"]
        c[name] = amounts(code, block)
        for k, v in block.items():
            if not v or not k.startswith("field_"):
                continue
            if re.fullmatch("field_200_01_001_[ABCDE]", k):
                c[name]["_001"][k[-1]] = int(v)
            else:
                require(
                    re.fullmatch("field_200_" + code + "_[0-9]{3}(_[1-4])?", k),
                    "unsupportedField",
                )
    income = c["application_01"]
    income["_002"] = {"manual": "_002" in income, "value": income.get("_002")}
    for code in TABLES:
        if code in f:
            rows = [detail(code, row, i) for i, row in enumerate(f[code][0]["rows"], 1)]
            c["application_" + code] = [summary(code, rows), *rows]
    doc = dict(
        meta,
        fnoYear=2025,
        periodValue=int(src["quarter"][-1]),
        periodType="QUARTER",
        currencyCode="KZT",
        taxpayerNameRu=h["payer_name1"],
        creatorNameRu=h["payer_name1"],
        ogdCodeByLocation=h["rating_auth_code"],
        ogdCodeByResidence=h["rating_auth_code_struct"],
        declarationTypes=["NEXT_PRIORITY"],
        fnoContent=c,
    )
    validate25(doc, True)
    verify(doc)
    return doc


if __name__ == "__main__":
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("--draft", type=Path, required=True)
    parser.add_argument("--metadata", type=Path, required=True)
    args = parser.parse_args()
    try:
        print(encode(draft(args.draft.read_bytes(), read(args.metadata.read_bytes()))))
    except (
        OSError,
        ParseError,
        KeyError,
        AttributeError,
        IndexError,
        ArithmeticError,
        TypeError,
        ValueError,
    ) as exc:
        print(json.dumps(dict(error=str(exc))), file=sys.stderr)
        sys.exit(2)
