"""Value restrictions over the SONO wire catalogue, before running the form checks."""

import re
from datetime import datetime
from decimal import Decimal

from cash import require


def valid_id(text):
    if not re.fullmatch("[0-9]{12}", text) or len(set(text)) == 1:
        return False
    for weights in (range(1, 12), (3, 4, 5, 6, 7, 8, 9, 10, 11, 1, 2)):
        digit = sum(int(n) * w for n, w in zip(text[:11], weights, strict=True)) % 11
        if digit != 10:
            return digit == int(text[-1])
    return False


def checked(data, spec, negative):
    require(isinstance(data, dict) and data.keys() <= spec.keys(), "unknownField")
    result = {}
    for k, v in data.items():
        require(type(v) in (str, int), "badValue")
        kind, size, scale, fixed = spec[k]
        text = str(v)
        require(text.strip() == text and text.isprintable(), "invalidText " + k)
        if not text:
            result[k] = text
            continue
        if kind == "NUMERIC":
            require(
                re.fullmatch(r"-?[0-9]+(?:\.[0-9]+)?", text)
                and len(text.partition(".")[2]) <= scale
                and (not text.startswith("-") or (negative and k.startswith("field_"))),
                "invalidNumber " + k,
            )
            length = len(text.lstrip("-").replace(".", ""))
        else:
            length = len(text)
        require(
            (not size or length <= size) and (not fixed or length == size), "invalidLength " + k
        )
        if kind in ("CHECKBOX", "TCHECKBOX", "RADIO"):
            require(text in ("1", "0", "true", "false"), "invalidBoolean " + k)
            text = "1" if text in ("1", "true") else "0"
        if kind == "DATE":
            require(
                datetime.strptime(text, "%d.%m.%Y").strftime("%d.%m.%Y") == text, "invalidDate " + k
            )
        if k in ("iin", "iin_fil", "field_200_05_C", "field_200_06_C", "field_200_02_C"):
            require(valid_id(text), "invalidId " + k)
        if k.startswith("rating_auth_code"):
            require(re.fullmatch("[0-9]{4}", text), "taxOffice")
        result[k] = text
    return result


def kind(fields, suffix=""):
    active = {
        k
        for k in ("main", "regular", "additional", "notice", "final")
        if fields.get("dt_" + k + suffix) == "1"
    }
    require(
        active
        in (
            {"main"},
            {"regular"},
            {"additional"},
            {"additional", "notice"},
            {"final"},
            {"main", "final"},
        ),
        "invalidDeclarationKind",
    )
    for k in ("notice_number", "notice_date"):
        require(bool(fields.get(k + suffix)) == ("notice" in active), "noticeDetails")
    return active


def legal_form(doc):
    require(
        isinstance(doc, dict) and set(doc) == {"quarter", "revision", "forms"}, "invalidRequest"
    )
    label = doc["quarter"]
    require(
        re.fullmatch(r"202[3-6]-Q[1-4]", label)
        and type(doc["revision"]) is int
        and doc["revision"] in (141, 142)
        and not (label.startswith("2026") and doc["revision"] == 141),
        "unknownPeriodOrEdition",
    )
    forms = doc["forms"]
    require(
        isinstance(forms, dict) and "00" in forms and all(re.fullmatch("0[0-6]", k) for k in forms),
        "invalidForms",
    )
    for k, blocks in forms.items():
        require(
            isinstance(blocks, list) and blocks and (k in ("03", "04", "06") or len(blocks) == 1),
            "duplicateOrMissingForm",
        )
        for b in blocks:
            require(
                isinstance(b, dict)
                and set(b) in ({"fields"}, {"fields", "rows"}, {"fields", "rows", "sheets"})
                and isinstance(b["fields"], dict)
                and isinstance(b.get("rows", []), list),
                "badBlock",
            )
    return label


def check_header(doc):
    h = doc["forms"]["00"][0]["fields"]
    require(
        all(
            h.get(k)
            for k in ("iin", "submit_date", "filler_name", "payer_name1", "rating_auth_code")
        ),
        "missingHeader",
    )
    require(h.get("currency_code") == "KZT", "currency")
    active = kind(h)
    for left, right in (("Struct1", "Struct2"), ("rezident", "not_rezident")):
        require(not (h.get(left) == h.get(right) == "1"), "conflictingRadio")
    if "03" in doc["forms"]:
        require(h.get("Struct2") != "1", "branchFlag")
    for n in range(1, 7):
        require(h.get(f"pril_{n}") == str(int(f"{n:02}" in doc["forms"])), "attachmentFlag")
    for m in (1, 2, 3):
        require(int(h.get(f"empl_not_res_{m}") or 0) <= int(h.get(f"empl_{m}") or 0), "staffCount")
    return active


def periods(doc, errors):
    year, q = int(doc["quarter"][:4]), int(doc["quarter"][-1])
    forms = doc["forms"]
    main = forms["00"][0]["fields"]
    if q != 4 and main.get("dt_final") != "1":
        for name, first in (("05", 2025), ("06", 2026)):
            if year >= first and name in forms:
                errors.append(dict(rule="annualOnly", form=name))
    if year == 2023:
        for name, line in [("00", "013"), ("03", "008")]:
            for block in forms.get(name, []):
                if any(
                    Decimal(x or 0)
                    for k, x in block["fields"].items()
                    if k.startswith(f"field_200_{name}_{line}_")
                ):
                    errors.append(dict(rule="opvrBefore2024", form=name))
        for name, key in [("02", "AM"), ("05", "AD"), ("06", "L")]:
            if any(Decimal(r.get(key) or 0) for b in forms.get(name, []) for r in b["rows"]):
                errors.append(dict(rule="opvrBefore2024", form=name))
    warnings = []
    if year == 2026:
        warnings.append("legacy2026")
    if (
        year == 2023
        and q == 1
        and (
            "06" in forms
            or any(Decimal(v or 0) for k, v in main.items() if k.startswith("field_200_00_014_"))
        )
    ):
        warnings.append("firstSingleEditionReview")
    return warnings
