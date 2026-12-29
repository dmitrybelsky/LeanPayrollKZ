"""Populate only cells backed by the independent calculation, before XML control."""

from decimal import Decimal

from cash import require
from replay import decode
from settlement import settle
from sono_checks import legal_form


def insert(row, key, value):
    require(
        key not in row or (type(row[key]) in (str, int) and Decimal(row[key]) == value),
        "payrollConflict " + key,
    )
    row[key] = str(value)


def fill(doc, path, advance_period=None, *, evidence=None):
    quarter = legal_form(doc)
    require(quarter[:4] < "2026", "edition695RequiresIsna")
    data = decode(path.read_bytes())
    r = settle(data, advance_period, filing_inputs=evidence)
    h = doc["forms"]["00"][0]["fields"]
    request = next((req for req in data.get("forms", []) if req["quarter"] == quarter), {})
    require(
        ("liquidation" in request) == (str(h.get("dt_final")) in ("1", "true"))
        and str(h.get("dt_additional")) not in ("1", "true"),
        "payrollKindMismatch",
    )
    forms = doc["forms"]
    require(r["organization"] == doc["forms"]["00"][0]["fields"]["iin"], "organizationMismatch")
    f = next((f for f in r["forms"] if f["quarter"] == quarter), None)
    require(f is not None, "missingPayrollQuarter")
    require(
        not any(code in forms for code in ("03", "04")), "splitOrganizationRequiresExplicitInput"
    )
    for line, value in f["lines"].items():
        code = line.split(".")[1]
        fields = forms.setdefault(code, [dict(fields={})])[0]["fields"]
        key = "field_" + line.replace(".", "_")
        if isinstance(value, list):
            for i, n in enumerate(value, 1):
                insert(fields, key + "_" + str(i), n)
        else:
            insert(fields, key, value)
    # The calling file owns identities and classification, never infer names.
    for item in f["persons"]:
        code = item["form"][-2:]
        matches = [
            row
            for block in forms.get(code, [])
            for row in block.get("rows", [])
            if row.get("C") == item["person"]
            and (
                not advance_period
                or code != "02"
                or (str(row.get("I")) == "1050") == ("incomeCode" in item)
            )
            and (code != "05" or str(row.get("D")) == item["category"])
        ]
        require(len(matches) == 1, "ambiguousOrMissingPayrollPerson " + code)
        for col, n in (item["columns"] | item.get("attributes", {})).items():
            insert(matches[0], col, n)
    require(
        sum(len(b.get("rows", [])) for c in ("02", "05", "06") for b in forms.get(c, []))
        == len(f["persons"]),
        "unmappedPayrollRows",
    )
    return r["warnings"]
