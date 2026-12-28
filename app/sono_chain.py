"""Read only original SONO cells, independent of the XML serialization path."""

import re
from copy import deepcopy
from decimal import Decimal

from amendments import ensure, merge
from cash import require
from gph_status import history
from isna_wire import MONTHS
from sono import normalize
from sono_checks import periods
from sono_wire import PAGES, SCHEMA, read_xml
from zup200 import branch_detail, compare_content


def amounts(code, fields):
    result = {}
    for name, value in fields.items():
        match = re.fullmatch(f"field_200_{code}_([0-9]{{3}})(?:_([1-4]))?", name)
        if match and value != "":
            line, slot = match.groups()
            if slot:
                result.setdefault("_" + line, {})[(*MONTHS, "total")[int(slot) - 1]] = (
                    Decimal(value)
                )
            else:
                result["_" + line] = Decimal(value)
    return result


def legacy_report(raw, data, result, plan, additions=(), *, observations=None):
    source = read_xml(raw)
    errors = []
    validated = normalize(deepcopy(source), errors, True)
    warnings = periods(validated, errors)
    q = source["quarter"]
    f = result["forms"][0]
    forms = source["forms"]
    header = forms["00"][0]["fields"]
    org = result["organization"]
    flags = validated["forms"]["00"][0]["fields"]
    require(q == f["quarter"] and header["iin"] == org, "wrongScope")
    require(
        ("liquidation" in data["forms"][0]) == (flags.get("dt_final") == "1")
        and flags.get("dt_additional") != "1",
        "wrongKind",
    )
    c = content(forms, org, plan, warnings)
    if additions:

        def changes():
            for raw_change in additions:
                delta = read_xml(raw_change)
                faults = []
                checked = normalize(deepcopy(delta), faults, True)
                warnings.extend(periods(checked, faults))
                h = checked["forms"]["00"][0]["fields"]
                ensure(not faults, "invalidAmendment")
                ensure(
                    delta["quarter"] == q
                    and delta["revision"] == source["revision"]
                    and h["iin"] == org,
                    "wrongAmendmentScope",
                )
                ensure(h.get("dt_additional") == "1", "wrongAmendmentKind")
                yield content(delta["forms"], org, plan, warnings)

        c, audit = merge(c, changes())
        warnings.append("additionalReturnReview")
    service = any(x["form"] == "200.05" and x["category"] == "2" for x in f["persons"])
    payments = history(f, warnings)
    report = compare_content(
        c, org, data, f, warnings, errors, plan, None, True, ledger=result, legacy=True, observations=observations
    )
    if service:
        report["gphStatusAudit"] = dict(
            code="2", source="sono", revision=source["revision"], payments=payments
        )
    if additions:
        report["amendments"] = audit
    indicated = {"200." + code for code in forms if code != "00"}
    if flags.get("Struct1") == "1" or branch_detail(c, org):
        indicated.add("200.03")
    if any(int(header.get(f"empl_not_res_{n}") or 0) for n in range(1, 4)):
        indicated.add("200.02")
    report["indicatedSections"] = sorted(indicated)
    return report


def content(forms, org, plan, warnings):
    header = forms["00"][0]["fields"]
    c = {"calculatedIndicators": amounts("00", header)}
    if "01" in forms:
        c["application_01"] = amounts("01", forms["01"][0]["fields"])
    require(plan is not None or not forms.keys() & {"03", "04"}, "missingAllocations")
    for code in ("03", "04"):
        for block in forms.get(code, []):
            fields = block["fields"]
            item = amounts(code, fields)
            if code == "03":
                item["_7"] = fields["iin_fil"]
            else:
                item["_4"] = {"A": fields["num_ap1"], "B": fields["date_ap1"]}
            c.setdefault("application_" + code, []).append(item)
    for code in ("02", "05", "06"):
        monetary = {
            k[13:]
            for page in PAGES[code]
            for k, spec in SCHEMA[page]["row"].items()
            if spec[0] == "NUMERIC" and k[13:] not in ("A", "C", "D", "IIN", "H_1")
        }
        if code == "02":
            monetary -= {"I", "J"}
        for block in forms.get(code, []):
            rows = [
                {
                    k: Decimal(v) if k in monetary else v
                    for k, v in row.items()
                    if v != ""
                }
                for row in block["rows"]
            ]
            if code == "05":
                for row in rows:
                    if "G" in row:
                        row["G"] = row["G"] in ("1", "true")
            if code == "06":
                if "03" in forms and not block["fields"].get("iin_fil"):
                    warnings.append("singleOwnerReview")
                if any(r.get("D") for r in rows):
                    warnings.append("singleCategoryReview")
                owner = block["fields"].get("iin_fil") or org
                c.setdefault("application_06", []).append(
                    {"commonInfo": {"_3": owner}, "table": rows}
                )
            else:
                c["application_" + code] = rows
    return c
