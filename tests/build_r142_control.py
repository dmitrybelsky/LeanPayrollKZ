"""Build a distinct foreign-resident fixture, never reclassify the original employee."""

import json
from pathlib import Path

from isna25 import draft
from lean_bridge import rule
from money_json import encode
from settlement import settle
from sono import normalize
from sono_payroll import insert
from sono_wire import export, read_xml

p = Path("examples/advance-org")


def build(claimed, gross=300000):
    out = Path("examples/r142") / (
        "exact" if gross == 300600 else "deduction" if claimed else "foreign"
    )
    out.mkdir(exist_ok=True, parents=True)
    data = json.loads((p / "company.json").read_text())
    person = "800101300006"
    worker = data["register"]["employees"][0]
    worker["person"] = person
    for event in data["events"]:
        event["person"] = person
    for month in worker["ledger"]["months"]:
        if month["month"] < 202600:
            month.update(basic=claimed, gross=gross * 100)
        month["crossBorder"] = dict(
            citizenship="KG",
            tax="resident",
            social="eaeu",
            workCountry="KZ",
            taxProof="KGR",
            socialProof="KGS",
        )
    inputs = {}
    result = settle(
        data, [p / "period", (p / "pin.txt").read_text().strip()], filing_inputs=inputs
    )
    (out / "company.json").write_text(
        json.dumps(data, indent=2, ensure_ascii=False) + "\n"
    )
    for form in result["forms"]:
        q = form["quarter"]
        if not q.startswith("2025-"):
            continue
        # For the no-deduction control also compare all original 00 and 01 amounts.
        doc = read_xml(
            (Path("examples/strict-200/expanded") / (q + ".xml")).read_bytes()
        )
        forms = doc["forms"]
        forms.pop("05", None)
        head = forms["00"][0]["fields"]
        head.update(pril_2="1", pril_5="0")
        for m in "123":
            head["empl_not_res_" + m] = "1"
        base = rule("mixedSupplement", inputs[q])
        if claimed:
            for code in ["00", "01"]:
                fields = forms[code][0]["fields"]
                for key in list(fields):
                    if key.startswith("field_"):
                        del fields[key]
        for line, value in (form["lines"] | base["lines"]).items():
            code = line.split(".")[1]
            fields = forms[code][0]["fields"]
            key = "field_" + line.replace(".", "_")
            if isinstance(value, list):
                for i, v in enumerate(value, 1):
                    insert(fields, key + "_" + str(i), v)
            else:
                insert(fields, key, value)
        block = forms.setdefault("02", [dict(fields={}, rows=[])])[0]
        block["fields"] = {}
        block.pop("sheets", None)
        for item in form["persons"]:
            if item["person"] == person:
                r = dict(
                    B="Example KG",
                    C=person,
                    D="KG",
                    E="1",
                    F="KZ",
                    H_1="01",
                    H_2="43",
                    H_3="01.01.2023",
                    I="1200",
                    O=10,
                    **base["resident02"][person],
                )
                if claimed:
                    r["V"] = "1"
                block["rows"].append(r)
            else:
                r = next(x for x in block["rows"] if x["C"] == item["person"])
            for key, value in (item["columns"] | item.get("attributes", {})).items():
                insert(r, key, value)
        errors = []
        normalize(doc, errors, False)
        if errors:
            raise ValueError(errors)
        xml = export(doc)
        (out / (q + ".xml")).write_bytes(xml)
        meta = json.loads((out.parent / "header.json").read_text())
        (out / (q + ".json")).write_text(encode(draft(xml, meta)) + "\n")


if __name__ == "__main__":
    build(False)
    build(True)
    build(True, 300600)
