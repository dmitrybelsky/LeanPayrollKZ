"""The table spans several pages horizontally. Match fragments by row A."""

import json
from decimal import ROUND_HALF_UP, Decimal
from xml.etree import ElementTree as ET

from cash import require
from sono_checks import checked, kind
from sono_schema import CATALOG

SCHEMA = json.loads(CATALOG.read_text())
PAGES = {f"{i:02}": [p for p in SCHEMA if p.startswith(f"page_200_{i:02}_")] for i in range(7)}
COMMON = ("period_year", "period_quarter", "iin")
KEYS = {"03": ("iin_fil",), "04": ("num_ap1", "date_ap1"), "06": ("iin_fil",)}


def column(code, key):
    return "field_200_" + code + "_" + key


def assign(fields, key, value, errors, strict):
    if fields.get(key):
        if Decimal(fields[key]) != value:
            errors.append(dict(rule="computed", field=key, expected=str(value), actual=fields[key]))
    elif strict:
        errors.append(dict(rule="missingTotal", field=key))
    else:
        fields[key] = format(value, "f")


def prepare(code, block, spec, negative, errors, strict):
    fields = block["fields"]
    if code == "03":
        kind(fields, "_ap2")
        require(
            fields.get("rating_auth_code_ap2") and fields.get("rating_auth_code_struct_ap2"),
            "branchOffice",
        )
    if code == "04":
        for m in "123":
            base, rate, amount = [column(code, f"00{i}_{m}") for i in range(1, 4)]
            if not any(fields.get(k) for k in (base, rate, amount)):
                continue
            require(
                base in fields and rate in fields and 0 <= Decimal(fields[rate]) <= 100,
                "contractRate",
            )
            tax = Decimal(fields[base]) * Decimal(fields[rate]) / 100
            assign(fields, amount, tax.quantize(Decimal(1), rounding=ROUND_HALF_UP), errors, strict)
    for key in spec:
        if key.endswith("_4") and key.startswith("field_"):
            parts = [key[:-1] + i for i in "123"]
            if all(k in spec for k in parts) and any(fields.get(k) for k in parts + [key]):
                assign(fields, key, sum(Decimal(fields.get(k) or 0) for k in parts), errors, strict)
    rows = block.setdefault("rows", [])
    row_spec = {k: v for page in PAGES[code] for k, v in SCHEMA[page]["row"].items()}
    require(bool(row_spec) == bool(rows), "missingOrUnexpectedRows")
    capacity = SCHEMA[PAGES[code][0]]["capacity"]
    sizes = block.setdefault(
        "sheets", [min(capacity, len(rows) - i) for i in range(0, len(rows), capacity or 1)]
    )
    require(
        isinstance(sizes, list)
        and all(type(n) is int and 1 <= n <= capacity for n in sizes)
        and sum(sizes) == len(rows),
        "sheetSize",
    )
    require("page_number" not in fields, "derivedPageNumber")
    for ix, row in enumerate(rows, 1):
        require(isinstance(row, dict) and "B" in row and row["B"], "missingPerson")
        if code in ("05", "06"):
            require(row.get("C") and (code == "06" or row.get("D")), "missingPersonKey")
        require(str(row.setdefault("A", ix)) == str(ix), "rowSequence")
        item = checked({column(code, k): v for k, v in row.items()}, row_spec, negative)
        rows[ix - 1] = {k[13:]: v for k, v in item.items()}
    for key in spec:
        if key.endswith("_SUM"):
            k = key[13:-4]
            if any(row.get(k) for row in rows) or fields.get(key):
                assign(fields, key, sum(Decimal(row.get(k) or 0) for row in rows), errors, strict)
    checked(fields, spec, negative)


def export(doc):
    root = ET.Element("fno", code="200.00", version="33", revisionNumber=str(doc["revision"]))
    for code, blocks in sorted(doc["forms"].items()):
        for block in blocks:
            form = ET.SubElement(root, "form_200_" + code)
            rows = block["rows"]
            start = 0
            for page_no, step in enumerate(block["sheets"] or [0], 1):
                sheet = ET.SubElement(form, "sheet")
                for page in PAGES[code]:
                    node = ET.SubElement(sheet, page)
                    for k in SCHEMA[page]["fields"]:
                        if k == "page_number":
                            ET.SubElement(node, k).text = str(page_no)
                        elif k in block["fields"]:
                            ET.SubElement(node, k).text = block["fields"][k]
                    if rows:
                        body = ET.SubElement(node, "rowset")
                        for line in rows[start : start + step]:
                            row = ET.SubElement(body, "row")
                            for k in SCHEMA[page]["row"]:
                                if k[13:] in line:
                                    ET.SubElement(row, k).text = line[k[13:]]
                start += step
    return ET.tostring(root, encoding="utf-8", xml_declaration=True)


def children(node, allowed):
    seen = set()
    for x in node:
        require(
            x.tag in allowed
            and x.tag not in seen
            and not x.attrib
            and (x.tag == "rowset" or not len(x)),
            "unexpectedOrDuplicateField " + x.tag,
        )
        seen.add(x.tag)
        yield x


def read_block(code, form):
    fields = {}
    rows = []
    sizes = []
    capacity = SCHEMA[PAGES[code][0]]["capacity"]
    require(capacity or len(form) == 1, "duplicateSheet")
    for number, sheet in enumerate(form, 1):
        require(sheet.tag == "sheet" and not sheet.attrib and len(sheet), "invalidSheet")
        pages = set()
        fragments = {}
        sequence = None
        for page in sheet:
            require(
                page.tag in PAGES[code] and page.tag not in pages and not page.attrib, "invalidPage"
            )
            pages.add(page.tag)
            layout = SCHEMA[page.tag]
            allowed = set(layout["fields"]) | ({"rowset"} if capacity else set())
            for x in children(page, allowed):
                if x.tag == "page_number":
                    require(x.text == str(number), "pageNumber")
                elif x.tag != "rowset":
                    value = x.text or ""
                    require(fields.setdefault(x.tag, value) == value, "conflictingHeader")
                else:
                    require(0 < len(x) <= capacity, "invalidCapacity")
                    ids = []
                    for row in x:
                        require(row.tag == "row" and not row.attrib, "invalidRow")
                        part = {v.tag[13:]: v.text or "" for v in children(row, layout["row"])}
                        a = part["A"]
                        require(a not in ids, "duplicateRow")
                        ids.append(a)
                        fragments.setdefault(a, {}).update(part)
                    if sequence is None:
                        sequence = ids
                    require(sequence == ids, "misalignedFragments")
            if capacity:
                require(page.find("rowset") is not None, "missingRowset")
        require(pages == set(PAGES[code]), "missingPage")
        if capacity:
            sizes.append(len(fragments))
        rows.extend(fragments.values())
    require(all(fields.get(k) for k in COMMON), "missingIdentity")
    return dict(fields=fields, rows=rows, sheets=sizes)


def read_xml(raw, revision=None):
    require(b"<!" not in raw and b"\0" not in raw, "forbiddenMarkup")
    root = ET.fromstring(raw.decode("utf-8-sig"))
    key = {"document": ("type", "d200.00"), "fno": ("code", "200.00")}.get(root.tag)
    require(
        key
        and root.get("version") == "33"
        and root.get(key[0]) == key[1]
        and set(root.attrib) <= {key[0], "version", "revisionNumber"},
        "wrongForm",
    )
    rev = root.get("revisionNumber")
    if rev is None:
        require(revision is not None, "missingRevision")
        rev = str(revision)
    require(rev in ("141", "142") and revision in (None, int(rev)), "revisionMismatch")
    for node in root.iter():
        require(
            not (node.tail or "").strip() and (not len(node) or not (node.text or "").strip()),
            "mixedContent",
        )
    forms = {}
    for form in root:
        code = form.tag[-2:]
        require(
            code in PAGES and form.tag == "form_200_" + code and not form.attrib and len(form),
            "wrongSection",
        )
        forms.setdefault(code, []).append(read_block(code, form))
    main = forms["00"][0]["fields"]
    return dict(
        forms=forms, revision=int(rev), quarter=main["period_year"] + "-Q" + main["period_quarter"]
    )
