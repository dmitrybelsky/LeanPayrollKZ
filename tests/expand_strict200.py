"""Recreate only the eight enriched copies from the pinned synthetic register.
Run from repository root with PYTHONPATH=app python3 tests/expand_strict200.py.
"""

from pathlib import Path

from isna import read
from isna_wire import MONTHS, check, put
from lean_bridge import rule
from money_json import encode
from replay import decode
from settlement import settle
from sono import normalize
from sono_wire import export, read_xml


def expand(path, supplement):
    raw = path.read_bytes()
    if path.suffix == ".xml":
        doc = read_xml(raw)
        fields = doc["forms"]["01"][0]["fields"]
        for line, values in supplement["lines"].items():
            key = "field_" + line.replace(".", "_")
            if isinstance(values, list):
                for idx, value in enumerate(values, 1):
                    put(fields, key + "_" + str(idx), str(value))
            else:
                put(fields, key, str(values))
        # The only blank AH belongs to a 1050 service advance, with no social tax.
        for block in doc["forms"].get("02", []):
            for row in block["rows"]:
                if "AH" in row:
                    continue
                if row["I"] != "1050":
                    raise ValueError("unexpectedService")
                put(row, "AH", "0")
            block["fields"].setdefault("field_200_02_AH_SUM", "0")
        errors = []
        normalize(doc, errors, True)
        if errors:
            raise ValueError(errors)
        return export(doc)
    doc = read(raw)
    c = doc["fnoContent"]
    for line, values in supplement["lines"].items():
        _, _, key, *suffix = line.split(".")
        section = c["application_01"]["_" + key]
        if suffix:
            put(section, suffix[0], values)
        else:
            for k, value in zip((*MONTHS, "total"), values, strict=True):
                put(section, k, value)
    for person in c["application_05"]:
        for k, v in supplement["annual"][person["C"]].items():
            put(person, k, v)
    check(doc)
    return (encode(doc) + "\n").encode()


if __name__ == "__main__":
    root = Path("examples")
    company = root / "advance-org"
    dest = root / "strict-200/expanded"
    dest.mkdir(parents=True, exist_ok=True)
    inputs = {}
    settle(
        decode((company / "company.json").read_bytes()),
        [company / "period", (company / "pin.txt").read_text().strip()],
        filing_inputs=inputs,
    )
    for source in sorted((root / "mixed-200").glob("202?-Q*.*")):
        (dest / source.name).write_bytes(
            expand(source, rule("mixedSupplement", inputs[source.stem]))
        )

    nr = company / "2025-Q2-nr.xml"
    (dest.parent / nr.name).write_bytes(expand(nr, {"lines": {}}))
