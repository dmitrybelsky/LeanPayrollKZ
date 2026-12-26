"""Compare documents without using pagination or file order as identities."""

from collections import defaultdict
from decimal import Decimal

from cash import require
from sono_wire import KEYS, PAGES, SCHEMA, column


def canonical(code, key, value):
    if value == "":
        return value
    for page in PAGES[code]:
        spec = SCHEMA[page]["fields"].get(key) or SCHEMA[page]["row"].get(key)
        if spec:
            if spec[0] == "NUMERIC" and key.startswith("field_") and not spec[3]:
                # Monetary formatting can vary, identifiers and codes cannot.
                if (
                    code in ("02", "05", "06")
                    and not key.endswith("_SUM")
                    and key[13:] in ("A", "C", "D", "I", "J")
                    and not spec[2]
                ):
                    return value
                return format(Decimal(value).normalize(), "f")
            break
    return value


def entries(doc):
    return {
        (code, tuple(block["fields"].get(k, "") for k in KEYS.get(code, ()))): block
        for code, blocks in doc["forms"].items()
        for block in blocks
    }


def indexed(block, code):
    groups = defaultdict(list)
    for row in block["rows"]:
        cells = tuple(
            sorted((k, canonical(code, column(code, k), v)) for k, v in row.items() if k != "A")
        )
        groups[cells].append(int(row["A"]))
    return groups


def compare(source, control):
    require(
        (source["quarter"], source["revision"], source["forms"]["00"][0]["fields"]["iin"])
        == (control["quarter"], control["revision"], control["forms"]["00"][0]["fields"]["iin"]),
        "wrongZupScope",
    )
    differences = []
    left, right = entries(source), entries(control)
    for key in sorted(left.keys() | right.keys()):
        code, identity = key
        ref = dict(form=code, key=identity)
        if key not in left or key not in right:
            differences.append(
                dict(**ref, kind="missingZupBlock" if key in left else "extraZupBlock")
            )
            continue
        if (
            len(left[key]["rows"]) == len(right[key]["rows"])
            and left[key]["sheets"] != right[key]["sheets"]
        ):
            differences.append(
                dict(
                    **ref,
                    kind="pageShift",
                    calculated=left[key]["sheets"],
                    zup=right[key]["sheets"],
                )
            )
        a, b = left[key]["fields"], right[key]["fields"]
        for field in sorted(a.keys() | b.keys()):
            if (
                field not in a
                or field not in b
                or canonical(code, field, a[field]) != canonical(code, field, b[field])
            ):
                differences.append(
                    dict(
                        **ref, kind="field", field=field, calculated=a.get(field), zup=b.get(field)
                    )
                )
        ours, theirs = indexed(left[key], code), indexed(right[key], code)
        for record in sorted(ours.keys() | theirs.keys()):
            x, y = ours[record], theirs[record]
            for kind, indices in (("missingZupRow", x[len(y) :]), ("extraZupRow", y[len(x) :])):
                for row in indices:
                    differences.append(dict(**ref, kind=kind, row=row, values=dict(record)))
    return dict(status="different" if differences else "matched", differences=differences)
