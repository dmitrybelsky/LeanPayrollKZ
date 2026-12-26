"""File controls for the KGD client wire and the earlier SONO reports."""

from copy import deepcopy

from cash import require
from isna_wire import check, prepare

# Row A and index are positions, not keys. Keep income type and status distinct.
KEYS = {
    "application_02": lambda r: (
        r.get("C") or (r.get("E"), r.get("F")),
        r.get("H"),
        r.get("I"),
        r.get("J"),
        r.get("K"),
        r.get("G", {}).get("G2"),
    ),
    "application_03": lambda r: r["_7"],
    "application_04": lambda r: (r["_4"]["A"], r["_4"]["B"]),
    "application_05": lambda r: (r["C"], r["D"]),
    "application_06": lambda r: r["commonInfo"]["_3"],
    "table": lambda r: (r["C"], r.get("D")),
    "IJ": lambda r: r["I"],
    "MN": lambda r: r["M"],
}


def flatten(doc):
    out = {}

    def walk(x, path, key):
        if isinstance(x, dict):
            if key in ("table", "application_05", "application_02", "IJ", "MN", "OP"):
                require("index" in x and (key in ("IJ", "MN", "OP") or "A" in x), "missingRowIndex")
            for k, v in x.items():
                if k in ("index", "A") and key in (
                    "table",
                    "application_05",
                    "application_02",
                    "IJ",
                    "MN",
                    "OP",
                ):
                    require(v is not None, "missingRowIndex")
                    continue
                if (k == "I" and x.get("IJ")) or (k == "M" and x.get("MN")):
                    v = sorted(v.split(", "))
                walk(v, path + "." + k, k)
        elif isinstance(x, list):
            out[path + ".length"] = len(x)
            if key in KEYS:
                seen = set()
                for v in x:
                    identity = KEYS[key](v)
                    require(identity not in seen, "duplicateRow " + path)
                    seen.add(identity)
                    walk(v, f"{path}[{identity!r}]", key)
            else:
                values = sorted(x) if key != "OP" else x
                for i, v in enumerate(values):
                    walk(v, f"{path}[{i}]", key)
        else:
            out[path] = x

    walk(doc, "root", "")
    return out


def compare(source, control, transitional):
    for k in (
        "taxpayerCode",
        "fnoYear",
        "periodType",
        "periodValue",
        "revisionUid",
        "currencyCode",
    ):
        require(source[k] == control.get(k), "wrongZupScope " + k)
    require(
        sorted(control["declarationTypes"]) == sorted(source["declarationTypes"]),
        "wrongZupScope kind",
    )
    # Validate a copy. In particular never use inferred totals on the reference side.
    clone = deepcopy(control)
    prepare(clone, transitional)
    check(clone)
    left, right = flatten(source), flatten(control)
    diff = []
    for path in sorted(left.keys() | right.keys()):
        if path not in left or path not in right or left[path] != right[path]:
            diff.append(
                dict(
                    path=path,
                    expected=left.get(path),
                    actual=right.get(path),
                    missing="zup" if path not in right else "source" if path not in left else None,
                )
            )
    return dict(
        matched=not diff,
        scope="nativeFile",
        differences=diff,
        compared=len(left.keys() & right.keys()),
    )
