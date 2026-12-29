"""Translate verified ordinary ISNA 2025 drafts and pinned payroll for Lean."""

from hashlib import sha256

from cash import require
from isna25 import TABLES
from isna_wire import MONTHS
from lean_bridge import rule
from mixed_scope import integer
from replay import decode
from settlement import settle


def observed(doc):
    c = doc["fnoContent"]
    lines = {}
    for code, key in [("00", "calculatedIndicators"), ("01", "application_01")]:
        for k, v in c[key].items():
            line = "200." + code + "." + k[1:]
            if isinstance(v, dict):
                if "manual" in v:
                    require(not v["manual"] and v["value"] is None, "manualReview")
                    continue
                slots = [v.get(m) for m in (*MONTHS, "total")]
                if any(x is not None for x in slots):
                    lines[line] = [integer(x) if x is not None else None for x in slots]
                for suffix in "ABCDE":
                    if v.get(suffix) is not None:
                        lines[line + "." + suffix] = integer(v[suffix])
            elif v is not None:
                lines[line] = integer(v)
    people = []
    for code, layout in TABLES.items():
        for row in c["application_" + code][1:]:
            cols = {
                k: integer(v)
                for k, v in row.items()
                if layout[k] in ("amount", "rate") and v is not None
            }
            people.append(
                dict(
                    form="200." + code,
                    person=row["C"],
                    columns=cols,
                    **{k: row[k] for k in ("DEFIV" if code == "02" else "D")},
                )
            )
    return dict(lines=lines, people=people)


def evidence(args, org, docs, inputs):
    raw = args.payroll.read_bytes()
    ledgers = {}
    result = settle(decode(raw), args.advance_period, filing_inputs=ledgers)
    require(org == result["organization"], "organizationMismatch")
    forms = {x["quarter"]: x for x in result["forms"]}
    quarters = [
        dict(
            request=inputs[q],
            ledger=ledgers[q],
            actual=observed(docs[q]),
            lines=forms[q]["lines"],
            persons=forms[q]["persons"],
        )
        for q in sorted(inputs)
    ]
    proof = rule("isnaEvidence25", dict(quarters=quarters))
    return dict(
        proof,
        payrollSHA256=sha256(raw).hexdigest(),
        advanceSHA256=result.get("advancePlan", {}).get("sha256"),
        payrollWarnings=result["warnings"],
    )
