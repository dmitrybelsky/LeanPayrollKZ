"""Distinguish the internal service category, the order and the ISNA dictionary."""

from lean_bridge import rule
from zup import identifier

DICTIONARY = "38c5460b5cac207811850a38430a9a4b5758a51f9e6b787a27446bbfcdc6f789"


def history(form, warnings):
    result = rule("gphStatus", dict(payments=form["servicePayments"]))
    warnings.extend(result["warnings"])
    return result["payments"]


def resolve(doc, form, choice, warnings):
    if not isinstance(choice, dict):
        payments = history(form, warnings)
        return choice, dict(
            code=choice, payments=payments, source="manual"
        ) if choice else None
    result = rule(
        "gphStatus",
        dict(
            payments=form["servicePayments"],
            choice=choice,
            year=doc["fnoYear"],
            organization=doc["taxpayerCode"],
            quarter=form["quarter"],
            revisionUid=doc["revisionUid"],
            through=form["through"],
        ),
    )
    identifier(choice["basis"])
    warnings.extend(result.pop("warnings"))
    return result["code"], dict(result, dictionarySHA256=DICTIONARY)
