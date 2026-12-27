"""Distinguish the internal service category, the order and the ISNA dictionary."""

from cash import day, require
from zup import identifier

DICTIONARY = "38c5460b5cac207811850a38430a9a4b5758a51f9e6b787a27446bbfcdc6f789"


def history(form, warnings):
    rows = []
    for item in form["servicePayments"]:
        date = item["date"]
        period = item["accrual"]
        if period[:4] < str(date // 10000):
            warnings.append("gphCarryReview")
        if 20260101 <= date < 20260107:
            warnings.append("gphJanuaryGap")
        meaning = (
            "legacy"
            if date < 20260101
            else "gap"
            if date == 20260101
            else "immigrant"
            if date < 20260107
            else "services"
            if date < 20270101
            else "unconfirmed"
        )
        rows.append(
            dict(
                item,
                accrualCode="2" if period < "2026-01" else None,
                dictionaryAtPayment=meaning,
            )
        )
    return rows


def resolve(doc, form, choice, warnings):
    payments = history(form, warnings)
    if not isinstance(choice, dict):
        return choice, dict(
            code=choice, payments=payments, source="manual"
        ) if choice else None
    require(
        set(choice)
        == {
            "organization",
            "quarter",
            "revisionUid",
            "source",
            "code",
            "dictionaryDate",
            "basis",
        }
        and choice["quarter"] == form["quarter"]
        and choice["organization"] == doc["taxpayerCode"]
        and choice["revisionUid"] == doc["revisionUid"],
        "gphDecisionScope",
    )
    identifier(choice["basis"])
    date = choice["dictionaryDate"]
    day(date)
    require(date // 10000 == doc["fnoYear"], "gphDictionaryYear")
    require(date <= form["through"] and doc["fnoYear"] == 2026, "gphDecisionScope")
    code = choice["code"]
    expected = "12" if date >= 20260107 else None
    require(
        (choice["source"] == "dictionary" and expected and code == expected)
        or (choice["source"] == "rules" and code == "2"),
        "gphDecisionConflict",
    )
    return code, dict(
        code=code,
        payments=payments,
        dictionaryDate=date,
        dictionaryCode=expected,
        rulesCode="2",
        dictionarySHA256=DICTIONARY,
        source=choice["source"],
        revisionUid=doc["revisionUid"],
    )
