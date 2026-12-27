"""Replay monetary deltas on a copy of the raw declaration. Never infer a missing zero."""

from copy import deepcopy
from decimal import Decimal, ROUND_HALF_UP

from isna_wire import EXTRA, MONTHS, check, check_zup_rows, prepare


class AmendmentError(ValueError):
    pass


def ensure(test, reason):
    if not test:
        raise AmendmentError(reason)


def isna_changes(base, documents):
    for doc in documents:
        ensure(
            all(
                doc.get(k) == base[k]
                for k in (
                    "taxpayerCode",
                    "revisionUid",
                    "periodType",
                    "fnoYear",
                    "periodValue",
                    "currencyCode",
                )
            )
            and doc["fnoContent"].get("type") == "fno200",
            "wrongAmendmentScope",
        )
        ensure(
            set(doc["declarationTypes"]) <= EXTRA and doc["declarationTypes"],
            "wrongAmendmentKind",
        )
        prepare(doc, True)
        c = doc["fnoContent"]
        check_zup_rows(c)
        check(deepcopy(doc))
        yield c


def pairs(original, delta, identity):
    rows = {identity(row): row for row in original}
    ensure(len(rows) == len(original), "duplicateOriginalRow")
    seen = set()
    for row in delta:
        key = identity(row)
        ensure(key in rows and key not in seen, "missingOriginalRow")
        seen.add(key)
        yield rows[key], row


def personal(original, delta, add):
    for row, change in pairs(original, delta, lambda x: (x["C"], x.get("D"))):
        for column, value in change.items():
            if column in ("index", "A", "B", "C", "D") or value is None or value == "":
                continue
            if type(value) in (int, Decimal):
                add(row, column, value)
            else:
                ensure(
                    row.get(column) == value and not isinstance(value, (dict, list)),
                    "classificationChange",
                )


def merge(base, changes):
    effective = deepcopy(base)
    audit = []
    for version, change in enumerate(changes, 1):
        count = 0

        def add(row, k, value):
            nonlocal count
            ensure(
                type(row.get(k)) in (int, Decimal) and type(value) in (int, Decimal),
                "missingOriginalCell",
            )
            row[k] += value
            ensure(row[k] >= 0, "negativeEffectiveAmount")
            count += 1

        def lines(target, patch):
            for field, section in patch.items():
                if len(field) != 4 or not field[1:].isdigit():
                    continue
                if isinstance(section, dict):
                    values = {k: v for k, v in section.items() if v is not None}
                    if not values:
                        continue
                    ensure(
                        values.keys() <= {*MONTHS, "total"}
                        and "total" in values
                        and len(values) > 1
                        and sum(values.get(k, 0) for k in MONTHS) == values["total"],
                        "amendmentTotal",
                    )
                    for slot, value in values.items():
                        add(target.get(field, {}), slot, value)
                elif section is not None:
                    add(target, field, section)

        for key in ("calculatedIndicators", "application_01"):
            lines(effective.get(key, {}), change.get(key, {}))
        for key in ("application_02", "application_05"):
            personal(effective.get(key, []), change.get(key, []), add)
        for group, delta in pairs(
            effective.get("application_06", []),
            change.get("application_06", []),
            lambda x: x["commonInfo"]["_3"],
        ):
            personal(group["table"], delta["table"], add)
        for row, patch in pairs(
            effective.get("application_03", []),
            change.get("application_03", []),
            lambda x: x["_7"],
        ):
            lines(row, patch)
        for row, patch in pairs(
            effective.get("application_04", []),
            change.get("application_04", []),
            lambda x: (x["_4"]["A"], x["_4"]["B"]),
        ):
            for k, rate in patch.get("_002", {}).items():
                ensure(rate is None or row["_002"].get(k) == rate, "contractRateChange")
            lines(row, {k: v for k, v in patch.items() if k != "_002"})
            for k in MONTHS:
                if patch.get("_001", {}).get(k) is not None:
                    amount = Decimal(row["_001"][k]) * row["_002"][k] / 100
                    ensure(
                        row["_003"][k]
                        == amount.quantize(Decimal(1), rounding=ROUND_HALF_UP),
                        "contractRoundingReview",
                    )
        ensure(count, "emptyAmendment")
        audit.append(dict(revision=version, cells=count))
    return effective, audit
