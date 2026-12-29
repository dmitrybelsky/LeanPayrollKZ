"""Translate already validated filing fields for the independent Lean bridge."""

from decimal import Decimal
from lean_bridge import rule
from cash import require


def integer(value):
    number = Decimal(value)
    require(number == int(number), "fractionalDeclaration")
    return int(number)


def from_sono(doc, ledger, errors, template):
    forms = doc["forms"]
    amounts = {}
    for code in ("00", "01"):
        for block in forms.get(code, []):
            fields = block["fields"]
            for key in fields:
                if key.startswith("field_") and key.endswith("_4"):
                    line = key[6:-2].replace("_", ".")
                    if all(fields.get(key[:-1] + n) for n in "1234") and line in {
                        "200.00.001",
                        "200.00.002",
                        "200.00.005",
                        "200.00.008",
                        "200.00.010",
                        "200.00.011",
                        "200.01.001",
                        "200.01.007",
                        "200.01.016",
                    }:
                        amounts[line] = [integer(fields[key[:-1] + n]) for n in "1234"]
    people = [
        dict(
            status=row.get("E"),
            incomeCode=row.get("I"),
            branch=row.get("N") in ("1", "true"),
        )
        | {
            k: integer(row[k])
            for k in ("P", "AB", "AC", "AD", "AE", "AI", "AJ", "AL", "AG")
            if row.get(k)
        }
        for b in forms.get("02", [])
        for row in b["rows"]
    ]
    return rule(
        "mixedControl",
        dict(
            ledger=ledger,
            amounts=amounts,
            people=people,
            errors=errors,
            unresolved=bool(template["unresolved"]),
        ),
    )
