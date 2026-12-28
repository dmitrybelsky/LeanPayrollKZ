"""Compare the monthly distribution statement in integer tiyn. No imputed refunds."""

from collections import defaultdict
from decimal import Decimal
from fno import detail_accrual, kzt
from cash import day
from zup import identifier
from lean_bridge import rule

COMPONENTS = ("ipn", "opv", "vosms", "so", "oosms", "opvr")


class RegisterError(ValueError):
    pass


def check(ok, message):
    if not ok:
        raise RegisterError(message)


def reconcile_single(source, plan, form, ledger, owners, register, warnings):
    statuses = {
        (e["person"], day(m["month"] * 100 + 1)): m["status"]
        for e in register["employees"]
        for m in e["ledger"]["months"]
    }
    org = plan["organization"]
    check(
        set(source) == {"organization", "quarter", "basis", "rows"}
        and source["organization"] == org
        and source["quarter"] == form["quarter"],
        "singleScope",
    )
    identifier(source["basis"])
    year, q = form["quarter"].split("-Q")
    start = (
        year + "-01"
        if year >= "2026"
        and (q == "4" or any(p["form"] == "200.06" for p in form["persons"]))
        else f"{year}-{3 * int(q) - 2:02}"
    )
    expected = {
        (r["person"], r["period"]): r
        for r in ledger["accounts"]
        if "single" in r and start <= r["period"] <= day(form["through"])
    }
    check(expected and isinstance(source["rows"], list), "singleCoverage")
    bins = [
        org,
        *sorted(
            (
                set(plan["routing"]["departments"].values())
                if "routing" in plan
                else set(owners.values())
            )
            - {org}
        ),
    ]
    categories = defaultdict(set)
    seen = set()
    audit = []
    errors = []
    for i, item in enumerate(source["rows"], 1):
        check(
            set(item)
            == {
                "receipt",
                "person",
                "period",
                "unit",
                "independent",
                "categories",
                "gross",
                "transferred",
                "returned",
                *COMPONENTS,
            },
            "singleFields",
        )
        key = item["person"], item["period"]
        receipt = identifier(item["receipt"])
        check(key in expected and (receipt, key[0]) not in seen, "singleRow")
        seen.add((receipt, key[0]))
        r = expected.pop(key)
        unit = owners[key] if "routing" in plan else owners[key[0]]
        check(item["unit"] == unit, "singleUnit")
        check(item["independent"] is (unit == org), "singleSeparatePayer")
        try:
            outcome = rule(
                "singleControl",
                dict(
                    row=i,
                    ledger=r,
                    item=item,
                    year=int(year),
                    branch=unit != org,
                    status=statuses[key],
                ),
            )
        except ValueError as exc:
            raise RegisterError(str(exc)) from exc
        if outcome["review"]:
            warnings.append("singleCategoryReview")
        categories[key[0], unit].update(item["categories"])
        errors.extend(outcome["differences"])
        audit.append(
            dict(
                period=key[1],
                unit=bins.index(unit),
                line=outcome["line"],
                **r["single"],
                transferred=item["transferred"],
                returned=item["returned"],
                pending=outcome["pending"],
            )
        )
    check(not expected, "singleCoverage")
    return categories, dict(
        status="different" if errors else "matched",
        componentsCompared=len(audit) * 6,
        months=audit,
        differences=errors,
    )


def category_value(values):
    return ",".join(map(str, sorted(values)))


def source_category(value):
    if value in (None, ""):
        return ""
    codes = [v.strip() for v in value.split(",")]
    check(
        all(v in {str(n) for n in range(1, 12)} for v in codes)
        and len(set(codes)) == len(codes),
        "invalidSingleCategory",
    )
    return category_value(map(int, codes))


def split_units(form, ledger, owners):
    """Group already calculated single-payment shares by person and month owner."""
    if not any(p["form"] == "200.06" for p in form["persons"]):
        return
    year = int(form["quarter"][:4])
    totals = defaultdict(lambda: defaultdict(int))
    for r in ledger["accounts"]:
        key = r["person"], r["period"]
        if key in owners and "single" in r:
            detail_accrual(totals, ("200.06", r["person"], owners[key]), r, year)
    others = [p for p in form["persons"] if p["form"] != "200.06"]
    for (code, person, unit), values in sorted(totals.items()):
        columns = {
            k: kzt(v) if k == "E" else Decimal(v) / 100 for k, v in values.items()
        }
        others.append(
            dict(form=code, person=person, category="EP", unit=unit, columns=columns)
        )
    form["persons"] = others
