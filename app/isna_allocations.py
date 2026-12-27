"""Compare controls using fixed assignments or documented department movements."""

from decimal import Decimal, ROUND_HALF_UP
from isna_layout import validate
from cash import require
from contract_tax import link_contracts, adjust_sn
from isna_wire import MONTHS
from settlement import settle
from unit_schedule import schedule
from sono_checks import valid_id

# Order 695, annex 8, para 25. Branch numbers differ from the head's lines.
BRANCH = {1: 1, 2: 2, 3: 3, 4: 5, 5: 8, 6: 10, 7: 11, 8: 13, 9: 15}


def partition(data, controls, quarter):
    org = data["register"]["organization"]
    require(
        set(controls) - {"contractScope", "singleRegister"}
        == {
            "quarter",
            "organization",
            "routing" if "routing" in controls else "units",
            "contracts",
        }
        and controls["organization"] == org
        and controls["quarter"] == quarter,
        "allocationScope",
    )
    if "routing" in controls:
        r = controls["routing"]
        require(
            set(r) - {"flags", "services"}
            == {"basis", "departments", "opening", "payments"}
            and isinstance(controls["contracts"], list)
            and isinstance(r["departments"], dict)
            and isinstance(r["payments"], dict)
            and isinstance(r["opening"], list),
            "routingShape",
        )
        bins = set(r["departments"].values())
        require(org in bins and all(valid_id(b) for b in bins), "allocationUnit")
        return {}, bins
    require(
        isinstance(controls["units"], list) and isinstance(controls["contracts"], list),
        "allocationShape",
    )
    people = {e["person"] for e in data["register"]["employees"]} | {
        e["person"] for e in data["opening"]
    }
    owners = {}
    bins = set()
    for unit in controls["units"]:
        key = unit["bin"]
        require(
            set(unit) == {"bin", "people"}
            and valid_id(key)
            and key not in bins
            and isinstance(unit["people"], list)
            and unit["people"],
            "allocationUnit",
        )
        bins.add(key)
        for name in unit["people"]:
            require(name in people and name not in owners, "allocationPartition")
            owners[name] = key
    require(owners.keys() == people and org in bins, "allocationPartition")
    return owners, bins


def unit_lines(data, owners, key, quarter):
    def select(rows):
        return [r for r in rows if r.get("person") in owners and owners[r["person"]] == key]

    employees = select(data["register"]["employees"])
    require(employees, "emptyAllocationUnit")
    # Remittances have no person and never enter the accrual/payment lines.
    part = {k: select(data[k]) for k in ("opening", "events", "corrections")}
    part.update(
        register=dict(data["register"], employees=employees),
        asOf=data["asOf"],
        forms=[r for r in data["forms"] if r["quarter"] == quarter],
    )
    return settle(part)["forms"][0]


def compare_sections(code, expected, observed, identity, compare, unsupported):
    rows = {}
    for index, row in enumerate(observed, 1):
        key = identity(row)
        require(key not in rows, "duplicateAllocationRow")
        rows[key] = index, row
    for pos, (key, lines) in enumerate(expected.items(), 1):
        index, row = rows.pop(key, (None, {}))
        ref = dict(row=index, controlRow=pos)
        for n, values in lines.items():
            cell = row.get(f"_{n:03}", {})
            for slot, value in values.items():
                compare(dict(ref, line=f"{code}.{n:03}", slot=slot), value, cell.get(slot))
        for field, cell in row.items():
            if (
                len(field) == 4
                and field.startswith("_")
                and isinstance(cell, dict)
                and int(field[1:]) not in lines
            ):
                for slot, value in cell.items():
                    if value is not None:
                        unsupported.append(
                            dict(ref, line=code + "." + field[1:], slot=slot, reason="notComputed")
                        )
    for index, _ in rows.values():
        unsupported.append(dict(line=code, row=index, reason="unmatchedZupSection"))


def allocate(data, plan, content, form, warnings, compare, unsupported, ledger):
    quarter = form["quarter"]
    owners, bins = partition(data, plan, quarter)
    org = plan["organization"]
    branches, units, flags = {}, {}, {}
    if "routing" in plan:
        units, flags, owners = schedule(
            plan["routing"], org, form, ledger, warnings, data["register"]
        )
    else:
        fixed = {}
        for row in ledger["accounts"]:
            if row.get("opening"):
                continue
            for part in row.get("allocations", [row]):
                department = part["department"]
                require(
                    fixed.setdefault(row["person"], department) == department,
                    "departmentRoutingRequired",
                )
    contracts = contract_lines(plan["contracts"])
    changes = link_contracts(data, plan, form, ledger, owners, contracts, warnings)
    if len(bins) == 1:
        adjust_sn(form["lines"], org, changes)
    if len(bins) > 1:
        for index, key in enumerate([org, *sorted(bins - {org})]):
            if units:
                lines = units[key]["lines"]
            else:
                split = unit_lines(data, owners, key, quarter)
                lines = split["lines"]
                form["roundingAudit"].extend(
                    dict(a, unit=index)
                    for a in split["roundingAudit"]
                    if a["line"].startswith("200.00.")
                )
            adjust_sn(lines,key,changes)
            if key == org:
                form["lines"] = {k: v for k, v in form["lines"].items() if k.startswith("200.01.")}
                form["lines"].update({k: v for k, v in lines.items() if k.startswith("200.00.")})
                continue
            result = {}
            mapping = BRANCH if quarter[:4] >= "2026" else {**BRANCH, 9: 14}
            for n, source in mapping.items():
                line = f"200.00.{source:03}"
                if line in lines:
                    result[n] = dict(zip((*MONTHS, "total"), lines[line], strict=True))
            if any(k in lines for k in ("200.00.006", "200.00.007", "200.00.014", "200.00.015")):
                warnings.append("branchRegimeReview")
            branches[key] = result
    compare_sections(
        "200.03",
        branches,
        content.get("application_03", []),
        lambda r: r["_7"],
        compare,
        unsupported,
    )
    if contracts:
        warnings.append("contractTaxScopeReview")
    compare_sections(
        "200.04",
        contracts,
        content.get("application_04", []),
        lambda r: (r["_4"]["A"], r["_4"]["B"]),
        compare,
        unsupported,
    )
    return owners, units, flags


def contract_lines(contracts):
    result = {}
    for item in contracts:
        spec = dict(number="text", date="date", base=["amount"], rate=["rate"])
        validate(item, spec)
        require(
            item["number"].strip() and item["date"] and len(item["base"]) == len(item["rate"]) == 3,
            "invalidContract",
        )
        key = item["number"], item["date"]
        require(key not in result, "duplicateContract")
        fields = {1: {}, 2: {}, 3: {}}
        for slot, base, rate in zip(MONTHS, item["base"], item["rate"], strict=True):
            require(base is not None and rate is not None, "missingContractMonth")
            fields[1][slot] = base
            fields[2][slot] = rate
            fields[3][slot] = int(
                (Decimal(base) * rate / 100).quantize(Decimal(1), rounding=ROUND_HALF_UP)
            )
        for n in (1, 3):
            fields[n]["total"] = sum(fields[n].values())
        result[key] = fields
    return result
