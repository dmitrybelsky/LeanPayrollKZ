"""Project the settled ledger into head and branch controls, without recomputing tax."""

from collections import defaultdict
from decimal import Decimal
from cash import day, require
from fno import kzt, displayed
from zup import identifier
from recognition import ceilings

ACCRUAL = {3: "oppv", 5: "sn", 8: "so", 10: "oosms", 11: "vosms", 13: "opvr"}


def parts(row, key, services, regime):
    if not row.get("services"):
        for part in row.get("allocations", [row]):
            yield part, "2" if regime == "contract" else "1"
        return
    require(key in services, "serviceBranchRequired")
    amounts = ceilings(row, regime)
    fee = row["services"]
    for name, category in (("wage", "1"), ("contract", "2")):
        v = amounts[name]
        base = dict(row) if name == "wage" else dict.fromkeys(ACCRUAL.values(), 0)
        if name == "contract":
            base.update(department=services.pop(key), so=fee["so"], vosms=fee["vosms"])
        else:
            base["vosms"] -= fee["vosms"]
        base.update(gross=v["paidIncome"], net=v["amount"], opv=v["opv"], ipn=v["ipn"])
        yield base, category


def opening_debt(entry, row, departments):
    totals = dict(amount=row["net"], ipn=row["ipn"], opv=row["opv"])
    if "components" not in entry:
        require(entry["department"] in departments, "invalidOpeningBranch")
        return {departments[entry["department"]]: totals}
    items = entry["components"]
    require(
        isinstance(items, list)
        and items
        and row.get("incomeType") in ("wage", "contract"),
        "invalidOpeningBranch",
    )
    balances = {}
    for part in items:
        b = departments.get(part["department"])
        require(
            b
            and b not in balances
            and set(part) == {"department", *totals}
            and all(type(part[k]) is int and part[k] >= 0 for k in totals),
            "invalidOpeningBranch",
        )
        balances[b] = {k: part[k] for k in totals}
    require(
        all(sum(x[k] for x in balances.values()) == v for k, v in totals.items()),
        "openingBranchMismatch",
    )
    return balances


def schedule(routing, org, form, ledger, warnings, register):
    identifier(routing["basis"])
    departments = routing["departments"]
    bins = [org, *sorted(set(departments.values()) - {org})]
    year, q = form["quarter"].split("-Q")
    months = [f"{year}-{int(q) * 3 - i:02}" for i in (2, 1, 0)]
    start = year + "-01" if int(year) >= 2025 else months[0]
    ep_start = start if int(year) >= 2026 else months[0]
    through = day(form["through"])
    codes = {int(k[-3:]) for k in form["lines"] if k.startswith("200.00.")}
    ep = 15 if int(year) >= 2026 else 14
    single = {}
    ep_keys = set()
    require(codes <= {1, 2, ep, *ACCRUAL}, "routingRegimeReview")
    raw = {b: defaultdict(lambda: [0, 0, 0]) for b in bins}
    flags = defaultdict(set)
    debt = defaultdict(lambda: defaultdict(lambda: defaultdict(int)))
    regimes = {
        (e["person"], day(m["month"] * 100 + 1)): m["regime"]
        for e in register["employees"]
        for m in e["ledger"]["months"]
    }
    origins = {}
    services = {}
    service_bins = {}
    entries = routing.get("services", [])
    require(isinstance(entries, list), "invalidServiceBranch")
    for entry in entries:
        key = entry["person"], entry["period"]
        require(
            set(entry) == {"person", "period", "department"}
            and key not in services
            and entry["department"] in departments,
            "invalidServiceBranch",
        )
        services[key] = entry["department"]
    opening = {}
    for entry in routing["opening"]:
        key = entry["person"], entry["period"]
        require(
            set(entry)
            in ({"person", "period", "department"}, {"person", "period", "components"})
            and key not in opening,
            "invalidOpeningBranch",
        )
        opening[key] = entry
    for row in ledger["accounts"]:
        period = row["period"]
        key = row["person"], period
        origins[key] = row.get("incomeType", regimes.get(key))
        if "single" in row or row.get("incomeType") == "single":
            ep_keys.add(key)
        if row.get("opening"):
            require(key in opening, "openingBranchRequired")
            debt[key] = opening_debt(opening.pop(key), row, departments)
            continue
        for part, category in parts(row, key, services, regimes[key]):
            require(part["department"] in departments, "unknownDepartment")
            b = departments[part["department"]]
            if row.get("services"):
                service_bins[key, "contract" if category == "2" else "wage"] = b
            for k in ("net", "ipn", "opv", "gross"):
                debt[key][b][{"net": "amount", "gross": "paidIncome"}.get(k, k)] += (
                    part[k]
                )
            if key in ep_keys:
                if ep_start <= period <= through:
                    require(single.setdefault(key, b) == b, "singleTransferReview")
                if period in months and period <= through:
                    raw[b][3][months.index(period)] += part["oppv"]
                    require(ep in codes, "singleEditionReview")
                    raw[b][ep][months.index(period)] += part["single"]["due"]
                continue
            if start <= period <= through and part["gross"]:
                flags[row["person"], category].add(b != org)
            if period not in months or period > through:
                continue
            slot = months.index(period)
            raw[b][0][slot] += part["gross"]
            for n, field in ACCRUAL.items():
                if n in codes:
                    raw[b][n][slot] += part[field]
    require(not services, "unusedServiceBranch")
    require(not opening, "unusedOpeningBranch")

    def apply_movements():
        """The original obligation determines the unit even after a transfer."""
        posted = {}
        mapping = routing["payments"].copy()
        for event, recognition in zip(
            ledger["journal"], ledger["recognition"], strict=True
        ):
            if event["kind"] not in ("payment", "return"):
                continue
            sign = 1 if event["kind"] == "payment" else -1
            key = event["person"], event["period"]
            candidates = debt[key]
            if sign < 0:
                b, original = posted[event["reference"]]
            elif (key, event.get("incomeType")) in service_bins:
                b = service_bins[key, event["incomeType"]]
            elif event["id"] in mapping:
                b = departments.get(mapping.pop(event["id"]))
                require(b in candidates, "wrongPaymentBranch")
            else:
                require(len(candidates) == 1, "paymentBranchRequired")
                b = next(iter(candidates))
            if sign > 0:
                posted[event["id"]] = b, event["date"]
            remaining = candidates[b]
            require("ipn" in event, "missingBranchAmounts")
            for field in remaining:
                remaining[field] -= sign * event[field]
                require(remaining[field] >= 0, "paymentExceedsBranch")
            tax = recognition["taxPeriod"]
            if recognition["executed"] in months and event["date"] <= form["through"]:
                raw[b]["movement"][months.index(recognition["executed"])] += (
                    sign * event["amount"]
                )
            recognized = (
                original if event.get("treatment") == "original" else event["date"]
            )
            if (
                key not in ep_keys
                and tax
                and start <= tax <= through
                and recognized <= form["through"]
            ):
                category = (
                    "2" if event.get("incomeType", origins[key]) == "contract" else "1"
                )
                flags[event["person"], category].add(b != org)
            if key not in ep_keys and tax in months and recognized <= form["through"]:
                slot = months.index(tax)
                raw[b][1][slot] += sign * event["ipn"]
                raw[b][2][slot] += sign * event["opv"]
        require(not mapping, "unusedPaymentBranch")

    apply_movements()
    result = monthly_controls(bins, codes, raw, ep, form, warnings)
    return result, resolve_flags(routing, form, flags, warnings), single


def monthly_controls(bins, codes, raw, ep, form, warnings):
    rows = []
    for index, b in enumerate(bins):
        lines = {}
        for n in sorted(codes):
            if n == ep and ep not in raw[b]:
                continue
            amounts = (
                [Decimal(x) / 100 for x in raw[b][n]]
                if n == ep
                else [
                    displayed(
                        form["roundingAudit"], f"200.00.{n:03}", slot, v, unit=index
                    )
                    for slot, v in zip(("I", "II", "III"), raw[b][n], strict=True)
                ]
            )
            lines[f"200.00.{n:03}"] = amounts + [sum(amounts)]
        rows.append(
            dict(
                unit=index,
                netMovement=list(map(kzt, raw[b]["movement"])),
                gross=list(map(kzt, raw[b][0])),
                lines=lines,
            )
        )
    for key, amounts in form["lines"].items():
        if not key.startswith("200.00."):
            continue
        for slot in range(3):
            n = int(key[-3:])
            total = sum(raw[b][n][slot] for b in bins)
            if n == ep:
                require(Decimal(total) / 100 == amounts[slot], "routingMismatch")
                continue
            require(kzt(total) == amounts[slot], "routingMismatch")
            rounded = sum(r["lines"][key][slot] for r in rows)
            if rounded != amounts[slot]:
                form.setdefault("branchRounding", []).append(
                    dict(
                        line=key,
                        slot=("I", "II", "III")[slot],
                        consolidated=amounts[slot],
                        byUnit=rounded,
                    )
                )
                warnings.append("branchRoundingReview")
    return dict(zip(bins, rows, strict=True))


def resolve_flags(routing, form, flags, warnings):
    resolved = {}
    for item in form["persons"]:
        if item["form"] == "200.05":
            resolved[item["person"], item["category"]] = flags[
                item["person"], item["category"]
            ]
    decisions = routing.get("flags", [])
    require(isinstance(decisions, list), "invalidBranchFlag")
    for item in decisions:
        pair = item["person"], item["category"]
        require(
            set(item) == {"person", "category", "basis", "value"}
            and type(item["value"]) is bool,
            "invalidBranchFlag",
        )
        identifier(item["basis"])
        require(pair in resolved and len(resolved[pair]) != 1, "unusedBranchFlag")
        resolved[pair] = {item["value"]}
        warnings.append("confirmedBranchFlagReview")
    return resolved
