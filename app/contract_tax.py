"""Reconcile contract social tax with existing payroll slots before rounding."""

from collections import defaultdict
from datetime import datetime
from lean_bridge import rule
from cash import day
from fno import month_end, route, window
from zup import identifier


class ScopeError(ValueError):
    pass


def ensure(ok, reason):
    if not ok:
        raise ScopeError(reason)


def link_contracts(data, plan, form, ledger, owners, contracts, warnings):
    if "contractScope" not in plan:
        return {}
    scopes = plan["contractScope"]
    ensure(
        isinstance(scopes, list) and len(scopes) == len(contracts), "contractCoverage"
    )
    year, q = form["quarter"].split("-Q")
    scope = window(
        dict(quarter=form["quarter"], confirmed=True, liquidation=form["through"]),
        form["through"],
    )
    months = scope["months"]
    slots = ("I", "II", "III")
    monthspec = {
        (e["person"], day(m["month"] * 100 + 1)): m
        for e in data["register"]["employees"]
        for m in e["ledger"]["months"]
    }
    raw = defaultdict(int)
    staff = {}
    accrued = defaultdict(int)
    start = scope["unitStart"]
    for row in ledger["accounts"]:
        person, period = row["person"], row["period"]
        if row.get("opening") or not start <= period <= day(form["through"]):
            continue
        if route(person, monthspec[person, period], int(year)) == (
            "200.05",
            person,
            "1",
        ):
            accrued[person] += row["sn"]
        if period not in months:
            continue
        for part in row.get("allocations", [row]):
            unit = (
                plan["routing"]["departments"][part["department"]]
                if "routing" in plan
                else owners[person]
            )
            raw[unit, period] += part["sn"]
            key = person, period, part["department"], part["contract"]
            staff.setdefault(key, []).append((unit, part))
    seen = set()
    used = set()
    changes = defaultdict(int)
    personal = defaultdict(int)
    audit = []
    for spec in scopes:
        key = spec["number"], spec["date"]
        ensure(key in contracts and key not in seen, "contractCoverage")
        seen.add(key)
        fields = contracts[key]
        signed = int(datetime.strptime(key[1], "%d.%m.%Y").strftime("%Y%m%d"))
        ensure(
            set(spec)
            == {
                "number",
                "date",
                "basis",
                "kind",
                "authority",
                "stableSN",
                "method",
                "workers",
            },
            "contractEligibility",
        )
        identifier(spec["basis"])
        identifier(spec["authority"])
        ensure(isinstance(spec["workers"], list) and spec["workers"], "contractWorkers")
        workers, owners_for_delta = [], []
        for entry in spec["workers"]:
            person, period = entry["person"], entry["period"]
            k = person, period, entry["department"], entry["contract"]
            ensure(
                k in staff and k not in used and len(staff[k]) == 1, "contractWorkerKey"
            )
            used.add(k)
            unit, part = staff[k][0]
            m = monthspec[person, period]
            i = months.index(period)
            ensure(
                set(entry)
                == {"person", "period", "department", "contract", "base", "sn"}
                and type(entry["base"]) is int
                and type(entry["sn"]) is int,
                "contractWorkerAmounts",
            )
            workers.append(
                dict(
                    person=person,
                    slot=i,
                    gross=part["gross"],
                    sn=part["sn"],
                    base=entry["base"],
                    tax=entry["sn"],
                    rate=fields[2][slots[i]].as_integer_ratio(),
                    regime=m["regime"],
                    services=bool(m.get("services")),
                    sector=bool(m.get("sector")),
                    citizenship=m.get("crossBorder", {}).get("citizenship", "KZ"),
                    through=min(month_end(period), form["through"]),
                )
            )
            owners_for_delta.append((unit, period, person))
        try:
            outcome = rule(
                "contractScope",
                dict(
                    year=int(year),
                    kind=spec["kind"],
                    signed=signed,
                    stableSN=spec["stableSN"],
                    method=spec["method"],
                    workers=workers,
                    base=[fields[1][k] for k in slots],
                    special=[fields[3][k] for k in slots],
                ),
            )
        except ValueError as exc:
            raise ScopeError(str(exc)) from exc
        for (unit, period, person), delta in zip(
            owners_for_delta, outcome.pop("deltas"), strict=True
        ):
            changes[unit, period] += delta
            personal[person] += delta
        audit.append(dict(index=len(audit) + 1, **outcome))
    form["contractAudit"] = audit
    column = "X" if year >= "2026" else "AA"
    for item in form["persons"]:
        if (
            item["form"] == "200.05"
            and item["category"] == "1"
            and item["person"] in personal
        ):
            name = item["person"]
            try:
                item["columns"][column] = rule(
                    "substituteSN",
                    dict(
                        line=[item["columns"][column]],
                        changes=[
                            dict(slot=0, base=accrued[name], delta=personal[name])
                        ],
                    ),
                )[0]
            except ValueError as exc:
                raise ScopeError(str(exc)) from exc
            if year >= "2025" and q != "1":
                warnings.append("contractPriorQuartersReview")
    result = defaultdict(list)
    for (unit, period), delta in changes.items():
        result[unit].append(
            dict(slot=months.index(period), base=raw[unit, period], delta=delta)
        )
    return result


def adjust_sn(lines, unit, changes):
    if unit in changes:
        lines["200.00.005"] = rule(
            "substituteSN",
            dict(
                line=lines["200.00.005"],
                changes=changes[unit],
            ),
        )
