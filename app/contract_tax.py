"""Reconcile contract social tax with existing payroll slots before rounding."""

from collections import defaultdict
from datetime import datetime
from decimal import Decimal, ROUND_HALF_UP
from cash import day, require
from fno import kzt, month_end, route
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
    months = [f"{year}-{int(q) * 3 - i:02}" for i in (2, 1, 0)]
    slots = ("I", "II", "III")
    monthspec = {
        (e["person"], day(m["month"] * 100 + 1)): m
        for e in data["register"]["employees"]
        for m in e["ledger"]["months"]
    }
    raw = defaultdict(int)
    staff = {}
    accrued = defaultdict(int)
    start = year + "-01" if year >= "2025" else months[0]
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
            }
            and spec["stableSN"] is True
            and spec["method"] == "replace"
            and (
                spec["kind"] == "presidential"
                or (spec["kind"] == "psa" and signed < 20090101)
            ),
            "contractEligibility",
        )
        identifier(spec["basis"])
        identifier(spec["authority"])
        ensure(isinstance(spec["workers"], list) and spec["workers"], "contractWorkers")
        base, special, ordinary = [0] * 3, [0] * 3, [0] * 3
        people = [set() for _ in slots]
        for entry in spec["workers"]:
            person, period = entry["person"], entry["period"]
            k = person, period, entry["department"], entry["contract"]
            ensure(
                k in staff and k not in used and len(staff[k]) == 1, "contractWorkerKey"
            )
            used.add(k)
            unit, part = staff[k][0]
            m = monthspec[person, period]
            ensure(
                m["regime"] == "company"
                and not m.get("services")
                and not m.get("sector")
                and m.get("crossBorder", {}).get("citizenship", "KZ") == "KZ"
                and signed <= min(month_end(period), form["through"]),
                "contractWorkerEligibility",
            )
            i = months.index(period)
            amount, tax = entry["base"], entry["sn"]
            ensure(
                set(entry)
                == {"person", "period", "department", "contract", "base", "sn"}
                and type(amount) is int
                and 0 < amount <= kzt(part["gross"])
                and type(tax) is int
                and tax >= 0,
                "contractWorkerAmounts",
            )
            exact = Decimal(amount) * fields[2][slots[i]] / 100
            ensure(
                exact.quantize(Decimal(1), rounding=ROUND_HALF_UP) == tax,
                "contractRateMismatch",
            )
            base[i] += amount
            special[i] += tax
            ordinary[i] += part["sn"]
            people[i].add(person)
            delta = tax * 100 - part["sn"]
            changes[unit, period] += delta
            personal[person] += delta
        ensure(
            all(
                base[i] == fields[1][slot] and special[i] == fields[3][slot]
                for i, slot in enumerate(slots)
            ),
            "contractMonthlyMismatch",
        )
        audit.append(
            dict(
                index=len(audit) + 1,
                article=755 if year >= "2026" else 722,
                workers=list(map(len, people)),
                ordinarySN=list(map(kzt, ordinary)),
                contractSN=special,
                base=base,
            )
        )
    form["contractAudit"] = audit
    column = "X" if year >= "2026" else "AA"
    for item in form["persons"]:
        if (
            item["form"] == "200.05"
            and item["category"] == "1"
            and item["person"] in personal
        ):
            name = item["person"]
            ensure(
                item["columns"][column] == kzt(accrued[name]),
                "contractOriginalMismatch",
            )
            item["columns"][column] = kzt(accrued[name] + personal[name])
            if year >= "2025" and q != "1":
                warnings.append("contractPriorQuartersReview")
    return {
        (unit, months.index(period)): (
            kzt(raw[unit, period]),
            kzt(raw[unit, period] + delta),
        )
        for (unit, period), delta in changes.items()
    }


def adjust_sn(lines, unit, changes):
    for (owner, i), (before, after) in changes.items():
        if owner == unit:
            sn = lines["200.00.005"]
            require(sn[i] == before, "contractOriginalMismatch")
            sn[i] = after
            sn[3] = sum(sn[:3])
