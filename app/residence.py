"""Evidence for the payroll month, independent of the reporting and cash dates."""

from collections import defaultdict
from copy import deepcopy
from datetime import date, timedelta
from cash import day, require


def profile(m):
    border = m.get("crossBorder", {})
    return dict(
        citizenship=border.get("citizenship", "KZ"), tax=border.get("tax", "resident")
    )


def annex(status, year):
    foreign = (
        status["citizenship"] != "KZ" if year < 2026 else status["tax"] == "nonresident"
    )
    return "200.02" if foreign else "200.05"


def check_month(m, cutoff):
    if act := m.get("serviceAct"):
        require(act["signedOn"] <= cutoff, "futureServiceAct")
    change = m.get("residenceChange")
    if change:
        require(change["confirmedOn"] <= cutoff, "futureResidenceEvidence")
    for key in ("crossBorder", "services"):
        if treaty := m.get(key, {}).get("treaty"):
            require(treaty["received"] <= cutoff, "futureTreatyEvidence")


def check_dates(reg, cutoff):
    for e in reg["employees"]:
        for m in e["ledger"]["months"]:
            check_month(m, cutoff)


def treaty_payments(reg, events, warnings):
    actual = defaultdict(list)
    for e in events:
        if e["kind"] == "payment":
            actual[e["person"], e["period"]].append(e)
    for emp in reg["employees"]:
        for m in emp["ledger"]["months"]:
            payments = actual[emp["person"], day(m["month"] * 100 + 1)]
            for key, kind in (("crossBorder", "wage"), ("services", "contract")):
                if treaty := m.get(key, {}).get("treaty"):
                    dates = [
                        e["date"]
                        for e in payments
                        if "services" not in m or e.get("incomeType") == kind
                    ]
                    if dates != [treaty["paidOn"]]:
                        warnings.append("treatyPaymentReview")


def change_treaty(months, event):
    x = event["treatyChange"]
    require(
        isinstance(x, dict)
        and set(x) == {"month", "incomeType", "previous", "treaty"}
        and x["incomeType"] in ("wage", "contract")
        and type(x["month"]) is int
        and x["month"] <= event["date"] // 100,
        "invalidTreatyChange",
    )
    m = next((m for m in months if m["month"] == x["month"]), None)
    require(m and profile(m)["tax"] == "nonresident", "invalidTreatyChange")
    service = x["incomeType"] == "contract"
    require(
        (service and (m["regime"] == "contract" or "services" in m))
        or (not service and m["regime"] == "company"),
        "invalidTreatyChange",
    )
    target = m["services"] if service and "services" in m else m["crossBorder"]
    require(target.get("treaty") == x["previous"], "staleTreaty")
    z = x["treaty"]
    if z is None:
        target.pop("treaty", None)
    else:
        require(
            isinstance(z, dict) and type(z.get("received")) is int,
            "invalidTreatyChange",
        )
        target["treaty"] = z
    check_month(m, event["date"])


def audit_routes(facts, opening, routes, events, start, end, year, in_detail, warnings):
    paid = defaultdict(list)
    for e in events:
        if e["kind"] in ("payment", "return") and start <= day(e["date"]) <= end:
            paid[e["person"], e["period"]].append(e["date"])
    facts = dict(facts)
    for entry in opening:
        if "originStatus" in entry:
            key = entry["person"], entry["period"]
            facts[key] = (entry, dict(crossBorder=entry["originStatus"]))
    people = {name: i for i, name in enumerate(sorted({p for p, _ in facts}), 1)}
    tracked = {
        person
        for (person, _), (_, m) in facts.items()
        if "crossBorder" in m or "residenceChange" in m
    }
    result = []
    for key, (account, m) in sorted(facts.items()):
        person, period = key
        if person not in tracked or period > end or (period < start and not paid[key]):
            continue
        change = m.get("residenceChange", {})
        target = routes[key]
        item = dict(
            employee=people[person],
            period=period,
            **profile(m),
            rule="citizenship" if year < 2026 else "tax",
            form=target[0],
            accrualIncluded=period >= start and in_detail(target, period),
            effective=change.get("effective"),
            confirmedOn=change.get("confirmedOn"),
            recognized=[date for date in paid[key] if in_detail(target, day(date))],
        )
        for label, source, decision in (
            ("treaty", "crossBorder", account),
            ("serviceTreaty", "services", account.get("services", {})),
        ):
            if t := decision.get("treaty"):
                proof = m[source]["treaty"]
                item[label] = {
                    k: t[k]
                    for k in ("country", "article", "exempt", "days", "deadline")
                }
                item[label].update(
                    {k: proof[k] for k in ("workDay", "received", "paidOn")}
                )
        if account.get("originStatus") or (int(period[:4]) != year and paid[key]):
            item["originForm"] = annex(item, int(period[:4]))
            if item["originForm"] != target[0]:
                warnings.add("crossYearRoutingReview")
        result.append(item)
    return result


def residence_days(stays, year, cutoff):
    """Domestic test. Count both endpoints, using windows ending in the tax year."""

    def parse(v):
        require(type(v) is int and 20220101 <= v <= cutoff, "invalidPresenceDate")
        return date(v // 10000, v // 100 % 100, v % 100)

    require(isinstance(stays, list), "invalidPresence")
    spans = []
    for pair in stays:
        require(isinstance(pair, list) and len(pair) == 2, "invalidPresence")
        lo, hi = map(parse, pair)
        require(lo <= hi and (not spans or spans[-1][1] < lo), "invalidPresence")
        spans.append((lo, hi))
    # Inside a stay a day gained can at most replace one lost day.
    # Outside a stay the count can only fall.
    first = date(year, 1, 1)
    last = min(date(year, 12, 31), parse(cutoff))
    require(first <= last, "futureCorrection")
    best = 0
    for end in [first] + [min(hi, last) for _, hi in spans if hi >= first]:
        try:
            prior = end.replace(year=end.year - 1)
        except ValueError:  # 29 February
            prior = date(end.year - 1, 2, 28)
        begin = prior + timedelta(days=1)
        best = max(
            best,
            sum(max(0, (min(hi, end) - max(lo, begin)).days + 1) for lo, hi in spans),
        )
    return best


def revise_presence(months, event):
    proof = event["presence"]
    require(
        isinstance(proof, dict) and set(proof) == {"country", "previous", "stays"},
        "invalidPresence",
    )
    targets = [
        (m, z)
        for m in months
        for key in ("crossBorder", "services")
        if (z := m.get(key, {}).get("treaty")) and z["country"] == proof["country"]
    ]
    require(
        targets and all(z["stays"] == proof["previous"] for _, z in targets),
        "stalePresence",
    )
    years = sorted({m["month"] // 100 for m, _ in targets})
    info = []
    for year in years:
        before, after = (
            residence_days(proof[k], year, event["date"]) for k in ("previous", "stays")
        )
        info.append(
            dict(
                year=year, fromDays=before, toDays=after, thresholdReached=after >= 183
            )
        )
    for m, z in targets:
        require(m["month"] <= event["date"] // 100, "futureCorrection")
        check_month(m, event["date"])
        z["stays"] = proof["stays"]
    return dict(country=proof["country"], years=info)


def reclassify(months, event):
    """Correct only documented cross-border facts, never the posted gross."""
    change = event["residence"]
    require(
        set(change) == {"fromMonth", "throughMonth", "previous", "crossBorder"},
        "invalidResidenceCorrection",
    )
    first, last = change["fromMonth"], change["throughMonth"]
    require(
        type(first) is int
        and type(last) is int
        and first // 100 == last // 100
        and first <= last <= event["date"] // 100,
        "invalidResidencePeriod",
    )
    selected = [m for m in months if first <= m["month"] <= last]
    require(len(selected) == last - first + 1, "missingResidenceMonth")
    border = change["crossBorder"]
    require(
        isinstance(border, dict) and change["previous"] in ("resident", "nonresident"),
        "invalidResidenceCorrection",
    )
    if "treaty" in border:
        require(
            first == last and border["treaty"]["received"] <= event["date"],
            "futureTreatyEvidence",
        )
    for m in selected:
        require(
            profile(m)["tax"] == change["previous"]
            and m["regime"] in ("company", "contract"),
            "staleResidence",
        )
        if border.get("tax") == "resident":
            m.get("services", {}).pop("treaty", None)
        m["crossBorder"] = deepcopy(border)
    # Both edges may gain or lose a transition, including a return to the old status.
    for a, b in zip(months, months[1:]):
        if not (first <= b["month"] <= last or a["month"] == last):
            continue
        before, after = profile(a)["tax"], profile(b)["tax"]
        if before != after and (b["month"] % 100 != 1 or "residenceChange" in b):
            b["residenceChange"] = dict(
                previous=before,
                effective=b["month"] * 100 + 1,
                confirmedOn=event["date"],
                document=event["id"],
            )
        else:
            b.pop("residenceChange", None)


def changes(old, new):
    result = []
    for a, b in zip(old, new, strict=True):
        if a.get("crossBorder") == b.get("crossBorder") and a.get("services", {}).get(
            "treaty"
        ) == b.get("services", {}).get("treaty"):
            continue
        y = a["month"] // 100
        result.append(
            dict(
                period=day(a["month"] * 100 + 1),
                before=annex(profile(a), y),
                after=annex(profile(b), y),
            )
        )
    return result


def affected_returns(versions, events, cutoff, requests):
    """Include the payment quarter and annual detail when a prior route moves."""
    affected = set()
    final = {f["quarter"][:4]: f["quarter"] for f in requests if "liquidation" in f}
    for v in versions:
        for change in v.get("routes", []):
            period = change["period"]
            year = period[:4]
            if "200.05" in (change["before"], change["after"]) and year >= "2025":
                if year in final or cutoff >= int(year) * 10000 + 1231:
                    affected.add(final.get(year, year + "-Q4"))
            if change["before"] == change["after"]:
                continue
            for e in events:
                if (
                    e.get("person") == v["person"]
                    and e.get("period") == period
                    and e["kind"] in ("payment", "return")
                ):
                    date = e["date"]
                    affected.add(f"{date // 10000}-Q{(date // 100 % 100 - 1) // 3 + 1}")
    return affected


def route_deltas(new, prior, versions):
    """A whole moved row has a known zero opposite side in a two-ledger replay."""
    moved = {
        v["person"]
        for v in versions
        for c in v.get("routes", [])
        if c["before"] != c["after"]
    }
    for left, right in ((new, prior), (prior, new)):
        existing = {k[:4] for k in right}
        for key in left.keys() - right.keys():
            if (
                key[1] in ("200.02", "200.05")
                and key[2] in moved
                and key[:4] not in existing
            ):
                right[key] = 0
    return new, prior
