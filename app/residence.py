"""Evidence for the payroll month, independent of the reporting and cash dates."""

from collections import defaultdict
from lean_bridge import rule
from cash import day, require


def profile(m):
    border = m.get("crossBorder", {})
    return dict(
        citizenship=border.get("citizenship", "KZ"), tax=border.get("tax", "resident")
    )


def annex(status, year):
    return rule("annexCode", dict(status=status, year=year))


def check_month(m, cutoff):
    if "serviceAct" in m or "contractFacts" in m or "facts" in m.get("services", {}):
        rule("serviceCutoff", dict(terms=m, cutoff=cutoff))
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
    return rule("presenceDays", dict(stays=stays, year=year, cutoff=cutoff))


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
    months[:] = rule("reclassify", dict(months=months, event=event))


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
    final = {f["quarter"][:4]: f["quarter"] for f in requests if "liquidation" in f}
    return set(
        rule(
            "affectedForms",
            dict(
                versions=[
                    dict(person=v.get("person"), routes=v.get("routes", []))
                    for v in versions
                ],
                events=events,
                cutoff=cutoff,
                final=final,
            ),
        )
    )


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
