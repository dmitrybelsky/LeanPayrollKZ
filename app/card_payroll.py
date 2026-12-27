"""Link contract earnings with one monthly Lean tax ledger per person and agent."""

from collections import defaultdict
from hr_common import require, num, index, day
from zup import identifier


def applications(t, org, ym, flag):
    if t.get("country", "KZ") != t.get("workCountry", "KZ") and not t.get(
        "residenceDocument"
    ):
        flag("C004", "residenceEvidence")
    for a in t.get("reliefs", []):
        if (
            not a.get("basis")
            or not a.get("document")
            or a.get("payment")
            not in ("opv", "ipn", "vosms", "sn", "so", "opvr", "oppv", "oosms")
            or a["end"] // 100 < ym
            or a["start"] // 100 > ym
        ):
            flag("C019", "reliefEvidence")
    if "annualLimit" in t and num(t["claimed"]) + num(t["used"]) > num(
        t["annualLimit"]
    ):
        flag("C020", "annualClaim")
    active = []
    for a in index(t.get("applications", [])).values():
        if a["kind"] != "basic":
            flag("C019", "unknownApplication")
            continue
        day(a["start"])
        if "revoked" in a:
            require(
                day(a["revoked"]) >= day(a["start"]) and identifier(a["withdrawal"])
            )
            if a["revoked"] // 100 == ym and a["revoked"] % 100 != 1:
                flag("C020", "midMonthWithdrawal")
            if a["revoked"] // 100 <= ym:
                continue
        if a["start"] // 100 <= ym:
            active.append(identifier(a["agent"]))
    if len(active) > 1:
        flag("C020", "duplicateApplication")
    return active == [org]


def services(plan, ym):
    schedule = plan["schedule"]
    require(schedule in ("monthly", "final"))
    acts = index(plan["acts"])
    require(acts)
    for a in acts.values():
        day(num(a["month"]) * 100 + 1)
        require(num(a["amount"]) and plan["facts"]["signedOn"] // 100 <= a["month"])
    if schedule == "final":
        day(plan["end"])
        end = plan["end"] // 100
        require(all(a["month"] <= end for a in acts.values()))
        fee = sum(a["amount"] for a in acts.values()) if end == ym else 0
    else:
        fee = sum(a["amount"] for a in acts.values() if a["month"] == ym)
    if not fee:
        return None
    result = dict(
        review=identifier(plan["review"]),
        fee=fee,
        independent=True,
        facts=plan["facts"],
    )
    if "socialLimit" in plan:
        result["socialLimit"] = plan["socialLimit"]
    return result


def deductions(t, ym, slip, flag):
    def evidence(x):
        if not x.get("original") or not x.get("recalculation"):
            return False
        identifier(x["recalculation"])
        day(num(x["original"]) * 100 + 1)
        return 202301 <= x["original"] <= ym

    if "ipnRefund" in t:
        refund = t["ipnRefund"]
        if not (num(refund["amount"]) and evidence(refund) and refund.get("posting")):
            flag("C034", "unlinkedIPN")
    taken = 0
    balances = {}
    rows = []
    for key, x in index(t.get("deductions", [])).items():
        identifier(x["document"])
        if x["kind"] in ("union", "party", "voluntary") and not x.get("consent"):
            flag("F168", "consent", id=key)
        reverse = x.get("refund", False)
        require(type(reverse) is bool)
        if reverse and not evidence(x):
            flag("C040", "unlinkedRefund", id=key)
        values = []
        for field, sign, rule in [("input", 1, "C033"), ("posted", -1, "C040")]:
            direction = x.get(field + "Sign", sign)
            require(
                type(x[field]) is int
                and type(direction) is int
                and direction in (-1, 1)
            )
            value = x[field] * direction
            if value * (-1 if reverse else 1) < 0:
                flag(rule, "sign", id=key)
            values.append(value)
        raw, actual = values
        if raw != actual and not x.get("differenceOrder"):
            flag("F103", "withholdingDifference", id=key)
        if "cap" in x:
            kind = identifier(x.get("accumulator", x["kind"]))
            prior, cap = balances.setdefault(kind, (num(x["used"]), num(x["cap"])))
            require(cap == x["cap"])
            closing = prior + (-1 if reverse else 1) * abs(actual)
            if x["year"] != ym // 100 or not 0 <= closing <= cap:
                flag("C046", "annualLimit", id=key, closing=closing)
            balances[kind] = (closing, cap)
        taken += max(0, actual)
        rows.append(dict(id=key, expected=raw, actual=actual))
    if taken > slip["gross"]:
        flag("C037", "excess", amount=taken - slip["gross"])
    return rows


def external(t, ym, lean, flag):
    result = {}
    if "family" in t:
        f = t["family"]
        require(f["mode"] == "family" and f["date"] // 100 == ym)
        result["family"] = lean(f)
        if "error" in result["family"]:
            flag("F018", "familyReview", reason=result["family"]["error"])
    if "other" in t:
        outside = []
        for x in index(t["other"]).values():
            identifier(x["kind"])
            identifier(x["document"])
            require(num(x["gross"]) >= num(x["taxable"]) >= num(x["ipn"]))
            outside.append(dict(x, source="reported"))
        result["outsidePayroll"] = outside
    return result


def payroll(data, ym, rows, issues, lean):
    totals = defaultdict(int)
    worked = defaultdict(int)
    norms = defaultdict(int)
    for row in rows:
        totals[row["person"]] += row["gross"]
        worked[row["person"]] += row["minutes"]
        norms[row["person"]] += row["norm"]
    people = index(data["taxpayers"])
    require(set(totals) <= people.keys())
    results = []
    for person, t in people.items():

        def flag(rule, code, **detail):
            issues.append(dict(rule=rule, code=code, person=person, **detail))

        basic = applications(t, data["organization"], ym, flag)
        details = external(t, ym, lean, flag)
        staff = person in totals
        month = dict(
            month=ym,
            gross=totals[person],
            regime="company",
            status="ordinary",
            basic=basic,
            employmentChange=False,
        )
        policy = t.get("policy", {})
        require(
            not set(policy)
            & {"gross", "month", "basic", "targetNet", "services", "contracts"}
        )
        month.update(policy)
        if "service" in t:
            service = services(t["service"], ym)
            if service:
                details["serviceActs"] = [
                    a["id"]
                    for a in t["service"]["acts"]
                    if t["service"]["schedule"] == "final" or a["month"] == ym
                ]
                if staff:
                    month["services"] = service
                else:
                    facts = service["facts"]
                    day(facts["signedOn"])
                    signs = [
                        facts[k]
                        for k in ("jobFunction", "personalSubordination", "wage")
                    ]
                    require(all(type(v) is bool for v in signs))
                    if any(signs):
                        flag(
                            "F102",
                            "employmentRequired"
                            if facts["signedOn"] >= 20260608
                            else "contractReview",
                        )
                    month.update(regime="contract", gross=service["fee"])
        ledger = dict(
            mode="taxes",
            birthYear=num(t["birthYear"]),
            opening=t["opening"],
            months=t.get("history", []) + [month],
        )
        for k in ("openingSource", "credits", "aidOpening"):
            if k in t:
                ledger[k] = t[k]
        result = (
            lean(ledger) if staff or month["gross"] else {"months": [{"warnings": []}]}
        )
        if "error" in result:
            flag("F025", "ledgerReview", error=result["error"])
            results.append(dict(person=person, error=result["error"]))
            continue
        last = result["months"][-1]
        last.update(details)
        if "slip" in last:
            # The consolidated taxes entry point receives money only.
            last["slip"].update(
                worked_minutes=worked[person], scheduled_minutes=norms[person]
            )
            last["deductionsChecked"] = deductions(t, ym, last["slip"], flag)
        else:
            require(not t.get("deductions") and (details or "dividend" in t))
        if "dividend" in t:
            d = t["dividend"]
            if (
                d.get("resident") is not True
                or not d.get("document")
                or (d["gross"] != d["taxable"] and not d.get("exclusion"))
            ):
                flag("F017", "dividendReview")
            else:
                require(num(d["gross"]) >= num(d["taxable"]))
                last["dividend"] = lean(
                    dict(
                        mode="payBasis",
                        month=ym,
                        priorTaxable=num(d["priorTaxable"]),
                        taxableDividend=d["taxable"],
                    )
                )
        for warning in last["warnings"]:
            flag("F025", "taxReview", reason=warning)
        results.append(dict(last, person=person))
    return results
