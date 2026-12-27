"""Link contract earnings with one monthly Lean tax ledger per person and agent."""

from collections import defaultdict
from hr_common import require, num, index, day
from zup import identifier
from lean_bridge import rule


def applications(t, org, ym, flag):
    for a in index(t.get("applications", [])).values():
        if a["kind"] == "basic":
            if "revoked" in a:
                identifier(a["withdrawal"])
            if "agent" in a:
                identifier(a["agent"])
    result = rule("claims", dict(month=ym, org=org, tax=t))
    for issue in result["issues"]:
        flag(**issue)
    return result["active"]


def services(plan, ym):
    index(plan["acts"])
    fee = rule("serviceFee", dict(month=ym, plan=plan))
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
    docs = list(index(t.get("deductions", [])).values())
    for x in docs:
        identifier(x["document"])
        if "cap" in x:
            identifier(x.get("accumulator", x["kind"]))
    for x in docs + [t.get("ipnRefund", {})]:
        if x.get("recalculation"):
            identifier(x["recalculation"])
    result = rule("withholdings", dict(month=ym, tax=t, gross=slip["gross"]))
    for issue in result["issues"]:
        flag(**issue)
    return result["rows"]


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
