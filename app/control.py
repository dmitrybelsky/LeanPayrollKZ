"""Local control desk. Workspace files belong to the trusted payroll operator."""

import argparse
import json
import sys
from collections import defaultdict
from copy import deepcopy
from datetime import date, timedelta
from pathlib import Path

from control_evidence import evidence, labour
from control_journal import run
from control_limits import tasks, threshold_checks
from control_report import page
from register import contract_rows, payroll
from report import unique
from zup import MONEY, identifier

KEYS = ("organization", "month", "person", "contract", "department", "group")


def require(condition):
    if not condition:
        raise ValueError("invalidControl")


def key(row):
    ym = row["month"]
    require(type(ym) is int and 202301 <= ym <= 202712 and 1 <= ym % 100 <= 12)
    return tuple(ym if k == "month" else identifier(row[k]) for k in KEYS)


TAX = dict(
    ipn="KZ02",
    taxable="KZ02",
    basic_deduction="KZ03",
    opv="KZ05",
    opvr="KZ06",
    oppv="KZ07",
    so="KZ08",
    vosms="KZ09",
    oosms="KZ10",
    sn="KZ11",
    net="C028",
    gross="C031",
    balance="C032",
    paid="C028",
)


def expected_rows(plan):
    """Recalculate the entire history per taxpayer before splitting assignments."""
    calculated = {}
    rejects = {}
    seen = set()
    for org in plan["organizations"]:
        code = identifier(org["organization"])
        require(code not in seen)
        seen.add(code)
        require(
            org["employees"]
            and len({e["person"] for e in org["employees"]}) == len(org["employees"])
        )
        for emp in deepcopy(org["employees"]):
            person = identifier(emp["person"])
            for m in emp["ledger"]["months"]:
                m["matrix"] = True
            try:
                rows = payroll(dict(organization=code, employees=[emp]), control=True)
            except (ValueError, KeyError, TypeError, IndexError):
                rejects[code, person] = "calculationRejected"
                continue
            for row in rows:
                for part in contract_rows([row]):
                    k = (
                        code,
                        int(row["period"].replace("-", "")),
                        person,
                        part["contract"],
                        part["department"],
                    )
                    require(k not in calculated)
                    calculated[k] = (part, row)
    return calculated, rejects


def compare(flag, field, expected, actual, rule):
    if type(actual) is not type(expected) or actual != expected:
        flag(
            "difference",
            rule,
            field=field,
            expected=expected,
            actual=actual,
            delta=actual - expected
            if type(actual) is int and type(expected) is int
            else None,
        )


def audit(plan, actual, conflicts, pending, access):
    roster = {key(r): r for r in plan["roster"]}
    require(roster and len(roster) == len(plan["roster"]))
    require(len({k[:-1] for k in roster}) == len(roster))
    calculated, rejects = expected_rows(plan)
    facts = defaultdict(list)
    for r in actual["rows"]:
        facts[key(r)].append(r)
    groups = {
        (identifier(g["organization"]), identifier(g["group"])): g
        for g in plan["groups"]
    }
    require(len(groups) == len(plan["groups"]))
    for f in ["run", "timesheet", "orders", "source", "policy"]:
        identifier(plan[f])
    require(identifier(actual["source"]) != plan["source"])
    issues = []
    totals = {}
    people = {}
    assignments = []
    population = dict(
        expected=len(roster),
        people=len({(k[0], k[2]) for k in roster}),
        received=len(actual["rows"]),
        distinct=len(facts),
    )
    # One inaccessible assignment makes that person's coverage incomplete.
    coverage = defaultdict(dict)
    for org, ym, person, contract, dept, group in roster:
        owner = groups[org, group]["owner"]
        account = access.get(owner, {})
        depts = account.get("scope", {}).get(org, [])
        visible = (
            account.get("role") == "payroll"
            and isinstance(depts, list)
            and ("*" in depts or dept in depts)
        )
        seen = coverage[org, ym, group]
        seen[person] = seen.get(person, True) and visible
    leave_dates = set()
    shift_ends = {}  # roster keys are visited in organization/month order
    claimants = defaultdict(set)
    for k, assignment in roster.items():
        if (
            k[:-1] in calculated
            and calculated[k[:-1]][1]["controlSource"]["basic"]
            and assignment.get("personRef")
        ):
            claimants[k[1], identifier(assignment["personRef"])].add(k[0])
    for k in sorted(roster.keys() | facts.keys()):
        org, ym, person, contract, dept, group = k
        entry = roster.get(k, {})
        fact = facts[k][0] if len(facts[k]) == 1 else {}
        g = groups.get((org, group), {})
        if entry:
            require(g and type(g["lead"]) is int and 0 <= g["lead"] <= 365)
        deadline = (
            date.fromisoformat(g["close"]) - timedelta(days=g["lead"]) if g else None
        )

        def flag(kind, rule="PCC03", **detail):
            issues.append(
                dict(
                    zip(KEYS, k),
                    kind=kind,
                    rule=rule,
                    document=fact.get("document"),
                    revision=fact.get("revision"),
                    owner=g.get("owner"),
                    deputy=g.get("deputy"),
                    due=detail.get("until", str(deadline) if deadline else None),
                    **detail,
                )
            )

        start = len(issues)
        if entry and not coverage[org, ym, group][person]:
            flag("scopeGap", "V002")
        if pending:
            flag("pendingOrder", "F022", basis=pending[0])
        if k not in roster:
            flag("unexpected", "V034")
            continue
        policies = [
            (name, m)
            for (agent, name), config in groups.items()
            if agent == org
            for m in config.get("matches", [])
        ]
        if policies:
            eligible = [
                name
                for name, m in policies
                if m["start"] <= ym <= m["end"]
                and all(
                    identifier(m[f]) == entry.get(f)
                    for f in ["position", "grade", "cost"]
                )
            ]
            if len(eligible) != 1:
                flag("assignmentReview", "F152", field="group", eligible=eligible)
            else:
                compare(flag, "group", eligible[0], group, "F152")
        expected = calculated.pop(k[:-1], None)
        if not expected:
            flag(rejects.get((org, person), "missingCalculation"), "C047")
            continue
        part, row = expected
        if row["controlSource"]["basic"] and len(plan["organizations"]) > 1:
            if not entry.get("personRef"):
                flag("missingPersonReference", "KZ03")
            elif len(claimants[ym, entry["personRef"]]) > 1:
                flag("duplicateBasicAgent", "KZ03")
        sums = totals.setdefault(
            (org, ym, group),
            dict(
                organization=org,
                month=ym,
                group=group,
                expected=dict.fromkeys(MONEY, 0),
                actual=dict.fromkeys(MONEY, 0),
                complete=True,
            ),
        )
        account = people.setdefault(
            (org, ym, person),
            dict(
                organization=org,
                month=ym,
                person=person,
                expected=dict.fromkeys(MONEY, 0),
                actual=dict.fromkeys(MONEY, 0),
                complete=True,
            ),
        )
        assignments.append(
            dict(
                zip(KEYS, k),
                expected={f: part[f] for f in MONEY},
                actual={f: fact.get("money", {}).get(f) for f in MONEY},
                version=row["assessment"]["slip"]["version"],
                revision=entry["revision"],
                state=fact.get("state", "missing" if not facts[k] else "duplicate"),
            )
        )
        for field in MONEY:
            account["expected"][field] += part[field]
            sums["expected"][field] += part[field]
        if len(facts[k]) != 1:
            account["complete"] = sums["complete"] = False
            flag("duplicate" if facts[k] else "missing", "V034")
            continue
        identifier(g["owner"])
        identifier(g["deputy"])
        for code in g.get("disabled", []):
            flag("disabled", "V001", field=identifier(code))
        if fact.get("state") != "done":
            state = fact.get("state", "notStarted")
            require(
                state
                in ["blocked", "pending", "failed", "retry", "notStarted", "deferred"]
            )
            flag(
                state,
                dict(blocked="C010", deferred="V007", failed="C047").get(state, "V015"),
                reason=fact.get("reason"),
                justified=bool(fact.get("reason") and fact.get("document")),
            )
            account["complete"] = sums["complete"] = False
            continue
        if not fact.get("document"):
            flag("missingDocument", "PCC05")
        else:
            identifier(fact["document"])
        if (org, group) in conflicts:
            flag("redefinedPolicy", "V036")
        executed = fact.get("executed", {})
        for code in sorted(set(g.get("receipts", [])) | set(executed)):
            if executed.get(code) != "ok":
                flag("notExecuted", "V001", field=identifier(code))
        for field in sorted(set(fact.get("money", {})) - MONEY.keys()):
            flag("unmappedAmount", "V001", field=identifier(field))
        sums["policyVersion"] = threshold_checks(g, entry, fact, flag)
        labour(entry, fact, row, flag, compare, shift_ends)
        evidence(entry, fact, row, flag, compare, leave_dates)
        slip = row["assessment"]["slip"]
        require(type(entry["revision"]) is int and entry["revision"] > 0)
        compare(flag, "version", slip["version"], fact.get("version"), "KZ01")
        compare(flag, "revision", entry["revision"], fact.get("revision"), "KZ24")
        objects = row["assessment"].get("matrix", {}).get("totals")
        if not objects or "bases" not in fact:
            flag("missingBases", "V001")
        else:
            for field, amount in objects.items():
                compare(
                    flag, "bases." + field, amount, fact["bases"].get(field), TAX[field]
                )
        for field, value in slip["closing"].items():
            observed = fact.get("closing", {}).get(field)
            compare(flag, "closing." + field, value, observed, "V013")
            if type(observed) is int and observed < 0:
                flag("negativeAccumulator", "V042", field=field, actual=observed)
        for msg in sorted(set(fact.get("messages", [])) & set(g.get("messages", []))):
            flag("payrollMessage", "C045", field=identifier(msg))
        for warning in sorted(set(row["warnings"])):
            flag("leanReview", "C045", field=warning)
        money = fact.get("money", {})
        net = money.get("net")
        if net is None:
            state = "missingNet"
        elif net == 0:
            state = "zeroGross" if money.get("gross") == 0 else "withheld"
        elif money.get("paid") == net:
            state = (
                "settledByAdvance" if fact.get("advanceApplied") == net else "settled"
            )
        else:
            state = "open"
        assignments[-1]["netState"] = state
        if "net" not in fact.get("money", {}):
            flag("noNet", "C028")
        if fact.get("money", {}).get("gross", 0) < 0:
            flag("negativeGross", "C031")
        if fact.get("money", {}).get("balance", 0) < 0:
            flag("debt", "C032")
        for field in MONEY:
            value = fact.get("money", {}).get(field)
            compare(flag, field, part[field], value, TAX.get(field, "PCC05"))
            if type(value) is int:
                sums["actual"][field] += value
                account["actual"][field] += value
            else:
                account["complete"] = sums["complete"] = False
        applied = {f"KZ{n:02d}" for n in range(1, 12)} | {
            "KZ24",
            "V013",
            "C028",
            "C031",
            "C032",
            "C045",
        }
        if "work" in entry and not any(
            issue["kind"] == "invalidNorms" for issue in issues[start:]
        ):
            applied.update(["KZ12", "KZ13", "KZ14"])
            if entry["work"]["exit"]:
                applied.add("KZ17")
        if "time" in row["assessment"]:
            applied.update(["KZ13", "KZ14"])
        for feature, code in [
            ("intervals", "KZ23"),
            ("collection", "KZ18"),
            ("average", "KZ15"),
            ("leave", "KZ16"),
        ]:
            if entry.get(feature):
                applied.add(code)
        if entry.get("changes"):
            applied.update(["V008", "V009"])
        checks = set(g.get("checks", []))
        for code in sorted(checks - applied):
            flag("missingInput", "V001", field=identifier(code))
        failed = {i["rule"] for i in issues[start:]}
        missing = {i.get("field") for i in issues[start:] if i["rule"] == "V001"}
        if not objects or "bases" not in fact:
            missing.update(
                TAX[f]
                for f in ["ipn", "opv", "opvr", "oppv", "so", "sn", "vosms", "oosms"]
            )
        required = checks | set(g.get("receipts", [])) | set(g.get("disabled", []))
        if required:
            absent = sorted(required & missing)
            assignments[-1]["ruleCoverage"] = dict(
                required=len(required),
                executed=len(required) - len(absent),
                missing=absent,
            )
        assignments[-1]["checks"] = {
            code: "missing"
            if code in missing
            else "failed"
            if code in failed
            else "passed"
            for code in sorted(applied | failed | required)
        }
    for (org, ym, group), total in totals.items():
        total["people"] = len(
            {k[2] for k in roster if (k[0], k[1], k[5]) == (org, ym, group)}
        )
        previous = groups[org, group].get("previous")
        prior = totals.get((org, ym - (89 if ym % 100 == 1 else 1), group))
        if prior:
            previous = dict(people=prior["people"], gross=prior["expected"]["gross"])
        if previous:
            total["movement"] = dict(
                people=total["people"] - previous["people"],
                gross=total["expected"]["gross"] - previous["gross"],
            )
    require(not calculated and set(rejects) <= {(k[0], k[2]) for k in roster})
    return dict(
        issues=issues,
        tasks=tasks(issues),
        ready=False,
        totals=list(totals.values()),
        population=population,
        ownerCoverage=[
            dict(
                organization=o,
                month=m,
                group=g,
                owner=groups[o, g]["owner"],
                expected=len(people),
                visible=sum(people.values()),
                missing=len(people) - sum(people.values()),
            )
            for (o, m, g), people in sorted(coverage.items())
        ],
        byPerson=list(people.values()),
        assignments=assignments,
    )


if __name__ == "__main__":
    p = argparse.ArgumentParser()
    p.add_argument("--root", type=Path, required=True)
    p.add_argument("--credential", type=Path, required=True)
    p.add_argument("--format", choices=["json", "html"], default="json")
    args = p.parse_args()
    try:
        result = run(args, json.load(sys.stdin, object_pairs_hook=unique), audit)
    except (
        ValueError,
        TypeError,
        KeyError,
        AttributeError,
        IndexError,
        OSError,
        OverflowError,
    ):
        result = dict(error="invalidControl")
    print(
        page(result)
        if args.format == "html"
        else json.dumps(result, ensure_ascii=False)
    )
    sys.exit(2 if "error" in result else 0 if result.get("ready") else 1)
