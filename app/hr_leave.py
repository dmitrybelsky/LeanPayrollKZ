"""Authorization and consumption of dated absence requests."""

import json
import subprocess
from collections import defaultdict

from hr_common import at, require, num, day, key, index, render, DAY
from report import BINARY
from zup import identifier
from lean_bridge import rule


def ledger_key(r):
    return (
        identifier(r["person"]),
        identifier(r["contract"]),
        identifier(r["kind"]),
        key(day(r["year"])),
    )


def leave_report(data, spans, people, docs, flag):
    cutoff = day(data["asOf"])
    balances = {}
    export = []
    unpaid = []
    for r in data.get("balances", []):
        k = ledger_key(r)
        require(k not in balances and k[:2] in spans and type(r["opening"]) is int)
        accrued = num(r.get("accrued", 0))
        if "earn" in r:
            require("accrued" not in r and r["kind"] == "annual")
            history = spans[k[:2]]
            require(history[0]["date"] <= k[3] <= history[-1]["through"])
            policy = r["earn"]
            require(set(policy) <= {"annual", "evidence", "absences", "rounding"})
            query = dict(
                policy,
                mode="leaveBook",
                start=k[3],
                asOf=history[-1]["through"],
                vacations=[],
            )
            book = json.loads(
                subprocess.check_output([BINARY], input=json.dumps(query).encode())
            )
            require(len(book["years"]) == 1)
            accrued = book["earned"]
            for warning in book["warnings"]:
                flag("F153", warning, r)
        balances[k] = dict(r, accrued=accrued, remaining=r["opening"] + accrued, used=0)
    for k, items in spans.items():
        job = items[-1]
        if "exit" in job:
            continue
        for kind in job.get("entitlements", []):
            if not any(
                b[:3] == (*k, kind) and b[3] == job.get("workYear", b[3])
                for b in balances
            ):
                flag("V056", "missingEntitlement", job, kind=kind)
    programs = []
    program_keys = set()
    for r in data.get("programs", []):
        k = (r["person"], r["contract"], identifier(r["kind"]), r["year"])
        require(
            k[:2] in spans
            and k not in program_keys
            and 2023 <= num(k[3]) <= cutoff.year
        )
        program_keys.add(k)
        total = num(r["previous"]) + num(r["minutes"])
        item = dict(r, total=total, reached=False)
        if r.get("optional") is True and "limit" in r:
            cap = num(r["limit"])
            item["reached"] = total >= cap
            if total > cap:
                flag("V054", "programLimit", r, kind=k[2], excess=total - cap)
        programs.append(item)
    screenings = defaultdict(int)
    longest = defaultdict(int)
    occupied = set()
    orders = set()
    stats = {}

    def assignment(k, d):
        job = next(row for row in spans[k] if row["date"] <= d <= row["through"])
        dept = at(data["positions"], job["position"], day(d))["department"]
        return (dept, job["grade"], job["cost"])

    def department(k, d):
        dept = assignment(k, d)[0]
        return stats.setdefault(
            dept, dict(department=dept, worked=0, absenceDays=defaultdict(int))
        )

    requests = index(data.get("requests", []))
    for r in sorted(requests.values(), key=lambda x: (x["start"], x["id"])):
        a, b = day(r["start"]), day(r["end"])
        require(2023 <= a.year and a <= b and b.year <= 2027)
        if a > cutoff:
            continue
        k = identifier(r["person"]), identifier(r["contract"])
        job = next(
            (j for j in spans.get(k, []) if j["date"] <= r["start"] <= j["through"]),
            None,
        )
        b = min(b, cutoff)
        if not job or spans[k][-1]["through"] < key(b):
            flag("F007", "outsideEmployment", r)
            continue

        def routes_on(d):
            fields = assignment(k, d)
            return [
                v
                for v in data.get("routes", [])
                if (v["department"], v["grade"], v["cost"]) == fields
                and v.get("start", 20230101) <= d <= v.get("end", 20271231)
            ]

        routes = routes_on(key(a))
        docs.append(render(data, "request", dict(r, date=r["start"])))
        if r["status"] == "rejected":
            if r.get("attendanceRestored") is not True:
                flag("V047", "restoreAttendance", r)
            continue
        if len(routes) != 1:
            flag("F154", "routeReview", r)
            continue
        route = routes[0]
        owner = identifier(route["owner"])
        if (
            r["status"] != "approved"
            or not r.get("actor")
            or r["actor"] == k[0]
            or r["actor"] not in (owner, route.get("deputy"))
            or not r.get("order")
        ):
            flag("V047", "approvalRequired", r, owner=owner)
            continue
        paid = r["kind"] in ("annual", "additional")
        dates = [key(a + i * DAY) for i in range((b - a).days + 1)]
        if any(routes_on(d) != routes for d in dates[1:]):
            flag("F154", "routeChanged", r, owner=owner)
            continue
        original_end = b
        recall = r.get("recall")
        role = job
        if paid and recall:
            role = next(
                (j for j in spans[k] if j["date"] <= recall["date"] <= j["through"]),
                job,
            )
        rights = rule(
            "leaveRights",
            dict(
                request=r,
                asOf=data["asOf"],
                role=role,
                profile=people[k[0]],
                secondary=bool(job.get("secondary")),
                screenings={
                    str(y): screenings[k[0], y] for y in range(a.year, b.year + 1)
                },
            ),
        )
        if "errorCode" in rights:
            flag(rights["rule"], rights["errorCode"], r)
            continue
        dates, compensation = rights["dates"], rights["compensation"]
        if r["kind"] == "screening":
            for d in dates:
                screenings[k[0], d // 10000] += 1
        if rights["unpaid"]:
            unpaid.append(
                dict(
                    request=r["id"],
                    contract=k[1],
                    document=identifier(r["mainLeave"]["document"]),
                    dates=rights["unpaid"],
                )
            )
        if rights["warning"]:
            flag("F083", rights["warning"], r)
        if rights["recalled"]:
            for field in ("need", "consent", "order"):
                identifier(recall[field])
            if recall["decision"] == "pay":
                identifier(recall["agreement"])
            b = day(recall["date"]) - DAY
        if r["order"] in orders or any((k, d) in occupied for d in dates):
            flag("F008", "overlapReview", r)
            continue
        if paid:
            account = balances.get(ledger_key(r))
            if account is None:
                flag("V056", "missingEntitlement", r)
                continue
            debit = rule(
                "leaveUse",
                dict(
                    account=account,
                    days=len(dates),
                    compensation=compensation,
                    advance=bool(r.get("advance")),
                ),
            )
            if "excess" in debit:
                flag("V053", "advanceRequired", r, excess=debit["excess"])
                continue
            if "advance" in r:
                identifier(r["advance"])
            if r["kind"] == "annual":
                kyear = ledger_key(r)
                longest[kyear] = max(longest[kyear], len(dates))
            account.update(debit)
            if original_end > b:
                docs.append(
                    render(
                        data, "recall", dict(r, id=recall["order"], date=recall["date"])
                    )
                )
        orders.add(r["order"])
        for d in dates:
            occupied.add((k, d))
            department(k, d)["absenceDays"][r["kind"]] += 1
        docs.append(
            render(data, "absence", dict(r, date=r["start"], id=identifier(r["order"])))
        )
        export.append(
            dict(
                person=k[0],
                contract=k[1],
                request=r["id"],
                order=r["order"],
                kind=r["kind"],
                department=route["department"],
                dates=dates,
                compensation=compensation,
                advance=r.get("advance"),
            )
        )
        if (
            "returnAfter" in job
            and (b - a).days + 1 >= num(job["returnAfter"])
            and b < cutoff
        ):
            returned = r.get("returned", {})
            due = r.get("returnDue", key(b + DAY))
            if (
                not b < day(due)
                or returned.get("date") != due
                or not all(returned.get(f) is True for f in ("time", "pay"))
            ):
                flag("C003", "returnReview", r, expected=due)
    for kyear, account in balances.items():
        if (
            account.get("splitComplete") is True
            and kyear[2] == "annual"
            and longest[kyear] < 14
        ):
            flag("F007", "shortSplit", account, year=kyear[3], longest=longest[kyear])
    for row in data.get("time", []):
        k = row["person"], row["contract"]
        d = row["date"]
        if day(d) > cutoff:
            continue
        require(k in spans and any(v["date"] <= d <= v["through"] for v in spans[k]))
        require(num(row["minutes"]) <= 1440)
        if (k, d) in occupied and row["minutes"]:
            flag("F086", "workedDuringAbsence", row, date=d)
        department(k, d)["worked"] += row["minutes"]
    schedule = []
    notices = []
    for s in index(data.get("schedule", [])).values():
        actual = [
            d
            for x in export
            if x["person"] == s["person"]
            and x["contract"] == s["contract"]
            and x["request"] == s["request"]
            for d in x["dates"]
        ]
        schedule_counts = rule(
            "leaveSchedule",
            dict(start=s["start"], end=s["end"], asOf=key(cutoff), dates=actual),
        )
        schedule.append(dict(s, **schedule_counts))
        notices.append(
            dict(
                schedule=s["id"], person=s["person"], ack=s.get("ack"), start=s["start"]
            )
        )
        if a <= cutoff and not s.get("ack"):
            flag("F155", "missingAcknowledgement", s)
        if s.get("productionChange") and (
            not s.get("notice") or (a - day(s["notice"])).days < 14
        ):
            flag("F155", "shortNotice", s)
    return dict(
        unpaidRequested=unpaid,
        statistics=list(stats.values()),
        export=export,
        schedule=schedule,
        notices=notices,
        programs=programs,
        balances=list(balances.values()),
    )
