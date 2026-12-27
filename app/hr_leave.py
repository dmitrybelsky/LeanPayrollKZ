"""Authorization and consumption of dated absence requests."""

import json
import subprocess
from functools import lru_cache
from collections import defaultdict

from hr_common import at, require, num, day, key, index, render, DAY, shift
from report import BINARY
from zup import identifier


@lru_cache(maxsize=5)
def calendar(year):
    raw = json.dumps(dict(mode="calendar", year=year, week=5, hours=40))
    return {
        r["date"]: r
        for r in json.loads(subprocess.check_output([BINARY], input=raw.encode()))[
            "days"
        ]
    }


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
        require(
            r["kind"]
            in {
                "annual",
                "additional",
                "sick",
                "trip",
                "care",
                "social",
                "unpaid",
                "study",
                "maternity",
                "publicDuty",
                "absence",
                "shelter",
                "screening",
                "family",
            }
        )
        if r["kind"] == "care":
            birth = day(r["birth"])
            if a < birth or b >= shift(birth, 3) or not r.get("proof"):
                flag("F007", "careAge", r)
                continue
        if r["kind"] == "shelter":
            if (
                key(a) < 20240616
                or len(dates) > 30
                or not r.get("agreement")
                or not r.get("notice")
            ):
                flag("F085", "outsideStatutoryWindow", r)
                continue
        if r["kind"] == "family" and (len(dates) > 5 or not r.get("notice")):
            flag("F085", "familyReview", r)
            continue
        if r["kind"] == "screening":
            if "workingDates" in r:
                dates = sorted(set(r["workingDates"]) & set(dates))
            else:
                dates = [d for d in dates if calendar(d // 10000)[d]["minutes"]]
            parts = {
                year: sum(d // 10000 == year for d in dates)
                for year in range(a.year, b.year + 1)
            }
            if not dates or any(screenings[k[0], y] + n > 3 for y, n in parts.items()):
                flag("F007", "screeningLimit", r)
                continue
            for y, n in parts.items():
                screenings[k[0], y] += n
        if paid and job.get("secondary"):
            main = r.get("mainLeave", {})
            if (
                main.get("start") != key(a)
                or not main.get("document")
                or day(main["end"]) < a
            ):
                flag("F007", "mainLeaveEvidence", r)
                continue
            if main.get("unpaidRequested") is True and main["end"] > r["end"]:
                last = day(main["end"])
                require(last.year <= 2027)
                unpaid.append(
                    dict(
                        request=r["id"],
                        contract=k[1],
                        document=identifier(main["document"]),
                        dates=[
                            key(day(r["end"]) + i * DAY)
                            for i in range(1, (last - day(r["end"])).days + 1)
                        ],
                    )
                )
        original_end = b
        compensation = 0
        recall = r.get("recall")
        if paid:
            dates = [d for d in dates if not calendar(d // 10000)[d]["holiday"]]
            require(dates)
            if recall and day(recall["date"]) <= cutoff:
                start = day(recall["date"])
                profile = people[k[0]]
                role = next(
                    (j for j in spans[k] if j["date"] <= key(start) <= j["through"]),
                    job,
                )
                blocked = (
                    not a < start <= b
                    or not profile.get("birth")
                    or shift(day(profile["birth"]), 18) > start
                    or profile.get("pregnancyCertificate")
                    or any(role.get(f) for f in ("hazard", "heavy", "dangerous"))
                    or not all(recall.get(f) for f in ("need", "consent", "order"))
                    or recall["decision"] not in ("pay", "carry")
                    or (recall["decision"] == "pay" and not recall.get("agreement"))
                )
                if blocked:
                    flag("F083", "recallForbidden", r)
                else:
                    for field in ("need", "consent", "order"):
                        identifier(recall[field])
                    b = start - DAY
                    if recall["decision"] == "pay":
                        identifier(recall["agreement"])
                        compensation = sum(d >= key(start) for d in dates)
                    dates = [d for d in dates if d < key(start)]
        if r["order"] in orders or any((k, d) in occupied for d in dates):
            flag("F008", "overlapReview", r)
            continue
        if paid:
            account = balances.get(ledger_key(r))
            if account is None:
                flag("V056", "missingEntitlement", r)
                continue
            amount = len(dates) + compensation
            if amount > account["remaining"] and not r.get("advance"):
                flag(
                    "V053",
                    "advanceRequired",
                    r,
                    excess=amount - max(0, account["remaining"]),
                )
                continue
            if "advance" in r:
                identifier(r["advance"])
            if r["kind"] == "annual":
                kyear = ledger_key(r)
                longest[kyear] = max(longest[kyear], len(dates))
            account["remaining"] -= amount
            account["used"] += amount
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
        a, b = day(s["start"]), day(s["end"])
        require(2023 <= a.year and a <= b and b.year <= 2027)
        planned = {
            key(a + i * DAY)
            for i in range((b - a).days + 1)
            if not calendar((a + i * DAY).year)[key(a + i * DAY)]["holiday"]
        }
        actual = {
            d
            for x in export
            if x["person"] == s["person"]
            and x["contract"] == s["contract"]
            and x["request"] == s["request"]
            for d in x["dates"]
        }
        schedule.append(
            dict(
                s,
                planned=len(planned),
                taken=len(actual),
                deferred=sum(d <= key(cutoff) for d in planned - actual),
                upcoming=sum(d > key(cutoff) for d in planned),
                outside=len(actual - planned),
            )
        )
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
