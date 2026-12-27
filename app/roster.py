"""Individual plans and dated exceptions."""

from functools import lru_cache
import subprocess
import json
from calendar import monthrange
from hr_common import require, day, key, num, index, DAY
from report import BINARY
from zup import identifier


@lru_cache(maxsize=24)
def calendar(year, week, hours):
    q = dict(mode="calendar", year=year, week=week, hours=hours)
    result = json.loads(subprocess.check_output([BINARY], input=json.dumps(q).encode()))
    return {r["date"]: r for r in result["days"]}


def build_plan(row, ym, flag):
    require(sum(k in row for k in ("cycle", "plan", "calendar")) <= 1)
    plan = index(row.get("plan", []))
    year, month = divmod(ym, 100)
    for i in range(0 if "cycle" in row else 1, monthrange(year, month)[1] + 1):
        d = ym * 100 + i if i else key(day(ym * 100 + 1) - DAY)
        if not row["from"] <= d <= row["to"]:
            continue
        sid = f"plan-{d}"
        if "calendar" in row:
            c = row["calendar"]
            mins = calendar(year, num(c["week"]), num(c["hours"]))[d]["minutes"]
            if mins:
                breaks = c.get("breaks", [])
                plan[sid] = dict(
                    id=sid,
                    date=d,
                    start=c["start"],
                    end=num(c["start"]) + mins + sum(b - a for a, b in breaks),
                    breaks=breaks,
                )
        if "cycle" in row:
            c = row["cycle"]
            delta = (day(d) - day(c["anchor"])).days
            if delta >= 0:
                t = c["days"][delta % len(c["days"])]
                if t is not None:
                    plan[sid] = dict(t, id=sid, date=d)
    for swap in row.get("swaps", []):
        source, target = day(swap["source"]), day(swap["target"])
        selected = [t for t in plan.values() if day(t["date"]) == source]
        if (
            swap.get("approved") is not True
            or not swap.get("order")
            or len(selected) != 1
            or any(day(t["date"]) == target for t in plan.values())
            or not row["from"] <= key(target) <= row["to"]
            or key(target) // 100 != ym
        ):
            flag("F156", "swapReview", date=key(source))
            continue
        selected[0] = dict(
            selected[0], date=key(target), swap=identifier(swap["order"])
        )
        plan[selected[0]["id"]] = selected[0]
    return plan


def marks(row, plan, notices, flag):
    tickets = index(row["qr"])
    used = set()
    times = []
    for sid, m in index(row["marks"]).items():
        code = identifier(m["qr"])
        ticket = tickets.get(code)
        if (
            not ticket
            or code in used
            or m["profile"] != row["person"]
            or ticket["person"] != row["person"]
            or ticket["date"] != m["date"]
            or not ticket["start"] <= num(m["start"]) < ticket["end"]
        ):
            flag("F089", "qrRejected", shift=sid)
            continue
        used.add(code)
        v = plan.get(sid)
        if (
            not v
            or v["date"] != m["date"]
            or m["channel"] not in ("mobile", "browser")
            or num(m["distance"]) > num(row["radius"])
        ):
            flag("F158", "locationOrPlan", shift=sid)
            continue
        if "end" not in m:
            notices.append(
                dict(shift=sid, proposedEnd=v["end"], order=m.get("closeOrder"))
            )
            if not m.get("closeOrder"):
                flag("F158", "missingCheckout", shift=sid)
                continue
            identifier(m["closeOrder"])
        item = dict(v, start=m["start"], end=m.get("end", v["end"]))
        if (item["start"], item["end"]) != (v["start"], v["end"]) and not m.get(
            "deviationOrder"
        ):
            flag("F158", "markDeviation", shift=sid)
        times.append(item)
    return times


def special_day(row, d):
    c = row.get("calendar", row.get("period", {}))
    schedule = row.get("schedule", "standard" if c else "roster")
    require(schedule in ("standard", "roster"))
    date = calendar(d // 10000, c.get("week", 5), c.get("hours", 40))[d]
    return (
        date["holiday"]
        or date["mandatoryOff"]
        or (
            date["minutes"] == 0
            if schedule == "standard"
            else d in row.get("offDays", [])
        )
    )
