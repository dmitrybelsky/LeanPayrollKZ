"""Individual plans and dated exceptions."""

from hr_common import require, index
from lean_bridge import rule
from zup import identifier


def build_plan(row, ym, flag):
    require(sum(k in row for k in ("cycle", "plan", "calendar")) <= 1)
    src = {k: row[k] for k in ("plan", "cycle", "calendar", "swaps") if k in row}
    schedule = rule(
        "schedulePlan", dict(src, month=ym, first=row["from"], last=row["to"])
    )
    for d in schedule["warnings"]:
        flag("F156", "swapReview", date=d)
    for x in schedule["plan"]:
        if "swap" in x:
            identifier(x["swap"])
    return index(schedule["plan"])


def marks(row, plan, notices, flag):
    observations = list(index(row["marks"]).values())
    for m in observations:
        identifier(m["qr"])
    result = rule(
        "clockMarks",
        dict(
            tickets=index(row["qr"]),
            marks=observations,
            plan=plan,
            person=row["person"],
            radius=row.get("radius"),
        ),
    )
    for notice in result["notices"]:
        if notice["order"]:
            identifier(notice["order"])
        notices.append(notice)
    for issue in result["issues"]:
        flag(**issue)
    return result["actual"]
