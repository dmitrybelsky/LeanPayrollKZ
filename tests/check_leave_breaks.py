"""Sweep a holiday-free fortnight against Python weekdays, separately per job."""

from test_leave_breaks import recall
from test_benefits import sick, row, leave
from test_concurrent_leave import pair
from test_payroll import compute
from datetime import date
from itertools import product


def main():
    if not __debug__:
        raise RuntimeError("Run without -O to enable assertions")
    checks = 0
    for year, week in product(range(2023, 2028), (5, 6)):
        feb = year * 10000 + 200
        work = {d for d in range(1, 15) if date(year, 2, d).weekday() < week}
        for kind in ("sick", "keep", "pay", "carry"):
            for day in range(1 if kind in ("sick", "keep") else 2, 15):
                q = pair()
                for i, j in enumerate((q["main"], q["secondary"])):
                    b = j["benefits"]
                    b.update(
                        week=week,
                        hired=year * 100 + 1,
                        history=[row(year * 100 + 1, 2000000 * (2 - i))],
                        events=[leave(feb + 1, 14)],
                    )
                    if kind in ("sick", "keep"):
                        b["events"].append(sick(feb + day, min(15 - day, 4)))
                        if kind == "sick":
                            j["transfer"] = dict(
                                kind=kind, date=feb + day, order="O", request="R"
                            )
                    else:
                        j["recall"] = recall(kind, date=feb + day)
                        if kind == "pay":
                            amount = (
                                len({d for d in work if d >= day}) * 100000 * (2 - i)
                            )
                            j["recall"]["settlement"] = dict(
                                document="line" + str(i),
                                credited=amount,
                                expected=amount,
                            )
                rs = compute(q)
                assert "jobs" in rs, (year, week, kind, day, rs)
                for i, j in enumerate(rs["jobs"]):
                    rate = 100000 * (2 - i)
                    gone = (
                        set(range(day, min(day + 4, 15)))
                        if kind == "sick"
                        else set()
                        if kind == "keep"
                        else set(range(day, 15))
                    )
                    assert j["event"]["gross"] == len(work - gone) * rate
                    if gone:
                        assert len(j["adjustment"]["released"]) == len(gone)
                    if kind in ("sick", "keep"):
                        assert j["sickness"][0]["gross"] == len(work & gone) * rate
                assert (
                    rs["months"][0]["gross"]
                    == len(work - gone if kind == "carry" else work) * 300000
                ), (year, week, kind, day, rs)
                checks += 1
    print(checks, "checks passed")


if __name__ == "__main__":
    main()
