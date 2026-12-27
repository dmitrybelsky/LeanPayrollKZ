"""Independent reference using civil minutes and Python dates. Money in tiyn."""

from datetime import date
from fractions import Fraction
from itertools import product

from test_benefits import leave, row, sick
from test_disputes import crossover
from test_leave_changes import raise_on, revised
from test_payroll import compute
from test_period import shift


def rounded(value):
    return int(value + Fraction(1, 2))


def check_night():
    count = split = 0
    for start, stop, pause, off in product(
        (1080, 1200, 1319, 1320, 1321),
        (1740, 1800, 1801, 1920),
        ([], [[1430, 1450]], [[1440, 1441]]),
        ([], [20260607], [20260608], [20260607, 20260608]),
    ):
        p = crossover()
        p.update(
            schedule="roster", offDays=off, shifts=[shift(20260607, start, stop, pause)]
        )
        p["months"][0]["salary"] = 35200003
        minutes = [
            m for m in range(start, stop) if not any(a <= m < b for a, b in pause)
        ]

        def special(m):
            return 20260607 + m // 1440 in off

        def night(m):
            return m % 1440 < 360 or m % 1440 >= 1320

        weights = sum(
            6 if special(m) and night(m) else 3 if special(m) or night(m) else 2
            for m in minutes
        )
        rate = Fraction(35200003, 2 * 176 * 60)
        result = compute(p)
        assert result["months"][0]["weightedHalfMinutes"] == weights
        for key, since in [("old", 2880), ("byDate", 1440), ("atClose", 0)]:
            ot = max(
                0, len(minutes) - 480 - sum(special(m) and m >= since for m in minutes)
            )
            premium = rounded((weights + ot) * rate) - rounded(weights * rate)
            t = result["transition"]
            assert (t[key], t[key + "Premium"]) == (ot, premium), (p, key, t)
            count += 1
        # Close Sunday and Monday independently. Monday's reduced norm is 240.
        p.update(periodEnds=[20260607], last=20260608)
        p["months"][0].update(relief=240, reliefDays=[[20260608, 240]])
        result = compute(p)
        before = [m for m in minutes if m < 1440]
        after = [m for m in minutes if m >= 1440]
        a, b = result["windows"]
        left = len(before)
        right = max(0, sum(not special(m) for m in after) - 240)
        assert (a["overtime"], b["overtime"]) == (left, right)
        for w, paid in [(a, before), (b, after)]:
            assert (w["actual"], w["night"]) == (len(paid), sum(map(night, paid)))
        gross = rounded((weights + left + right) * rate)
        first = rounded((weights + left) * rate)
        assert (a["premium"], b["premium"]) == (
            first - rounded(weights * rate),
            gross - first,
        )
        assert result["months"][0]["slip"]["gross"] == gross
        split += 1
    return count, split


def check_sickness():
    count = 0
    for year, week, change in product(range(2023, 2028), (5, 6), range(1, 15)):
        feb = year * 10000 + 200
        job = revised(raise_on(feb + change, 27000000))["secondary"]
        job["benefits"].update(
            week=week,
            hired=year * 100 + 1,
            history=[row(year * 100 + 1, 10000009)],
            events=[leave(feb + 1, 14), sick(feb + 4, 6)],
        )
        job["transfer"] = dict(kind="sick", request="R", order="T", date=feb + 4)
        gross = Fraction(10000009, 20)
        days = {
            i: gross * (Fraction(27, 20) if i >= change else 1)
            for i in range(1, 15)
            if date(year, 2, i).weekday() < week
        }
        vacation = rounded(sum(v for i, v in days.items() if not 4 <= i <= 9))
        sickness = rounded(sum(v for i, v in days.items() if 4 <= i <= 9))
        r = compute(dict(mode="singleLeave", job=job))
        item = r["jobs"][0]
        assert (item["event"]["gross"], item["sickness"][0]["gross"]) == (
            vacation,
            sickness,
        )
        assert r["months"][0]["gross"] == vacation + sickness
        count += 1
    return count


def check_after_night():
    from test_after_night import night_case

    def parts(start, stop, pause):
        minutes = [x for x in range(start, stop) if not pause <= x < pause + 30]
        return sum(x < 1440 for x in minutes), sum(x >= 1440 for x in minutes)

    count = 0
    for end, first_break, start, pause, same_day in product(
        (1740, 1800, 1890, 1920),
        (1410, 1425, 1440),
        (1260, 1320, 1380),
        (1410, 1430, 1440, 1560),
        (False, True),
    ):
        q = night_case()
        before, worked = parts(1320, end, first_break)
        left, right = parts(start, 1800, pause)
        completed = shift(20260607, 1320, end, [[first_break, first_break + 30]])
        following = shift(20260608, start, 1800, [[pause, pause + 30]])
        q["period"]["shifts"] = [completed]
        q["afterNight"]["plan"] = [completed, following]
        days = [[20260609, right]]
        if same_day:
            days.insert(0, [20260608, left])
        q["period"]["months"][0].update(relief=sum(z for _, z in days), reliefDays=days)
        q["benefits"]["events"] = [sick(days[0][0], len(days), missed=days)]
        r = compute(q)
        check = r["time"]["afterNight"][0]
        assert check["worked"] == worked and check["uncovered"] == (
            0 if same_day else left
        )
        expected = rounded(Fraction(200000 * (right + (left if same_day else 0)), 60))
        assert r["settlements"] == [] and r["previews"][0]["benefits"] == expected
        assert r["previews"][0]["slip"]["worked_minutes"] == before + worked
        count += 1
    return count


if __name__ == "__main__":
    total, split = check_night()
    print(
        total,
        "transition comparisons,",
        split,
        "separate closes,",
        check_sickness(),
        "interrupted leave cases,",
        check_after_night(),
        "certificates after night shifts",
    )
