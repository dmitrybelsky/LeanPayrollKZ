"""Independent reference arithmetic at the public JSON-lines boundary."""

import calendar
from datetime import date, timedelta
from fractions import Fraction
import json
from random import Random
import subprocess
import unittest

from test_payroll import ROOT


def batch(requests):
    stream = "".join(json.dumps(q) + "\n" for q in requests)
    p = subprocess.run(
        [ROOT / ".lake/build/bin/payroll", "--lines"],
        input=stream,
        text=True,
        capture_output=True,
        timeout=40,
        check=True,
    )
    replies = [json.loads(line) for line in p.stdout.splitlines()]
    if len(replies) != len(requests):
        raise AssertionError((len(replies), len(requests)))
    return replies


def request(op, data):
    return dict(mode="rules", op=op, data=data)


def nearest(v):
    return int(v + Fraction(1, 2)) if v >= 0 else int(v - Fraction(1, 2))


def stamp(d):
    return d.year * 10000 + d.month * 100 + d.day


class Reference(unittest.TestCase):
    def test_stream_failure_is_local_and_rounding_is_symmetric(self):
        values = [Fraction(n, d) for n in range(-100, 101) for d in (1, 2, 7, 60, 100)]
        qs = [request("round", [v.numerator, v.denominator]) for v in values]
        replies = batch([request("round", [9, 0]), request("round", [True, 2]), *qs])
        self.assertEqual(replies[0], dict(error="zeroDenominator"))
        self.assertIn("error", replies[1])
        self.assertEqual([x["result"] for x in replies[2:]], list(map(nearest, values)))

    def test_interval_reference(self):
        rng = Random(230627)
        queries, expected = [], []
        for year in range(2023, 2028):
            for i in range(100):
                month = rng.randint(1, 12)
                day = date(
                    year, month, calendar.monthrange(year, month)[1] if i % 2 else 15
                )
                start = rng.randrange(1440)
                stop = start + rng.randint(10, 1440)
                a, b, c, d = sorted(rng.sample(range(start + 1, stop), 4))
                shift = dict(
                    id="S",
                    date=stamp(day),
                    start=start,
                    end=stop,
                    breaks=[[c, d], [a, b]],
                )
                extra = 0
                if day == date(2024, 2, 29) and stop >= 1440:
                    extra = (0, 25, 60)[i % 3]
                    shift["rollbackMinutes"] = extra
                absence = dict(date=stamp(day), start=100, end=200)
                points = (
                    set(range(start, stop))
                    - set(range(a, b))
                    - set(range(c, d))
                    - set(range(100, 200))
                )
                result = []
                for offset in (0, 1):
                    cur = day + timedelta(days=offset)
                    part = [x % 1440 for x in points if x // 1440 == offset]
                    if offset == 0:
                        part.extend(range(1380, 1380 + extra))
                    if part:
                        result.append(
                            (
                                stamp(cur),
                                len(part),
                                sum(t < 360 or t >= 1320 for t in part),
                            )
                        )
                queries.append(
                    request(
                        "attendance",
                        dict(
                            month=stamp(day) // 100,
                            first=year * 10000 + 101,
                            last=year * 10000 + 1231,
                            plan=[shift],
                            actual=[shift],
                            absent=[absence],
                            inferred=True,
                        ),
                    )
                )
                expected.append(result)
        for q, reply, ref in zip(queries, batch(queries), expected, strict=True):
            x = reply["result"]
            self.assertEqual(
                [(v["date"], v["minutes"], v["night"]) for v in x["lines"]],
                [line for line in ref if line[0] // 100 == q["data"]["month"]],
                q,
            )
            self.assertEqual(
                x["norm"],
                sum(n for day, n, _ in ref if day // 100 == q["data"]["month"]),
            )
            self.assertEqual(x["deviation"], 0)
            paid = sum(
                t["stop"] - t["start"] - sum(b - a for a, b in t["breaks"])
                + t.get("rollbackMinutes", 0)
                for t in x["shifts"]
            )
            self.assertEqual(paid, sum(n for d, n, _ in ref), q)

    def test_price_reference_mixed_tariffs(self):
        rng = Random(451)
        lines, expected = [], []
        accrued = total = Fraction()
        for i in range(400):
            minutes = rng.randint(1, 1440)
            special = rng.choice((0, minutes))
            night = rng.randrange(minutes + 1)
            value = rng.randrange(10**8)
            item = dict(units=rng.randrange(12), date=20240101, end=1440)
            if i % 4 == 0:
                rate = dict(hour=value)
                price = Fraction(value * minutes, 60)
            elif i % 4 == 1:
                rate = dict(monthly=value, loadBP=7500, norm=9911)
                price = Fraction(value * minutes * 3, 9911 * 4)
            elif i % 4 == 2:
                rate = dict(daily=value, standard=480)
                price = Fraction(value * minutes, 480)
            else:
                rate = dict(piece=value, premiumHour=236111)
                price = Fraction(value * item["units"])
            per_minute = (
                Fraction(rate["premiumHour"], 60)
                if "premiumHour" in rate
                else price / minutes
            )
            premium = per_minute * (special + night + 2 * min(special, night)) / 2
            base = nearest(accrued + price) - nearest(accrued)
            expected.append(
                (base, nearest(total + price + premium) - nearest(total) - base)
            )
            accrued += price
            total += price + premium
            lines.append(
                dict(
                    item=item,
                    date=item["date"],
                    rate=rate,
                    minutes=minutes,
                    night=night,
                    special=special,
                )
            )
        result = batch([request("price", lines)])[0]["result"]
        self.assertEqual([(r["base"], r["premium"]) for r in result], expected)

    def test_service_five_year_boundary_and_unpaid_zero(self):
        job = dict(
            person="P",
            contract="C",
            id="job",
            date=20230101,
            through=20230101,
            scale=[dict(years=5, when="anniversary", bp=300)],
            appliedBP=0,
        )
        q = dict(
            career=[job], previous=[dict(start=20180101, end=20221231)], asOf=20230101
        )
        responses = batch(
            [
                request("service", q),
                request("cashflow", dict(net=0, ipn=0, opv=0, events=[])),
            ]
        )
        self.assertEqual(responses[0]["result"]["issues"][0]["effective"], 20230101)
        self.assertEqual(responses[1]["result"]["account"]["balance"], 0)

    def test_bridge_timeout_and_restart(self):
        # The client must discard a late reply before accepting the next request.
        program = """
import subprocess
import sys
from unittest.mock import patch
from lean_bridge import run
from subprocess import TimeoutExpired
popen = subprocess.Popen
def stalled(args,**kwargs):
    return popen([sys.executable,"-c","import time;time.sleep(10)"],**kwargs)
request = {"mode":"rules","op":"round","data":[-5,2]}
try:
    with patch("lean_bridge.subprocess.Popen",stalled):
        run(request, timeout=0.1)
except TimeoutExpired:
    pass
else:
    raise AssertionError("timeout not enforced")
assert run(dict(request,data=[5,2])) == {"result":3}
"""
        import sys

        p = subprocess.run(
            [sys.executable, "-c", program],
            cwd=ROOT / "app",
            text=True,
            capture_output=True,
            timeout=10,
        )
        self.assertEqual(p.returncode, 0, p.stderr)
