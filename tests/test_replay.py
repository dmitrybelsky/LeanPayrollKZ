import copy
import json
import subprocess
import sys
import unittest

from test_payroll import ROOT
from test_period import new_year, period, month, shift


def replay(data):
    run = subprocess.run([sys.executable, ROOT / "app/replay.py"], input=json.dumps(data),
                         text=True, capture_output=True, timeout=20, check=True)
    return json.loads(run.stdout)


def journal():
    p = period()
    p.update(first=20270301, last=20270430, shifts=[shift(20270301), shift(20270401)],
             months=[month(202703, 30000000), month(202704, 30000000)])
    p["opening"].update(taxable=3986000000, tax=398600000, basic=0)
    return dict(original=p, corrections=[dict(id="A1", reason="late pay", month=202703, amount=5000000)])


class Replay(unittest.TestCase):
    def test_T12_replay_progression_and_retry(self):
        data = journal()
        data["corrections"] *= 2
        r = replay(data)
        self.assertEqual(len(r["versions"]), 2)
        initial, updated = r["versions"]
        self.assertEqual(initial["input"], data["original"])
        self.assertEqual(updated["input"]["months"][0]["adjustment"], 5000000)
        self.assertEqual(updated["changes"][0]["gross"], 5000000)
        self.assertEqual(updated["changes"][1]["gross"], 0)
        self.assertGreater(updated["changes"][1]["ipn"], 0)
        self.assertEqual(updated["quarters"], ["2027-Q1", "2027-Q2"])
        self.assertEqual(r["duplicates"], ["A1"])
        self.assertEqual(replay(data), r)

    def test_storno_restores_full_result(self):
        data = journal()
        data["corrections"].append(dict(id="A2", reason="reversal", month=202703, amount=-5000000))
        a,b,c = replay(data)["versions"]
        self.assertEqual(a["result"], c["result"])
        for before,after in zip(b["changes"], c["changes"]):
            for k in ("ipn","opv","net","gross","so","sn","opvr","vosms","oosms"):
                self.assertEqual(before[k], -after[k])

    def test_replacement_shifts_and_reset(self):
        p = new_year()
        entry = dict(id="T1", reason="missing day", shifts=[shift(20261201)] + p["shifts"])
        a,b = replay(dict(original=p, corrections=[entry]))["versions"]
        self.assertEqual(b["changes"][0]["gross"], 1600000)
        self.assertEqual(a["result"]["months"][1], b["result"]["months"][1])

    def test_reject_reused_id_changed_payload_or_negative_gross(self):
        data = journal()
        entry = copy.deepcopy(data["corrections"][0])
        entry["amount"] += 1
        data["corrections"].append(entry)
        self.assertEqual(replay(data), {"error":"conflictingId"})
        entry.update(id="A2", amount=-90000000)
        self.assertEqual(replay(data), {"error":"negativeGross"})
