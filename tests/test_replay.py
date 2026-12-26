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

    def test_duplicate_id_is_type_sensitive(self):
        data = journal()
        item = dict(id="R1", reason="replacement", shifts=[shift(20270301, 0, 300, [])])
        altered = copy.deepcopy(item)
        altered["shifts"][0]["start"] = False
        data["corrections"] = [item, altered]
        self.assertEqual(replay(data).get("error"), "conflictingId")

    def test_empty_reason_or_fraction(self):
        for field,value in [("reason", "   "), ("amount", 0.5), ("amount", True), ("amount", 0)]:
            data = journal()
            data["corrections"][0][field] = value
            self.assertEqual(replay(data).get("error"), "invalidInput")

    def test_example_delta_report(self):
        raw = (ROOT / "examples/corrections.json").read_text()
        proc = subprocess.run([sys.executable, ROOT / "app/replay.py", "--html"], input=raw,
                              text=True, capture_output=True, timeout=20, check=True)
        for text in ["<table>", "Доплата за март", "2027-Q2", "38 725", "−1 325", "5 275"]:
            self.assertIn(text, proc.stdout)

    def test_second_change_keeps_prior_history(self):
        data = journal()
        data["corrections"].append(dict(id="A2", reason="April", month=202704, amount=50000))
        a,b,c = replay(data)["versions"]
        for version in [a,b,c]:
            self.assertEqual(version["input"]["opening"], data["original"]["opening"])
        march, april = c["result"]["months"]
        self.assertEqual(march, b["result"]["months"][0])
        self.assertEqual(april["opening"], march["slip"]["closing"])
        self.assertEqual(c["changes"][0]["ipn"], 0)
        self.assertEqual(c["quarters"], ["2027-Q2"])

    def test_historical_boundary(self):
        p = period()
        p.update(first=20260607, last=20260630, months=[month(202606,30000000)],
                 shifts=[shift(20260608)], opening=dict(taxable=0, tax=0, basic=0, unused=0))
        data = dict(original=p, corrections=[])
        self.assertEqual(replay(data), {"error":"historicalRulesRequired"})
        p["first"] += 1
        self.assertEqual(len(replay(data)["versions"]), 1)
