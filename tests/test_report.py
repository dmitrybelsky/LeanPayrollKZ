import json
import subprocess
import sys
import unittest

from test_payroll import ROOT, facts


def report(raw):
    return subprocess.run([sys.executable, ROOT / "app/report.py"], input=raw,
                          text=True, capture_output=True, timeout=10)


class Report(unittest.TestCase):
    def test_slip(self):
        result = report(json.dumps(facts()))
        self.assertEqual(result.returncode, 0, result.stderr)
        for text in ["250 575", "348 840", "2026-12", "kz-2026-v1", "176", "ИПН",
                     "134 250", "129 750", "147 675", "ОПВР", "ст. 441"]:
            self.assertIn(text, result.stdout)

    def test_no_output_on_error(self):
        raw = json.dumps(facts())
        for bad, reason in [(raw.replace('"day": 1,', '"day": 9, "day": 1,'), "invalidInput"),
                            (raw.replace('"disputes": []', '"disputes": ["K26"]'), "K26"),
                            ("{", "invalidInput")]:
            result = report(bad)
            self.assertNotEqual(result.returncode, 0)
            self.assertEqual(result.stdout, "")
            self.assertIn(reason, result.stderr)

    def test_shift_details_and_review(self):
        from test_period import new_year, period
        r = report(json.dumps(new_year()))
        self.assertEqual(r.returncode, 0, r.stderr)
        for item in ["2026-12", "2027-01", "300", "Ночные", "Праздничные", "30 000", "6 000"]:
            self.assertIn(item, r.stdout)
        p = period()
        p["shifts"][0]["stop"] += 121
        r = report(json.dumps(p))
        self.assertIn("dailyOvertimeReview", r.stdout)
        self.assertIn("провер", r.stdout)

    def test_calendar_report(self):
        r = report(json.dumps(dict(mode="calendar",year=2027,week=5,hours=36)))
        self.assertEqual(r.returncode, 0)
        for word in ("2027", "1778:24", "247", "Июль", "Декабрь", "07:12"):
            self.assertIn(word, r.stdout)

    def test_final_settlement(self):
        from test_benefits import request, term, account
        p=request(term())
        p["account"]=account(20000000)
        p["account"]["months"][0]["advances"]=[["payment",5000000]]
        result=report(json.dumps(p))
        self.assertEqual(result.returncode, 0, result.stderr)
        for text in ["Увольнение", "23.12.2026", "50 000", "Авансы", "К выдаче", "250 000", "10 000"]:
            self.assertIn(text,result.stdout)
