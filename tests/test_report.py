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
