"""Use normal unittest discovery, then check the actual results in Lean."""
import json
import subprocess
import sys
import unittest

from samples import prepare


class Results(unittest.TextTestResult):
    def __init__(self, *args, **kwargs):
        super().__init__(*args, **kwargs)
        self.passed = []

    def addSuccess(self, test):
        super().addSuccess(test)
        self.passed.append(test.id())


if __name__ == "__main__":
    prepare()  # skipUnless checks the environment at module import time.
    suite = unittest.defaultTestLoader.discover("tests")
    result = unittest.TextTestRunner(verbosity=2, resultclass=Results).run(suite)
    report = dict(run=result.testsRun, passed=result.passed, skipped=len(result.skipped),
                  success=result.wasSuccessful())
    check = subprocess.run(["lean", "--run", "ci/CheckSuite.lean"],
                           input=json.dumps(report), text=True)
    sys.exit(check.returncode or int(not result.wasSuccessful()))
