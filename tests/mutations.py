"""Run isolated variants through Lean without editing the checkout."""
import json
import subprocess
import tempfile
from pathlib import Path

ROOT = Path(__file__).resolve().parents[1]
MODULES = [f"LeanPayrollKZ/{name}.lean" for name in
           ("Calendar", "Input", "Core", "Time", "Shifts", "Settlement", "BenefitCore",
            "Average", "BenefitInput", "Benefits")] + ["LeanPayrollKZ.lean", "Main.lean"]
CHANGES = [
    ("if old then 35", "if old then 45", "opvr", 1350000),
    ("1025,1216]", "1025,1217]", "error", "calendarMismatch"),
    ("(20*r.mzp) * 2", "(20*r.mzp) * 3", "vosms", 900000),
]


def main():
    source = "import Std\nimport Lean.Data.Json\n" + "\n".join(
        line for name in MODULES for line in (ROOT / name).read_text().splitlines()
        if not line.startswith("import ")
    )
    data = (ROOT / "examples/2026-12.json").read_text()
    with tempfile.TemporaryDirectory() as temp:
        path = Path(temp) / "Variant.lean"

        def run(text):
            path.write_text(text)
            proc = subprocess.run(["lean", "--run", path], input=data, text=True,
                                  capture_output=True, check=True, timeout=60)
            return json.loads(proc.stdout)

        baseline = run(source)
        if (baseline["net"], baseline["opvr"], baseline["vosms"]) != (25057500, 1050000, 600000):
            raise RuntimeError(baseline)
        for old, new, key, expected in CHANGES:
            if source.count(old) != 1:
                raise ValueError(old)
            changed = run(source.replace(old, new))
            if changed.get(key) != expected or baseline.get(key) == expected:
                raise RuntimeError(changed)
            print(f"Detected {old} -> {new} ({key})")


if __name__ == "__main__":
    main()
