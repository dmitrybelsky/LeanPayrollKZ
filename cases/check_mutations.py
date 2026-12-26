"""Run the baseline and deliberately broken copies with Lean 4.19.0."""
import os
from pathlib import Path
import subprocess
from tempfile import TemporaryDirectory

CHANGES = [
    ("K37", "20260828, 20260831", "20260828, 20260901"),
    ("K39", "60000 * 3", "60000 * 2"),
    ("K42", "m < 360", "m ≤ 360"),
    ("K42", "1320 ≤ m", "1320 < m"),
    ("K46", "15 * (income", "10 * (income"),
    ("K48", "min (50 * minimum)", "min (51 * minimum)"),
    ("K45", "revs == List.range revs.length", "true"),
    ("K11", "4 * 225000 <", "4 * 225000 >"),
]


def main():
    source = Path(__file__).with_name("Checks.lean")
    text = source.read_text(encoding="utf-8")
    lean = os.environ.get("LEAN", "lean")
    subprocess.run([lean, str(source)], check=True)
    with TemporaryDirectory() as work:
        for num, (case, old, new) in enumerate(CHANGES):
            if text.count(old) != 1:
                raise ValueError(f"{case} needs exactly one target for {old!r}")
            copy = Path(work) / f"Mutation{num}.lean"
            copy.write_text(text.replace(old, new), encoding="utf-8")
            run = subprocess.run([lean, str(copy)], capture_output=True, text=True)
            log = run.stdout + run.stderr
            if run.returncode != 1 or not any(
                marker in log for marker in ("is false", "unsolved goals", "evaluates to false")
            ):
                raise RuntimeError(f"{case} unexpected Lean result\n{log}")
            print(f"{case} detected {old!r} -> {new!r}")


if __name__ == "__main__":
    main()
