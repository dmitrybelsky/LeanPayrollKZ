"""Run isolated variants through Lean without editing the checkout."""
import json
import os
import shutil
import subprocess
import tempfile
from pathlib import Path

ROOT = Path(__file__).resolve().parents[1]

def sources(entry="Main.lean"):
    """Follow local Lean imports once, in dependency order."""
    seen = set()

    def visit(name):
        if name in seen:
            return
        seen.add(name)
        for line in (ROOT / name).read_text().splitlines():
            if line.startswith("import LeanPayrollKZ"):
                yield from visit(line.split()[1].replace(".", "/") + ".lean")
        yield name

    return list(visit(entry))


MODULES = sources()
CHANGES = [
    ("432500, 8500000, 35", "432500, 8500000, 45", "opvr", 1350000),
    ("1025,1216]", "1025,1217]", "error", "calendarMismatch"),
    ("healthCap * 2", "healthCap * 3", "vosms", 900000),
]


def check_benefits(work):
    # Check the affected module together with its actual boundary tests.
    source = (ROOT / "LeanPayrollKZ/BenefitCore.lean").read_text()
    guards = (ROOT / "tests/Benefits.lean").read_text().removeprefix("import LeanPayrollKZ")
    path = Path(work) / "BenefitVariant.lean"
    changes = [
        ("then 15 else 25", "then 15 else 24"),
        ("ym < 202307", "ym < 202306"),
        ("decide (start ≤ d) && !holiday d", "decide (start ≤ d)"),
        ("then go tail seen", "then go tail ((id, amount) :: seen)"),
    ]
    for old, new in changes:
        if source.count(old) != 1:
            raise ValueError(old)
        path.write_text(source.replace(old, new) + guards)
        proc = subprocess.run(["lake", "env", "lean", path], text=True,
                              capture_output=True, timeout=60)
        errors = proc.stdout + proc.stderr
        if proc.returncode != 1 or "did not evaluate to" not in errors:
            raise RuntimeError(errors)
        print(f"Detected {old} -> {new}")


def main():
    modules = {name: (ROOT / name).read_text() for name in MODULES}
    source = "\n".join(modules.values())
    data = (ROOT / "examples/2026-12.json").read_text()
    with tempfile.TemporaryDirectory() as temp:
        # elan resolves the toolchain from the compiler's cwd, including nested overlays.
        shutil.copyfile(ROOT / "lean-toolchain", Path(temp) / "lean-toolchain")
        check_benefits(temp)
        subprocess.run(["lake", "build", "payroll"], cwd=ROOT, check=True)
        # Preserve private declarations and module initializers. Compile only the
        # changed body into a fresh overlay, then run the original entry point.
        library = ROOT / ".lake/build/lib/lean"
        env = dict(os.environ, LEAN_PATH=str(library))

        def run(change=None, data=data):
            with tempfile.TemporaryDirectory(dir=temp) as folder:
                work = Path(folder)
                if change:
                    old, new = change
                    (name,) = [n for n, src in modules.items() if old in src]
                    path = work / name
                    path.parent.mkdir(parents=True, exist_ok=True)
                    path.write_text(modules[name].replace(old, new))
                    target = path.with_suffix(".olean")
                    for compiled in library.rglob("*.olean"):
                        dest = work / compiled.relative_to(library)
                        if dest != target:
                            dest.parent.mkdir(exist_ok=True, parents=True)
                            dest.symlink_to(compiled)
                    subprocess.run(["lean", "-o", target, path], cwd=work,
                                   env=env, check=True, timeout=90)
                proc = subprocess.run(["lean", "--run", ROOT / "Main.lean"], input=data,
                                      cwd=ROOT, env=dict(env, LEAN_PATH=str(work) if change else str(library)),
                                      capture_output=True, text=True, timeout=60)
                # An edit before a deriving clause can rename generated helpers.
                # Re-elaborate consumers when their cached bytecode names one.
                if change and "unknown declaration" in proc.stderr + proc.stdout:
                    changed = {name}
                    for consumer, body in modules.items():
                        if consumer == "Main.lean" or consumer == name:
                            continue
                        imports = {line.split()[1].replace(".", "/") + ".lean"
                                   for line in body.splitlines() if line.startswith("import LeanPayrollKZ")}
                        if not imports.intersection(changed):
                            continue
                        changed.add(consumer)
                        file = work / consumer
                        file.write_text(body)
                        obj = file.with_suffix(".olean")
                        obj.unlink(missing_ok=True)
                        subprocess.run(["lean", "-o", obj, file], cwd=work, check=True,
                                       env=dict(env, LEAN_PATH=str(work)), timeout=90)
                    proc = subprocess.run(["lean", "--run", ROOT / "Main.lean"], input=data,
                                          env=dict(env, LEAN_PATH=str(work)), cwd=ROOT,
                                          capture_output=True, text=True, timeout=60)
                if proc.returncode:
                    raise RuntimeError(proc.stderr + proc.stdout)
                return json.loads(proc.stdout)

        def reference(raw):
            proc = subprocess.run([ROOT / ".lake/build/bin/payroll"], input=raw, text=True,
                                  capture_output=True, check=True, timeout=10)
            return json.loads(proc.stdout)

        baseline = run()
        if baseline != reference(data):
            raise RuntimeError("module baseline differs from payroll")
        if (baseline["net"], baseline["opvr"], baseline["vosms"]) != (25057500, 1050000, 600000):
            raise RuntimeError(baseline)
        for old, new, key, expected in CHANGES:
            if source.count(old) != 1:
                raise ValueError(old)
            changed = run((old, new))
            if changed.get(key) != expected or baseline.get(key) == expected:
                raise RuntimeError(changed)
            print(f"Detected {old} -> {new} ({key})")

        historical = (ROOT / "examples/2023-01.json").read_text()
        original = reference(historical)
        for old, new, key, expected in [
            ("then 14 else 30", "then 30 else 30", "net", 24795000),
            ("pure (accrued - so)", "pure accrued", "sn", 2508000),
        ]:
            if source.count(old) != 1:
                raise ValueError(old)
            changed = run((old, new), historical)
            if changed.get(key) != expected or original.get(key) == expected:
                raise RuntimeError(changed)
            print(f"Detected {old} -> {new} ({key})")

        for example, old, new, select, expected, wrong in [
            ("methodology/hiring-trip-confirmed", "x.regularExtra + x.excluded", "x.excluded",
             lambda r: r["settlements"][0]["slip"]["gross"], 8600000, 8000000),
            ("inventory", "let applied := min p.opening p.used", "let applied := p.used",
             lambda r: r["items"][0]["applied"], 5000000, 6000000),
            ("career", "t.salary*t.loadBP*actual.length", "t.salary*10000*actual.length",
             lambda r: r["months"][0]["gross"], 15500000, 21000000),
            ("career-leave", 'if a.kind == "once" then', 'if ["once","half"].contains a.kind then',
             lambda r: r["events"][0]["career"]["excluded"][0][0], "once", "half"),
            ("leave-chain", "applied := (step.parent,booked) :: applied",
             "applied := (original.id,booked) :: applied",
             # The order conservation check rejects the wrong parent before a book is issued.
             lambda r: r["error"] if "error" in r else r["jobs"][1]["book"]["deferred"],
             2, "invalidLeaveChain"),
            ("leave-recovery", "let amount := if m.month == c.date/100 then c.balance else 0",
             "let amount := c.balance", lambda r: r.get("error", "ok"), "ok", "invalidLeaveDebt"),
            ("leave-transfer", "let blocked := interval.filter fun d => !recall.any (·.date ≤ d) && !moved.contains d",
             "let blocked := interval.filter fun d => !recall.any (·.date ≤ d)",
             lambda r: r["jobs"][1]["sickness"][0]["gross"], 1000000, 0),
            ("leave-changes", "effective := effective.add (pay load)", "effective := effective.add (pay loadBP)",
             lambda r: r.get("error", "ok"), "ok", "staleLeaveDecision"),
            ("methodology/Q18-sick", "sickLines b a eligible injury missed used priorMinutes change",
             "sickLines b a eligible injury missed used priorMinutes none",
             lambda r: r["jobs"][1]["sickness"][0]["gross"], 1100000, 1000000),
            ("leave-half-2025", "let load := b.loadBP?.getD 10000\n  if rounded then",
             "let load := 10000\n  if rounded then",
             lambda r: r["events"][0]["gross"], 1886932, 3773864),
            ("fund-interest", "365*10000*10000", "366*10000*10000",
             lambda r: r["items"][0]["penalty"], 22500, 22439),
            ("matrix", "if family then amount else wage", "if family then wage else wage",
             lambda r: r["months"][0]["slip"]["opv"], 3700000, 3181000),
            ("family-2025", "if q.date ≥ 20250408 then min income", "if q.date > 20250408 then min income",
             lambda r: r["gross"], 279650000, 376000000),
            ("leave-book", "taken := taken + actual.length", "taken := taken + span.length",
             lambda r: r["available"], 52, 50),
            ("branches", "shareMoney s.vosms gross", "shareMoney s.vosms (gross.reverse)",
             lambda r: r["months"][0]["allocations"][0]["vosms"], 2040000, 1360000),
            ("collection", "2026 => 5085100", "2026 => 5085000",
             lambda r: r["months"][0]["balance"], 5085100, 5085000),
            ("earnings", "included && date < 20260608", "included && date ≤ 20260608",
             lambda r: r["months"][0]["earnings"]["lines"][2]["amount"], 120000, 0),
            ("review-rounding", "min soBase (ceiling - wageBase)", "min soBase (ceiling - s.so * 20)",
             lambda r: r["months"][0]["services"]["so"], 275000, 274900),
            ("review-scale", "threshold - prev.taxable", "threshold - 0",
             lambda r: r["months"][1]["scale"]["upper"], 323750000, 0),
            ("review-student", 'fundFlag choice first last c', 'fundFlag choice last first c',
             lambda r: r["months"][0]["slip"]["vosms"], 0, 600000),
            ("agriculture", "roundRatio (3*s.sn) 10", "roundRatio (7*s.sn) 10",
             lambda r: r["months"][0]["slip"]["sn"], 466200, 1087800),
            ("ext-cn", "then days < 183", "then days ≤ 183",
             lambda r: r["months"][0]["slip"]["ipn"], 6000000, 0),
            ("ext-mixed", "x.fee - opv - vosms - so", "x.fee - opv - vosms",
             lambda r: r["months"][0]["slip"]["ipn"], 83500, 110500),
            ("ext-trip", "serialDay start ≥ 40", "serialDay start > 40",
             lambda r: r["months"][1]["expenses"][1]["exempt"], 0, 2595000),
            ("ext-split", "capBase b.health healthCap", "capBase gross healthCap",
             lambda r: r["months"][0]["slip"]["vosms"], 180000, 600000),
            ("tax-history", "gross + adjustedOut ≤ 25*r.mrp", "gross + adjustedOut < 25*r.mrp",
             lambda r: r["months"][1]["slip"]["ipn"], 31456, 314560),
            ("tax-single", "then 32 else 45", "then 32 else 50",
             lambda r: r["months"][0]["single"]["excess"], 1811300, 1513800),
            ("tax-contract", "contract && !r.legacy then capBase", "contract then capBase",
             lambda r: r["months"][0]["slip"]["so"], 425000, 225000),
            ("tax-hazard", "(harmful * 5)", "(harmful * 4)",
             lambda r: r["months"][0]["oppv"], 1000000, 800000),
            ("transition", "x.date ≥ 20260608", "x.date ≥ 20260607",
             lambda r: r["overtime"], 60, 0),
            ("roster-2023", 'if policy.method == "roster" then roster else []',
             'if policy.method == "balance" then roster else []',
             lambda r: r["events"][0]["gross"], 15400000, 15654545),
            ("sick-at-exit", "dates.filter (· ≤ last)", "dates.filter (· < last)",
             lambda r: r["events"][0]["gross"], 2000000, 1000000),
        ]:
            data = (ROOT / "examples" / (example + ".json")).read_text()
            if source.count(old) != 1 or select(reference(data)) != expected:
                raise ValueError(example)
            if select(run((old, new), data)) != wrong:
                raise RuntimeError(example)
            print(f"Detected {old} -> {new} ({example})")


if __name__ == "__main__":
    main()
