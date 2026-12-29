import Lean

structure Report where
  run : Nat
  passed : List String
  skipped : Nat
  success : Bool
  deriving Lean.FromJson

def checkSuite (report : Report) (required : List String) : Except String Unit := do
  let passed := Std.HashSet.ofList report.passed
  unless report.success && report.skipped == 0 && report.run == passed.size do
    throw s!"ran {report.run}, distinct passes {passed.size}, skipped {report.skipped}"
  unless report.run ≥ 1630 do
    throw s!"incomplete discovery: {report.run} tests"
  unless (Std.HashSet.ofList required).size == 33 do
    throw "expected the 33 distinct sample tests from Actions #57"
  for name in required do
    unless passed.contains name do throw s!"missing sample test: {name}"

def main : IO Unit := do
  let raw ← (← IO.getStdin).getLine
  let report : Report ← IO.ofExcept (Lean.Json.parse raw >>= Lean.fromJson?)
  let required := (← IO.FS.lines "ci/sample-tests.txt").toList
  IO.ofExcept (checkSuite report required)
  IO.println s!"Lean CI: {report.run} distinct tests passed, 0 skipped, 33/33 sample tests passed"
