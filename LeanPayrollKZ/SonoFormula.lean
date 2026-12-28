import Std.Internal.Rat
import LeanPayrollKZ.Execution

namespace Payroll.Domain
open Lean


open Std.Internal (Rat mkRat)

private structure Atom where
  text : String
  number : Option Rat
  decimal : Bool

private def scalar (v : Rat) (decimal := true) : Atom :=
  ⟨toString v, some v, decimal⟩

private def comparison (op : String) (eq lt : Bool) : R Atom := do
  let yes ← match op with
    | "=" => pure eq
    | "<>" => pure (!eq)
    | "<" => pure lt
    | ">" => pure (!eq && !lt)
    | "<=" => pure (eq || lt)
    | ">=" => pure (!lt)
    | _ => throw "unknownOperator"
  return scalar (if yes then 1 else 0) false

private def ratioOf (j : Json) : R Rat := do
  let (n,d) ← fromJson? j (α := Int × Nat)
  ensure (d > 0) "numericType"
  return mkRat n d

-- Binding may fail on a branch that is never evaluated. Preserve short-circuiting.
private def evaluateSono (node : Json) : Nat → R Atom
  | 0 => throw "formulaDepth"
  | fuel+1 => do
    if has node "error" then throw (← str node "error")
    if has node "sum" then
      let mut total : Rat := 0
      for v in ← rows node "sum" do total := total + (← ratioOf v)
      return scalar total
    if !has node "op" then
      let n ← if has node "ratio" then some <$> ratioOf (node.getObjValD "ratio") else pure none
      return ⟨← str node "text", n, ← opt node "decimal" false⟩
    let op ← str node "op"
    let a ← evaluateSono (node.getObjValD "a") fuel
    if op == "*" && (a.text == "0" || a.text.isEmpty || (a.decimal && a.number == some 0)) then
      return scalar 0
    let b ← evaluateSono (node.getObjValD "b") fuel
    if ← opt node "strings" false then
      return ← comparison op (a.text == b.text) (a.text < b.text)
    let some x := a.number | throw "numericType"
    let some y := b.number | throw "numericType"
    match op with
    | "+" => return scalar (x + y)
    | "-" => return scalar (x - y)
    | "*" => return scalar (x * y)
    | "/" =>
      ensure (y.num != 0) "numericType"
      return scalar (x / y)
    | _ => comparison op (x == y) (x < y)

private def runSono (item : Json) : R Json := do
  let mut yes := true
  if has item "condition" then
    let some c := (← evaluateSono (item.getObjValD "condition") 128).number | throw "numericType"
    yes := c.num != 0
  let node := item.getObjValD (if yes then "yes" else "no")
  if node == Json.null then return Json.null
  let result ← evaluateSono node 128
  if result.decimal && has item "scale" then
    let scale ← nat item "scale"
    ensure (scale ≤ 28) "numericType"
    let some v := result.number | throw "numericType"
    return obj [("scaled",toJson (roundSigned (v.num * 10^scale) v.den))]
  if result.decimal && has item "aggregate" then
    let some v := result.number | throw "numericType"
    return obj [("ratio",toJson (v.num,v.den))]
  return obj [("text",toJson result.text)]

def sonoEval (j : Json) : R Json := do
  return toJson ((← rows j "items").map fun item =>
    match runSono item with
    | .ok answer => answer
    | .error reason => obj [("error",toJson reason)])


def sonoPeriod (j : Json) : R Json := do
  let year ← nat j "year"
  let quarter ← nat j "quarter"
  ensure (1 ≤ quarter && quarter ≤ 4)
  let forms ← field j "forms" (α := List String)
  let mut errors := #[]
  let mut warnings := #[]
  if quarter != 4 && !(← field j "final" (α := Bool)) then
    for (form,first) in [("05",2025),("06",2026)] do
      if year ≥ first && forms.contains form then
        errors := errors.push (obj [("rule",toJson "annualOnly"),("form",toJson form)])
  if year == 2023 then
    for form in ← rows j "opvr" do
      errors := errors.push (obj [("rule",toJson "opvrBefore2024"),("form",form)])
    if quarter == 1 && (forms.contains "06" || (← field j "single" (α := Bool))) then
      warnings := warnings.push "firstSingleEditionReview"
  if year == 2026 then warnings := warnings.push "legacy2026"
  return obj [("warnings",toJson warnings),("errors",toJson errors)]

end Payroll.Domain
