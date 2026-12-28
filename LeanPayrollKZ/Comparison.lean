import LeanPayrollKZ.Execution

namespace Payroll.Domain
open Lean


-- A covered subset and a fully evidenced reconciliation are separate claims.
def chainMatch (j : Json) : R Json := do
  let payroll ← str j "payroll"
  let summary ← str j "summary"
  let declaration ← str j "declaration"
  let different := [payroll,summary,declaration,← str j "carry"].contains "different"
  let unchecked ← rows j "unchecked"
  let required ← rows j "requiredMetrics"
  let codes ← field j "required" (α := List String)
  let coverage := j.getObjValD "coverage"
  let yes := fun k => field j k (α := Bool)
  let comparable := !different && (← nat j "payrollCount") > 0 && (← nat j "summaryCount") > 0 &&
    !required.any unchecked.contains && (← yes "movements") && coverage.getObj?.isOk &&
    !(← yes "sourceIssues") && !(← yes "unsupported") && !(← yes "missing")
  let matched := comparable && !(← yes "missingSections")
  let applicable := comparable && !(← yes "conflicts") && !(← yes "unconfirmed") &&
    !codes.isEmpty && codes.all (fun k => coverage.getObjValD k == toJson "matchedCells")
  let complete := matched && applicable && (← rows j "warnings").isEmpty &&
    payroll == "matched" && summary == "matched" && declaration == "matchedCells"
  return obj [("status",toJson (if different then "different" else if complete then "matched" else "review")),
    ("computedCellsMatch",toJson matched),("applicableSectionsMatch",toJson applicable),
    ("endToEnd",toJson complete),("filingVerified",toJson false)]


private def zupKeys := ["organization","department","person","contract","period"]

private def zupIndex (rs : List Json) (duplicate : String) : R (Std.TreeMap (List String) Json) := do
  let mut index : Std.TreeMap (List String) Json := {}
  for r in rs do
    let k ← zupKeys.mapM (str r)
    ensure (!index.contains k) duplicate
    index := index.insert k r
  return index

def zupMatch (j : Json) : R Json := do
  let actual ← rows j "actual"
  ensure (!actual.isEmpty) "emptyReconciliation"
  let external ← rows j "external"
  if has j "expectedRows" then
    let mut total : Int := 0
    for r in external do total := total + (← field r "gross" (α := Int))
    ensure (external.length == (← nat j "expectedRows") &&
      total == (← field j "expectedGross" (α := Int))) "controlTotalMismatch"
  let a ← zupIndex actual "duplicateLean"
  let b ← zupIndex external "duplicateZup"
  let labels ← field j "labels" (α := List String)
  let fields ← field j "fields" (α := List String)
  let core ← field j "core" (α := List String)
  let trip ← field j "trip" (α := List String)
  let mut diffs := #[]
  ensure (!core.isEmpty && core.all labels.contains && fields.eraseDups == fields &&
    fields.all labels.contains) "invalidComparisonScope"
  let mut incomplete := Std.HashSet.emptyWithCapacity (α := String)
  let mut compared := 0
  for key in Std.TreeSet.ofList (a.keys ++ b.keys) do
    let id := zupKeys.zip (key.map toJson)
    let some x := a.get? key | do
      diffs := diffs.push (obj (("field",toJson "missingLean") :: id))
      continue
    let some y := b.get? key | do
      diffs := diffs.push (obj (("field",toJson "missingZup") :: id))
      continue
    let mut complete := true
    for k in labels.filter fields.contains do
      let value := if k != "totalSO" then x.getObjValD k else
        if has x "services" then (x.getObjValD "services").getObjValD k else x.getObjValD "so"
      let control := y.getObjValD k
      ensure (value == Json.null || value.getInt?.isOk) "invalidLeanAmount"
      if (core.contains k || k == "totalSO") && (value == Json.null || control == Json.null) then
        incomplete := incomplete.insert k
        complete := false
      if value != control then
        let delta ← if value == Json.null || control == Json.null then pure Json.null
          else pure (toJson ((← control.getInt?) - (← value.getInt?)))
        diffs := diffs.push (obj ([("field",toJson k),("lean",value),("zup",control),("delta",delta)] ++ id))
    if complete then compared := compared + 1
  let mixed := actual.any (fun r => has r "services")
  let trips := actual.any (fun r => has r "tripMinutes")
  let unchecked := labels.filter fun k => incomplete.contains k || !fields.contains k && (k != "totalSO" || mixed) && (!trip.contains k || trips)
  let status := if !diffs.isEmpty then "different" else
    if unchecked.any core.contains || unchecked.contains "totalSO" then "partial" else "matched"
  return obj [("differences",toJson diffs),("checked",toJson (fields.filter fun k => !incomplete.contains k)),("unchecked",toJson unchecked),
    ("compared",toJson compared),("controlRows",toJson b.size),("status",toJson status)]

end Payroll.Domain
