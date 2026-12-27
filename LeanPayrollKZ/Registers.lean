import LeanPayrollKZ.RuleInput

namespace Payroll.Domain
open Lean

private def addMoney (sum part : Json) (fields : List String) (mixed : Bool) : R Json := do
  let mut out := sum
  for k in fields do
    let n : Int ← field part k
    out := out.setObjVal! k (toJson ((← opt sum k (0:Int))+n))
  if mixed then
    let so ← if has part "services" then nat (part.getObjValD "services") "totalSO" else nat part "so"
    out := out.setObjVal! "totalSO" (toJson ((← opt sum "totalSO" (0:Nat))+so))
  return out

def registerTotals (j : Json) : R Json := do
  let fields : List String ← field j "fields"
  let people ← rows j "rows"
  let mixed := people.any (has · "services")
  let mut totals := obj []
  let mut groups := obj [("byDepartment",obj []),("byContract",obj []),("byPeriod",obj [])]
  let mut contracts := #[]
  for row in people do
    let parts ← opt row "allocations" [row]
    let mut summed := obj []
    let mut names := []
    let mut merged : Std.HashMap (String × String) Json := {}
    for part in parts do
      let dept ← str part "department"
      let contract ← str part "contract"
      let period ← str row "period"
      summed ← addMoney summed part fields false
      totals ← addMoney totals part fields mixed
      for (k,v) in [("byDepartment",dept),("byContract",contract),("byPeriod",period)] do
        let group := groups.getObjValD k
        let current ← opt group v (obj [])
        groups := groups.setObjVal! k (group.setObjVal! v (← addMoney current part fields mixed))
      if has row "allocations" then
        let key := (contract,dept)
        if !merged.contains key then names := key::names
        let base := obj [("organization",row.getObjValD "organization"),("person",row.getObjValD "person"),
          ("department",toJson dept),("contract",toJson contract),("period",toJson period),("warnings",row.getObjValD "warnings")]
        merged := merged.insert key (← addMoney (merged.getD key base) part fields false)
    for k in fields do
      ensure ((← opt summed k (0:Int)) == (← field row k (α := Int))) "allocationMismatch"
    if !has row "allocations" then contracts := contracts.push row
    else
      for key in names.reverse do contracts := contracts.push (merged.getD key Json.null)
  return groups.mergeObj (obj [("totals",totals),("contracts",toJson contracts)])

def migrationTotals (j : Json) : R Json := do
  let mut totals := obj []
  for (key,value) in ← fromJson? j (α := List (String × Int)) do
    let current := totals.getObjValD key
    let positive := (← opt current "positive" (0:Int))+max 0 value
    let negative := (← opt current "negative" (0:Int))+min 0 value
    let count := (← opt current "count" (0:Nat))+1
    totals := totals.setObjVal! key (obj [("count",toJson count),("positive",toJson positive),
      ("negative",toJson negative),("net",toJson (positive+negative))])
  return totals

end Payroll.Domain
