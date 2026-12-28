import LeanPayrollKZ.Execution

namespace Payroll.Domain
open Lean


private def dayRoutes (routes : List Json) (day : Json) : R (Array Json) := do
  let d ← nat day "date"
  ensure (validDate d)
  let mut found := #[]
  for route in routes do
    if ["department","grade","cost"].all (fun k => has route k && route.getObjValD k == day.getObjValD k) then
      let a ← if has route "start" then nat route "start" else pure 20230101
      let b ← if has route "end" then nat route "end" else pure 20271231
      if a ≤ d && d ≤ b then found := found.push route
  return found

def leaveRoute (j : Json) : R Json := do
  let request := j.getObjValD "request"
  let status ← str request "status"
  if status == "rejected" then
    if request.getObjValD "attendanceRestored" != toJson true then return flagRow "V047" "restoreAttendance"
    return obj [("skip",toJson true)]
  let days ← rows j "days"
  let routes ← rows j "routes"
  let some first := days[0]? | throw "missingLeaveDates"
  let found ← dayRoutes routes first
  if found.size != 1 then return flagRow "F154" "routeReview"
  let route := found[0]!
  let owner ← payText route "owner"
  let info := [("owner",toJson owner)]
  let actor := request.getObjValD "actor"
  let order := request.getObjValD "order"
  if status != "approved" || actor == Json.null || actor == toJson "" || actor == request.getObjValD "person" ||
      (actor != toJson owner && actor != route.getObjValD "deputy") || order == Json.null || order == toJson "" then
    return flagRow "V047" "approvalRequired" info
  for day in days.drop 1 do
    if (← dayRoutes routes day) != found then return flagRow "F154" "routeChanged" info
  return obj [("department",route.getObjValD "department"),("owner",toJson owner)]


def importDecision (j : Json) : R Json := do
  let version ← nat j "version"
  let asOf ← nat j "asOf"
  ensure (version > 0 && validDate asOf)
  let blocked ← field j "blocked" (α := Bool)
  let mut same := false
  let mut code := ""
  if has j "prior" then
    let prior := j.getObjValD "prior"
    let old ← nat prior "version"
    if version < old then code := "staleVersion"
    else if version > old && asOf < (← nat prior "asOf") then code := "staleCutoff"
    else if version == old then
      if (← payText j "checksum") != (← payText prior "checksum") then code := "versionConflict"
      else same := true
  let ok := !blocked && code.isEmpty
  return obj [("code",toJson code),("replay",toJson (same && ok)),("apply",toJson (!same && ok))]

def waiverCheck (j : Json) : R Json := do
  if (← str j "priority") != "P2" then return toJson "nonWaivable"
  if ← field j "locked" (α := Bool) then return toJson "locked"
  return toJson (if (← nat j "until") < (← nat j "today") then "expired" else "")


def ownerVisibility (j : Json) : R Json := do
  let mut people : Std.TreeMap String Bool := {}
  for a in ← rows j "assignments" do
    let p ← payText a "person"
    let scope ← rows a "scope"
    let visible := a.getObjValD "role" == toJson "payroll" &&
      (scope.contains (toJson "*") || scope.contains (a.getObjValD "department"))
    people := people.insert p (people.getD p true && visible)
  return obj (people.toList.map fun (p,v) => (p,toJson v))

def absenceConflict (j : Json) : R Json := do
  let days ← field j "dates" (α := List Nat)
  let occupied ← field j "occupied" (α := List Nat)
  let used ← field j "orderUsed" (α := Bool)
  return toJson (used || days.any (Std.HashSet.ofList occupied).contains)

end Payroll.Domain
