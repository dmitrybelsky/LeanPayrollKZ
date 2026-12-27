import LeanPayrollKZ.RuleInput
import LeanPayrollKZ.LeaveRights
namespace Payroll.Domain
open Lean

def controlSpans (j : Json) : R Json := do
  let month ← nat j "month"
  let start := month*100+1
  ensure (validDate start) "date"
  let nextMonth := anniversary start 1
  let first := (Staff.serial start + 1)*1440
  let boundary := (Staff.serial nextMonth + 1)*1440
  let mut points := []
  for xs in ← field j "intervals" (α := List (List Nat)) do
    let [d,a,b] := xs | throw "shift"
    ensure (d == nextMonth || validDate d) "date"
    ensure (a < 1440 && a < b && b ≤ a+1440) "shift"
    let origin := (Staff.serial d + 1)*1440
    points := (origin+a,origin+b)::points
  let mut tailLimit := boundary
  let mut merged := []
  let mut duplicated := 0
  let mut outside := false
  for (a,b) in points.mergeSort (fun x y => x.1 < y.1 || (x.1 == y.1 && x.2 ≤ y.2)) do
    if a < first then outside := true
    else if a ≥ boundary then
      if a != boundary || b > tailLimit then outside := true
    else if b == boundary then tailLimit := a+1440
    match merged with
    | (l,r)::rest =>
      if a > r then merged := (a,b)::merged
      else
        duplicated := duplicated + (min b r - a)
        merged := (l,max b r)::rest
    | [] => merged := [(a,b)]
  let prior ← opt j "prior" (0:Nat)
  let overlap := (merged.map fun (a,b) => min b prior - a).sum
  return obj [("duplicate",toJson duplicated),("outside",toJson outside),("merged",toJson merged.reverse),
    ("overlap",toJson overlap),("through",toJson (max prior (merged.head?.map Prod.snd |>.getD 0)))]

def schedulePlan (j : Json) : R Json := do
  let ym ← nat j "month"
  let start := ym*100+1
  ensure (validDate start)
  let first ← nat j "first"
  let last ← nat j "last"
  let mut plan ← opt j "plan" ([] : List Json)
  let calendar := j.getObjValD "calendar"
  let cycle := j.getObjValD "cycle"
  let mut dates := allDates.filter fun d => d/100 == ym
  if has j "cycle" then dates := Staff.pred start :: dates
  let mut warnings := #[]
  for d in dates do
    if d < first || d > last then continue
    let id := toJson ("plan-" ++ toString d)
    if has j "calendar" then
      let w ← nat calendar "week"
      let h ← nat calendar "hours"
      ensure (validSchedule w h)
      let n := dayNorm d w h
      if n > 0 then
        let bs : List (Nat × Nat) ← opt calendar "breaks" []
        let a ← nat calendar "start"
        let b := a+n+(bs.map fun (l,r) => r-l).sum
        plan := obj [("date",toJson d),("id",id),("start",toJson a),("end",toJson b),("breaks",toJson bs)]::plan
    if has j "cycle" then
      let anchor ← Staff.dateField cycle "anchor"
      if d < anchor then continue
      let choices ← rows cycle "days"
      ensure (!choices.isEmpty)
      let x := choices[(Staff.distance anchor d)%choices.length]!
      if x == Json.null then continue
      ensure x.getObj?.isOk
      plan := ((x.setObjVal! "id" id).setObjVal! "date" (toJson d))::plan
  if has j "calendar" || has j "cycle" then plan := plan.reverse
  for swap in ← opt j "swaps" ([] : List Json) do
    let a ← Staff.dateField swap "source"
    let b ← Staff.dateField swap "target"
    let isSource := fun (x : Json) => x.getObjValD "date" == toJson a
    if swap.getObjValD "approved" != toJson true || !provided swap "order" ||
        (plan.filter isSource).length != 1 || plan.any (fun x => x.getObjValD "date" == toJson b) ||
        b < first || b > last || b/100 != ym then
      warnings := warnings.push a
      continue
    plan := plan.map fun x => if isSource x then
        (x.setObjVal! "date" (toJson b)).setObjVal! "swap" (swap.getObjValD "order")
      else x
  return obj [("plan",toJson plan),("warnings",toJson warnings)]

def dayType (j : Json) : R Json := do
  let d ← nat j "date"
  let week ← nat j "week"
  let hours ← nat j "hours"
  let schedule ← str j "schedule"
  let off : List Nat ← field j "offDays"
  ensure (validDate d && validSchedule week hours && ["standard","roster"].contains schedule)
  return toJson (holiday d || mandatoryOff d ||
    (if schedule == "standard" then dayNorm d week hours == 0 else off.contains d))

def workLimits (j : Json) : R Json := do
  let norms : List (Nat × Nat) ← field j "norms"
  let lines ← rows j "lines"
  let expected ← nat j "expected"
  let planned : Bool ← field j "planned"
  let limits ← j.getObjVal? "limits"
  let mut worked : Std.TreeMap Nat Nat := {}
  for line in lines do
    let d ← nat line "date"
    worked := worked.insert d (worked.getD d 0 + (← nat line "minutes"))
  let total := (worked.toList.map Prod.snd).sum
  let shortfall := if planned then (norms.map fun (d,n) => n - worked.getD d 0).sum else expected-total
  let mut overtime := 0
  let mut days := #[]
  for (d,n) in worked.toList do
    let extra := n - (norms.lookup d).getD 0
    overtime := overtime + extra
    let allowed ← opt limits "day" extra
    if extra > allowed then days := days.push (d,extra-allowed)
  if !planned then overtime := total-expected
  let month := overtime - (← opt limits "month" overtime)
  return obj [("shortfall",toJson shortfall),("days",toJson days),("month",toJson month)]

end Payroll.Domain
