import LeanPayrollKZ.RuleInput
import LeanPayrollKZ.Staff
namespace Payroll.Domain
open Lean

def provided (x : Json) (key : String) : Bool :=
  let v := x.getObjValD key
  ![Json.null,toJson false,toJson "",toJson 0,toJson ([] : List Nat),obj []].contains v

private def denied (code reason : String) :=
  obj [("rule",toJson code),("errorCode",toJson reason)]

def leaveRights (j : Json) : R Json := do
  let r ← j.getObjVal? "request"
  let a ← nat r "start"
  let requested ← nat r "end"
  let asOf ← nat j "asOf"
  let b := min requested asOf
  ensure (validDate a && validDate requested && validDate asOf && a ≤ b)
  let k ← str r "kind"
  ensure (["annual","additional","sick","trip","care","social","unpaid","study","maternity",
    "publicDuty","absence","shelter","screening","family"].contains k)
  let mut dates := allDates.filter fun d => a ≤ d && d ≤ b
  let mut unpaid := []
  let mut warning := ""
  let mut compensation := 0
  let mut recalled := false
  if k == "care" then
    let birth ← Staff.dateField r "birth"
    if a < birth || b ≥ Staff.annualDate birth 3 || !provided r "proof" then return denied "F007" "careAge"
  if k == "shelter" && (a < 20240616 || dates.length > 30 || !provided r "agreement" || !provided r "notice") then
    return denied "F085" "outsideStatutoryWindow"
  if k == "family" && (dates.length > 5 || !provided r "notice") then return denied "F085" "familyReview"
  if k == "screening" then
    if has r "workingDates" then
      let actual : List Nat ← field r "workingDates"
      dates := dates.filter actual.contains
    else dates := dates.filter fun d => dayNorm d 5 40 > 0
    if dates.isEmpty then return denied "F007" "screeningLimit"
    for y in (dates.map (· / 10000)).eraseDups do
      let n := (dates.filter fun d => d/10000 == y).length
      let previous ← opt (j.getObjValD "screenings") (toString y) 0
      if n+previous > 3 then return denied "F007" "screeningLimit"
  if k == "annual" || k == "additional" then
    if (← opt j "secondary" false) then
      let main := r.getObjValD "mainLeave"
      if main.getObjValD "start" != toJson a || !provided main "document" then return denied "F007" "mainLeaveEvidence"
      let last ← Staff.dateField main "end"
      if last < a then return denied "F007" "mainLeaveEvidence"
      if main.getObjValD "unpaidRequested" == toJson true && last > requested then
        ensure (validDate last)
        unpaid := allDates.filter fun d => requested < d && d ≤ last
    dates := dates.filter fun d => !holiday d
    ensure (!dates.isEmpty)
    if provided r "recall" then
      let recall := r.getObjValD "recall"
      let d ← Staff.dateField recall "date"
      if d ≤ asOf then
        let profile := j.getObjValD "profile"
        let role := j.getObjValD "role"
        let decision := recall.getObjValD "decision"
        let adult ← if provided profile "birth" then do
            pure (decide (Staff.annualDate (← Staff.dateField profile "birth") 18 ≤ d))
          else pure false
        if d ≤ a || d > b || !adult || provided profile "pregnancyCertificate" ||
            ["hazard","heavy","dangerous"].any (provided role) ||
            !["need","consent","order"].all (provided recall) ||
            !(decision == toJson "carry" || (decision == toJson "pay" && provided recall "agreement")) then
          warning := "recallForbidden"
        else
          recalled := true
          if decision == toJson "pay" then compensation := (dates.filter (· ≥ d)).length
          dates := dates.filter (· < d)
  return obj [("dates",toJson dates),("unpaid",toJson unpaid),("compensation",toJson compensation),
    ("warning",toJson warning),("recalled",toJson recalled)]

def leaveUse (j : Json) : R Json := do
  let a ← j.getObjVal? "account"
  let opening : Int ← field a "opening"
  let accrued ← nat a "accrued"
  let used ← opt a "used" (0:Nat)
  let n ← nat j "days"
  let total := n + (← nat j "compensation")
  let balance := opening + accrued - used
  let excess := if (← opt j "advance" false) then 0 else total - balance.toNat
  if excess > 0 then return obj [("excess",toJson excess)]
  return obj [("remaining",toJson (balance-total)),("used",toJson (used+total))]

def leaveSchedule (j : Json) : R Json := do
  let first ← nat j "start"
  let last ← nat j "end"
  let cutoff ← nat j "asOf"
  ensure (validDate first && validDate last && validDate cutoff && first ≤ last)
  let dates : List Nat ← field j "dates"
  ensure (dates.all validDate)
  let actual := dates.eraseDups
  let planned := allDates.filter fun d => first ≤ d && d ≤ last && !holiday d
  let pending := planned.filter fun d => !actual.contains d
  return obj [("planned",toJson planned.length),("taken",toJson actual.length),
    ("deferred",toJson (pending.filter (· ≤ cutoff)).length),
    ("upcoming",toJson (planned.filter (· > cutoff)).length),
    ("outside",toJson (actual.filter (fun d => !planned.contains d)).length)]

def staffing (j : Json) : R Json := do
  let mut occupancy : Std.HashMap String Nat := {}
  for a in ← rows j "active" do
    let id ← str a "position"
    let fte ← nat a "fte"
    ensure (0 < fte && fte ≤ 10000)
    occupancy := occupancy.insert id (occupancy.getD id 0 + fte)
  let mut result := #[]
  for p in ← rows j "positions" do
    let occupied := occupancy.getD (← str p "id") 0
    let vacant := Int.ofNat (← nat p "capacity") - occupied
    result := result.push (obj [("occupied",toJson occupied),("vacant",toJson vacant)])
  return toJson result

end Payroll.Domain
