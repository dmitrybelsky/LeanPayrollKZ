import LeanPayrollKZ.Average
import LeanPayrollKZ.Allocation

namespace Payroll
open Lean

structure Terms where
  date : Nat
  document : String
  evidence? : Option String
  reason : String
  position : String
  department : String
  week : Nat
  hours : Nat
  loadBP : Nat
  salary : Nat
  deriving FromJson, ToJson

structure Award where
  id : String
  document : String
  kind : String
  first : Nat
  accrued : Nat
  paid? : Option Nat
  amount : Nat
  category : String
  deriving FromJson, ToJson

structure Career where
  mode : String
  contract : String
  through : Nat
  confirmed : Bool
  comparability? : Option String
  changes : List Terms
  absences : List Nat
  awards : List Award
  deriving FromJson, ToJson

structure CareerMonth where
  month : Nat
  worked : Nat
  norm : Nat
  workedMinuteBP : Nat
  normMinuteBP : Nat
  wages : Nat
  awards : List Award
  gross : Nat
  contracts : List ContractShare
  terms : List Terms
  deriving ToJson

def CareerMonth.basicPay (m : CareerMonth) : Nat :=
  m.wages + ((m.awards.filter (·.kind == "allowance")).map (·.amount)).sum

private def careerMonth (q : Career) (ym : Nat) : Except String CareerMonth := do
  let first := ym*100+1
  let last := ym*100+((monthLengths (ym/100))[ym%100-1]?).getD 0
  let dates := (List.range (last-first+1)).map (first+·)
  let awards := q.awards.filter (·.accrued/100 == ym)
  let mut parts := []
  let mut terms := []
  let mut worked := 0
  let mut norm := 0
  let mut minutes := 0
  let mut planned := 0
  let mut num := 0
  let mut den := 1
  for (t,stopAt) in q.changes.zip ((q.changes.drop 1).map (·.date) ++ [last+1]) do
    let start := max t.date first
    let stop := min last (stopAt-1)
    if start > stop then continue
    let work := dates.filter fun d => dayNorm d t.week t.hours > 0
    let active := work.filter fun d => start ≤ d && d ≤ stop
    let actual := active.filter fun d => !q.absences.contains d
    let duration := fun d => dayNorm d t.week t.hours * t.loadBP
    minutes := minutes + (actual.map duration).sum
    planned := planned + (active.map duration).sum
    let denom := work.length * 10000
    if denom == 0 then throw "invalidSchedule"
    let prior := roundRatio num den
    num := num*denom + t.salary*t.loadBP*actual.length*den
    den := den*denom
    let extra := awards.filter fun a => start ≤ a.accrued && a.accrued ≤ stop
    if actual.isEmpty && extra.any (·.kind == "allowance") then throw "allowanceReview"
    let gross := roundRatio num den - prior + (extra.map (·.amount)).sum
    parts := {contract := q.contract, hazardous? := none, department? := some t.department,
              start? := some start, stop? := some stop, gross : ContractShare} :: parts
    terms := t :: terms
    worked := worked + actual.length
    norm := norm + active.length
  return ⟨ym,worked,norm,minutes,planned,roundRatio num den,awards,roundRatio num den + (awards.map (·.amount)).sum,parts.reverse,terms.reverse⟩

private def invalidRef (s : String) := s.trim.isEmpty || s.trim != s

private def validateTerms (q : Career) (hire : Terms) : Except String Unit := do
  if q.comparability?.any invalidRef || invalidRef q.contract || (hire.reason != "hire" && !(hire.reason == "opening" && hire.date == 20230101)) then throw "invalidCareer"
  let mut last := hire
  let mut seen := []
  for t in q.changes do
    if !validDate t.date || t.date/100 > q.through ||
        (!seen.isEmpty && t.date ≤ last.date) then throw "careerOrder"
    if !validSchedule t.week t.hours then throw "invalidSchedule"
    if t.loadBP == 0 || t.loadBP > 10000 then throw "invalidLoad"
    if t.salary == 0 || [t.document,t.department,t.position].any invalidRef ||
        seen.contains t.document || t.evidence?.any invalidRef then throw "careerDocument"
    if !seen.isEmpty then
      if t.evidence?.isNone then throw "careerDocument"
      let role := t.position != last.position
      let moved := t.department != last.department
      let load := t.loadBP != last.loadBP
      let schedule := t.week != last.week || t.hours != last.hours
      let same := t.salary == last.salary
      let stable := !role && !moved && !load && !schedule
      let ok := match t.reason with
        | "transfer" => role || (moved && same)
        | "raise" => stable && decide (t.salary > last.salary)
        | "grade" | "seniority" => stable && decide (t.salary > last.salary)
        | "cut" => stable && decide (t.salary < last.salary)
        | "schedule" => !role && !moved && !load && same && schedule
        | "load" => !role && !moved && !schedule && same && load
        | _ => false
      if !ok then throw "careerReason"
    last := t
    seen := t.document :: seen
  if q.absences.eraseDups.length != q.absences.length ||
      q.absences.any (fun d => !validDate d || d < hire.date || d/100 > q.through) then
    throw "invalidAbsence"

private def validateAwards (q : Career) (hire : Terms) : Except String Unit := do
  let ids := q.awards.map (·.id)
  let monthly := (q.awards.filter (·.kind == "monthly")).map (·.first)
  if ids.eraseDups.length != ids.length || monthly.eraseDups.length != monthly.length then
    throw "invalidAward"
  for a in q.awards do
    let length := match a.kind with
      | "monthly" | "once" | "allowance" => 1
      | "quarter" => 3
      | "half" => 6
      | "annual" => 12
      | _ => 0
    if length == 0 || invalidRef a.document || invalidRef a.id || a.amount == 0 ||
        !["system","budgetSavings","stateExecutive"].contains a.category ||
        (a.kind == "allowance" && (a.first != a.accrued/100 || a.category != "system")) ||
        (a.category == "stateExecutive" && a.kind != "annual") ||
        !validDate a.accrued || a.accrued < hire.date || a.accrued/100 > q.through ||
        a.paid?.any (fun d => !validDate d || d < a.accrued) ||
        a.first < 202201 || a.first%100 == 0 || a.first%100 > 12 ||
        anniversary (a.first*100+1) (length-1) > a.accrued then throw "invalidAward"

def careerMonths (q : Career) : Except String (List CareerMonth) := do
  let some h := q.changes.head? | throw "invalidCareer"
  if !validDate h.date || !validDate (q.through*100+1) || h.date/100 > q.through ||
      !q.confirmed || q.mode != "career" then throw "invalidCareer"
  validateTerms q h
  validateAwards q h
  let mut rows := []
  for n in List.range 60 do
    let month := anniversary (h.date/100*100+1) n / 100
    if month > q.through then break
    rows := (← careerMonth q month) :: rows
  return rows.reverse

def runCareer (q : Career) : Except String Json := do
  return Json.mkObj [("contract",toJson q.contract),("months",toJson (← careerMonths q))]

-- Index each comparable run using full-time rates, never the fraction of a post.
private def factor (q : Career) (date : Nat) (m : CareerMonth) :
    Except String (Nat × Nat × Nat) := do
  let some start := m.terms.getLast? | throw "careerTerms"
  let mut salary := start.salary
  let mut boundary := false
  for t in q.changes do
    if t.date/100 ≤ m.month || t.date > date then continue
    if ["transfer","cut","grade","seniority"].contains t.reason then boundary := true
    if t.reason == "raise" then
      if boundary then
        if q.comparability?.isNone then throw "careerRebaseReview"
      else
        if m.terms.any (·.salary != start.salary) then throw "careerMixedMonth"
        salary := t.salary
  let g := Nat.gcd salary start.salary
  return (m.month,salary/g,start.salary/g)

-- Payroll books the entire award once. The average uses only allocated portions.
def careerAverage (q : Career) (date week hours : Nat) (basis : String)
    (hired salary loadBP : Nat) (prior : List History) : Except String (Average × Json) := do
  let months ← careerMonths q
  let some t := (q.changes.filter (·.date ≤ date)).getLast? | throw "careerTerms"
  let some first := q.changes.head? | throw "invalidCareer"
  if (first.reason == "opening" && hired ≥ 202301) ||
      (first.reason == "hire" && (first.date/100 != hired || !prior.isEmpty)) then throw "careerTerms"
  if q.through < date/100 ||
      week != t.week || hours != t.hours || loadBP != t.loadBP ||
      salary != roundRatio (t.salary*t.loadBP) 10000 then throw "careerTerms"
  let history := months.filter (·.month < date/100)
  -- Keep fractional minutes until the final division for arbitrary FTEs.
  let fractional := history.any fun m => m.workedMinuteBP % 10000 != 0 || m.normMinuteBP % 10000 != 0
  let scale := if basis != "day" && fractional then 10000 else 1
  let imported := prior.map fun h => {h with worked := h.worked*scale, norm := h.norm*scale}
  let rows := imported ++ history.map fun m =>
    let (worked,norm) := if basis == "day" then (m.worked,m.norm) else
      (m.workedMinuteBP/(10000/scale),m.normMinuteBP/(10000/scale))
    (⟨m.month,m.basicPay,0,worked,norm,(m.terms.getLast?.map (·.salary)).getD 0⟩ : History)
  let mut bonuses := []
  let mut excluded := []
  for a in q.awards do
    if a.kind == "allowance" then continue
    if a.kind == "once" then
      excluded := (a.id,"once") :: excluded
    else if a.category == "stateExecutive" || (a.category == "budgetSavings" && date ≥ 20251103) then
      excluded := (a.id,a.category) :: excluded
    else if a.kind == "annual" then
      let paid := a.paid?.getD 0
      if paid == date then throw "awardPaymentOrder"
      if paid == 0 || paid > date then
        excluded := (a.id,"notPaidAtEvent") :: excluded
      else
        bonuses := (⟨a.id,a.kind,paid/100-100,paid/100,a.amount⟩ : Bonus) :: bonuses
    else if a.accrued/100 ≥ date/100 then
      excluded := (a.id,"outsideAccrual") :: excluded
    else bonuses := (⟨a.id,a.kind,a.first,a.accrued/100,a.amount⟩ : Bonus) :: bonuses
  let current := rows.any (fun m => m.month ≥ date/100-100 && m.worked > 0)
  let upper := if current then date/100 else date/100-100
  let window := history.filter fun m => upper-100 ≤ m.month && m.month < upper
  let currentFactors ← window.mapM (factor q date)
  -- Opening net amounts are already normalised to the documented opening rate.
  let priorWindow := prior.filter fun h => upper-100 ≤ h.month && h.month < upper
  let priorFactors ← priorWindow.mapM fun h =>
    factor q date ⟨h.month,h.worked,h.norm,0,0,0,[],0,[],[first]⟩
  let factors := priorFactors ++ currentFactors
  let avg ← averageFor date week hours basis hired salary 0 rows bonuses loadBP (verifiedPayments := true) (factors := factors) (unitScale := scale)
  let used := rows.filter fun h => upper-100 ≤ h.month && h.month < upper
  let trace := Json.mkObj [("contract",toJson q.contract),("history",toJson used),("factors",toJson (factors.map fun (m,n,d) => [m,n,d])),
    ("unitScale",toJson scale),("worked",toJson (used.map (·.worked)).sum),("bonuses",toJson bonuses.reverse),
    ("excluded",toJson excluded.reverse)]
  return (avg,trace)

end Payroll
