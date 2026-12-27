import LeanPayrollKZ.Average
import LeanPayrollKZ.BenefitInput

namespace Payroll
open Lean

structure LeaveAmendment where
  date : Nat
  document : String
  loadBP? : Option Nat
  fullSalary? : Option Nat
  reason? : Option String
  deriving FromJson, ToJson

structure LeaveDecision where
  method : String
  document : String
  expected : Nat
  deriving FromJson, ToJson

structure LeaveChange where
  decision? : Option LeaveDecision
  event : String
  fullSalary : Nat
  changes : List LeaveAmendment
  deriving FromJson, ToJson

def LeaveChange.varies (q : LeaveChange) := q.changes.any (·.loadBP?.isSome)

-- A later increase after a reduction or transfer needs a new comparability check.
def LeaveChange.rebaseReview (q : LeaveChange) : Bool := Id.run do
  let mut interrupted := false
  for x in q.changes do
    if x.reason? == some "raise" && interrupted then return true
    if x.reason?.any (· != "raise") then interrupted := true
  return false

-- Ratios stay exact even over several raises. Only differences of rounded
-- cumulative totals are posted, including across the month boundary.
private structure ExactPay where
  n : Nat := 0
  d : Nat := 1

private def ExactPay.scale (x : ExactPay) (n d : Nat) : ExactPay :=
  let g := Nat.gcd (x.n*n) (x.d*d)
  ⟨x.n*n/g,x.d*d/g⟩

private def ExactPay.add (x y : ExactPay) : ExactPay :=
  (⟨x.n*y.d + y.n*x.d,x.d*y.d⟩ : ExactPay).scale 1 1

private def ExactPay.money (x : ExactPay) := roundRatio x.n x.d

-- One comparable full-time salary path for both leave and related sickness.
private structure SalaryIndex where
  reference : Nat
  factor : ExactPay := ⟨1,1⟩

private def SalaryIndex.apply (s : SalaryIndex) (x : LeaveAmendment) : SalaryIndex := Id.run do
  let some value := x.fullSalary? | return s
  if x.reason? == some "raise" then
    if value > s.reference then return ⟨value, s.factor.scale value s.reference⟩
    return s
  if x.reason? == some "decrease" then return s
  return {s with reference := value}

-- Days and roster minutes already reflect the employee's schedule. Accumulate
-- unrounded amounts in date order and round once per certificate and month.
def LeaveChange.indexedPay (q : LeaveChange) (a : Average) (days : List (Nat × Nat))
    (limit : Nat) (divisor := 1) : Nat × List Json := Id.run do
  let mut remaining := limit
  let mut total : ExactPay := {}
  let mut details := []
  let mut state : SalaryIndex := {reference := q.fullSalary}
  let mut pending := q.changes
  for (date,count) in days do
    let units := min remaining count
    if units == 0 then continue
    let changes := pending.takeWhile (·.date ≤ date)
    state := changes.foldl SalaryIndex.apply state
    pending := pending.drop changes.length
    let factor := state.factor
    let prior := total.money
    total := total.add (factor.scale (units * a.numerator) (divisor * a.denominator))
    remaining := remaining - units
    details := Json.mkObj [("date",toJson date),("units",toJson units),
      ("index",toJson (factor.n,factor.d)),("beforeLimit",toJson (total.money-prior))] :: details
  return (total.money,details.reverse)

private def validateAmendments (q : LeaveChange) (start last loadBP : Nat) : Except String Unit := do
  if q.fullSalary == 0 || q.changes.isEmpty then throw "invalidLeaveChange"
  let mut prev := start - 1
  let mut salary := q.fullSalary
  let mut load := loadBP
  for x in q.changes do
    if !validDate x.date || x.date ≤ prev || x.date > last || x.document.trim.isEmpty then
      throw "invalidLeaveChange"
    if let some n := x.loadBP? then
      if n == load || n == 0 || n > 10000 then throw "invalidLoad"
      load := n
    if let some value := x.fullSalary? then
      let valid := match x.reason? with
        | some "raise" => decide (value > salary)
        | some "decrease" => decide (value < salary)
        | some "transfer" | some "grade" | some "seniority" => value != salary
        | _ => false
      if value == 0 || !valid then throw "invalidSalaryChange"
      salary := value
    else if x.reason?.isSome || x.loadBP?.isNone then throw "invalidLeaveChange"
    prev := x.date
  if let some d := q.decision? then
    if (!q.varies && !q.rebaseReview) || d.document.trim.isEmpty || !["initial","effective"].contains d.method then
      throw "invalidLeaveDecision"

def annualLeaveBalance (start week hours : Nat) : Nat × Nat :=
  let year := yearDates (start/10000)
  ((year.map (fun d => dayNorm d week hours)).sum,(year.filter (!holiday ·)).length)

structure RevisedLeave where
  lines : List BenefitLine
  report : Json
  rounded : Nat
  roster : Nat
  balance : Nat

def reviseLeave (q : LeaveChange) (a : Average) (basis : String) (start last week hours loadBP : Nat)
    (original : List BenefitLine) (roster : List (Nat × Nat)) (byRoster : Bool)
    (kept? : Option (List Nat) := none) :
    Except String RevisedLeave := do
  validateAmendments q start last loadBP
  let span ← calendarSpan start (ordinal last - ordinal start + 1)
  let cuts := span.filter (fun d => d == start || d%100 == 1 || q.changes.any (·.date == d))
  let useNew := q.decision?.any (·.method == "effective")
  let (yearMinutes,yearDays) := annualLeaveBalance start week hours
  let hours100 := roundRatio (yearMinutes * 100) (60 * yearDays)
  let mut rosterPay : ExactPay := {}
  let mut rounded : ExactPay := {}
  let mut state : SalaryIndex := {reference := q.fullSalary}
  let mut total : ExactPay := {}
  let mut initial : ExactPay := {}
  let mut effective : ExactPay := {}
  let mut salary := q.fullSalary
  let mut load := loadBP
  let mut minutes := 0
  let mut parts := #[]
  let mut lines := []
  let mut monthly := #[]
  for line in original do
    let before := total.money
    let oldMinutes := roundRatio minutes 10000
    for (first,next) in cuts.zip (cuts.drop 1 ++ [last+1]) do
      if first/100 != line.month then continue
      let change := q.changes.find? (·.date == first)
      if let some x := change then
        state := state.apply x
        salary := x.fullSalary?.getD salary
        load := x.loadBP?.getD load
      let factor := state.factor
      -- Changes during an interruption still affect subsequent paid dates.
      let dates := (kept?.getD span).filter fun d => first ≤ d && d < next
      if dates.isEmpty then continue
      let norm := dates.map fun d => dayNorm d week hours
      let days := (norm.filter (· > 0)).length
      let rate := factor.scale a.numerator a.denominator
      let calendarDays := (dates.filter (!holiday ·)).length
      let applied := if useNew then load else loadBP
      let pay := fun bp => if basis == "day" then rate.scale days 1
        else if basis == "summed" then rate.scale (calendarDays * yearMinutes * bp) (yearDays * 10000)
        else rate.scale (norm.sum * bp) 10000
      if basis == "summed" then
        rounded := rounded.add (rate.scale (calendarDays * hours100 * 60 * applied) (100 * 10000))
      let booked := ((roster.filter (fun x => first ≤ x.1 && x.1 < next)).map Prod.snd).sum
      rosterPay := rosterPay.add (rate.scale booked 1)
      let prior := total.money
      initial := initial.add (pay loadBP)
      effective := effective.add (pay load)
      total := if byRoster then rosterPay else if useNew then effective else initial
      minutes := minutes + norm.sum * applied
      parts := parts.push (Json.mkObj [("first",toJson dates.head?),("last",toJson dates.getLast?),
        ("fullSalary",toJson salary),("index",toJson (factor.n,factor.d)),("loadBP",toJson load),
        ("calendarDays",toJson calendarDays),("workingDays",toJson days),
        ("amount",toJson (total.money-prior)),("change",toJson change)])
    let amount := total.money - before
    let units := if basis == "hour" then roundRatio minutes 10000 - oldMinutes else line.units
    lines := {line with units, amount, beforeLimit := amount} :: lines
    monthly := monthly.push (Json.mkObj [("month",toJson line.month),("original",toJson line.amount),
      ("amount",toJson amount),("delta",toJson ((amount : Int)-line.amount))])
  -- For a subset, eventResults already checked the signed total on the full order.
  if kept?.isNone && q.decision?.any (·.expected != total.money) then throw "staleLeaveDecision"
  let old := (original.map (·.amount)).sum
  let report := Json.mkObj [("original",toJson old),("segments",toJson parts),
    ("initial",toJson (if byRoster then rosterPay.money else initial.money)),
    ("effective",toJson (if byRoster then rosterPay.money else effective.money)),("months",toJson monthly),
    ("decision",toJson q.decision?),("delta",toJson ((total.money : Int) - old))]
  return ⟨lines.reverse,report,rounded.money,rosterPay.money,
    if useNew then effective.money else initial.money⟩

end Payroll
