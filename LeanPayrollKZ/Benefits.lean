import LeanPayrollKZ.Average
import LeanPayrollKZ.BenefitInput

namespace Payroll
open Lean

structure Benefits where
  mode : String
  week : Nat
  hours : Nat
  basis : String
  confirmed : Bool
  hired : Nat
  salary : Nat
  indexSalary : Nat
  history : List History
  bonuses : List Bonus
  events : List Event
  absences : List Nat
  used : List (Nat × Nat)
  account : Option Account
  deriving FromJson, ToJson

structure EventResult where
  id : String
  kind : String
  start : Nat
  last : Nat
  due : Option Nat
  average : Average
  lines : List BenefitLine
  gross : Nat
  unusedPay : Nat := 0
  severance : Nat := 0
  excludedDates : List Nat := []
  deriving ToJson

def distinctKeys {α : Type} [BEq α] (xs : List α) : Bool := xs.eraseDups.length == xs.length

def Benefits.validate (b : Benefits) : Except String (List Nat) := do
  if !b.confirmed then throw "unconfirmed"
  if !validSchedule b.week b.hours || !(b.basis == "day" || b.basis == "summed") then
    throw "invalidSchedule"
  if b.events.isEmpty || b.events.any (fun e => e.key.trim.isEmpty || !validDate e.date ||
      e.date / 100 < b.hired) then throw "invalidEvent"
  if !distinctKeys (b.events.map Event.key) then throw "duplicateEvent"
  if b.events.map Event.date != (b.events.map Event.date).mergeSort then throw "eventOrder"
  if !distinctKeys (b.used.map Prod.fst) || b.used.any (fun (ym,amount) =>
      !validDate (ym*100+1) || amount > sickCap ym (rulesFor ym true).mrp) then throw "invalidUsed"
  if !distinctKeys b.absences || b.absences.any (!validDate ·) then throw "invalidAbsence"
  let mut vacation := []
  let mut sick := []
  let mut certificates := []
  let mut ends := none
  for e in b.events do
    if ends.isSome then throw "postTerminationReview"
    match e with
    | .leave _ start count granted =>
      if granted != 0 && (!validDate granted || granted > start) then throw "invalidGrant"
      let ds ← leaveSpan start count
      let span ← calendarSpan start (ordinal (ds.getLast?.getD start) - ordinal start + 1)
      if span.any (fun d => vacation.contains d || b.absences.contains d) then throw "duplicateAbsence"
      vacation := vacation ++ span
    | .sick _ start count cert injury act missed =>
      if cert.trim.isEmpty then throw "missingCertificate"
      if injury && act.trim.isEmpty then throw "missingInjuryAct"
      if !injury && !act.trim.isEmpty then throw "invalidEvent"
      let ds ← calendarSpan start count
      if ds.any sick.contains || certificates.contains cert then throw "duplicateAbsence"
      if !distinctKeys (missed.map Prod.fst) ||
         missed.any (fun (d,n) => !ds.contains d || n > 1440) ||
         (b.basis == "day" && !missed.isEmpty) ||
         (b.basis == "summed" && missed.length != ds.length) then throw "invalidRoster"
      sick := sick ++ ds
      certificates := cert :: certificates
    | .termination _ date _ _ =>
      if (sick ++ vacation).any (· > date) then throw "postTerminationReview"
      ends := some date
    | .average .. => pure ()
  return b.absences ++ vacation

def paidFor (a : Average) (units : Nat) : Nat :=
  (averagePay a.numerator a.denominator units).getD 0

-- Rule 7-1 uses the balance in force at event start. The 1/12 factors cancel.
def eventPay (b : Benefits) (a : Average) (start : Nat) (ds : List Nat) : Nat :=
  if b.basis == "day" then paidFor a (ds.filter fun d => dayNorm d b.week b.hours > 0).length
  else
    let year := yearDates (start/10000)
    let minutes := (year.map (fun d => dayNorm d b.week b.hours)).sum
    let days := (year.filter (!holiday ·)).length
    roundRatio (a.numerator * minutes * ds.length) (a.denominator * days)

def leaveLines (b : Benefits) (a : Average) (start : Nat) (ds : List Nat) : List BenefitLine := Id.run do
  let mut prev := 0
  let mut lines := []
  for ym in (ds.map (· / 100)).eraseDups do
    let through := ds.filter (fun d => d/100 ≤ ym)
    let total := eventPay b a start through
    let units := (ds.filter fun d => d/100 == ym &&
      (b.basis == "summed" || dayNorm d b.week b.hours > 0)).length
    let line : BenefitLine := ⟨ym, units, total-prev, total-prev⟩
    lines := line :: lines
    prev := total
  return lines.reverse

def sickLines (b : Benefits) (a : Average) (ds : List Nat) (injury : Bool)
    (missed used priorMinutes : List (Nat × Nat)) : List BenefitLine := Id.run do
  let mut lines := []
  for ym in (ds.map (· / 100)).eraseDups do
    let dates := ds.filter (fun d => d/100 == ym)
    let counted := ((priorMinutes.filter (fun x => x.1 == ym)).map Prod.snd).sum
    let units := if b.basis == "day" then
        (dates.filter fun d => dayNorm d b.week b.hours > 0).length
      else
        let roster := ((missed.filter (fun x => dates.contains x.1)).map Prod.snd).sum
        if ym < 202401 then roster else min (monthNorm ym b.week b.hours - counted) roster
    let requested := paidFor a units
    let prior := ((used.filter (fun x => x.1 == ym)).map Prod.snd).sum
    let amount := sickLimit (rulesFor ym true).mrp prior requested injury ym
    let line : BenefitLine := ⟨ym, units, requested, amount⟩
    lines := line :: lines
  return lines.reverse

def eventResults (b : Benefits) : Except String (List EventResult) := do
  let skip ← b.validate
  let mut used := b.used
  let mut priorMinutes := []
  let mut results := []
  for e in b.events do
    let a ← averageFor e.date b.week b.hours b.basis b.hired b.salary b.indexSalary b.history b.bonuses
    let base : EventResult :=
      { id := e.key, kind := "average", start := e.date, last := e.date,
        due := none, average := a, lines := [], gross := 0 }
    match e with
    | .average .. => results := base :: results
    | .leave _ start days granted =>
      let dates ← leaveSpan start days
      let due ← workFrom (if granted == 0 then start else granted) b.week b.hours 3 (granted == 0)
      let lines := leaveLines b a start dates
      results := {base with kind := "leave", due := some due, last := dates.getLast?.getD start,
                            gross := (lines.map (·.amount)).sum, lines} :: results
    | .sick _ start days _ injury _ missed =>
      let span ← calendarSpan start days
      let lines := sickLines b a (span.filter (!skip.contains ·)) injury missed used priorMinutes
      priorMinutes := priorMinutes ++ lines.map (fun l => (l.month, l.units))
      if !injury then used := used ++ lines.map (fun l => (l.month, l.amount))
      results := {base with kind := if injury then "injury" else "sick",
                            last := span.getLast?.getD start, lines, gross := (lines.map (·.amount)).sum,
                            excludedDates := span.filter skip.contains} :: results
    | .termination _ date unused reason =>
      let due ← workFrom date b.week b.hours 3
      let mut unusedPay := 0
      if unused > 0 then
        let first ← workFrom date b.week b.hours 1
        let ds ← leaveSpan first unused
        unusedPay := eventPay b a date ds
      let window ← separationDays date reason
      let severance := eventPay b a date window
      let gross := unusedPay + severance
      results := {base with kind := "termination", due := some due, unusedPay, severance, gross,
                            lines := [⟨date/100, unused, gross, gross⟩]} :: results
  return results.reverse

def ymNumber (ym : Nat) := ym/100 * 12 + ym%100

def settlements (b : Benefits) (events : List EventResult) : Except String (List PayResult) := do
  let some account := b.account | return []
  if events.any (fun e => e.severance > 0 || e.kind == "injury") then
    throw "specialTaxReview"
  let months := account.months.map (·.month)
  let lines := events.flatMap (·.lines)
  if months.isEmpty || lines.any (fun l => !months.contains l.month) then throw "monthMismatch"
  let mut last := 0
  let mut opening := account.opening
  let mut seen := []
  let mut result := []
  for item in account.months do
    let ym := item.month
    if !validDate (ym*100+1) || ym < b.hired ||
       (last != 0 && ymNumber ym != ymNumber last + 1) ||
       events.any (fun e => e.kind == "termination" && e.start / 100 < ym) then throw "monthMismatch"
    if item.deduction != "yes" && item.deduction != "no" then throw "missingApplication"
    if last != 0 && ym%100 == 1 then opening := ⟨0,0,0,0⟩
    last := ym
    let r := rulesFor ym true
    if account.birthYear < r.year - 59 || account.birthYear > r.year - 19 then throw "unsupportedProfile"
    let changed := ym == b.hired || events.any (fun e => e.kind == "termination" && e.start/100 == ym)
    let benefits := ((lines.filter (fun l => l.month == ym)).map (·.amount)).sum
    -- Hours are supplied by payroll upstream. Do not invent paid work from an absence.
    let slip ← settle r opening (periodLabel ym) account.birthYear 0 0
      (item.wages + benefits) (item.deduction == "yes") changed
    if item.advances.any (fun x => seen.contains x.1) then throw "conflictingAdvance"
    let paid ← advanceTotals item.advances
    seen := seen ++ item.advances.map Prod.fst
    let balance := balanceDue slip.net.toNat paid
    let pay : PayResult := ⟨slip, benefits, paid, balance.toNat, (-balance).toNat⟩
    result := pay :: result
    opening := carryOpening r slip.closing
  return result.reverse

-- The specific summed-time formulas and termination rule were inserted
-- by Order 504. Earlier roster-based estimates require confirmation.
def Benefits.reviewFlags (b : Benefits) : List String :=
  if b.events.any (fun e => e.date < 20240101 &&
      (b.basis == "summed" || match e with | .termination .. => true | _ => false))
  then ["historicalBenefitReview"] else []

def runBenefits (b : Benefits) : Except String Json := do
  let events ← eventResults b
  let payments ← settlements b events
  let rows := payments.map fun payment =>
    let slip := (toJson payment.slip).setObjVal! "worked_minutes" .null
    (toJson payment).setObjVal! "slip" (slip.setObjVal! "scheduled_minutes" .null)
  let result := Json.mkObj [("events", toJson events), ("settlements", toJson rows)]
  return if b.reviewFlags.isEmpty then result else result.setObjVal! "warnings" (toJson b.reviewFlags)

end Payroll
