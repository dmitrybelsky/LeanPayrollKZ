import LeanPayrollKZ.Benefits
import LeanPayrollKZ.Shifts
import LeanPayrollKZ.Settlement

namespace Payroll
open Lean

structure MonthResult extends Totals where
  month : Nat
  norm : Nat
  fullNorm : Nat
  opening : Opening
  weightedHalfMinutes : Nat
  overtimePremium : Nat
  slip : Slip
  deriving ToJson

structure PeriodResult extends Totals where
  norm : Nat
  closed : Bool
  overtime : Option Nat
  warnings : List String
  months : List MonthResult
  pieces : List Piece
  deriving ToJson

-- Half-minute weights: ordinary 2, night or special 3, both 6.
def weight (t : Totals) := 2*t.actual + t.night + t.special + 2*t.overlap

theorem weight_decomposition (a n s x : Nat) (h1 : x ≤ n) (h2 : x ≤ s)
    (h3 : n+s ≤ a+x) :
    weight ⟨a,n,0,s,x⟩ = 2*(a+x-n-s) + 3*(n-x) + 3*(s-x) + 6*x := by
  simp only [weight]
  omega

def balance (p : Period) (dates : List Nat) (terms : MonthTerms) : Except String Nat := do
  let days := dates.filter (fun d => d/100 == terms.month)
  let norm := (days.map (fun d => dayNorm d p.week p.hours)).sum
  if terms.relief > norm then throw "invalidRelief"
  return norm - terms.relief

def payMonth (p : Period) (terms : MonthTerms) (prev : Opening) (t : Totals)
    (norm overtime : Nat) : Except String MonthResult := do
  let r := rulesFor terms.month true
  if terms.version != r.version then throw "wrongVersion"
  if p.profile != "ordinary-resident" || p.birthYear < r.year - 59 ||
     p.birthYear > r.year - 19 then throw "unsupportedProfile"
  if terms.deduction != "yes" && terms.deduction != "no" then throw "missingApplication"
  if terms.salary < r.mzp then throw "belowMinimum"
  -- The denominator is the full month, even when an accounting period ends early.
  let full := monthNorm terms.month p.week p.hours
  if full == 0 then throw "invalidCalendar"
  let weighted := weight t
  let before := roundRatio (terms.salary * weighted) (2 * full)
  let earned := roundRatio (terms.salary * (weighted + overtime)) (2 * full)
  let gross := (earned : Int) + terms.adjustment
  if gross < 0 then throw "negativeGross"
  let slip ← settle r prev (periodLabel terms.month) p.birthYear norm t.actual gross.toNat
    (terms.deduction == "yes") (p.termination / 100 == terms.month)
  return { toTotals := t, month := terms.month, norm, fullNorm := full, opening := prev,
           weightedHalfMinutes := weighted, overtimePremium := earned - before, slip }

def calculatePeriod (p : Period) : Except String PeriodResult := do
  let dates ← p.dates
  let (pieces, shortRest) ← splitShifts p
  let norms ← p.months.mapM (balance p dates)
  let t := totals pieces
  let closed := p.close || p.termination != 0
  -- Article 75(10) applies from 8 June 2026. A period spanning the
  -- amendment still has a single balance. Classify each piece by work date.
  let excluded := (totals (pieces.filter (fun x => x.date ≥ 20260608))).special
  let repeated := (p.shifts.map (fun s => s.rollbackMinutes?.getD 0)).sum
  let extra := if closed then max repeated (overtimeMinutes t.actual norms.sum excluded) else 0
  if extra + p.priorOvertime > 7200 then throw "annualOvertimeLimit"
  let mut warnings := []
  if p.first < 20260608 && p.untilDate ≥ 20260608 then
    warnings := "overtimeTransitionReview" :: warnings
  if shortRest then warnings := "shortRest" :: warnings
  if extra > 120 then warnings := "dailyOvertimeReview" :: warnings
  if extra > 0 && p.months.length > 1 then warnings := "closingRateReview" :: warnings
  let mut prev := p.opening
  let mut months := []
  for (terms, norm) in p.months.zip norms do
    if terms.month % 100 == 1 && terms.month != p.first / 100 then
      prev := ⟨0, 0, 0, 0⟩
    let part := totals (pieces.filter (fun x => x.date/100 == terms.month))
    if terms.month < 202307 && part.actual > norm + 720 && !warnings.contains "monthlyOvertimeReview" then
      warnings := "monthlyOvertimeReview" :: warnings
    let premiumMinutes := (if closed && terms.month == 202402 then repeated else 0) +
      (if terms.month == p.untilDate / 100 then extra - repeated else 0)
    let m ← payMonth p terms prev part norm premiumMinutes
    -- Carry unused allowance only under the old Code.
    prev := carryOpening (rulesFor terms.month true) m.slip.closing
    months := m :: months
  return { toTotals := t, norm := norms.sum, closed,
           overtime := if closed then some extra else none,
           warnings, months := months.reverse, pieces }

end Payroll

namespace Payroll
open Lean

structure Close where
  mode : String
  period : Period
  benefits : Benefits
  advances : List (Nat × List (String × Nat))
  deriving FromJson, ToJson

structure TimeSummary where
  closed : Bool
  overtime : Option Nat
  warnings : List String
  months : List Json
  deriving ToJson

-- Only gross components from the time engine are added to the final assessment.
-- Intermediate tax estimates must not be exposed as another payable settlement.
def closeBenefits (c : Close) : Except String Json := do
  let p := c.period
  let b := c.benefits
  if p.mode != "period" || b.mode != "benefits" || b.basis != "summed" ||
      b.week != p.week || b.hours != p.hours || b.account.isSome then throw "profileMismatch"
  let stops := b.events.filterMap fun e => match e with
    | .termination _ date .. => some date
    | _ => none
  if stops != (if p.termination == 0 then [] else [p.termination]) then throw "terminationMismatch"
  let time ← calculatePeriod p
  let events ← eventResults b
  if !time.closed then throw "openPeriod"
  for e in events do
    if e.start < p.first || e.last > p.untilDate then throw "eventOutsidePeriod"
    if e.kind == "leave" || e.kind == "sick" || e.kind == "injury" then
      if time.pieces.any (fun x => e.start ≤ x.date && x.date ≤ e.last) then
        throw "workedDuringAbsence"
  if time.pieces.any (fun x => b.absences.contains x.date) then throw "workedDuringAbsence"
  if !distinctKeys (c.advances.map Prod.fst) ||
      c.advances.any (fun x => !(p.months.map (·.month)).contains x.1) then
    throw "invalidAdvance"
  let inputs := (time.months.zip p.months).map fun (m,t) =>
    let payments := (c.advances.lookup m.month).getD []
    (⟨m.month, m.slip.gross, t.deduction, payments⟩ : PayInput)
  let account : Account := ⟨p.birthYear,p.opening,inputs⟩
  let pay ← settlements {b with account := some account} events
  let final := (pay.zip time.months).map fun (item,m) =>
    {item with slip := {item.slip with scheduled_minutes := m.norm, worked_minutes := m.actual}}
  let times := time.months.map fun m =>
    Json.mkObj [("month",toJson m.month), ("gross",toJson m.slip.gross),
                ("overtimePremium",toJson m.overtimePremium), ("minutes", toJson m.actual)]
  let summary : TimeSummary := ⟨time.closed, time.overtime, time.warnings ++ b.reviewFlags, times⟩
  return Json.mkObj [("time",toJson summary), ("events",toJson events), ("settlements",toJson final)]

end Payroll
