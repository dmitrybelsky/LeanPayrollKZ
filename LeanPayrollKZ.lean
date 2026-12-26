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

def periodLabel (ym : Nat) :=
  toString (ym/100) ++ (if ym%100 < 10 then "-0" else "-") ++ toString (ym%100)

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
  let extra := if closed then overtimeMinutes t.actual norms.sum t.special else 0
  if extra + p.priorOvertime > 7200 then throw "annualOvertimeLimit"
  let mut warnings := []
  if shortRest then warnings := "shortRest" :: warnings
  if extra > 120 then warnings := "dailyOvertimeReview" :: warnings
  if extra > 0 && p.months.length > 1 then warnings := "closingRateReview" :: warnings
  let mut prev := p.opening
  let mut months := []
  for (terms, norm) in p.months.zip norms do
    if terms.month % 100 == 1 && terms.month != p.first / 100 then
      prev := ⟨0, 0, 0, 0⟩
    let part := totals (pieces.filter (fun x => x.date/100 == terms.month))
    let premiumMinutes := if terms.month == p.untilDate / 100 then extra else 0
    let m ← payMonth p terms prev part norm premiumMinutes
    -- Internal monthly residue is disclosed in closing, never rolled forward.
    prev := { m.slip.closing with unused := 0 }
    months := m :: months
  return { toTotals := t, norm := norms.sum, closed,
           overtime := if closed then some extra else none,
           warnings, months := months.reverse, pieces }

end Payroll
