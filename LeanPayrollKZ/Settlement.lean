import LeanPayrollKZ.Time
import LeanPayrollKZ.Input
import LeanPayrollKZ.Core

open Lean
namespace Payroll

-- All external amounts are tiyn. For v1, only
-- exact whole-tenge amounts may leave the monthly calculation.
def exact (numerator denominator : Nat) : Except String Nat := do
  if denominator == 0 || numerator % (100 * denominator) != 0 then throw "roundingRequired"
  return numerator / denominator

def prorate (salary minutes unpaid scheduled : Nat) : Except String Nat := do
  if minutes + unpaid != scheduled || scheduled == 0 then throw "incompleteDay"
  exact (salary * minutes) scheduled

def dayMinutes (d : Day) : Except String Nat := do
  let some n := worked d.spans | throw "invalidInterval"
  if d.spans.any (fun (a,b) => !(540 ≤ a && b ≤ 780 || 840 ≤ a && b ≤ 1080)) then
    throw "outsideSchedule"
  if n + d.unpaid != 480 then throw "incompleteDay"
  return n

structure Slip where
  period : String
  version : String
  scheduled_minutes : Nat
  worked_minutes : Nat
  gross : Nat
  opv : Nat
  vosms : Nat
  basic_deduction : Nat
  taxable : Nat
  ipn : Int
  net : Int
  opvr : Nat
  oosms : Nat
  so : Nat
  sn : Nat
  gross_plus_employer : Nat
  closing : Opening
  deriving ToJson

def netPay (gross opv vosms : Nat) (ipn : Int) : Int :=
  (gross : Int) - opv - vosms - ipn

theorem net_balance (gross opv vosms : Nat) (ipn : Int) :
    netPay gross opv vosms ipn + ipn + vosms + opv = (gross : Int) := by
  unfold netPay
  omega

inductive UnitRule where
  | tiyn
  | medical
  | social

-- Rate is numerator / denominator in tiyn. Never round through an intermediate unit.
def payment (rules : Rules) (n d : Nat) (unit : UnitRule := .tiyn) : Except String Nat := do
  if !rules.rounded then return ← exact n d
  if d == 0 then throw "zeroDenominator"
  return match unit with
    | .tiyn => roundRatio n d
    | .medical => 100 * roundRatio n (d * 100)
    | .social => 100 * ((n + d * 100 - 1) / (d * 100))

def settle (r : Rules) (prev : Opening) (period : String) (birthYear scheduled minutes gross : Nat)
    (useBasic employmentChange : Bool) : Except String Slip := do
  if !r.rounded && prev.unused > 0 then throw "K12"
  if (r.rounded && prev.unused > 30*r.mrp) || prev.basic + prev.unused > r.priorMonths * 30 * r.mrp ||
      (r.priorMonths == 0 && (prev.taxable != 0 || prev.tax != 0)) ||
      (if r.rounded then roundRatio (annualNumerator prev.taxable r.mrp) 100 != prev.tax
       else annualNumerator prev.taxable r.mrp != 100 * prev.tax || prev.tax % 100 != 0) then
    throw "invalidOpening"
  let opv ← payment r (capBase gross (50*r.mzp) * 10) 100
  let vosms ← payment r (capBase gross (20*r.mzp) * 2) 100 .medical
  let income := gross - opv - vosms
  let available := if useBasic then min (30*r.mrp) (360*r.mrp - prev.basic) else 0
  let basic := min available income
  let taxable := income - basic
  let ytd := prev.taxable + taxable
  let tax ← payment r (annualNumerator ytd r.mrp) 100
  let ipn := (tax : Int) - prev.tax
  let opvr ← payment r (opvrBase gross r.mzp birthYear * r.opvrPermille) 1000
  let oosms ← payment r (capBase gross (40*r.mzp) * 3) 100 .medical
  let so ← payment r (socialBase (gross - opv) r.mzp * 5) 100 .social
  let sn ← payment r (snBase income r.mrp employmentChange * 6) 100
  let closing : Opening := ⟨ytd, tax, prev.basic + basic, available - basic⟩
  return ⟨period, r.version, scheduled, minutes, gross, opv, vosms, basic, taxable,
    ipn, netPay gross opv vosms ipn, opvr, oosms, so, sn,
    gross + opvr + oosms + so + sn, closing⟩

def calculate (req : Request) : Except String Slip := do
  if !req.disputes.isEmpty then throw "reviewRequired"
  let r ← requestRules req
  let prev ← validate req r
  let scheduled := req.days.length * 480
  let minutes := (← req.days.mapM dayMinutes).sum
  let gross ← if r.rounded then payment r (req.salary * minutes) scheduled
              else prorate req.salary minutes (req.days.map (·.unpaid)).sum scheduled
  settle r prev req.period req.birthYear scheduled minutes gross (req.deduction == "yes") false

end Payroll
