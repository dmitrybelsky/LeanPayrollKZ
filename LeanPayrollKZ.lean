import LeanPayrollKZ.Input
import LeanPayrollKZ.Core

open Lean
namespace Payroll

-- All external amounts are tiyn. Until rounding policies are approved, only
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

def calculate (req : Request) : Except String Slip := do
  if !req.disputes.isEmpty then throw "reviewRequired"
  let r ← selectRules req.period
  let prev ← validate req r
  if prev.unused > 0 then throw "K12"
  if annualNumerator prev.taxable r.mrp != 100 * prev.tax || prev.tax % 100 != 0 then
    throw "invalidOpening"
  let scheduled := req.days.length * 480
  let minutes := (← req.days.mapM dayMinutes).sum
  let gross ← prorate req.salary minutes (req.days.map (·.unpaid)).sum scheduled
  let opv ← exact (capBase gross (50*r.mzp) * 10) 100
  let vosms ← exact (capBase gross (20*r.mzp) * 2) 100
  let income := gross - opv - vosms
  let available := if req.deduction == "yes" then min (30*r.mrp) (360*r.mrp - prev.basic) else 0
  let basic := min available income
  let taxable := income - basic
  let ytd := prev.taxable + taxable
  let tax ← exact (annualNumerator ytd r.mrp) 100
  let ipn := deltaTax ytd r.mrp prev.tax
  let opvr ← exact (opvrBase gross r.mzp req.birthYear * r.opvrPermille) 1000
  let oosms ← exact (capBase gross (40*r.mzp) * 3) 100
  let so ← exact (socialBase (gross - opv) r.mzp * 5) 100
  let sn ← exact (snBase income r.mrp false * 6) 100
  let closing : Opening := ⟨ytd, tax, prev.basic + basic, available - basic⟩
  return ⟨req.period, r.version, scheduled, minutes, gross, opv, vosms, basic, taxable,
    ipn, netPay gross opv vosms ipn, opvr, oosms, so, sn,
    gross + opvr + oosms + so + sn, closing⟩

end Payroll
