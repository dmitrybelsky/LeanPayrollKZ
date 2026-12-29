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

-- Under the old Code tax is rounded on each month's income. An opening
-- aggregate can differ from 10% by up to half a tiyn per settled month.
def validTaxOpening (r : Rules) (prev : Opening) : Bool :=
  if r.legacy then
    10*prev.tax ≤ prev.taxable + 5*r.priorMonths &&
    prev.taxable ≤ 10*prev.tax + 4*r.priorMonths && prev.tax ≤ prev.taxable
  else if r.rounded then roundRatio (annualNumerator prev.taxable r.mrp) 100 == prev.tax
  else annualNumerator prev.taxable r.mrp == 100 * prev.tax && prev.tax % 100 == 0

def carryOpening (r : Rules) (closing : Opening) : Opening :=
  if r.legacy then closing else {closing with unused := 0}

structure Coverage where
  pension : Bool := true
  employerPension : Bool := true
  health : Bool := true
  otherHealthBase : Nat := 0
  social : Bool := true
  professional : Bool := true

inductive SocialTax where
  | normal | fixed (mrp : Nat) | agricultural | farm (mrp : Nat) | exempt

structure EligiblePay where
  pension : Nat
  employerPension : Nat
  health : Nat
  social : Nat
  deriving Lean.ToJson

def pensionDue (r : Rules) (base : Nat) : Except String Nat :=
  payment r (capBase base (50*r.mzp) * 10) 100

def assessIncome (r : Rules) (prev : Opening) (period : String) (birthYear scheduled minutes gross : Nat)
    (useBasic employmentChange : Bool)
    (c : Coverage := {}) (contract : Bool := false)
    (additional : Nat := 0) (policy : SocialTax := .normal)
    (bases : Option EligiblePay := none)
    (adjustedOut healthOnly snOnly : Nat := 0)
    (opvForSO employerHealth : Option Nat := none) (excludedNet : Nat := 0) : Except String (Slip × Nat) := do
  if (r.rounded && !r.legacy && prev.unused > r.allowance) || prev.basic + prev.unused > r.priorMonths * r.allowance ||
      (r.priorMonths == 0 && (prev.taxable != 0 || prev.tax != 0)) ||
      !validTaxOpening r prev then throw "invalidOpening"
  if !r.legacy && prev.unused > 0 then throw "K12"
  let limit := (if r.legacy then 10 else 20)*r.mzp
  if c.otherHealthBase > limit then throw "invalidHealthBase"
  let healthCap := limit - c.otherHealthBase
  let employerCap := (if r.legacy then 10 else 40)*r.mzp
  let b := bases.getD ⟨gross,gross,gross+healthOnly,gross⟩
  let opv ← if !c.pension then pure 0 else pensionDue r b.pension
  let vosms ← if !c.health then pure 0 else payment r (capBase b.health healthCap * 2) 100 .medical
  let soRate := if r.year < 2025 then 35 else 50
  let base := if contract && !r.legacy then capBase (b.social - opv) (7*r.mzp)
              else socialBase (b.social - opvForSO.getD opv) r.mzp
  let so ← if !c.social || (contract && r.year < 2025) then pure 0
           else payment r (base * soRate) 1000 .social
  let retained := if contract then so else 0
  if contract && opv + vosms + retained > gross then throw "insufficientContractIncome"
  let income := gross - opv - vosms - retained - excludedNet
  let available := min (12*r.allowance - prev.basic)
    (prev.unused + if useBasic then r.allowance else 0)
  -- Under Art. 439(2) the social deduction for a service contract
  -- precedes the basic allowance. Employment uses the Art. 401 order.
  let priority := if contract && !r.legacy then additional else 0
  let basic := min available (income - priority)
  let applied := min additional (income - basic)
  let residual := income - basic - applied
  let taxable := if r.legacy && !contract && gross + adjustedOut ≤ 25*r.mrp then roundRatio residual 10 else residual
  let ytd := prev.taxable + taxable
  let tax ← if r.legacy then do
      pure (prev.tax + (← payment r taxable 10))
    else payment r (annualNumerator ytd r.mrp) 100
  let ipn := (tax : Int) - prev.tax
  let opvr ← if contract || !c.employerPension then pure 0 else payment r (opvrBase b.employerPension r.mzp birthYear * r.opvrPermille) 1000
  let oosms ← if contract || !c.health then pure 0 else payment r (capBase (employerHealth.getD b.health) employerCap * 3) 100 .medical
  let sn ← if contract || gross + snOnly == 0 then pure 0 else do
    let accrued ← match policy with
      | .normal =>
        if r.legacy then payment r (snBase (gross + snOnly - opv - vosms) r.mrp false * (if r.year < 2025 then 95 else 110)) 1000
        else payment r (snBase (gross + snOnly - opv - vosms) r.mrp employmentChange * 6) 100
      | .agricultural => payment r (snBase income r.mrp employmentChange * 18) 1000
      | .fixed mrp => pure mrp
      | .farm mrp => payment r (mrp*3) 10
      | .exempt => pure 0
    if r.legacy then pure (accrued - so) else pure accrued
  let closing : Opening := ⟨ytd, tax, prev.basic + basic, available - basic⟩
  return (⟨period, r.version, scheduled, minutes, gross, opv, vosms, basic, taxable,
    ipn, netPay gross opv vosms ipn - retained, opvr, oosms, so, sn,
    gross + opvr + oosms + (so - retained) + sn, closing⟩, applied)

def settle (r : Rules) (prev : Opening) (period : String) (birthYear scheduled minutes gross : Nat)
    (useBasic employmentChange : Bool) : Except String Slip :=
  (assessIncome r prev period birthYear scheduled minutes gross useBasic employmentChange).map Prod.fst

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
