import Std

namespace Payroll

def capBase (base ceiling : Nat) : Nat :=
  if base ≤ ceiling then base else ceiling

def socialBase (base mzp : Nat) : Nat :=
  if base = 0 then 0 else max mzp (capBase base (7 * mzp))

def snBase (base mrp : Nat) (employmentChange : Bool) : Nat :=
  if base = 0 then 0
  else if base < 100 then base
  else if employmentChange then base
  else max base (14 * mrp)

def annualNumerator (taxable mrp : Nat) : Nat :=
  10 * taxable + 5 * (taxable - 8500 * mrp)

def annualTax (taxable mrp : Nat) : Nat :=
  annualNumerator taxable mrp / 100

def deltaTax (taxable mrp priorTax : Nat) : Int :=
  (annualTax taxable mrp : Int) - (priorTax : Int)

def opvrBase (base mzp birthYear : Nat) : Nat :=
  if base = 0 then 0
  else if birthYear < 1975 then 0
  else max mzp (capBase base (50 * mzp))

def workedFrom (priorStop : Nat) : List (Nat × Nat) → Option Nat
  | [] => some 0
  | (start, stop) :: rest =>
    if priorStop ≤ start ∧ start < stop ∧ stop ≤ 1440 then
      (workedFrom stop rest).map (fun minutes => stop - start + minutes)
    else
      none

def worked (spans : List (Nat × Nat)) : Option Nat :=
  workedFrom 0 spans

theorem capBase_bound (base ceiling : Nat) : capBase base ceiling ≤ ceiling := by
  unfold capBase
  split <;> omega

theorem adjacent_minutes (a b c : Nat) (hab : a ≤ b) (hbc : b ≤ c) :
    c - a = (b - a) + (c - b) := by
  omega

end Payroll
