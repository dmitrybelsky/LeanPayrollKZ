import LeanPayrollKZ.Calendar
import LeanPayrollKZ.Time

namespace Payroll

def averagePay (earnings worked units : Nat) : Option Nat :=
  if worked == 0 then none else some (roundRatio (earnings * units) worked)

def sickCap (ym mrp : Nat) := (if ym < 202307 then 15 else 25) * mrp

def sickLimit (mrp used requested : Nat) (injury : Bool) (ym : Nat := 202307) : Nat :=
  if injury then requested else min requested (sickCap ym mrp - used)

def advanceTotals (payments : List (String × Nat)) : Except String Nat :=
  let rec go (rest seen : List (String × Nat)) : Except String Nat :=
    match rest with
    | [] => .ok (seen.foldl (fun total p => total + p.2) 0)
    | (id, amount) :: tail =>
      if id.trim != id || id == "" || amount == 0 then .error "invalidAdvance"
      else match seen.find? (fun p => p.1 == id) with
        | some p =>
          if p.2 == amount then go tail seen else .error "conflictingAdvance"
        | none => go tail ((id, amount) :: seen)
  go payments []

def balanceDue (net paid : Nat) : Int :=
  (net : Int) - (paid : Int)

def leaveDates (start count : Nat) : Option (List Nat) :=
  if !validDate start || count == 0 then none
  else
    let dates := (allDates.filter fun d =>
      decide (start ≤ d) && !holiday d).take count
    if dates.length == count then some dates else none

def nthWorking (date week hours n : Nat) (before : Bool) : Option Nat :=
  if !validDate date || n == 0 then none
  else
    let dates := allDates.filter fun d =>
      (if before then decide (d < date) else decide (date < d)) &&
        decide (0 < dayNorm d week hours)
    -- A January 2023 vacation may require a December 2022 payment.
    -- Only the three preceding working days are available as deadline context.
    let prior := if week == 5 then [20221230,20221229,20221228] else [20221231,20221230,20221229]
    let ordered := if before then dates.reverse ++ prior else dates
    ordered[n - 1]?

theorem sickLimit_le_requested (mrp used requested ym : Nat) (injury : Bool) :
    sickLimit mrp used requested injury ym ≤ requested := by
  unfold sickLimit
  split <;> omega

theorem sickLimit_le_cap (mrp used requested ym : Nat) :
    sickLimit mrp used requested false ym ≤ sickCap ym mrp - used := by
  unfold sickLimit
  simp only [Bool.false_eq_true, ↓reduceIte]
  omega

theorem balanceDue_add_paid (net paid : Nat) :
    balanceDue net paid + (paid : Int) = (net : Int) := by
  unfold balanceDue
  omega

end Payroll

namespace Payroll
open Lean

-- Employer policy on a confirmed net basis. A proposal never becomes a payment.
inductive AdvanceRule where
  | fixed : Nat → AdvanceRule
  | percent : Nat → AdvanceRule
  | worked (actual scheduled : Nat)
  deriving FromJson, ToJson

structure AdvancePlan where
  mode : String
  approvedNet : Nat
  confirmed : Bool
  rule : AdvanceRule
  paid : List (String × Nat)
  deriving FromJson, ToJson

def proposeAdvance (p : AdvancePlan) : Except String Json := do
  if !p.confirmed then throw "unconfirmed"
  let paid ← advanceTotals p.paid
  let target ← match p.rule with
    | .fixed value => do
      if value > p.approvedNet then throw "invalidAdvanceRule"
      pure value
    | .percent points => do
      if points > 10000 then throw "invalidAdvanceRule"
      pure (roundRatio (p.approvedNet * points) 10000)
    | .worked actual scheduled => do
      if scheduled == 0 || actual > scheduled then throw "invalidAdvanceRule"
      pure (roundRatio (p.approvedNet * actual) scheduled)
  return Json.mkObj [("target", toJson target), ("paid", toJson paid),
    ("proposed", toJson (target - paid)), ("abovePlan", toJson (paid - target))]

end Payroll
