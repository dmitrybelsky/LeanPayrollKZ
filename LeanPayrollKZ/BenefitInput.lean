import LeanPayrollKZ.BenefitCore
import LeanPayrollKZ.Settlement

namespace Payroll
open Lean

inductive Event where
  | leave (id : String) (start days granted : Nat)
  | sick (id : String) (start days : Nat) (certificate : String)
      (injury : Bool) (act : String) (missed : List (Nat × Nat))
  | termination (id : String) (date unused : Nat) (reason : String)
  | average (id : String) (date : Nat)
  deriving FromJson, ToJson

def Event.key : Event → String
  | .leave k .. | .sick k .. | .termination k .. | .average k .. => k

def Event.date : Event → Nat
  | .leave _ d .. | .sick _ d .. | .termination _ d .. | .average _ d => d

structure PayInput where
  month : Nat
  wages : Nat
  deduction : String
  advances : List (String × Nat)
  deriving FromJson, ToJson

structure Account where
  birthYear : Nat
  opening : Opening
  months : List PayInput
  deriving FromJson, ToJson

-- A single line is attributed to one accrual month. Units are days or minutes.
structure BenefitLine where
  month : Nat
  units : Nat
  beforeLimit : Nat
  amount : Nat
  deriving ToJson

structure PayResult where
  slip : Slip
  benefits : Nat
  paid : Nat
  due : Nat
  overpaid : Nat
  deriving ToJson

def workFrom (start week hours n : Nat) (before := false) : Except String Nat := do
  let some d := nthWorking start week hours n before | throw "calendarExhausted"
  return d

def calendarSpan (start count : Nat) : Except String (List Nat) := do
  if !validDate start || count == 0 then throw "invalidEvent"
  let ds := (allDates.drop (ordinal start)).take count
  if ds.length != count then throw "calendarExhausted"
  return ds

def leaveSpan (start count : Nat) : Except String (List Nat) := do
  if count == 0 then throw "invalidEvent"
  let some ds := leaveDates start count | throw "calendarExhausted"
  return ds

-- Return the event window for the statutory one- or two-month guarantee.
-- A calendar month is not a fixed number of days.
def separationDays (date : Nat) (reason : String) : Except String (List Nat) := do
  if reason == "resignation" || reason == "expiry" then return []
  if reason == "seasonalReduction" || reason == "seasonalLiquidation" then return ← calendarSpan (dateAfter date) 14
  let months ← match reason with
    | "reduction" | "liquidation" | "employerBreach" => pure 1
    | "productionDrop" => pure 2
    | _ => throw "terminationReview"
  let m := date / 100 % 100 - 1 + months
  let endDate := (date / 10000 + m / 12) * 10000 + (m%12+1)*100 +
    min (date%100) ((monthLengths (date / 10000 + m / 12))[m%12]?.getD 0)
  if !validDate endDate then throw "calendarExhausted"
  return allDates.filter fun d => date < d && d ≤ endDate
where
  dateAfter (d : Nat) := allDates[ordinal d+1]?.getD 0

end Payroll
