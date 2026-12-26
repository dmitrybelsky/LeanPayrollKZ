import Lean.Data.Json

namespace Payroll
open Lean

structure Day where
  day : Nat
  spans : List (Nat × Nat)
  unpaid : Nat
  deriving FromJson, ToJson

structure Opening where
  taxable : Nat
  tax : Nat
  basic : Nat
  unused : Nat
  deriving FromJson, ToJson

structure Request where
  period : String
  versions : List String
  profile : String
  birthYear : Nat
  salary : Nat
  deduction : String
  opening : Option Opening
  days : List Day
  disputes : List String
  deriving FromJson, ToJson

structure Rules where
  version : String
  year : Nat
  mrp : Nat
  mzp : Nat
  opvrPermille : Nat
  priorMonths : Nat
  startWeekday : Nat
  daysOff : List Nat

-- Weekday of the 1st, Monday = 0. Only months covered by the fixtures.
def selectRules (period : String) : Except String Rules :=
  match period with
  | "2026-12" => .ok ⟨"kz-2026-v1", 2026, 432500, 8500000, 35, 11, 1, [16]⟩
  | "2027-01" => .ok ⟨"kz-2027-v1", 2027, 469300, 11000000, 45, 0, 4, [1, 4, 7]⟩
  | _ => .error "unsupportedPeriod"

def calendar (rules : Rules) : List Nat :=
  ((List.range 31).filter fun i =>
    (rules.startWeekday + i) % 7 < 5 && !rules.daysOff.contains (i+1)).map (· + 1)

def validate (req : Request) (r : Rules) : Except String Opening := do
  match req.versions with
  | [] => throw "missingVersion"
  | [v] => if v != r.version then throw "wrongVersion"
  | _ => throw "versionConflict"
  if req.profile != "ordinary-resident" || req.birthYear < r.year - 59 ||
     req.birthYear > r.year - 19 then throw "unsupportedProfile"
  if req.deduction != "yes" && req.deduction != "no" then throw "missingApplication"
  if req.salary < r.mzp then throw "belowMinimum"
  let some prev := req.opening | throw "missingOpening"
  if prev.basic + prev.unused > r.priorMonths * 30 * r.mrp ||
     (r.priorMonths == 0 && (prev.taxable != 0 || prev.tax != 0)) then throw "invalidOpening"
  if req.days.map (·.day) != calendar r then throw "calendarMismatch"
  return prev

end Payroll
