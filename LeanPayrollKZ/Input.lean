import LeanPayrollKZ.Calendar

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
  rounded : Bool

def rulesFor (ym : Nat) (rounded : Bool) : Rules :=
  let year := ym / 100
  let version := "kz-" ++ toString year ++ (if rounded then "-v2" else "-v1")
  let (mrp, mzp, opvr) := match year with
    | 2023 => (345000, 7000000, 0)
    | 2024 => (369200, 8500000, 15)
    | 2025 => (393200, 8500000, 25)
    | 2026 => (432500, 8500000, 35)
    | 2027 => (469300, 11000000, 45)
    | _ => (0, 0, 0) -- Rejected by all public entry points.
  ⟨version, year, mrp, mzp, opvr, ym % 100 - 1, rounded⟩

def Rules.legacy (r : Rules) : Bool := r.year < 2026
def Rules.allowance (r : Rules) := (if r.legacy then 14 else 30) * r.mrp

-- Keep the original exact-only inputs reproducible.
def selectRules (period : String) : Except String Rules :=
  match period with
  | "2026-12" => .ok (rulesFor 202612 false)
  | "2027-01" => .ok (rulesFor 202701 false)
  | _ => .error "unsupportedPeriod"

def requestRules (req : Request) : Except String Rules := do
  if !req.versions.any (·.endsWith "-v2") then return ← selectRules req.period
  let [y,m] := req.period.splitOn "-" | throw "unsupportedPeriod"
  let some year := y.toNat? | throw "unsupportedPeriod"
  let some month := m.toNat? | throw "unsupportedPeriod"
  if y.length != 4 || m.length != 2 || month < 1 || month > 12 ||
      !supportedYear year then throw "unsupportedPeriod"
  return rulesFor (year * 100 + month) true

def calendar (rules : Rules) : List Nat :=
  let ym := rules.year * 100 + rules.priorMonths + 1
  ((List.range 31).map (· + 1)).filter fun d => dayNorm (ym*100+d) 5 40 > 0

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
  if prev.basic + prev.unused > r.priorMonths * r.allowance ||
     (r.priorMonths == 0 && (prev.taxable != 0 || prev.tax != 0)) then throw "invalidOpening"
  if req.days.map (·.day) != calendar r then throw "calendarMismatch"
  return prev

def periodLabel (ym : Nat) :=
  toString (ym/100) ++ (if ym%100 < 10 then "-0" else "-") ++ toString (ym%100)

end Payroll
