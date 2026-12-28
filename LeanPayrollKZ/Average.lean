import LeanPayrollKZ.Calendar
import LeanPayrollKZ.Time
open Lean
namespace Payroll

-- Item 9, appendix to Order 908. The value is already included in excluded.
structure SafetyIssue where
  id : String
  date : Nat
  kind : String
  amount : Nat
  deriving FromJson, ToJson, BEq

private def validIssue (ym : Nat) (x : SafetyIssue) : Bool :=
  evidenceDate x.date && x.date/100 == ym && x.amount > 0 && !x.id.trim.isEmpty &&
    (["milk","equivalentFood","workwear","ppe"].contains x.kind ||
      if x.date < 20260608 then x.kind == "specialDiet"
      else ["therapeuticDiet","preventiveDiet"].contains x.kind)

structure History where
  month : Nat
  gross : Nat
  excluded : Nat
  worked : Nat
  norm : Nat
  salary : Nat
  safetyIssues? : Option (List SafetyIssue) := none
  deriving FromJson, ToJson
structure Bonus where
  id : String
  kind : String
  first : Nat
  paid : Nat
  amount : Nat
  category? : Option String := none
  deriving FromJson, ToJson

def excludedAward (category : String) (event : Nat) : Bool :=
  category == "stateExecutive" || (category == "budgetSavings" && event ≥ 20251103)

structure Average where
  numerator : Nat
  denominator : Nat
  rate : Nat
  source : String
  deriving ToJson

private def validYM (ym : Nat) : Bool :=
  ym ≥ 100001 && ym ≤ 999912 && decide (1 ≤ ym % 100) && decide (ym % 100 ≤ 12)
private def ymNext (ym : Nat) : Nat :=
  if ym % 100 == 12 then (ym / 100 + 1) * 100 + 1 else ym + 1
private def ymPrev (ym : Nat) : Nat :=
  if ym % 100 == 1 then (ym / 100 - 1) * 100 + 12 else ym - 1
private def ymAdd (ym : Nat) : Nat → Nat
  | 0 => ym
  | n + 1 => ymAdd (ymNext ym) n
private def ymMinus (ym : Nat) : Nat → Nat
  | 0 => ym
  | n + 1 => ymMinus (ymPrev ym) n
private def window (event back hired : Nat) : List Nat :=
  ((List.range 12).map (fun i => ymAdd (ymMinus event back) i)).filter
    (fun ym => decide (hired ≤ ym))

private structure Frac where
  num : Nat
  den : Nat
private def fzero : Frac := ⟨0, 1⟩
private def fadd (a b : Frac) : Frac :=
  ⟨a.num * b.den + b.num * a.den, a.den * b.den⟩
private def fscale (a : Frac) (n d : Nat) : Frac := ⟨a.num * n, a.den * d⟩

private def bonusDivisor (kind : String) : Option Nat :=
  if kind == "monthly" then some 1 else if kind == "quarter" then some 3
  else if kind == "half" then some 6 else if kind == "annual" then some 12 else none
private def validBonus (b : Bonus) : Bool :=
  ["system","stateExecutive","budgetSavings"].contains (b.category?.getD "system") &&
  (b.category? != some "stateExecutive" || b.kind == "annual") &&
  !b.id.trim.isEmpty && b.amount > 0 && validYM b.first && (bonusDivisor b.kind).isSome &&
    (b.kind != "annual" || validYM b.paid)
private def bonusPay (event : Nat) (h : History) (bonuses : List Bonus) : Frac :=
  bonuses.foldl (fun acc b =>
    match bonusDivisor b.kind with
    | none => acc
    | some k =>
      let allocated := (List.range k).any (fun i => ymAdd b.first i == h.month)
      let annualOK := b.kind != "annual" ||
        (decide (b.paid < event) && decide (ymMinus b.paid 12 ≤ h.month) &&
          decide (h.month < b.paid))
      if allocated && annualOK then
        fadd acc ⟨b.amount * min h.worked h.norm, k * h.norm⟩
      else acc) fzero

private def hasDups {α : Type} [BEq α] : List α → Bool
  | [] => false
  | x :: xs => xs.any (fun y => y == x) || hasDups xs
private def selectHistory (history : List History) :
    List Nat → Except String (List History)
  | [] => .ok []
  | ym :: rest =>
    match history.find? (fun h => h.month == ym) with
    | none => .error "missingHistory"
    | some h =>
      match selectHistory history rest with
      | .error e => .error e
      | .ok hs => .ok (h :: hs)

private def totalHistory (factors : List (Nat × Nat × Nat)) (event indexSalary : Nat) (bonuses : List Bonus) :
    List History → Except String (Frac × Nat)
  | [] => .ok (fzero, 0)
  | h :: rest => do
    if h.excluded > h.gross then throw "invalidHistory"
    if h.worked > 0 && h.norm == 0 then throw "invalidHistory"
    let net := h.gross - h.excluded
    if (h.worked == 0) != (net == 0) then throw "invalidHistory"
    let (tailPay, tailWorked) ← totalHistory factors event indexSalary bonuses rest
    if h.worked == 0 then return (tailPay, tailWorked)
    if indexSalary != 0 && (h.salary == 0 || h.salary > indexSalary) then throw "invalidHistory"
    let monthly := fadd ⟨net, 1⟩ (bonusPay event h bonuses)
    let indexed := match factors.lookup h.month with
      | some (n,d) => fscale monthly n d
      | none => if indexSalary == 0 then monthly else fscale monthly indexSalary h.salary
    return (fadd indexed tailPay, h.worked + tailWorked)

def averageRatio (basis source : String) (n d : Nat) : Average :=
  let g := Nat.gcd n d
  let numerator := if g == 0 then n else n / g
  let denominator := if g == 0 then d else d / g
  let rate := if basis == "day" then roundRatio numerator denominator
    else roundRatio (numerator * 60) denominator
  ⟨numerator, denominator, rate, source⟩
private def finish (basis source : String) (pay : Frac) (worked : Nat) :
    Except String Average :=
  if worked == 0 then .error "invalidHistory"
  else .ok (averageRatio basis source pay.num (pay.den * worked))
def monthWorkDays (ym week hours : Nat) : Nat :=
  ((List.range 31).filter (fun i => dayNorm (ym*100+i+1) week hours > 0)).length

def salaryResult (event week hours salary loadBP : Nat) (basis : String) :
    Except String Average :=
  let d := if basis == "day" then monthWorkDays event week hours else monthNorm event week hours
  if d == 0 || salary == 0 || loadBP == 0 then .error "invalidHistory"
  else if basis == "day" then .ok (averageRatio basis "salary" salary d)
  else .ok (averageRatio basis "salary" (salary*10000) (d*loadBP))

def averageFor (date week hours : Nat) (basis : String) (hired salary indexSalary : Nat)
    (history : List History) (bonuses : List Bonus) (loadBP := 10000)
    (verifiedPayments := false) (factors : List (Nat × Nat × Nat) := [])
    (unitScale := 1) : Except String Average := do
  if !validDate date then throw "invalidDate"
  if !["day","hour","summed"].contains basis then throw "invalidBasis"
  let event := date / 100
  if !validYM hired || hired > event then throw "invalidHistory"
  if history.any (fun h => !validYM h.month || h.month < hired) then throw "invalidHistory"
  if hasDups (history.map (fun h => h.month)) then throw "invalidHistory"
  let mut seen := Std.HashSet.emptyWithCapacity (α := String)
  for h in history do
    if let some issues := h.safetyIssues? then
      if (issues.map (·.amount)).sum > h.excluded then throw "invalidSafetyIssue"
      for x in issues do
        if !validIssue h.month x || seen.contains x.id.trim then throw "invalidSafetyIssue"
        seen := seen.insert x.id.trim
  if hasDups (bonuses.map (fun b => b.id)) || bonuses.any (fun b => !validBonus b) then
    throw "invalidBonus"
  let bonuses := bonuses.filter fun b => !excludedAward (b.category?.getD "system") date
  if hasDups ((bonuses.filter (·.kind == "monthly")).map (·.first)) then throw "invalidBonus"
  -- Legacy month-only payments must precede the event month. Career has
  -- already compared full payment dates and rejected same-day ambiguity.
  let cutoff := if verifiedPayments then ymNext event else event
  let current ← selectHistory history (window event 12 hired)
  let (cp, cw) ← totalHistory factors cutoff indexSalary bonuses current
  if cp.num != 0 then finish basis "current" (fscale cp unitScale 1) cw
  else
    let previous ← selectHistory history (window event 24 hired)
    let (pp, pw) ← totalHistory factors cutoff indexSalary bonuses previous
    if pp.num != 0 then finish basis "previous" (fscale pp unitScale 1) pw
    else salaryResult event week hours salary loadBP basis

end Payroll
