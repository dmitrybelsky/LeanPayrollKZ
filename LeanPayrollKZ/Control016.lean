import LeanPayrollKZ.FilingWindow

namespace Payroll.Domain.Control016
open Lean

-- F76 points 2 and 4, ordinary returns only. The witness is a signed
-- diagnostic, never an amount to insert into the return.
def possible (months x : Nat) : Bool := decide (x ≤ months)

theorem possible_iff (months x : Nat) :
    possible months x = true ↔ ∃ ag : Nat, months = ag + x := by
  simp only [possible, decide_eq_true_eq]
  constructor
  · intro h
    exact ⟨months - x, by omega⟩
  · rintro ⟨ag,h⟩
    omega

private def suppliedSum (q : Json) (form key : String) : R (Option Nat) := do
  let mut total := none
  for row in ← rows q form do
    if has row key then total := some (total.getD 0 + (← nat row key))
  return total

-- Report a missing operand as null. The workbook comparison uses the sum
-- of the supplied entries (zero for an empty sum), as in Strict200.
def analyze (qs : List Json) (quarterEvidence : Array Json) : R Json := do
  ensure (qs.length == 4 && quarterEvidence.size == 4) "annualScope"
  let mut prior := 0
  let mut annual := 0
  let mut annexes := 0
  let mut aligned := true
  let mut mismatches := #[]
  let mut overhang : Option Int := none
  let mut periods := #[]
  let mut blocked := #[]
  let mut incomplete := #[]
  for q in qs, proof in quarterEvidence, index in [1:5] do
    let n ← nat q "period"
    ensure ((← nat q "year") == 2025 && !(← field q "closing" : Bool)) "ordinary2025Only"
    ensure (n == index && (← nat proof "period") == n) "quarterMismatch"
    let ag ← suppliedSum q "02" "AG"
    let x ← suppliedSum q "05" "X"
    let slots : List String ← field q "slots"
    let mut sum : Option Nat := none
    if ["I","II","III"].all (fun m => slots.contains ("01.016." ++ m)) then
      let some row := (← rows q "local").find? (fun r =>
        r.getObjValD "line" == toJson "01.016") | throw "missing016Total"
      let ms : List Nat ← field row "months"
      ensure (ms.length == 3) "months016"
      let registered ← field (α := List Nat) proof "monthlyBaseTiyn"
      ensure (registered.length == 3) "months016"
      for month in [1:4], value in ms, basis in registered do
        if value != basis then
          mismatches := mismatches.push (monthKey (202500 + (n-1)*3 + month))
      sum := some ms.sum
    let expected := ag.getD 0 + x.getD 0
    let actual := (q.getObjValD "lines").getObjValD "01.016"
    match sum with
    | none =>
      incomplete := incomplete.push n
      aligned := false
    | some v =>
      let resident ← nat proof "residentBaseTiyn"
      aligned := aligned && actual == toJson v && v == resident + ag.getD 0 && (n == 4 || x.isNone)
      annual := annual + v
      if n < 4 then prior := prior + resident
      else overhang := some ((x.getD 0 : Int) - resident)
      if v != expected || actual != toJson v then blocked := blocked.push n
    annexes := annexes + expected
    periods := periods.push (obj [("period",toJson n),("liquidationQ1",toJson false),
      ("agTiyn",toJson ag),("xTiyn",toJson x),("reportedTiyn",actual),
      ("monthSumTiyn",toJson sum),("literalSumTiyn",toJson expected),
      ("requiredAgTiyn",toJson (sum.map fun v => (v : Int) - x.getD 0)),
      ("minimumExcessTiyn",toJson (sum.map fun v => x.getD 0 - v)),
      ("nonnegativeAgPossible",toJson (sum.map fun v => possible v (x.getD 0)))])
  let verdict := if !blocked.isEmpty then toJson false
    else if incomplete.isEmpty then toJson true else Json.null
  return obj [("periodReconciliationPassed",toJson (aligned && mismatches.isEmpty && annual == annexes)),
    ("mismatchedMonths",toJson mismatches),
    ("annualFromMonthsTiyn",if incomplete.isEmpty then toJson annual else Json.null),
    ("annualFromAnnexesTiyn",toJson annexes),
    ("priorDomesticTiyn",if incomplete.any (· < 4) then Json.null else toJson prior),
    ("q4AnnualOverhangTiyn",toJson overhang),
    ("periods",toJson periods),("blockedPeriods",toJson blocked),
    ("incompletePeriods",toJson incomplete),("fixedAmountsPass",verdict),
    ("serverStatus",toJson "unverified")]

end Payroll.Domain.Control016
