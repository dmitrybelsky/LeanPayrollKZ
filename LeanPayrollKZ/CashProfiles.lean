import LeanPayrollKZ.CashFx
import LeanPayrollKZ.UnifiedFlows

namespace Payroll.Domain.Existing
open Lean

private abbrev Periods := Std.TreeMap String (List Json)

private def readPeriods (policy : Json) (asOf : Nat) : R Periods := do
  let mut people : Periods := {}
  for r in ← opt policy "residencePeriods" ([] : List Json) do
    let person ← payText r "person"
    let first ← nat r "first"
    let last ← nat r "last"
    let confirmed ← nat r "confirmedOn"
    let tax ← str r "tax"
    discard (payText r "document")
    discard (payText r "approvedBy")
    ensure (validDate first && validDate last && first ≤ last && first/10000 == last/10000 &&
      [2025,2026].contains (first/10000) && validDate confirmed && confirmed ≤ asOf &&
      ["resident","nonresident"].contains tax) "invalidResidencePeriod"
    if tax == "resident" then discard (nat r "priorBase")
    else ensure (!has r "priorBase") "unexpectedResidentBase"
    let known := people.getD person []
    for earlier in known do
      ensure (last < (← nat earlier "first") || first > (← nat earlier "last")) "residenceOverlap"
    people := people.insert person (r :: known)
  return people

-- One chronological pass across all approved acts of the person. The
-- documented opening carries other income, never another copy of this act.
private def assignResidence (events adjustments : List Json) (people : Periods) (approved : List String) : R (List Json) := do
  let mut scheduled := #[]
  let mut roots : Std.TreeMap String String := {}
  for e in events do
    let id ← payText e "id"
    ensure (!roots.contains id) "duplicateOperation"
    let ref ← opt e "original" (← opt e "reissueOf" "")
    roots := roots.insert id (roots.getD ref id)
    let person ← payText e "person"
    if !people.contains person || !approved.contains (← opt e "act" "") || !has e "gross" then
      ensure (!has e "deduction" && !has e "externalBase") "unexpectedResidentBase"
      continue
    scheduled := scheduled.push (((← nat e "date"),(← nat e "minute"),(← payText e "id")),e)
  let mut undo : Std.TreeMap String String := {}
  for a in adjustments do
    if (← str a "action") != "reverse" then continue
    let id ← payText a "id"
    let ref ← payText a "original"
    if let some root := roots[ref]? then
      undo := undo.insert id root
      scheduled := scheduled.push (((← nat a "date"),(← nat a "minute"),id),a)
  let mut used : Std.TreeMap String Nat := {}
  let mut updated : Std.TreeMap String Json := {}
  let mut running : Std.TreeMap (String × Nat) (Nat × Nat) := {}
  let mut covered : Std.HashSet String := {}
  for ((d,_,id),e) in scheduled.toList.mergeSort (fun a b => compare a.1 b.1 != .gt) do
    if let some root := undo[id]? then
      if let some original := updated[root]? then
        if (original.getObjValD "cashResidence").getObjValD "tax" == toJson "resident" then
          let key := (← payText original "person",(← nat original "date")/10000)
          let some (first,prior) := running[key]? | throw "residentReversal"
          let count := used.getD root 0
          let released ← residentSlice original e count
          ensure (released ≤ prior) "residentReversal"
          running := running.insert key (first,prior-released)
          used := used.insert root (count + (← opt e "foreignGross" (← nat e "gross")))
      continue
    let person ← payText e "person"
    let some r := (people.getD person []).find? (fun p =>
      (nat p "first").toOption.getD 0 ≤ d && d ≤ (nat p "last").toOption.getD 0) | throw "residenceGap"
    covered := covered.insert person
    let mut evidence := r
    if (← str r "tax") == "resident" then
      let k := (person,d/10000)
      let first ← nat r "first"
      let opening ← nat r "priorBase"
      let (start,prior) := running.getD k (first,opening)
      ensure (start == first || opening ≥ prior) "residentBaseRollback"
      let external ← opt e "externalBase" (0 : Nat)
      let deduction ← opt e "deduction" (0 : Nat)
      if external + deduction > 0 then discard (payText e "baseEvidence")
      let base := (if start == first then prior else opening) + external
      let fx := e.getObjValD "cashFx"
      if has e "cashFx" && !has fx "taxGross" then
        ensure (r.getObjValD "fxBasis" == toJson "book" && (payText r "fxDecision").isOk) "residentFxReview"
      ensure (!has fx "taxGross" || !has r "fxBasis") "conflictingFxBasis"
      let gross ← opt fx "taxGross" (← nat e "gross")
      ensure (deduction ≤ gross) "residentDeduction"
      running := running.insert k (first,base+gross-deduction)
      evidence := r.setObjVal! "priorBase" (toJson base)
    else ensure (!has e "deduction" && !has e "externalBase") "unexpectedResidentBase"
    updated := updated.insert id (e.setObjVal! "cashResidence" evidence)
  ensure (people.keys.all covered.contains) "unusedResidence"
  return events.map (fun e => updated.getD ((str e "id").toOption.getD "") e)

def prepareCashProfiles (j scope : Json) (asOf : Nat) : R Json := do
  let policy := scope.getObjValD "unified"
  let approvals ← opt policy "services" ([] : List Json)
  let mut approved := []
  for a in approvals do
    if ← opt a "cashBasis" false then approved := (← payText a "document") :: approved
  let events := j.getObjValD "events"
  let people ← readPeriods policy asOf
  let raw ← rows events "payments"
  for e in raw do
    ensure (!has e "cashResidence" && !has e "cashFx") "derivedCashField"
  let (payments,advances) ← priceCash j policy asOf raw
  let payments ← assignResidence payments (← opt events "ipnAdjustments" ([] : List Json)) people approved
  let j := j.setObjVal! "advanceLedger" (toJson advances)
  return j.setObjVal! "events" (events.setObjVal! "payments" (toJson payments))

def preserveCashProfiles (a b : Json) : R Unit := do
  let old := a.getObjValD "unified"
  let now := b.getObjValD "unified"
  for k in ["residencePeriods","fxRates","annualResidence","advanceContracts","advanceTax","advanceCorrections"] do
    let current ← opt now k ([] : List Json)
    for r in ← opt old k ([] : List Json) do
      ensure (current.contains r) "changedCashEvidence"
  let current ← indexLines (← opt now "services" ([] : List Json)) ["document"]
  for r in ← opt old "services" ([] : List Json) do
    if ← opt r "cashBasis" false then
      let some next := current[[← payText r "document"]]? | throw "changedCashEvidence"
      ensure ((← opt next "cashBasis" false) &&
        next.getObjValD "foreignFee" == r.getObjValD "foreignFee") "changedCashEvidence"
      let certs ← opt next "certificates" ([] : List Json)
      for c in ← opt r "certificates" ([] : List Json) do
        ensure (certs.contains c) "changedCashEvidence"

end Payroll.Domain.Existing
