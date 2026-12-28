import LeanPayrollKZ.Settlement

namespace Payroll
open Lean

structure InsuredMonth where
  month : Nat
  payer : String
  paid? : Option Nat
  received? : Option Nat
  base : Nat
  deriving FromJson, ToJson

structure FamilySupplement where
  average : Nat
  award : Nat
  document : String
  deriving FromJson, ToJson

-- A confirmed award in payment at 31 December is not a new application.
structure CareContinuation where
  asOf : Nat
  awardedOn : Nat
  activeAtYearEnd : Bool
  document : String
  gross : Nat
  deriving FromJson, ToJson

structure CareRepresentation where
  motherDiedOn : Nat
  motherAwarded : Bool
  document : String
  deriving FromJson, ToJson

structure CareResidence where
  category : String
  registeredOn : Nat
  permanent : Bool
  document : String
  treaty? : Option String
  deriving FromJson, ToJson

structure FamilyClaim where
  residence? : Option CareResidence
  representation? : Option CareRepresentation
  continuation? : Option CareContinuation
  appliedOn? : Option Nat
  birth? : Option Nat
  child? : Option Nat
  claimant? : Option String
  supplement? : Option FamilySupplement
  mode : String
  date : Nat
  kind : String
  evidence : String
  history : List InsuredMonth
  days? : Option Nat
  deriving FromJson, ToJson

private def fundMonth (ym : Nat) := ym / 100 * 12 + ym % 100

def fundMaximum (ym : Nat) : Nat :=
  7 * match ym/100 with
  | 2021 => 4250000
  | 2022 => 6000000
  | _ => (rulesFor ym true).mzp

def benefitMrp (ym : Nat) : Nat :=
  if ym ≥ 202701 then 432500 else (rulesFor ym true).mrp

def careMinimum (ym child : Nat) : Nat × Nat :=
  let rate := if child == 1 then 576 else if child == 2 then 681 else if child == 3 then 785 else 890
  let minimum := 100 * ((benefitMrp ym * rate + 9999)/10000)
  (minimum, 100 * ((minimum*10+899)/900))

def runFamily (q : FamilyClaim) : Except String Json := do
  if q.mode != "family" || !validDate q.date || q.evidence.trim.isEmpty then
    throw "invalidFamilyClaim"
  let ym := q.date/100
  let care := q.kind == "care"
  if let some a := q.continuation? then
    if !care || q.appliedOn?.isSome || !q.history.isEmpty || !a.activeAtYearEnd ||
        a.document.trim.isEmpty || a.gross == 0 || !validDate a.awardedOn ||
        a.awardedOn < q.date || a.awardedOn > 20261231 ||
        !validDate a.asOf || a.asOf < 20270101 || a.asOf > anniversary q.date 18 then
      throw "invalidContinuation"
  let period := if care then 24 else 12
  let mut warnings : List String := []
  let applied := q.appliedOn?.getD q.date
  if q.appliedOn?.isSome && (!care || !validDate applied || applied < q.date) then
    throw "invalidApplicationDate"
  if care && applied > anniversary q.date 18 then throw "careApplicationExpired"
  if q.date < 20270101 && applied ≥ 20270101 then warnings := "careTransitionReview" :: warnings
  let newRepresentative := care && applied ≥ 20270101 && q.claimant? == some "representative"
  if newRepresentative then
    let some proof := q.representation? | throw "claimantReview"
    if q.appliedOn?.isNone || proof.document.trim.isEmpty || proof.motherAwarded ||
        !validDate proof.motherDiedOn || proof.motherDiedOn < q.date || proof.motherDiedOn > applied then
      throw "claimantReview"
  else if q.representation?.isSome then throw "claimantReview"
  let mut seen := []
  let mut income := 0
  for item in q.history do
    let age := fundMonth ym - fundMonth item.month
    if item.month%100 < 1 || item.month%100 > 12 || age == 0 || age > period ||
        item.payer.trim.isEmpty || item.base > fundMaximum item.month then throw "invalidFundMonth"
    let key := (item.month,item.payer.trim)
    if seen.contains key then throw "duplicateFundMonth"
    seen := key :: seen
    for d in item.paid?.toList ++ item.received?.toList do
      if !evidenceDate d || d/100 < item.month then throw "invalidReceiptDate"
    if item.received?.any (fun d => item.paid?.any (· > d)) then throw "invalidReceiptDate"
    let cutoff := if q.date < 20250408 then item.received? <|> item.paid?
      else if q.date < 20260101 then item.paid? else item.received?
    if cutoff.isNone && (item.paid?.isSome || item.received?.isSome) then throw "missingFundDate"
    -- The preceding month exception does not reopen a filed care claim.
    if q.appliedOn?.any (fun a => item.received?.any (· > a)) then
      warnings := "afterApplication" :: warnings
      continue
    if let some d := cutoff then
      if d > q.date then
        warnings := "lateContributionReview" :: warnings
        if q.date < 20250408 then throw "priorFundDecisionRequired"
        if age != 1 then continue
    income := income + item.base
  let mut days := 0
  let mut minimum := 0
  let mut source := "fund"
  let mut gross := 0
  let mut supplement := 0
  let mut coefficient := 0
  if care then
    let some child := q.child? | throw "invalidChild"
    if child == 0 || q.supplement?.isSome || q.days?.isSome || q.birth?.isSome then
      throw "invalidChild"
    let claimant := q.claimant?.getD ""
    if !["mother","parent","representative"].contains claimant ||
        (applied ≥ 20270101 && claimant == "parent") then throw "claimantReview"
    if newRepresentative && income == 0 then throw "claimantReview"
    if claimant == "representative" then warnings := "representativeReview" :: warnings
    -- Monthly floor follows the allowance in force (Art. 82, rule 62).
    -- The ceiling stays tied to the date of entitlement (Art. 85).
    let assessment := (q.continuation?.map (·.asOf)).getD applied
    let ceiling := fundMaximum ym*4/10
    let (amount, floor) := careMinimum (assessment/100) child
    minimum := amount
    if let some award := q.continuation? then
      if award.gross > ceiling then throw "invalidContinuation"
      if award.gross < floor then warnings := "awardDifference" :: warnings
      gross := award.gross
    else if income == 0 then
      source := "budget"
      gross := minimum
    else
      let uncapped := 100 * roundRatio (income*4) (period*1000)
      gross := min ceiling (max floor uncapped)
      if uncapped < floor then warnings := "minimumReview" :: warnings
  else
    if q.child?.isSome || q.claimant?.isSome then throw "invalidFamilyClaim"
    if q.kind == "adoption" then
      let some birth := q.birth? | throw "invalidCertificate"
      if !evidenceDate birth || birth > q.date || q.days?.isSome then throw "invalidCertificate"
      let elapsed := if birth < 20230101 then
        (yearDates 2022 |>.filter (· ≥ birth)).length + ordinal q.date
        else ordinal q.date - ordinal birth
      days := 56 - elapsed
      if days == 0 then throw "invalidCertificate"
    else
      days := q.days?.getD 0
      if q.kind != "birth" || q.birth?.isSome || ![56,70,79,93,126,140,170,184].contains days then
        throw "invalidCertificate"
    if income == 0 then throw "noInsuredIncome"
    coefficient := roundRatio days 3
    let limited := if q.date ≥ 20250408 then min income (period*fundMaximum ym) else income
    gross := 100 * roundRatio (limited*coefficient) (period*1000)
    if let some s := q.supplement? then
      if s.document.trim.isEmpty then throw "missingEvidence"
      supplement := s.average - s.award
      if s.award != gross then warnings := "awardDifference" :: warnings
  -- Article 81(4)(3) concerns the budget allowance, not an insured award.
  let mut eligibleFrom := q.date
  if let some z := q.residence? then
    if source != "budget" || q.date < 20270101 || q.appliedOn?.isNone ||
        !z.permanent || !evidenceDate z.registeredOn || z.registeredOn > applied ||
        z.document.trim.isEmpty || !["foreign","kandas"].contains z.category ||
        (z.category == "foreign" && (z.treaty?.getD "").trim.isEmpty) then
      throw "careResidenceReview"
    eligibleFrom := max q.date z.registeredOn
  let opv := if source == "budget" then 0 else roundRatio gross 10
  let result := Json.mkObj [("gross",toJson gross),("opv",toJson opv),("net",toJson (gross-opv)),
    ("source",toJson source),("minimum",toJson minimum),("supplement",toJson supplement),
    ("days",toJson days),("warnings",toJson warnings.eraseDups),
    ("average",toJson (roundRatio income period)),("coefficientTenths",toJson coefficient),
    ("income",toJson income),("months",toJson period)]
  if care then
    let result := if q.residence?.isSome then result.setObjVal! "eligibleFrom" (toJson eligibleFrom) else result
    let result := if q.continuation?.isSome || applied ≥ 20270101 then
        result.setObjVal! "budgetOpvSubsidy" (toJson 0) else result
    let result := if let some award := q.continuation? then
        (result.setObjVal! "continued" (toJson true)).setObjVal! "asOf" (toJson award.asOf)
      else result
    return (result.setObjVal! "cashAnniversary" (toJson (anniversary q.date 18))).setObjVal!
      "leaveAnniversary" (toJson (anniversary q.date 36))
  return result

end Payroll
