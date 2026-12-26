import LeanPayrollKZ.Settlement

namespace Payroll
open Lean

-- One consolidated payment base per month, per person and tax agent.
structure TaxMonth where
  month : Nat
  gross : Nat
  regime : String
  status : String
  statusFrom? : Option Nat
  basic : Bool
  employmentChange : Bool
  paymentMonth? : Option Nat
  personal? : Option Bool
  dependants? : Option Nat
  family? : Option String
  medical? : Option Nat
  mortgage? : Option Nat
  voluntary? : Option Nat
  preliminary? : Option Nat
  otherHealthBase? : Option Nat
  opvElection? : Option Bool
  hazardous? : Option Nat
  evidence? : Option String
  deriving FromJson, ToJson

structure Credits where
  personal : Nat := 0
  dependent : Nat := 0
  medical : Nat := 0
  preliminary : Nat := 0
  carry : Nat := 0
  deriving FromJson, ToJson, BEq

structure TaxLedger where
  mode : String
  birthYear : Nat
  opening : Opening
  source? : Option Json
  openingSource? : Option String
  credits? : Option Credits
  months : List TaxMonth
  deriving FromJson, ToJson

structure EPRule where
  tariffBP : Nat       -- полный тариф, сотые процента
  coeffBP  : List Nat  -- ИПН, ОПВ, ВОСМС, ОПВР, СО, ООСМС

def epTable : List (Nat × EPRule) :=
  [(2023, ⟨2000, [900, 5000, 1000, 0,    1600, 1500]⟩),
   (2024, ⟨2150, [840, 4650, 930,  695,  1490, 1395]⟩),
   (2025, ⟨2380, [760, 4200, 840,  1050, 1890, 1260]⟩),
   (2026, ⟨2480, [730, 4030, 810,  1410, 1810, 1210]⟩),
   (2027, ⟨2580, [700, 3880, 780,  1740, 1740, 1160]⟩)]

theorem epTable_coeffs_sum :
    epTable.all (fun r => r.2.coeffBP.sum == 10000) = true := by
  decide

structure SinglePayment where
  full : Nat
  due : Nat
  exempt : Nat
  excess : Nat
  deriving ToJson

structure Assessment where
  month : Nat
  slip : Slip
  oppv : Nat
  employer : Nat
  withheld : Int
  personal : Nat
  additional : Nat
  credits : Credits
  single? : Option SinglePayment := none
  deriving ToJson

-- These are verified full-month statuses. Pension for service by itself
-- does not establish that the statutory retirement age has been reached.
private def coverageFor (m : TaxMonth) (birth : Nat) : Except String Coverage := do
  let y := m.month / 100
  if birth + 18 > y || birth + 110 < y then throw "invalidAge"
  let atAge := m.status == "retired" || m.status == "ageOnly"
  if atAge then
    if birth + 61 > y then throw "invalidAge"
  else if birth + 63 < y || (birth + 61 ≤ y && (m.evidence?.getD "").trim.isEmpty) then
    throw "retirementReview"
  if atAge && birth + 63 ≥ y && m.statusFrom?.isNone then
    throw "statusDateRequired"
  if let some d := m.statusFrom? then
    if !validDate d || d > m.month*100+1 ||
        (atAge && d/10000 < birth+61) then throw "statusDateRequired"
  let elect := m.opvElection?.getD false
  if elect && m.status != "permanent12" then throw "invalidElection"
  if m.status != "ordinary" && (m.evidence?.getD "").trim.isEmpty then throw "missingEvidence"
  let other := m.otherHealthBase?.getD 0
  if other > 0 then
    if (m.evidence?.getD "").trim.isEmpty then throw "missingEvidence"
    if m.regime == "single" || !["ordinary","veteran"].contains m.status then
      throw "invalidHealthBase"
  match m.status with
  | "ordinary" | "veteran" => return {otherHealthBase := other}
  | "student" | "group3" | "temporary12" | "decoratedMother" => return {health := false}
  | "permanent12" => return {pension := elect, employerPension := false, health := false}
  | "ageOnly" => return {pension := false, employerPension := false, social := false, professional := false}
  | "retired" => return ⟨false,false,false,0,false,false⟩
  | "servicePension" => return ⟨false,false,false,0,true,false⟩
  | _ => throw "unsupportedProfile"

-- Cumulative rounding makes each difference telescope, including at one tiyn.
private def portion (total bp : Nat) := roundRatio (total * bp) 10000

private def allocateFrom (total offset : Nat) : List Nat → List Nat
  | [] => []
  | bp :: rest => (portion total (offset+bp) - portion total offset) ::
                  allocateFrom total (offset+bp) rest

def distribute (total : Nat) (shares : List Nat) : List Nat :=
  allocateFrom total 0 shares

private theorem allocation_sum (total offset : Nat) (shares : List Nat) :
    (allocateFrom total offset shares).sum + portion total offset =
      portion total (offset + shares.sum) := by
  induction shares generalizing offset with
  | nil => simp [allocateFrom]
  | cons bp rest ih =>
    have h : portion total offset ≤ portion total (offset+bp) := by
      unfold portion roundRatio
      have hmul := Nat.mul_le_mul_left total (Nat.le_add_right offset bp)
      omega
    simp only [allocateFrom, List.sum_cons, ← Nat.add_assoc]
    rw [← ih (offset+bp)]
    omega

theorem distribute_conserves (total : Nat) (shares : List Nat) (h : shares.sum = 10000) :
    (distribute total shares).sum = total := by
  have a := allocation_sum total 0 shares
  rw [h] at a
  unfold distribute
  simp [portion, roundRatio] at a
  omega

private def singleAssessment (m : TaxMonth) (r : Rules) (prev : Opening) (used : Credits)
    (oppv birth : Nat) (c : Coverage) : Except String Assessment := do
  if (m.evidence?.getD "").trim.isEmpty then throw "missingEvidence"
  if m.basic || m.personal?.getD false || used != {} ||
      prev.tax + prev.basic + prev.taxable + prev.unused != 0 then throw "singleConflict"
  let some rule := epTable.lookup r.year | throw "unsupportedPeriod"
  let total := roundRatio (m.gross * rule.tariffBP) 10000
  let [ipn,p,v,e,s,h] := distribute total rule.coeffBP | throw "invalidTable"
  let eligible := [ipn, if c.pension then p else 0, if c.health then v else 0,
    if c.employerPension && birth ≥ 1975 then e else 0, if c.social then s else 0,
    if c.health then h else 0]
  let ceilings := [total, 5*r.mzp, (if r.legacy then 10 else 20)*r.mzp*2/100,
    50*r.mzp*r.opvrPermille/1000, 7*r.mzp*(if r.year < 2025 then 32 else 45)/1000,
    (if r.legacy then 10 else 40)*r.mzp*3/100]
  let [_,opv,vosms,opvr,so,oosms] := eligible.zipWith min ceilings | throw "invalidTable"
  let held := ipn + opv + vosms
  let cost := opvr + so + oosms + oppv
  let due := held + cost - oppv
  let slip : Slip := ⟨periodLabel m.month,r.version,0,0,m.gross,opv,vosms,0,m.gross,
    ipn,m.gross - (held : Int),opvr,oosms,so,0,m.gross+cost,prev⟩
  return ⟨m.month,slip,oppv,cost,held,0,0,used,some ⟨total,due,total - eligible.sum,eligible.sum - due⟩⟩

structure ClaimRoom where
  personal : Nat
  dependent : Nat
  other : Nat
  medical : Nat
  preliminary : Nat

private def claimRoom (m : TaxMonth) (r : Rules) (used : Credits) : Except String ClaimRoom := do
  let family ← match m.family? with
    | none => pure 0
    | some "sole" => pure (47*r.mrp/2)
    | some "split" => pure (47*r.mrp/4)
    | _ => throw "invalidFamily"
  let medical := m.medical?.getD 0
  let expenses := m.mortgage?.getD 0 + m.voluntary?.getD 0
  let plan := m.preliminary?.getD 0
  let n := m.dependants?.getD 0
  let claim := m.personal?.getD false
  if (claim || n + medical + expenses + family + plan + used.carry > 0) &&
      (m.evidence?.getD "").trim.isEmpty then throw "missingEvidence"
  if m.regime == "single" && (claim || n + medical + expenses + family + plan > 0) then
    throw "singleConflict"
  if m.regime == "contract" && medical + expenses + family + plan + used.carry > 0 then
    throw "invalidContract"
  if (r.year ≥ 2025 && medical + expenses + used.medical > 0) ||
      (r.year != 2025 && family + plan + used.preliminary > 0) ||
      (!r.legacy && used.carry > 0) then throw "invalidClaimPeriod"
  if (r.priorMonths == 0 && used != {}) || used.medical > 94*r.mrp ||
      used.preliminary + plan > 282*r.mrp ||
      used.personal > (if r.legacy then 882 else 5000)*r.mrp then throw "invalidCredits"
  let high := ["temporary12","permanent12"].contains m.status
  let limit := (if !r.legacy && high then 5000 else 882)*r.mrp
  if claim && !(high || m.status == "group3" || m.status == "veteran") then throw "invalidClaim"
  if claim && used.personal > limit then throw "statusChangeReview"
  let med := min medical (94*r.mrp - used.medical)
  return ⟨if claim then limit - used.personal else 0, n*882*r.mrp - used.dependent,
          used.carry + family + plan + med + expenses, med, plan⟩

private def assessMonth (m : TaxMonth) (birth : Nat) (prev : Opening) (used : Credits) :
    Except String Assessment := do
  let r := rulesFor m.month true
  if !supportedYear r.year || m.month%100 < 1 || m.month%100 > 12 then throw "unsupportedPeriod"
  let contract := m.regime == "contract"
  if contract && (m.employmentChange || m.hazardous?.getD 0 != 0 ||
      (r.year < 2025 && (m.basic || prev.unused > 0))) then throw "invalidContract"
  if !["company","contract"].contains m.regime && (m.evidence?.getD "").trim.isEmpty then
    throw "missingEvidence"
  let paidIn := m.paymentMonth?.getD m.month
  if m.paymentMonth?.isSome && (!["entrepreneur","farm"].contains m.regime ||
      paidIn < m.month || !validDate (paidIn*100+1)) then throw "invalidPaymentMonth"
  let paymentMRP := (rulesFor paidIn true).mrp
  let policy ← match m.regime with
    | "company" | "contract" | "single" => pure SocialTax.normal
    | "entrepreneur" => pure (SocialTax.fixed paymentMRP)
    | "agriculture" => if r.legacy then throw "unsupportedProfile" else pure SocialTax.agricultural
    | "farm" => if r.legacy then throw "unsupportedProfile" else pure (SocialTax.farm paymentMRP)
    | "simplified" | "specialized" => if r.legacy then throw "unsupportedProfile" else pure SocialTax.exempt
    | _ => throw "unsupportedProfile"
  let c ← coverageFor m birth
  let harmful := m.hazardous?.getD 0
  if harmful > m.gross then throw "invalidHazardousBase"
  if harmful > 0 && (m.evidence?.getD "").trim.isEmpty then throw "missingEvidence"
  let oppv ← if !c.professional then pure 0 else payment r (harmful * 5) 100
  let claims ← claimRoom m r used
  if m.regime == "single" then return ← singleAssessment m r prev used oppv birth c
  let room := claims.personal + claims.dependent + claims.other
  let (s, applied) ← assessIncome r prev (periodLabel m.month) birth 0 0 m.gross m.basic
    m.employmentChange c contract room policy
  let personal := min applied claims.personal
  let dependent := min (applied - personal) claims.dependent
  let credits : Credits := ⟨used.personal + personal, used.dependent + dependent,
    used.medical + claims.medical, used.preliminary + claims.preliminary,
    claims.other - (applied - personal - dependent)⟩
  let cost := s.gross_plus_employer + oppv
  return ⟨m.month, {s with gross_plus_employer := cost}, oppv, cost - s.gross, (s.gross : Int) - s.net,
          personal, applied, credits, none⟩

def assessTaxes (q : TaxLedger) (advances : List Nat := []) : Except String Json := do
  if q.mode != "taxes" then throw "invalidInput"
  let some first := q.months.head? | throw "missingMonth"
  if q.months.any (fun m => m.regime != first.regime) then throw "mixedRegimes"
  let o := q.opening
  let history := o.tax + o.taxable + o.basic + o.unused > 0 || q.credits?.getD {} != {}
  if (history || q.openingSource?.isSome) && (q.openingSource?.getD "").trim.isEmpty then
    throw "invalidOpeningSource"
  let mut rows := []
  let mut expected := 0
  let mut prev := q.opening
  let mut used := q.credits?.getD {}
  if q.source?.isSome && advances.length != q.months.length then throw "invalidSource"
  let paid := if q.source?.isSome then advances else List.replicate q.months.length 0
  for (m, advance) in q.months.zip paid do
    if expected != 0 && expected != m.month then throw "monthMismatch"
    if expected != 0 && m.month%100 == 1 then
      prev := ⟨0,0,0,0⟩
      used := {}
    let a ← assessMonth m q.birthYear prev used
    used := a.credits
    let rules := rulesFor m.month true
    let mut warnings : List String := []
    if m.hazardous?.getD 0 > 50*rules.mzp && a.oppv > 0 then
      warnings := "professionalCapReview" :: warnings
    if let some ep := a.single? then
      if ep.excess > 0 then warnings := "singleExcessReview" :: warnings
      if let some rule := epTable.lookup rules.year then
        if rule.coeffBP.any (fun bp => ep.full * bp % 10000 != 0) then
          warnings := "singleRoundingReview" :: warnings
    let row := ((toJson a).setObjVal! "paid" (toJson advance)).setObjVal! "warnings" (toJson warnings)
    rows := row.setObjVal! "balance" (toJson (a.slip.net - advance)) :: rows
    prev := carryOpening (rulesFor m.month true) a.slip.closing
    expected := if m.month%100 == 12 then m.month+89 else m.month+1
  if expected % 100 == 1 then
    prev := ⟨0,0,0,0⟩
    used := {}
  return Json.mkObj [("months",toJson rows.reverse), ("nextOpening",toJson prev),
                     ("nextCredits", toJson used)]

end Payroll
