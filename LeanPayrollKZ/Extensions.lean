import LeanPayrollKZ.Settlement
namespace Payroll
open Lean

structure Treaty where
  country : String
  certificate : String
  validFrom : Nat
  validThrough : Nat
  received : Nat
  auditEnd? : Option Nat
  paidOn : Nat
  review : String
  complete : Bool
  workDay : Nat
  stays : List (Nat × Nat)
  localEmployer : Bool
  localCost : Bool
  fixedBase : Bool
  projectPE : Bool
  related : Bool
  deriving FromJson, ToJson

structure TreatyResult where
  country : String
  article : Nat
  days : Nat
  exempt : Bool
  deadline : Nat
  late : Bool
  deriving ToJson

structure ResidenceCertificate where
  certificate : String
  country : String
  validFrom : Nat
  validThrough : Nat
  received : Nat
  review : String
  deriving FromJson, ToJson

structure ServicePortion where
  document : String
  fee : Nat
  treaty? : Option Treaty
  cash? : Option (List Json) := none
  certificates? : Option (List ResidenceCertificate) := none
  deriving FromJson, ToJson

structure ActRelief where
  document : String
  fee : Nat
  taxable : Nat
  treaty? : Option TreatyResult
  cashTax? : Option Json := none
  deriving ToJson

structure CrossBorder where
  tax : String
  citizenship : String
  social : String
  workCountry : String
  taxProof : String
  socialProof : String
  treaty? : Option Treaty
  deriving FromJson, ToJson

def foreignCoverage (x : CrossBorder) (insured : Coverage) : Except String Coverage := do
  if x.workCountry != "KZ" || !["resident","nonresident"].contains x.tax ||
      x.taxProof.trim.isEmpty || x.socialProof.trim.isEmpty ||
      x.citizenship.length != 2 || !x.citizenship.toList.all Char.isUpper then
    throw "foreignReview"
  if x.social == "temporary" then
    if ["KZ","RU","BY","AM","KG"].contains x.citizenship then throw "coverageReview"
    return ⟨false,false,false,0,false,false⟩
  if x.social == "eaeu" && ["RU","BY","AM","KG"].contains x.citizenship then return insured
  if x.social == "permanent" then return insured
  throw "coverageReview"

-- Payroll years have a one-year margin for presence intervals and certificates.
private def lengths (y : Nat) := monthLengths (if y%4 == 0 then 2024 else 2023)

private def civil (d : Nat) : Bool :=
  let y := d/10000
  let m := d/100%100
  2022 ≤ y && y ≤ 2028 && 1 ≤ m && m ≤ 12 && d%100 > 0 &&
    d%100 ≤ (lengths y)[m-1]?.getD 0

def serialDay (d : Nat) :=
  let y := d/10000
  (y-2022)*365 + (if y > 2024 then 1 else 0) +
    ((lengths y).take (d/100%100-1)).sum + d%100

-- Half-open intervals. Windows start on every day, including in the
-- middle of a stay. The anniversary of Feb 29 normalizes to March 1.
def present (spans : List (Nat × Nat)) (lo hi : Nat) : Nat :=
  spans.foldl (fun n p => n + (min p.2 hi - max p.1 lo)) 0

private def presence (ym : Nat) (z : Treaty) (contract : Bool) : Except String Nat := do
  let y := ym/100
  let mut spans := []
  let mut last := 0
  for (lo,hi) in z.stays do
    if !civil lo || !civil hi || lo > hi || last ≥ lo then throw "invalidStay"
    spans := (serialDay lo, serialDay hi + 1) :: spans
    last := hi
  if !z.stays.any (fun p => p.1 ≤ z.workDay && z.workDay ≤ p.2) then throw "invalidStay"
  if z.country == "CN" then
    return present spans (serialDay (y*10000+101)) (serialDay ((y+1)*10000+101))
  -- Some conventions test every window starting or ending in the tax
  -- year, even if that window does not intersect this particular payslip.
  let wholeYear := ["BY","KG","IN","DE","TJ","GE","AM"].contains z.country ||
    (z.country == "AZ" && !contract)
  let first := if wholeYear then y*100+1 else ym
  let lastMonth := if wholeYear then y*100+12 else ym
  let mut best := 0
  for year in [y-1,y] do
    for m in List.range 12 do
      let start := year*10000 + (m+1)*100
      if start/100 ≥ first-100 && start/100 ≤ lastMonth then
        for day in List.range ((lengths year)[m]?.getD 0) do
          let lo := start+day+1
          let hi := lo+10000
          if hi > first*100+1 then
            best := max best (present spans (serialDay lo) (serialDay hi))
  return best

def treatyDeadline (z : Treaty) : Except String Nat := do
  let mut deadline := (z.paidOn/10000+1)*10000 + 331
  if let some last := z.auditEnd? then
    if !validDate last || last ≤ z.paidOn then throw "auditReview"
    let prior := allDates.filter (fun d => d < last && dayNorm d 5 40 > 0)
    let some fifth := prior.reverse[4]? | throw "auditReview"
    deadline := min deadline fifth
  return deadline

def treatyDecision (x : CrossBorder) (ym : Nat) (contract : Bool) (cashBasis := false) :
    Except String (Option TreatyResult) := do
  let some z := x.treaty? | return none
  if x.tax != "nonresident" || !["RU","CN","UZ","AM","BY","KG","IN","TR","DE","GB","TJ","GE","AZ"].contains z.country || !z.complete ||
      z.review.trim.isEmpty || z.certificate.trim.isEmpty || z.related || z.projectPE ||
      !validDate z.workDay || z.workDay/100 != ym then throw "treatyReview"
  if !civil z.validFrom || !civil z.validThrough || !civil z.received ||
      !validDate z.paidOn || z.paidOn < z.workDay || (!cashBasis && z.paidOn/10000 != ym/100) ||
      z.validFrom > z.workDay || z.validThrough < z.workDay ||
      z.received < z.validFrom then throw "certificateReview"
  let deadline ← treatyDeadline z
  if !cashBasis && z.received > deadline then throw "certificateDeadline"
  -- AM Art. 14 is employment. BY protocol Art. 8 has an atypical
  -- "not exceeding" source test, so do not infer relief for services.
  if contract && ["AM","BY"].contains z.country then throw "independentReview"
  let days ← presence ym z contract
  let exempt := if contract then
      !z.fixedBase && (["RU","KG","TR"].contains z.country ||
        (if ["CN","IN"].contains z.country then days < 183 else days ≤ 183))
    else !z.localEmployer && !z.localCost && days ≤ 183
  return some ⟨z.country, if contract || z.country == "AM" then 14 else 15, days, exempt, deadline, z.received > z.paidOn⟩

-- Domestic withholding before treaty relief, separately from insurance.
def foreignSlip (r : Rules) (prev : Opening) (s : Slip) (contract exempt : Bool) (hubBase := 0) (serviceExempt := 0) :
    Except String Slip := do
  if prev.unused + prev.basic != 0 || (r.priorMonths == 0 && prev.taxable + prev.tax != 0) then
    throw "invalidOpening"
  -- Art. 692(1) refers to Art. 738(4). Only qualifying wages leave the gross base.
  let taxable := if exempt then 0 else s.gross - hubBase - serviceExempt
  let ytd := prev.taxable + taxable
  let tax ← if contract then do
      if 5*prev.tax > prev.taxable + 2*r.priorMonths ||
          prev.taxable > 5*prev.tax + 2*r.priorMonths then throw "invalidOpening"
      pure (prev.tax + roundRatio taxable 5)
    else do
      if !validTaxOpening r prev then throw "invalidOpening"
      pure (if r.legacy then prev.tax + roundRatio taxable 10 else
        roundRatio (annualNumerator ytd r.mrp) 100)
  let ipn := (tax : Int) - prev.tax
  let net := s.net + s.ipn - ipn
  if net < 0 then throw "insufficientIncome"
  return {s with taxable, ipn, net, closing := ⟨ytd,tax,0,0⟩}

structure NonresidentScale where
  threshold : Nat
  prior : Nat
  lower : Nat
  upper : Nat
  annualIPN : Int
  monthlyIPN : Nat
  delta : Int
  deriving ToJson

-- The comparison is informational only. Do not feed it into closing balances.
def scaleComparison (r : Rules) (prev : Opening) (s : Slip) : NonresidentScale :=
  let threshold := 8500*r.mrp
  let lower := min s.taxable (threshold - prev.taxable)
  let monthly := roundRatio (annualNumerator s.taxable r.mrp) 100
  ⟨threshold,prev.taxable,lower,s.taxable-lower,s.ipn,monthly,s.ipn-monthly⟩

structure ContractFacts where
  renewedOn? : Option Nat
  signedOn : Nat
  jobFunction : Bool
  personalSubordination : Bool
  wage : Bool
  deriving FromJson, ToJson

def ContractFacts.effectiveSigning (f : ContractFacts) : Nat :=
  f.renewedOn?.getD f.signedOn

structure SocialRounding where
  method : String
  evidence : String
  deriving FromJson, ToJson

structure Services where
  treaty? : Option Treaty
  socialRounding? : Option SocialRounding
  facts? : Option ContractFacts
  fee : Nat
  independent : Bool
  review : String
  socialLimit? : Option String
  deriving FromJson, ToJson

def checkFacts (ym : Nat) (f : ContractFacts) (asWage := false) : Except String String := do
  if !validDate f.signedOn || !validDate f.effectiveSigning ||
      f.effectiveSigning < f.signedOn || f.effectiveSigning/100 > ym then throw "invalidSigningDate"
  if f.jobFunction || f.personalSubordination || f.wage then
    if asWage then return "employment"
    if f.effectiveSigning ≥ 20260608 then throw "employmentRequired"
    throw "contractReview"
  if asWage then throw "contractReview"
  return "independent"

-- Arts. 26(1-1) and 27 of the Labour Code. The relevant date is signing.
def qualify (ym : Nat) (x : Services) : Except String String := do
  if x.review.trim.isEmpty || x.fee == 0 then throw "contractReview"
  let some f := x.facts? | do
    if ym ≥ 202606 then throw "contractFactsRequired"
    if !x.independent then throw "contractReview"
    return "legacyReview"
  let asWage := !x.independent && x.socialLimit?.isNone && x.socialRounding?.isNone && x.treaty?.isNone
  let decision ← checkFacts ym f asWage
  if !x.independent && !asWage then throw "contractReview"
  return decision

structure ServicePart where
  treaty? : Option TreatyResult
  fee : Nat
  opv : Nat
  vosms : Nat
  so : Nat
  wageBase : Nat
  feeBase : Nat
  ceiling : Nat
  roundingGap : Nat
  limitApplied : String
  sharedBase : Nat
  separateBase : Nat
  sharedTotal : Nat
  separateTotal : Nat
  combinedTotal : Nat
  totalSO : Nat
  rounding : String
  sharedSO : Nat
  separateSO : Nat
  basic : Nat
  taxable : Nat
  ipn : Nat
  deriving ToJson

-- Apply monthly caps once to payroll and fees. Only the service portion
-- of social insurance is withheld from the worker.
-- Dated coverage restricts contribution bases, never the gross cash entitlement.
structure InsuredIncome where
  wage : Nat
  fee : Nat
  hazardous : Nat

def addServices (r : Rules) (s : Slip) (c : Coverage) (x : Services)
    (nonresident := false) (treaty : Option TreatyResult := none) (serviceExempt := 0)
    (insured : Option InsuredIncome := none) :
    Except String (Slip × ServicePart) := do
  if !x.independent || x.review.trim.isEmpty || x.fee == 0 ||
      x.socialLimit?.any (fun z => !["shared","separate"].contains z) then throw "contractReview"
  let total := s.gross + x.fee
  let eligible := insured.getD ⟨s.gross,x.fee,0⟩
  let covered := eligible.wage + eligible.fee
  let health := (if r.legacy then 10 else 20)*r.mzp - c.otherHealthBase
  let p ← if c.pension then payment r (min covered (50*r.mzp)) 10 else pure 0
  let v ← if c.health then payment r (min covered health * 2) 100 .medical else pure 0
  let opv := p - s.opv
  let vosms := v - s.vosms
  let base := eligible.fee - opv
  -- Rules 229 §§7,10-1 limit the assessment base. Apply §14 only afterwards.
  let ceiling := 7*r.mzp
  let wageBase := if c.social then socialBase (eligible.wage - s.opv) r.mzp else 0
  let soBase := if !c.social || r.year < 2025 then 0
                else if r.legacy then socialBase base r.mzp else min base ceiling
  let sharedBase := min soBase (ceiling - wageBase)
  let separate ← payment r soBase 20 .social
  let shared ← payment r sharedBase 20 .social
  if !r.legacy && x.socialLimit? == some "separate" then throw "sharedLimitRequired"
  if r.year == 2025 && sharedBase != soBase && x.socialLimit?.isNone then
    throw "limitDecisionRequired"
  let method := if r.year < 2025 then "none" else x.socialLimit?.getD "shared"
  let rounding := (x.socialRounding?.map (·.method)).getD "sources"
  if x.socialRounding?.any (fun d => d.evidence.trim.isEmpty || method != "shared" ||
      !["sources","combined"].contains d.method) then throw "socialRoundingReview"
  let feeBase := if method == "shared" then sharedBase else soBase
  let once ← if r.year < 2025 then pure s.so else payment r (wageBase + sharedBase) 20 .social
  let gap := if method == "shared" then s.so + shared - once else 0
  -- Preserve the employer's rounded charge. Only the residual is withheld.
  let so := if method != "shared" then separate
            else if rounding == "combined" then once - s.so else shared
  if opv + vosms + so > x.fee then throw "insufficientContractIncome"
  let income := x.fee - opv - vosms - so
  -- Independent nonresident services have their own gross withholding.
  -- Only employment feeds the progressive opening, even for the same agent.
  let basic := if nonresident || r.year < 2025 then 0 else min income s.closing.unused
  let taxable := if treaty.any (·.exempt) then 0 else if nonresident then x.fee - serviceExempt else income - basic
  let ytd := s.closing.taxable + taxable
  -- Round the combined monthly liability once to preserve validTaxOpening.
  let tax := if r.legacy then s.closing.tax - roundRatio s.taxable 10 +
                              roundRatio (s.taxable + taxable) 10
             else roundRatio (annualNumerator ytd r.mrp) 100
  let ipn := if nonresident then roundRatio taxable 5 else tax - s.closing.tax
  if ipn > income then throw "insufficientContractIncome"
  let closing : Opening := if nonresident then s.closing else
    ⟨ytd,tax,s.closing.basic+basic,s.closing.unused-basic⟩
  let slip := {s with
    gross := total, opv := p, vosms := v, closing,
    basic_deduction := s.basic_deduction + basic, taxable := s.taxable + taxable,
    ipn := s.ipn + ipn, net := s.net + income - ipn,
    gross_plus_employer := s.gross_plus_employer + x.fee}
  return (slip, ⟨treaty,x.fee,opv,vosms,so,wageBase,feeBase,ceiling,gap,method,sharedBase,soBase,
    s.so+shared,s.so+separate,once,s.so+so,rounding,shared,separate,basic,taxable,ipn⟩)

structure Expense where
  accidentCover? : Option String
  direct? : Option Bool
  id : String
  date : Nat
  kind : String
  amount : Nat
  evidence : String
  firstDay? : Option Nat
  limit? : Option Nat
  deriving FromJson, ToJson

structure ExpensePart where
  id : String
  exempt : Nat
  taxable : Nat
  deriving ToJson

def expenseLines (ym mrp : Nat) (xs : List Expense) : Except String (List ExpensePart) := do
  let mut daily := []
  let mut parts := []
  for x in xs do
    if x.id.trim.isEmpty || x.id.trim != x.id || x.evidence.trim.isEmpty || x.amount == 0 ||
        x.date/100 != ym || !validDate x.date then throw "invalidExpense"
    if let some cover := x.accidentCover? then
      if ym < 202701 || x.kind != "occupationalBenefit" then throw "invalidAccidentCover"
      -- Social Code 195-1(3). A single employer line cannot settle components 1–3.
      match cover with
      | "insured" => pure ()
      | "uninsured" => throw "threeProfessionalPaymentsRequired"
      | "stateInstitution" => throw "stateProfessionalReview"
      | _ => throw "invalidAccidentCover"
    let trip := ["domestic","abroad"].contains x.kind
    let field := x.kind == "field"
    let relocation := x.kind == "relocationRent"
    let allowance := ["rotationMeal","trainingDomestic","trainingAbroad"].contains x.kind
    let agreed := x.kind == "itinerant" || (field && ym ≥ 202601)
    if x.firstDay?.isSome != (trip || relocation) || x.limit?.isSome != agreed ||
        (agreed && x.limit?.getD 0 == 0) then throw "invalidExpense"
    if trip || field || allowance then
      if daily.contains x.date then throw "duplicateDay"
      daily := x.date :: daily
    let cap ← if relocation then do
        let start := x.firstDay?.getD 0
        if !civil start || start > x.date then throw "invalidRelocation"
        pure (if serialDay x.date - serialDay start < 30 then x.amount else 0)
      else if allowance then pure ((if x.kind == "trainingAbroad" then 8 else 6)*mrp)
      else if trip then do
        let some start := x.firstDay? | throw "invalidTrip"
        if !civil start || start > x.date then throw "invalidTrip"
        pure (if serialDay x.date - serialDay start ≥ 40 then 0
              else (if x.kind == "domestic" then 6 else 8)*mrp)
      else if field then pure (if agreed then min (6*mrp) (x.limit?.getD 0) else 2*mrp)
      else if agreed then pure (x.limit?.getD 0)
      else if ["fare","lodging","visa","relocationFare","relocationFreight","rotationHousing",
               "commute","ppe","uniform","tuition","trainingFare","occupationalBenefit"].contains x.kind then pure x.amount
      else throw "invalidExpense"
    let excluded := min x.amount cap
    parts := ⟨x.id,excluded,x.amount - excluded⟩ :: parts
  return parts.reverse

end Payroll
