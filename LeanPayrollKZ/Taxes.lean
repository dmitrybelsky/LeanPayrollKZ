import LeanPayrollKZ.TreatyCash
import LeanPayrollKZ.TaxMatrix
import LeanPayrollKZ.Allocation
import LeanPayrollKZ.Family
import LeanPayrollKZ.Earnings
import LeanPayrollKZ.Collections

namespace Payroll
open Lean

-- One consolidated payment base per month, per person and tax agent.
structure StatusSegment where
  start : Nat
  stop : Nat
  gross : Nat
  status : String
  evidence : String
  opvElection? : Option Bool
  deriving FromJson, ToJson

structure FundDecision where
  window : String
  evidence : String
  deriving FromJson, ToJson

structure FundDecisions where
  pension? : Option FundDecision
  employerPension? : Option FundDecision
  health? : Option FundDecision
  employerHealth? : Option FundDecision
  social? : Option FundDecision
  deriving FromJson, ToJson

structure HealthCertificate where
  previous : Nat
  document : String
  deriving FromJson, ToJson

structure SectorPart where
  items? : Option (List String)
  id : String
  start : Nat
  stop : Nat
  amount : Nat
  kind : String
  document : String
  deriving FromJson, ToJson

structure SectorWage where
  parts? : Option (List SectorPart)
  priorityCosts? : Option Nat
  totalCosts? : Option Nat
  kind : String
  start : Nat
  stop : Nat
  document : String
  deriving FromJson, ToJson

structure ResidenceChange where
  previous : String
  effective : Nat
  confirmedOn : Nat
  document : String
  deriving FromJson, ToJson

structure PensionAllocation where
  amounts? : Option (List Nat)
  method : String
  evidence : String
  deriving FromJson, ToJson

structure ServiceAct where
  signedOn : Nat
  document : String
  deriving FromJson, ToJson

structure FamilyChild where
  document : String
  born : Nat
  deriving FromJson, ToJson

-- Use certificate references, not dates, as identifiers (twins).
private def qualifyingMinors (children : List FamilyChild) : Except String Nat := do
  let refs := children.map (fun c => c.document.trim)
  if refs.contains "" || refs.eraseDups.length != refs.length then throw "invalidFamilyProof"
  let mut count := 0
  for child in children do
    let d := child.born
    let month := d / 100 % 100
    if d < 19010101 || d > 20251231 || month == 0 || month > 12 ||
        d%100 == 0 || d%100 > (monthLengths (d/10000))[month-1]?.getD 0 then
      throw "invalidFamilyProof"
    if d ≤ 20250101 && anniversary d 216 > 20250101 then count := count+1
  if count < 4 then throw "familyEligibility"
  return count

structure TaxMonth where
  opvAllocation? : Option PensionAllocation
  serviceAct? : Option ServiceAct
  contractFacts? : Option ContractFacts
  residenceChange? : Option ResidenceChange
  sector? : Option SectorWage
  agroRelief? : Option Bool
  matrix? : Option Bool
  healthCertificate? : Option HealthCertificate
  contracts? : Option (List ContractShare)
  payMix? : Option PayMix
  familyClaim? : Option FamilyClaim
  targetNet? : Option Nat
  collection? : Option Collection
  earnings? : Option (List Earning)
  funds? : Option FundDecisions
  month : Nat
  gross : Nat
  regime : String
  status : String
  segments? : Option (List StatusSegment)
  expenses? : Option (List Expense)
  services? : Option Services
  servicePortions? : Option (List ServicePortion)
  crossBorder? : Option CrossBorder
  statusFrom? : Option Nat
  basic : Bool
  employmentChange : Bool
  paymentMonth? : Option Nat
  personal? : Option Bool
  dependants? : Option Nat
  family? : Option String
  familyChildren? : Option (List FamilyChild)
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
  aidOpening? : Option AidUsed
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
  treaty? : Option TreatyResult := none
  services? : Option ServicePart := none
  expenses : List ExpensePart := []
  eligible? : Option EligiblePay := none
  reduction : Nat := 0
  qualification? : Option String := none
  sectorAudit? : Option Json := none
  actReliefs? : Option (List ActRelief) := none
  deriving ToJson

-- These are verified full-month statuses. Pension for service by itself
-- does not establish that the statutory retirement age has been reached.
private def coverageFor (m : TaxMonth) (birth : Nat) (asOf : Option Nat := none) : Except String Coverage := do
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
    if !evidenceDate d || d > asOf.getD (m.month*100+1) ||
        (atAge && d/10000 < birth+61) then throw "statusDateRequired"
  let elect := m.opvElection?.getD false
  if elect && m.status != "permanent12" then throw "invalidElection"
  if m.status != "ordinary" && (m.evidence?.getD "").trim.isEmpty then throw "missingEvidence"
  let mut other := m.otherHealthBase?.getD 0
  if let some certificate := m.healthCertificate? then
    let rules := rulesFor m.month true
    if certificate.document.trim.isEmpty || m.otherHealthBase?.isSome ||
        m.regime != "company" || m.status != "ordinary" || m.crossBorder?.isSome ||
        m.services?.isSome then throw "invalidCertificate"
    other := min certificate.previous ((if rules.legacy then 10 else 20)*rules.mzp)
  if other > 0 && m.healthCertificate?.isNone then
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

private def fundFlag (choice : Option FundDecision) (first last current : Coverage)
    (eligible : Coverage → Bool) : Bool :=
  match choice.map (·.window) with
  | some "start" => eligible first
  | some "end" => eligible last
  | _ => eligible current

-- Determine eligibility before applying any monthly floor, cap or rounding.
private def splitBases (m : TaxMonth) (birth : Nat) (xs : List StatusSegment) :
    Except String (EligiblePay × List Classified) := do
  if m.status != "split" || m.regime != "company" || m.statusFrom?.isSome ||
      m.services?.isSome || m.crossBorder?.isSome || m.expenses?.isSome ||
      m.otherHealthBase?.isSome || m.opvElection?.isSome || m.hazardous?.isSome ||
      (m.evidence?.getD "").trim.isEmpty || xs.length < 2 then throw "segmentReview"
  let funds := m.funds?.getD ⟨none,none,none,none,none⟩
  let decisions := [funds.pension?,funds.employerPension?,funds.health?,funds.employerHealth?,funds.social?].filterMap id
  if m.funds?.isSome && decisions.isEmpty then throw "fundReview"
  for f in decisions do
    if f.evidence.trim.isEmpty || !["segments","start","end"].contains f.window then
      throw "fundReview"
  let mut parts := []
  let mut next := m.month*100+1
  let mut atAge := false
  let mut retired := false
  let mut total := 0
  for x in xs do
    if x.start != next || x.stop < x.start || !validDate x.stop || x.stop/100 != m.month ||
        x.evidence.trim.isEmpty then throw "invalidSegment"
    let aged := ["ageOnly","retired"].contains x.status
    if (atAge && !aged) || (retired && x.status != "retired") then throw "retirementReview"
    retired := x.status == "retired"
    atAge := aged
    let part := {m with
      status := x.status, evidence? := some x.evidence,
      statusFrom? := some x.start, opvElection? := x.opvElection?}
    let c ← coverageFor part birth (some x.start)
    parts := (x.start,x.gross,c) :: parts
    total := total + x.gross
    next := x.stop+1
  if total != m.gross || validDate next then throw "invalidSegment"
  let some (_,_,last) := parts.head? | throw "invalidSegment"
  let some (_,_,first) := parts.getLast? | throw "invalidSegment"
  let mut b : EligiblePay := ⟨0,0,0,0⟩
  let mut disjoint := false
  let mut lines := []
  for (start,gross,c) in parts do
    let amount := fun choice flag => if fundFlag choice first last c flag then gross else 0
    let p := amount funds.pension? Coverage.pension
    let sc := amount funds.social? Coverage.social
    if p > sc then disjoint := true
    let ep := amount funds.employerPension? Coverage.employerPension
    let health := amount funds.health? Coverage.health
    let oosms := amount (funds.employerHealth? <|> funds.health?) Coverage.health
    b := ⟨b.pension+p,b.employerPension+ep,b.health+health,b.social+sc⟩
    let pension := if m.month ≥ 202401 && birth ≥ 1975 then ep else 0
    let objects : Objects := ⟨gross,p,pension,0,health,oosms,sc,gross⟩
    lines := (⟨"@" ++ toString start,"salary",gross,objects,"segment"⟩ : Classified) :: lines
  -- Only subtract all OPV when the SO base includes all pensionable earnings.
  if (disjoint && b.social > 0) != m.opvAllocation?.isSome then throw "opvWindowReview"
  return (b,lines)

-- Apply the monthly OPV cap and rounding once. Largest remainders use
-- chronological order. A nontrivial intersection requires explicit authority.
private def intervalPension (m : TaxMonth) (lines : List Classified) (total : Nat) :
    Except String (List Nat × Nat) := do
  let weights := lines.map (·.bases.opv)
  if m.opvAllocation?.any (·.evidence.trim.isEmpty) then throw "opvWindowReview"
  let amounts ← match m.opvAllocation? with
    | none | some ⟨none,"proportional",_⟩ => shareMoney total weights
    | some ⟨some ns,"document",_⟩ => do
      if ns.length != weights.length || ns.sum != total ||
          (ns.zip weights).any (fun (n,w) => n > (w+9)/10) then throw "opvWindowReview"
      pure ns
    | _ => throw "opvWindowReview"
  let matched := lines.zipWith (fun x n => if x.bases.so > 0 then n else 0) amounts
  return (amounts, matched.sum)

private def windowTotals (a : Assessment) : Json :=
  let s := a.slip
  Json.mkObj [("opv",toJson s.opv),("opvr",toJson s.opvr),("vosms",toJson s.vosms),
    ("oosms",toJson s.oosms),("so",toJson s.so),("sn",toJson s.sn),("ipn",toJson s.ipn),
    ("net",toJson s.net),("employer",toJson a.employer)]

private def windowAudit (m : TaxMonth) (birth : Nat) (xs : List StatusSegment)
    (selected byDate atEnd : Assessment) : Except String Json := do
  let (bases,lines) ← splitBases m birth xs
  let (parts,matched) ← intervalPension m lines selected.slip.opv
  let intervals := (xs.zip (lines.zip parts)).map fun (x,line,n) =>
    Json.mkObj [("start",toJson x.start),("stop",toJson x.stop),("status",toJson x.status),
      ("bases",toJson line.bases),("opv",toJson n),
      ("opvForSO",toJson (if line.bases.so > 0 then n else 0))]
  return Json.mkObj [("intervals",toJson intervals),("opvForSO",toJson matched),
    ("opvOutsideSO",toJson (selected.slip.opv-matched)),
    ("socialBase",toJson (socialBase (bases.social-matched) (rulesFor m.month true).mzp)),
    ("allocation",toJson m.opvAllocation?),("decisions",toJson m.funds?),
    ("selected",windowTotals selected),("segments",windowTotals byDate),("end",windowTotals atEnd)]

-- Paragraph 13 of the single-payment rules: send sub-tiyn remainders to IPN.
private def socialShares (total : Nat) (rates : List Nat) : List Nat :=
  rates.map fun bp => total * bp / 10000

def distribute (total : Nat) : List Nat → List Nat
  | [] => []
  | _ :: rates =>
    let parts := socialShares total rates
    (total - parts.sum) :: parts

private theorem shares_bound (total : Nat) (rates : List Nat) :
    (socialShares total rates).sum * 10000 ≤ total * rates.sum := by
  induction rates with
  | nil => simp [socialShares]
  | cons bp rest ih =>
    change (total * bp / 10000 + (socialShares total rest).sum) * 10000 ≤
      total * (bp + rest.sum)
    rw [Nat.add_mul, Nat.mul_add]
    exact Nat.add_le_add (Nat.div_mul_le_self _ _) ih

theorem distribute_conserves (total : Nat) (shares : List Nat) (h : shares.sum = 10000) :
    (distribute total shares).sum = total := by
  cases shares with
  | nil => simp at h
  | cons ipn rest =>
    simp only [List.sum_cons] at h
    have hrs : rest.sum ≤ 10000 := by omega
    have hbound := Nat.le_trans (shares_bound total rest) (Nat.mul_le_mul_left total hrs)
    have hs : (socialShares total rest).sum ≤ total := by omega
    exact Nat.sub_add_cancel hs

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
  return ⟨m.month,slip,oppv,cost,held,0,0,used,some ⟨total,due,total - eligible.sum,eligible.sum - due⟩, none, none, [], none, 0, none, none, none⟩

structure ClaimRoom where
  personal : Nat
  dependent : Nat
  other : Nat
  medical : Nat
  preliminary : Nat

private def claimRoom (m : TaxMonth) (r : Rules) (used : Credits)
    (medicalRelief : Nat) : Except String ClaimRoom := do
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
  let statuses := m.status :: (m.segments?.getD []).map (·.status)
  let high := statuses.any (["temporary12","permanent12"].contains ·)
  let low := statuses.any (["group3","veteran"].contains ·)
  if claim && high && low && !r.legacy then throw "statusChangeReview"
  let limit := (if !r.legacy && high then 5000 else 882)*r.mrp
  if claim && !(high || low) then throw "invalidClaim"
  if claim && used.personal > limit then throw "statusChangeReview"
  let med := min medical (94*r.mrp - used.medical - medicalRelief)
  return ⟨if claim then limit - used.personal else 0, n*882*r.mrp - used.dependent,
          used.carry + family + plan + med + expenses, med, plan⟩

-- A source reference can overlap another one in time, but its money
-- enters exactly once. Dates verify entitlement, not the share of payroll.
structure SectorSplit where
  kind : String
  ordinary : Nat
  special : Nat
  normalBases : Objects
  specialBases : Objects
  parkRelief : Bool
  lines : List Classified

private def sectorSplit (m : TaxMonth) (extras : Earnings) (expenses : List ExpensePart)
    (w : SectorWage) (parts : List SectorPart) :
    Except String SectorSplit := do
  let park := w.kind == "park"
  if m.regime != "company" || !["grant","park","agriculture","hub"].contains w.kind || w.document.trim.isEmpty ||
      !validDate w.start || !validDate w.stop || w.start > w.stop ||
      w.priorityCosts?.isSome != park || w.totalCosts?.isSome != park ||
      m.crossBorder?.any (fun x => w.kind != "hub" || (m.month < 202601 && x.tax != "resident") || x.treaty?.isSome) ||
      m.services?.isSome || m.familyClaim?.isSome || m.targetNet?.isSome ||
      m.segments?.isSome || m.contracts?.isSome || m.hazardous?.isSome ||
      extras.lines.any (·.kind == "hubCitizen") || m.collection?.isSome then throw "sectorReview"
  let foreignHub := w.kind == "hub" && m.crossBorder?.any (·.citizenship != "KZ")
  let mut items := extras.lines.map fun x => classify m.month x.id x.kind x.amount x.exempt
  for (x,e) in (m.expenses?.getD []).zip expenses do
    items := classify m.month x.id x.kind x.amount e.exempt :: items
  let mut normalLines := []
  let mut specialLines := []
  let mut special := 0
  let mut ordinary := 0
  let mut lines := []
  let mut seen := Std.HashSet.emptyWithCapacity (α := String)
  for p in parts do
    if p.id.trim.isEmpty || p.id != p.id.trim || seen.contains p.id || p.amount == 0 ||
        p.document.trim.isEmpty || !validDate p.start || !validDate p.stop || p.start > p.stop ||
        p.start/100 != m.month || p.stop/100 != m.month ||
        (p.kind != "ordinary" && p.kind != w.kind) then throw "invalidSectorPart"
    seen := seen.insert p.id
    let eligible := p.kind == w.kind
    if eligible then
      -- Old park rule starts on the first of the agreement month.
      let first := if park && m.month < 202601 then w.start/100*100+1 else w.start
      if p.start < first || p.stop > w.stop then throw "sectorDates"
      special := special + p.amount
    else ordinary := ordinary + p.amount
    let mut chunk := [classify m.month p.id "salary" p.amount 0]
    for id in p.items?.getD [] do
      let some line := items.find? (·.id == id) | throw "sectorItem"
      if seen.contains id then throw "sectorItem"
      seen := seen.insert id
      let dated := (m.expenses?.getD []).any (fun x => x.id == id && (x.date < p.start || x.date > p.stop)) ||
        (m.earnings?.getD []).any (fun x => x.id == id && x.date?.any (fun d => d < p.start || d > p.stop))
      if dated then throw "sectorDates"
      chunk := line :: chunk
      if eligible then special := special + line.bases.ipn
      else ordinary := ordinary + line.bases.ipn
    for line in chunk.reverse do
      let bases := if eligible && w.kind == "grant" && m.month < 202601 then
        {line.bases with sn := 0}
        else if eligible && w.kind == "hub" then
          {line.bases with ipn := 0, vosms := 0, oosms := 0, sn := if foreignHub then 0 else line.bases.sn}
        else line.bases
      let record := {line with rule := if line.rule == "ordinary" then p.kind else line.rule, bases}
      if eligible then specialLines := record :: specialLines else normalLines := record :: normalLines
      lines := record :: lines
  if lines.length != parts.length + items.length then throw "sectorItem"
  if special == 0 || ordinary + special != m.gross + (expenses.map (·.taxable)).sum then
    throw "sectorMismatch"
  let priority := w.priorityCosts?.getD 0
  let costs := w.totalCosts?.getD 0
  if park && (priority < special || costs < priority || costs < ordinary + special) then throw "sectorReview"
  return ⟨w.kind,ordinary,special,sumObjects normalLines,sumObjects specialLines,
    park && m.month < 202601 && 10*priority ≥ 7*costs,lines.reverse⟩

private def sectorTax (m : TaxMonth) (r : Rules) (p : SectorSplit) (s : Slip) :
    Except String (Slip × Json) := do
  let [opv,opvSpecial] ← shareMoney s.opv [p.normalBases.opv,p.specialBases.opv] | throw "sectorMismatch"
  let [health,healthSpecial] ← shareMoney s.vosms [p.normalBases.vosms,p.specialBases.vosms] | throw "sectorMismatch"
  let regular := p.normalBases.sn - opv - health
  let reduced := p.specialBases.sn - opvSpecial - healthSpecial
  let base := snBase (regular+reduced) r.mrp (!r.legacy && m.employmentChange)
  let [normal,eligible] ← shareMoney base [regular,reduced] | throw "sectorMismatch"
  let due := roundRatio (base * (if r.year < 2025 then 95 else 110)) 1000 - s.so
  let [first,second] ← shareMoney due [normal,eligible] | throw "sectorMismatch"
  let tax := if r.legacy then
               if p.parkRelief then first
               else if p.kind == "agriculture" then first + roundRatio (3*second) 10
               else due
             else if p.kind == "agriculture" then roundRatio (normal*60+eligible*18) 1000
             else roundRatio (base*6) 100
  -- Preserve the rounded monthly liability when projecting the two FNO cells.
  let specialTax ← if r.legacy then pure (tax-first) else do
    let weights := [normal*60,eligible*(if p.kind == "agriculture" then 18 else 60)]
    let [_,part] ← shareMoney tax weights | throw "sectorMismatch"
    pure part
  let audit := Json.mkObj [("ordinaryTax",toJson (tax-specialTax)),("specialTax",toJson specialTax),
    ("parkRelief",toJson p.parkRelief), ("ordinaryBase",toJson normal),("specialBase",toJson eligible),
    ("opvSpecial",toJson opvSpecial),("vosmsSpecial",toJson healthSpecial),
    ("ordinary",toJson p.ordinary),("special",toJson p.special),("socialTax",toJson tax)]
  return ({s with sn := tax, gross_plus_employer := s.gross_plus_employer - s.sn + tax}, audit)

private def exemptEmployer (m : TaxMonth) (r : Rules) : Except String Bool := do
  let some w := m.sector? | return false
  let hub := w.kind == "hub"
  let park := w.kind == "park"
  if park then
    let some eligible := w.priorityCosts? | throw "sectorReview"
    let some total := w.totalCosts? | throw "sectorReview"
    if total == 0 || eligible > total || eligible < m.gross then throw "sectorReview"
  else if w.priorityCosts?.isSome || w.totalCosts?.isSome then throw "sectorReview"
  if m.regime != "company" || (!park && !hub && w.kind != "grant") || w.document.trim.isEmpty ||
        !validDate w.start || !validDate w.stop || w.start/100 > m.month || (!park && w.start > m.month*100+1) ||
        w.stop/100 < m.month || (w.stop/100 == m.month && validDate (w.stop+1)) ||
        m.earnings?.isSome || m.expenses?.isSome || m.services?.isSome ||
        m.familyClaim?.isSome || m.targetNet?.isSome || m.segments?.isSome ||
        m.crossBorder?.any (fun x => !hub || (m.month < 202601 && x.tax != "resident") || x.treaty?.isSome) ||
        (hub && (m.basic || m.healthCertificate?.isSome || m.otherHealthBase?.isSome)) then
      throw "sectorReview"
  if hub then return m.crossBorder?.any (·.citizenship != "KZ")
  return r.legacy && (!park || 10*w.priorityCosts?.getD 0 ≥ 7*w.totalCosts?.getD 0)

-- Insurance ceilings are monthly. Treaty eligibility is specific to each act.
private def actReliefs (m : TaxMonth) : Except String (Option (List ActRelief)) := do
  let some parts := m.servicePortions? | return none
  let some border := m.crossBorder? | throw "treatyReview"
  let contract := m.regime == "contract"
  let fee := if contract then m.gross else (m.services?.map (·.fee)).getD 0
  if border.tax != "nonresident" || parts.isEmpty || (parts.map (·.fee)).sum != fee ||
      m.sector?.isSome || m.targetNet?.isSome || m.segments?.isSome ||
      (if contract then border.treaty?.isSome || m.contractFacts?.isNone
       else m.regime != "company" || !m.services?.any (fun x => x.independent && x.treaty?.isNone)) then
    throw "servicePortions"
  let mut seen : Std.HashSet String := {}
  let mut out : Array ActRelief := #[]
  for p in parts do
    if p.document.trim.isEmpty || seen.contains p.document || p.fee == 0 then throw "servicePortions"
    seen := seen.insert p.document
    out := out.push (← assessPortion border m.month p)
  return some out.toList

-- Reconcile the independently timed portions before writs and contract
-- allocation. Only the nonresident service base belongs in the 20% opening.
private def pricePortions (parts : List ActRelief) (s : Slip) (service : Option ServicePart) :
    Except String (Slip × Option ServicePart) := do
  let mut resident := 0
  let mut residentTax := 0
  for part in parts do
    if let some report := part.cashTax? then
      resident := resident + (← Domain.opt report "residentBase" (0 : Nat))
      residentTax := residentTax + (← Domain.opt report "residentIpn" (0 : Nat))
  let base := (parts.map (·.taxable)).sum
  let nonresident := base-resident
  let nrTax := roundRatio nonresident 5
  let tax := nrTax+residentTax
  if tax > s.net then throw "insufficientContractIncome"
  let closing := if service.isSome then s.closing else
    {s.closing with taxable := s.closing.taxable+nonresident, tax := s.closing.tax+nrTax}
  let result := {s with taxable := s.taxable+base, ipn := s.ipn+tax, net := s.net-tax, closing}
  return (result,service.map (fun f => {f with taxable := base, ipn := tax}))

private def assessMonth (m : TaxMonth) (birth : Nat) (prev : Opening) (used : Credits)
    (extras : Earnings := {}) (insured : Option InsuredIncome := none) : Except String Assessment := do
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
  let hub := m.sector?.any (fun w => w.kind == "hub" && w.parts?.isNone)
  let expenses ← expenseLines m.month r.mrp (m.expenses?.getD [])
  let splitSector ← match m.sector? with
    | some w => w.parts?.mapM (sectorSplit m extras expenses w)
    | none => pure none
  let sectorExclusion ← if splitSector.isSome then pure false else exemptEmployer m r
  let legacyAgro := m.regime == "agriculture" && r.legacy
  let splitAgro := r.legacy && splitSector.any (·.kind == "agriculture")
  if m.agroRelief?.getD false != (legacyAgro || splitAgro) then throw "agricultureReview"
  let policy ← match m.regime with
    | "company" | "contract" | "single" => pure SocialTax.normal
    | "entrepreneur" => pure (SocialTax.fixed paymentMRP)
    | "agriculture" => pure (if r.legacy then SocialTax.normal else SocialTax.agricultural)
    | "farm" => if r.legacy then throw "unsupportedProfile" else pure (SocialTax.farm paymentMRP)
    | "specialized" | "farmSpecial" => pure SocialTax.exempt
    | "retail" => if r.legacy then pure SocialTax.exempt else throw "unsupportedProfile"
    | "simplified" => if r.legacy then throw "unsupportedProfile" else pure SocialTax.exempt
    | _ => throw "unsupportedProfile"
  let policy := if sectorExclusion then SocialTax.exempt else policy
  if m.expenses?.isSome && (m.regime != "company" || m.crossBorder?.any (·.treaty?.isSome)) then
    throw "expenseReview"
  let special := (m.expenses?.getD []).filter (·.kind == "occupationalBenefit")
  if let some x := special.head? then
    if special.length != 1 || !x.direct?.getD false || r.year < 2024 || birth+55 > r.year ||
        ["retired","ageOnly"].contains m.status || x.amount != livingMinimum r.year then
      throw "professionalPaymentReview"
  if m.contractFacts?.isSome && !contract then throw "contractReview"
  let qualification ← if contract then m.contractFacts?.mapM (fun f => checkFacts m.month f)
    else m.services?.mapM (qualify m.month)
  let reclassified := qualification == some "employment"
  if let some act := m.serviceAct? then
    if (!contract && m.services?.isNone) || reclassified || act.document.trim.isEmpty ||
        !validDate act.signedOn || act.signedOn/100 != m.month ||
        (m.contractFacts? <|> m.services?.bind (·.facts?)).any (·.effectiveSigning > act.signedOn) then
      throw "invalidServiceAct"
  let extraWage := if reclassified then (m.services?.map (·.fee)).getD 0 else 0
  let gross := m.gross + extraWage + (expenses.map (·.taxable)).sum
  if m.funds?.isSome && m.segments?.isNone then throw "fundReview"
  if m.opvAllocation?.isSome && m.segments?.isNone then throw "opvWindowReview"
  let split ← m.segments?.mapM (splitBases m birth)
  let bases := split.map Prod.fst
  let matched ← split.mapM fun (b,lines) => do
    let total ← pensionDue r b.pension
    pure (← intervalPension m lines total).2
  let employerHealth := split.map fun (_,lines) => (sumObjects lines).oosms
  let additions := extras.lines.map (fun x => classify m.month x.id x.kind x.amount x.exempt)
  let additions := if let some claim := m.familyClaim? then
    let delta := claim.supplement?.map (fun t => t.average-t.award) |>.getD 0
    classify m.month "@family" "maternity" delta (min delta (12*r.mrp)) 0 claim.date :: additions
    else additions
  let totals := sumObjects additions
  let regular := gross - totals.ipn
  let objects := if additions.isEmpty then bases else
    some (⟨regular+totals.opv,regular+totals.opvr,regular+totals.vosms,regular+totals.so⟩ : EligiblePay)
  let fee := if reclassified then none else m.services?
  let localCoverage ← if bases.isSome then pure {} else coverageFor {m with services? := fee} birth
  let nonresident := m.crossBorder?.any (fun x => x.tax == "nonresident")
  let c ← match m.crossBorder? with
    | none => pure localCoverage
    | some x => do
      if !["company","contract"].contains m.regime || (x.social == "temporary" &&
          (m.status != "ordinary" || m.otherHealthBase?.isSome)) then throw "coverageReview"
      foreignCoverage x localCoverage
  let treaty ← match m.crossBorder? with
    | some x => treatyDecision x m.month contract
    | none => pure none
  let harmful := m.hazardous?.getD 0
  if harmful > m.gross then throw "invalidHazardousBase"
  if harmful > 0 && (m.evidence?.getD "").trim.isEmpty then throw "missingEvidence"
  let (objects, harmful) ← match insured with
    | none => pure (objects, harmful)
    | some b => do
      if objects.isSome || m.status != "ordinary" || m.crossBorder?.isNone ||
          m.sector?.isSome || m.expenses?.isSome || m.otherHealthBase?.isSome ||
          m.targetNet?.isSome || m.payMix?.isSome || reclassified || b.hazardous > harmful ||
          b.hazardous > b.wage || b.wage > (if contract then 0 else gross) ||
          b.fee > (if contract then gross else (fee.map (·.fee)).getD 0) then
        throw "annualInsuranceScope"
      let n := if contract then b.fee else b.wage
      pure (some ⟨n,n,n,n⟩,b.hazardous)
  let oppv ← if !c.professional then pure 0 else payment r (harmful * 5) 100
  let claims ← claimRoom m r used extras.medicalRelief
  if m.services?.isSome && m.regime != "company" then throw "contractReview"
  if fee.isSome && (m.personal?.isSome || m.dependants?.isSome ||
      m.family?.isSome || claims.other != 0) then throw "contractReview"
  let reliefs ← actReliefs m
  let serviceExempt := ((reliefs.getD []).map (·.fee)).sum
  if m.regime == "single" then return ← singleAssessment m r prev used oppv birth c
  let room := claims.personal + claims.dependent + claims.other
  if nonresident && (m.basic || room != 0 || used != {} || m.personal?.getD false ||
      m.dependants?.isSome) then throw "nonresidentDeduction"
  if hub && room != 0 then throw "sectorReview"
  let c := if hub then {c with health := false} else c
  let hubBase := if let some p := splitSector then (if p.kind == "hub" then p.special else 0) else 0
  let objects := if hubBase == 0 then objects else
    let b := objects.getD ⟨gross,gross,gross,gross⟩
    some {b with health := (splitSector.map (·.normalBases.vosms)).getD b.health}
  let excludedNet ← if hubBase == 0 then pure 0 else do
    let opv ← if c.pension then pensionDue r gross else pure 0
    let [_,part] ← shareMoney opv [gross-hubBase,hubBase] | throw "sectorMismatch"
    pure (hubBase-part)
  let prior := if nonresident then (⟨0,0,0,0⟩ : Opening) else prev
  let (s, applied) ← assessIncome r prior (periodLabel m.month) birth 0 0 gross m.basic
    m.employmentChange c contract room policy objects extras.exempt extras.healthOnly (totals.sn - totals.ipn) matched employerHealth excludedNet
  let s ← if nonresident then foreignSlip r prev s contract (treaty.any (·.exempt)) hubBase (if contract then serviceExempt else 0) else pure s
  -- Full-month qualifying employment adds nothing to taxable YTD.
  let s := if hub then
      {s with ipn := 0, net := s.net + s.ipn, basic_deduction := 0, taxable := 0, closing := prev}
    else s
  -- NK 700(3): first deduct social contributions, then reduce the balance.
  let s := if legacyAgro then
      let due := roundRatio (3*s.sn) 10
      {s with sn := due, gross_plus_employer := s.gross_plus_employer - s.sn + due}
    else s
  let (s, sectorAudit) ← match splitSector with
    | none => pure (s, none)
    | some parts => do
      let (slip, audit) ← sectorTax m r parts s
      pure (slip, some audit)
  let personal := min applied claims.personal
  let dependent := min (applied - personal) claims.dependent
  let credits : Credits := ⟨used.personal + personal, used.dependent + dependent,
    used.medical + claims.medical + extras.medicalRelief, used.preliminary + claims.preliminary,
    claims.other - (applied - personal - dependent)⟩
  let reduction := if nonresident || contract || hub then 0
    else gross - excludedNet - s.opv - s.vosms - s.basic_deduction - applied - s.taxable
  let (s, services) ← match fee with
    | none => pure (s,none)
    | some x => do
      let serviceTreaty ← match x.treaty?, m.crossBorder? with
        | none, _ => pure none
        | some z, some border => treatyDecision {border with treaty? := some z} m.month true
        | _, _ => throw "treatyReview"
      let (combined, part) ← addServices r s c x nonresident serviceTreaty serviceExempt insured
      pure (combined, some part)
  let (s,services) ← match reliefs with
    | none => pure (s,services)
    | some parts => pricePortions parts s services
  let exempt := (expenses.map (·.exempt)).sum + extras.exempt
  let s := {s with gross := s.gross + exempt, net := s.net + exempt}
  let cost := s.gross_plus_employer + oppv + exempt
  return ⟨m.month, {s with gross_plus_employer := cost}, oppv, cost - s.gross, (s.gross : Int) - s.net,
          personal, applied, credits, none, treaty, services, expenses, bases, reduction, qualification, sectorAudit, reliefs⟩

-- Inside a tax band a rise of at least 200 tiyn cannot reduce take-home:
-- OPV grows by ≤ 10% + 1 tiyn, VOSMS by ≤ 2% + 100 tiyn, and IPN
-- cannot grow faster than the residual income. A failed midpoint thus
-- eliminates only points at least 200 tiyn below it. Recheck the fringe.
private def firstTopUp (reaches : Nat → Except String Bool) (start stop : Nat) :
    Except String (Option Nat) := do
  if start > stop then return none
  let mut lo := start
  let mut hi := stop + 1
  for _ in [0:(stop-start+1).log2 + 2] do
    if lo ≥ hi then break
    let mid := (lo + hi) / 2
    if ← reaches mid then hi := mid else lo := mid+1
  for delta in [max start (hi-200):min (stop+1) (hi+1)] do
    if ← reaches delta then return some delta
  return none

private def wageTopUp (m : TaxMonth) (birth : Nat) (prev : Opening) (used : Credits)
    (extras : Earnings) : Except String Nat := do
  let some target := m.targetNet? | return 0
  if m.regime != "company" || m.segments?.isSome ||
      m.expenses?.isSome || m.crossBorder?.isSome || target == 0 then throw "targetReview"
  -- Keep the source in the final assessment, but search over the entire wage.
  let m ← match m.services? with
    | none => pure m
    | some x => do
      if x.independent || (← qualify m.month x) != "employment" then throw "targetReview"
      pure {m with services? := none, gross := m.gross + x.fee}
  let reaches := fun (delta : Nat) => do
    let a ← assessMonth {m with gross := m.gross + delta} birth prev used extras
    pure (decide (a.slip.net ≥ (target : Int) + extras.noncash))
  if ← reaches 0 then return 0
  let r := rulesFor m.month true
  let edge := 25*r.mrp
  let base := m.gross + extras.exempt
  let mut start := 1
  if r.legacy && base ≤ edge then
    if let some x ← firstTopUp reaches start (edge-base) then return x
    start := edge-base+1
  let stop := start + 4*(target + extras.noncash + 100)
  let some x ← firstTopUp reaches start stop | throw "unreachableNet"
  return x

private def paymentMatrix (m : TaxMonth) (birth : Nat) (a : Assessment) (extras : Earnings)
    (topUp : Nat) : Except String Json := do
  let base := m.gross - extras.taxable - topUp
  let prof := m.hazardous?.getD 0
  if prof > base then throw "hazardAllocationRequired"
  let initial : List Classified ← match m.segments?,m.contracts? with
    | some xs,_ => do pure (← splitBases m birth xs).2.reverse
    | _,some xs => pure (xs.reverse.map fun x =>
        classify m.month ("@" ++ x.contract) "salary" x.gross 0 (x.hazardous?.getD 0))
    | _,_ => pure [if m.regime == "contract" then serviceObjects m.month "@base" base
                   else classify m.month "@base" "salary" base 0 prof]
  let mut lines := initial
  for x in extras.lines do
    lines := classify m.month x.id x.kind x.amount x.exempt :: lines
  for (e,l) in (m.expenses?.getD []).zip a.expenses do
    lines := classify m.month e.id e.kind e.amount l.exempt :: lines
  if let some w := m.sector? then
    if let some parts := w.parts? then
      lines := (← sectorSplit m extras a.expenses w parts).lines.reverse
  if topUp > 0 then lines := classify m.month "@net" "topUp" topUp 0 :: lines
  if let some f := m.familyClaim? then
    let some terms := f.supplement? | throw "invalidSupplement"
    let delta := terms.average - terms.award
    lines := classify m.month "@family" "maternity" delta
      (min delta (12*(rulesFor m.month true).mrp)) 0 f.date :: lines
  if let some x := m.services? then
    let part := if a.qualification? == some "employment" then
      classify m.month "@fee" "employment" x.fee 0 else serviceObjects m.month "@fee" x.fee
    lines := part :: lines
  if let some acts := a.actReliefs? then
    lines := lines.filter (·.kind != "services")
    for p in acts do
      let line := serviceObjects m.month ("@act:" ++ p.document) p.fee
      let part := if p.cashTax?.isSome then {line with bases := {line.bases with ipn := p.taxable},rule := "treatyCash"}
                  else if p.taxable == 0 then {line with bases := {line.bases with ipn := 0},rule := "treaty"} else line
      lines := part :: lines
  if m.segments?.isNone then
    let localProfile ← coverageFor (if a.qualification? == some "employment" then
      {m with services? := none} else m) birth
    let coverage ← match m.crossBorder? with
      | none => pure localProfile
      | some x => foreignCoverage x localProfile
    lines := lines.map (coveredLine coverage birth)
  if a.sectorAudit?.isNone && m.sector?.any (·.kind == "hub") then
    let foreignWorker := m.crossBorder?.any (·.citizenship != "KZ")
    lines := lines.map (fun l => {l with rule := "hub", bases := {l.bases with
      ipn := 0, vosms := 0, oosms := 0, sn := if foreignWorker then 0 else l.bases.sn}})
  else if a.sectorAudit?.isNone && m.sector?.any (·.kind == "grant") && m.month < 202601 then
    lines := lines.map (fun l => {l with bases := {l.bases with sn := 0},rule := "grant"})
  let feeRelief := (a.services?.bind (·.treaty?)).any (·.exempt)
  if a.treaty?.any (·.exempt) || feeRelief then
    lines := lines.map fun l =>
      let relief := if l.kind == "services" && a.services?.isSome then feeRelief
                    else a.treaty?.any (·.exempt)
      if relief then {l with bases := {l.bases with ipn := 0},rule := "treaty"} else l
  if ["entrepreneur","farm","single","specialized","simplified","retail","farmSpecial"].contains m.regime then
    lines := lines.map (fun l => {l with bases := {l.bases with sn := 0},rule := m.regime})
  if (lines.map (·.amount)).sum != a.slip.gross then throw "matrixMismatch"
  matrixResult m.month lines.reverse

def assessTaxes (q : TaxLedger) (advances : List Nat := [])
    (insurance : Std.TreeMap Nat InsuredIncome := {}) : Except String Json := do
  if q.mode != "taxes" then throw "invalidInput"
  let some first := q.months.head? | throw "missingMonth"
  if q.months.any (fun m => m.regime != first.regime) then throw "mixedRegimes"
  let o := q.opening
  let history := o.tax + o.taxable + o.basic + o.unused > 0 || q.credits?.getD {} != {}
  if (history || q.openingSource?.isSome) && (q.openingSource?.getD "").trim.isEmpty then
    throw "invalidOpeningSource"
  let mut rows := []
  let mut receipts := Std.HashSet.emptyWithCapacity (α := String)
  let mut presenceRecord : Option (String × List (Nat × Nat)) := none
  let mut lastTax := first.crossBorder?.map (·.tax) |>.getD "resident"
  -- An opening from outside this ledger does not identify the prior status mix.
  let mut nrPrior : Option Nat := if o.taxable == 0 then some 0 else none
  let mut changedYear := false
  let mut expected := 0
  let mut prev := q.opening
  let mut used := q.credits?.getD {}
  if q.source?.isSome && advances.length != q.months.length then throw "invalidSource"
  let paid := if q.source?.isSome then advances else List.replicate q.months.length 0
  let mut aid := q.aidOpening?.getD {}
  if q.aidOpening?.isSome && (first.month%100 == 1 || q.openingSource?.isNone) then
    throw "invalidAidOpening"
  let mut debt := []
  let mut dismissed := false
  let mut transfers := Std.HashSet.emptyWithCapacity (α := String)
  for (m, advance) in q.months.zip paid do
    if expected != 0 && expected != m.month then throw "monthMismatch"
    let profile := (m.crossBorder?.map (·.tax)).getD "resident"
    let transition := expected != 0 && lastTax != profile
    if let some x := m.residenceChange? then
      if !transition || x.previous != lastTax || x.effective != m.month*100+1 ||
          !validDate x.confirmedOn || x.document.trim.isEmpty then
        throw "invalidResidenceChange"
    else if transition && m.month%100 != 1 then throw "residenceYearReview"
    if m.month%100 == 1 then changedYear := false
    else if transition then
      if m.regime != "company" then throw "residenceYearReview"
      changedYear := true
    lastTax := profile
    if expected != 0 && m.month%100 == 1 then
      prev := ⟨0,0,0,0⟩
      used := {}
      aid := {}
      presenceRecord := none
      nrPrior := some 0
    for z in [m.crossBorder?.bind (·.treaty?), m.services?.bind (·.treaty?)].filterMap id ++
        (m.servicePortions?.getD []).filterMap (·.treaty?) do
      let record := (z.country,z.stays)
      if presenceRecord.any (· != record) then throw "inconsistentTreatyHistory"
      presenceRecord := some record
    if m.earnings?.isSome && (m.regime == "contract" || m.segments?.isSome ||
        (m.earnings?.getD []).isEmpty) then throw "earningsReview"
    let entries := m.earnings?.getD []
    if entries.any downtime && (q.source?.isSome || entries.any (·.kind == "piece")) then
      throw "downtimeTimeReview"
    if entries.any aidKind && q.aidOpening?.isNone && first.month%100 != 1 &&
        first.month/100 == m.month/100 then throw "missingAidOpening"
    let aidBefore := aid
    let mut extras ← priceEarnings m.month aid used.medical entries
    let mut familyResult := Json.null
    if let some q := m.familyClaim? then
      let some terms := q.supplement? | throw "invalidSupplement"
      if q.date/100 != m.month || m.regime != "company" || m.segments?.isSome ||
          m.services?.isSome || m.crossBorder?.isSome || m.payMix?.isSome ||
          m.collection?.isSome || m.targetNet?.isSome then throw "supplementReview"
      let value ← runFamily q
      let delta := terms.average - terms.award
      let relief := min delta (12*(rulesFor m.month true).mrp)
      familyResult := value.setObjVal! "exempt" (toJson relief)
      extras := {extras with taxable := extras.taxable + (delta-relief), exempt := extras.exempt+relief}
    aid := extras.aidUsed
    if extras.exempt > 0 && (m.regime != "company" || m.crossBorder?.isSome ||
        m.services?.isSome) then throw "earningsReview"
    let m := {m with gross := m.gross + extras.taxable}
    let topUp ← wageTopUp m q.birthYear prev used extras
    let m := {m with gross := m.gross + topUp}
    -- Wage tax uses the running taxable base. Freeze resident-only deductions
    -- while nonresident, without granting or spending them in these months.
    let freeze := changedYear && profile == "nonresident"
    let taxableOpening := if freeze then {prev with basic := 0, unused := 0} else prev
    let currentCredits := if freeze then {} else used
    let a ← assessMonth m q.birthYear taxableOpening currentCredits extras insurance[m.month]?
    let a := if freeze then
        {a with credits := used, slip := {a.slip with closing :=
          {a.slip.closing with basic := prev.basic, unused := prev.unused}}}
      else a
    let mut detail := toJson a
    if a.qualification? == some "employment" then
      let some source := m.services? | throw "contractFactsRequired"
      let some f := source.facts? | throw "contractFactsRequired"
      detail := detail.setObjVal! "reclassified" (Json.mkObj [
        ("signedOn", toJson f.signedOn), ("effectiveSigning", toJson f.effectiveSigning),
        ("amount", toJson source.fee), ("document", toJson source.review)])
    if let some w := m.sector? then detail := detail.setObjVal! "sector" (toJson w)
    if m.regime == "agriculture" then
      detail := detail.setObjVal! "agroRule" (toJson (if m.month < 202601 then "700" else "557"))
    if m.matrix?.getD false || a.sectorAudit?.isSome then
      detail := detail.setObjVal! "matrix" (← paymentMatrix m q.birthYear a extras topUp)
    if m.familyClaim?.isSome then detail := detail.setObjVal! "familyClaim" familyResult
    if m.targetNet?.isSome then detail := detail.setObjVal! "topUp" (toJson topUp)
    if m.earnings?.isSome then detail := detail.setObjVal! "earnings" (toJson extras)
    if let some xs := m.segments? then
      -- Counterfactuals use identical openings and never advance the ledger.
      let plain := {m with funds? := none, opvAllocation? := none}
      let ref ← if m.funds?.isSome then assessMonth plain q.birthYear taxableOpening currentCredits extras
                else pure a
      let last : Option FundDecision := some ⟨"end","comparison"⟩
      let atEnd ← assessMonth {plain with funds? := some ⟨last,last,last,last,last⟩}
        q.birthYear taxableOpening currentCredits extras
      detail := detail.setObjVal! "windowAudit" (← windowAudit m q.birthYear xs a ref atEnd)
      if m.funds?.isSome then
        detail := detail.setObjVal! "fundDelta" (Json.mkObj [
          ("ipn", toJson (a.slip.ipn - ref.slip.ipn)),
          ("net", toJson (a.slip.net - ref.slip.net)),
          ("employer", toJson ((a.employer : Int) - ref.employer))])
    for line in a.expenses do
      if receipts.contains line.id then throw "duplicateExpense"
      receipts := receipts.insert line.id
    let creditsBefore := used
    used := a.credits
    let rules := rulesFor m.month true
    let mut warnings : List String := []
    if let some plan := m.preliminary? then
      if plan != 0 && plan != 47*rules.mrp/2 && plan != 282*rules.mrp then
        warnings := "preliminaryScheduleReview" :: warnings
    if let some children := m.familyChildren? then
      if m.family?.isNone || rules.year != 2025 then throw "invalidFamilyProof"
      detail := detail.setObjVal! "familyMinors" (toJson (← qualifyingMinors children))
    else if m.family?.isSome then warnings := "familyEligibilityReview" :: warnings
    if m.regime == "contract" || a.services?.isSome then
      let timing := Json.mkObj [
        ("period", toJson m.month), ("act", toJson m.serviceAct?),
        ("so", toJson ((a.services?.map (·.so)).getD a.slip.so)),
        ("vosms", toJson ((a.services?.map (·.vosms)).getD a.slip.vosms)),
        ("soTrigger", toJson (if m.month < 202501 then "none" else "act")),
        ("vosmsTrigger", toJson "payment")]
      detail := detail.setObjVal! "serviceTiming" timing
      if m.serviceAct?.isNone then warnings := "serviceActReview" :: warnings
    if a.sectorAudit?.isSome then warnings := "sectorSplitReview" :: warnings
    if changedYear then warnings := "residenceScaleReview" :: warnings
    if m.healthCertificate?.isSome then warnings := "agentCertificateReview" :: warnings
    if m.familyClaim?.isSome then warnings := "familyAwardReview" :: warnings
    if let some mix := m.payMix? then
      if mix.evidence.trim.isEmpty || m.regime == "contract" || a.services?.isSome ||
          m.expenses?.isSome || extras.noncash > 0 || entries.any (fun e => aidKind e || e.kind == "aid") ||
          mix.oneTime + mix.base > a.slip.gross || mix.oneTime == a.slip.gross then
        throw "invalidPayMix"
      let denominator := a.slip.gross - mix.oneTime
      if 4 * mix.base < 3 * denominator then warnings := "basicShareReview" :: warnings
      detail := detail.setObjVal! "payMix" (toJson mix)
    else if entries.any (fun e => e.kind == "kpi" || e.kind == "bonus" ||
        (e.kind == "piece" && e.bp?.isSome)) then
      warnings := "payMixRequired" :: warnings
    if entries.any (·.kind == "severance") then
      if m.collection?.isSome then throw "protectedIncomeReview"
      warnings := "severanceBasisReview" :: warnings
    if entries.any (·.kind == "hubCitizen") then warnings := "hubReview" :: warnings
    if extras.snOnly > 0 then warnings := "funeralSocialTaxReview" :: warnings
    if extras.healthOnly > 0 then warnings := "zoneEvidenceReview" :: warnings
    if entries.any downtime then
      warnings := (if m.month ≥ 202307 then "idleActCheck" else "idleContractCheck") :: warnings
    if a.qualification? == some "legacyReview" ||
        (m.regime == "contract" && m.month ≥ 202606 && m.contractFacts?.isNone) then
      warnings := "contractFactsReview" :: warnings
    if a.eligible?.isSome then warnings := "midMonthReview" :: warnings
    if a.services?.any (fun x => x.roundingGap > 0) then
      warnings := "socialRoundingReview" :: warnings
    if rules.year == 2025 && a.services?.any (fun x => x.separateBase != x.sharedBase) then
      warnings := "mixedLimitReview" :: warnings
    if ([a.treaty?, a.services?.bind (·.treaty?)] ++ ((a.actReliefs?.getD []).filter (·.cashTax?.isNone)).map (·.treaty?)).any (·.any (fun r => r.late && r.exempt)) then
      warnings := "lateCertificateReview" :: warnings
    if profile == "nonresident" then
      let feeBase := if m.regime == "contract" then a.slip.taxable else
        (a.services?.map (·.taxable)).getD 0
      let feeTax := if m.regime == "contract" then a.slip.ipn else
        ((a.services?.map (·.ipn)).getD 0 : Nat)
      let wage := {a.slip with taxable := a.slip.taxable-feeBase, ipn := a.slip.ipn-feeTax}
      let alternate := nrPrior.map fun prior =>
        if rules.legacy then roundRatio wage.taxable 10 else
          roundRatio (annualNumerator (prior+wage.taxable) rules.mrp) 100 -
          roundRatio (annualNumerator prior rules.mrp) 100
      detail := detail.setObjVal! "foreignAudit" (Json.mkObj [
        ("calendarYear",toJson rules.year),("wageBase",toJson wage.taxable),
        ("wageTax",toJson wage.ipn),("serviceBase",toJson feeBase),("serviceTax",toJson feeTax),
        ("nonresidentOnlyPrior",toJson nrPrior),("nonresidentOnlyTax",toJson alternate)])
      nrPrior := nrPrior.map (· + wage.taxable)
      if !rules.legacy && m.regime == "company" then
        let scale := scaleComparison rules prev wage
        detail := detail.setObjVal! "scale" (toJson scale)
        if scale.upper > 0 || scale.delta != 0 then
          warnings := "nonresidentScaleReview" :: warnings
    if m.hazardous?.getD 0 > 50*rules.mzp && a.oppv > 0 then
      warnings := "professionalCapReview" :: warnings
    if let some ep := a.single? then
      if ep.excess > 0 then warnings := "singleExcessReview" :: warnings
      if let some rule := epTable.lookup rules.year then
        if rule.coeffBP.any (fun bp => ep.full * bp % 10000 != 0) then
          warnings := "singleRoundingReview" :: warnings
          -- Order 28 did not specify a recipient for fractions below one tiyn.
          if m.month < 202307 then warnings := "singlePriorRulesReview" :: warnings
    let expenses := m.expenses?.getD []
    if expenses.any (·.kind == "occupationalBenefit") then
      warnings := "professionalPaymentReview" :: warnings
      if m.month ≥ 202701 && expenses.any (fun x => x.kind == "occupationalBenefit" && x.accidentCover?.isNone) then
        warnings := "accidentCoverReview" :: warnings
    let direct := ((expenses.filter (fun x => x.direct?.getD false)).map (·.amount)).sum
    let mut payable := a.slip.net - extras.noncash - direct
    if extras.noncash + direct > 0 then
      if payable < 0 then throw "insufficientCash"
      warnings := "noncashReview" :: warnings
      detail := detail.setObjVal! "slip" (toJson {a.slip with net := payable})
    let mut distribution := []
    if let some c := m.collection? then
      if dismissed || payable < 0 then throw "orderHistoryReview"
      -- Art. 98 protects one-off aid even where it was taxable. Attribute
      -- incremental taxes by replaying the same month without the aid.
      let regular := entries.filter (fun x => x.kind != "aid" && !aidKind x)
      let mut excluded := c.excluded?.getD 0
      if regular.length != entries.length then
        let ordinary ← priceEarnings m.month aidBefore creditsBefore.medical regular
        let reduced := {m with gross := m.gross - extras.taxable + ordinary.taxable}
        let ref ← assessMonth reduced q.birthYear prev creditsBefore ordinary
        let delta := a.slip.net - ref.slip.net
        if delta < 0 then throw "protectedIncomeReview"
        excluded := excluded + delta.toNat
        warnings := "aidAllocationReview" :: warnings
      if (m.regime == "contract" || m.services?.isSome || m.expenses?.isSome ||
          c.dismissal?.getD false || entries.any (·.kind == "hazard")) && c.excluded?.isNone then
        throw "protectedIncomeReview"
      let basis := {c with excluded? := some excluded}
      let (total, collection, nextDebt, flags, documents) ← collectPay basis m.month payable.toNat advance debt (expected == 0)
      for order in c.orders do
        if let some ref := order.transferRef? then
          if transfers.contains ref then throw "duplicateTransfer"
          transfers := transfers.insert ref
      distribution := documents
      debt := nextDebt
      dismissed := c.dismissal?.getD false
      warnings := flags ++ warnings
      payable := payable - total
      detail := ((detail.setObjVal! "collection" collection).setObjVal! "withheld"
        (toJson (a.withheld + total))).setObjVal! "slip" (toJson {a.slip with net := payable})
    else if !debt.isEmpty && !dismissed then throw "unresolvedOrder"
    if let some shares := m.contracts? then
      if m.regime != "company" || m.segments?.isSome || m.services?.isSome ||
          m.expenses?.isSome || m.earnings?.isSome ||
          m.targetNet?.isSome || m.familyClaim?.isSome then throw "contractScope"
      detail := detail.setObjVal! "allocations" (← allocatePay shares a.slip
        m.month (m.hazardous?.getD 0) a.oppv advance distribution)
    let row := (detail.setObjVal! "paid" (toJson advance)).setObjVal! "warnings" (toJson warnings)
    rows := row.setObjVal! "balance" (toJson (payable - advance)) :: rows
    prev := carryOpening (rulesFor m.month true) a.slip.closing
    expected := if m.month%100 == 12 then m.month+89 else m.month+1
  if expected % 100 == 1 then
    prev := ⟨0,0,0,0⟩
    used := {}
  return Json.mkObj [("months",toJson rows.reverse), ("nextOpening",toJson prev),
                     ("nextCredits", toJson used)]

end Payroll

namespace Payroll
open Lean

-- Read-only comparison for ordinary wages. Historical rates never flow into payroll.
structure DeductionMonth where
  month : Nat
  gross : Nat
  basic : Bool
  family : String
  deriving FromJson, ToJson

structure OtherParent where
  through : Nat
  originalUsed : Nat
  amendedUsed : Nat
  document : String
  deriving FromJson, ToJson

structure DeductionHistory where
  familyChildren? : Option (List FamilyChild)
  otherParent? : Option OtherParent
  mode : String
  months : List DeductionMonth
  deriving FromJson, ToJson

private def deductionRun (m : DeductionMonth) (opening : Opening) (carry family : Nat) :
    Except String (Opening × Nat × Slip × Json) := do
  let r := rulesFor m.month true
  let room := carry + family
  let (s, used) ← assessIncome r opening (periodLabel m.month) 1990 0 0 m.gross m.basic false
    {} false room
  let line := Json.mkObj [("basic",toJson s.basic_deduction), ("family",toJson family),
    ("familyUsed",toJson used), ("carry",toJson (room-used)), ("unusedBasic",toJson s.closing.unused),
    ("taxable",toJson s.taxable), ("ipn",toJson s.ipn), ("net",toJson s.net)]
  return (carryOpening r s.closing, room-used, s, line)

def compareDeductions (q : DeductionHistory) : Except String Json := do
  let some first := q.months.head? | throw "missingDeductionMonth"
  let y := first.month / 100
  if !supportedYear y then throw "unsupportedPeriod"
  let mut before : Opening := ⟨0,0,0,0⟩
  let mut after := before
  let mut oldUsed := 0
  let mut newUsed := 0
  let mut oldCarry := 0
  let mut newCarry := 0
  let mut total : Int := 0
  let mut rows := []
  for (m,i) in q.months.zipIdx do
    if i ≥ 12 || m.month != y*100+i+1 then throw "missingDeductionMonth"
    let mrp := (rulesFor m.month true).mrp
    if y != 2025 && m.family != "none" then throw "invalidClaimPeriod"
    let (prior,current) ← match m.family with
      | "none" => pure (0,0)
      | "sole" => pure (23*mrp,47*mrp/2)
      | "split" => pure (12*mrp,47*mrp/4)
      | _ => throw "invalidFamily"
    let (o,c,s,archived) ← deductionRun m before oldCarry prior
    let (n,d,t,revised) ← deductionRun m after newCarry current
    let delta := t.ipn - s.ipn
    rows := Json.mkObj [("month",toJson m.month), ("gross",toJson m.gross),
      ("opv",toJson s.opv), ("vosms",toJson s.vosms), ("original",archived),
      ("amended",revised), ("deltaIPN",toJson delta)] :: rows
    before := o
    after := n
    oldUsed := oldUsed + oldCarry + prior - c
    newUsed := newUsed + newCarry + current - d
    oldCarry := c
    newCarry := d
    total := total + delta
  let result := Json.mkObj [("months",toJson rows.reverse), ("deltaIPN",toJson total),
    ("simulation",toJson true)]
  if let some other := q.otherParent? then
    if y != 2025 || other.through != y*100+q.months.length || other.document.trim.isEmpty then
      throw "invalidOtherParent"
  let claimsFamily := q.months.any (·.family != "none")
  let mut result := result
  if let some children := q.familyChildren? then
    if !claimsFamily then throw "invalidFamilyProof"
    result := result.setObjVal! "familyMinors" (toJson (← qualifyingMinors children))
  else if claimsFamily then result := result.setObjVal! "familyEligibilityReview" (toJson true)
  if y != 2025 then return result
  let limit := 282*(rulesFor first.month true).mrp
  let excess := q.otherParent?.map fun p => (oldUsed+p.originalUsed-limit,newUsed+p.amendedUsed-limit)
  let state := match excess with
    | none => "unresolvedOtherParent"
    | some (0,0) => "withinLimit"
    | _ => "exceeded"
  let status := fun (n : Option Nat) => match n with
    | none => "unresolvedOtherParent"
    | some 0 => "withinLimit"
    | _ => "exceeded"
  let cap := Json.mkObj [("status",toJson state), ("limit",toJson limit),
    ("originalStatus", toJson (status (excess.map Prod.fst))),
    ("amendedStatus", toJson (status (excess.map Prod.snd))),
    ("originalUsed",toJson oldUsed), ("amendedUsed",toJson newUsed),
    ("originalExcess",toJson (excess.map Prod.fst)), ("amendedExcess",toJson (excess.map Prod.snd))]
  return result.setObjVal! "annualCap" cap

end Payroll
