import LeanPayrollKZ.CashProfiles
import LeanPayrollKZ.Taxes

namespace Payroll.Domain.Existing
open Lean

structure OriginalLedger where
  request : Json
  assessed : List Json

private def without (j : Json) (keys : List String) : R Json := do
  let fields ← j.getObj?
  return Json.obj (keys.foldl (fun a k => a.erase compare k) fields)

private def items := ["gross","taxable","basic_deduction","ipn","wageIpn","serviceIpn",
  "opv","opvr","oppv","vosms","oosms","so","serviceSo","sn","employer","employeeSocial"]

private def combine (a b : Json) (sign : Int) : R Json := do
  let mut fields := []
  for k in items do
    let n ← opt a k (0 : Int)
    fields := (k,toJson (n + sign * (← field b k (α := Int)))) :: fields
  return obj fields

-- A combined slip reports wage SO as an employer cost. Service SO is
-- withheld from the contractor and must not be added to that cost.
private def measures (x : Json) (contract : Bool) (nrBase : Option Nat := none) : R Json := do
  let s ← field x "slip" (α := Slip)
  let part := if contract then x.getObjValD "slip" else x.getObjValD "services"
  let feeTax ← opt part "ipn" (0 : Int)
  let feeBase ← opt part "taxable" (0 : Nat)
  let wage := s.ipn-feeTax
  let service := nrBase.map (fun n => Int.ofNat (roundRatio n 5)) |>.getD feeTax
  let social ← opt part "so" (0 : Nat)
  let oppv ← nat x "oppv"
  let companySo := if contract then 0 else s.so
  let cost := companySo+s.sn+s.opvr+s.oosms+oppv
  return obj [("gross",toJson s.gross),("taxable",toJson (s.taxable-feeBase+nrBase.getD feeBase)),
    ("basic_deduction",toJson s.basic_deduction),("ipn",toJson (wage+service)),
    ("wageIpn",toJson wage),("serviceIpn",toJson service),("opv",toJson s.opv),
    ("opvr",toJson s.opvr),("oppv",toJson oppv),("vosms",toJson s.vosms),
    ("oosms",toJson s.oosms),("so",toJson companySo),("serviceSo",toJson social),
    ("sn",toJson s.sn),("employer",toJson cost),("employeeSocial",toJson (s.opv+s.vosms+social))]

abbrev PayControls := Std.TreeMap (List String) Json

def payKey (row : Json) : R (List String) :=
  ["organization","department","person","contract","period"].mapM (str row)

-- Keep observed register values independent of the original Lean assessment.
private def reported (controls : PayControls) (actual : Array Json) (person period : String) : R Json := do
  let mut total := obj []
  for a in actual do
    if a.getObjValD "person" != toJson person || a.getObjValD "period" != toJson period then continue
    let some x := controls[← payKey a]? | throw "annualMissingControl"
    let service := has a "acts"
    let ipn ← field x "ipn" (α := Int)
    let social ← nat x "so"
    let source := x.mergeObj (obj [("serviceIpn",toJson (if service then ipn else 0)),
      ("wageIpn",toJson (if service then 0 else ipn)),("serviceSo",toJson (if service then social else 0)),
      ("so",toJson (if service then 0 else social)),
      ("employeeSocial",toJson ((← nat x "opv")+(← nat x "vosms")+(if service then social else 0)))])
    total ← combine total source 1
  return total

private structure Slice where
  first : Nat
  last : Nat
  social : String
  wage : Nat
  hazardous? : Option Nat
  document : String
  citizenship? : Option String
  confirmedOn : Nat
  deriving FromJson, ToJson

-- A month has a single ceiling for each fund. Select eligible earnings
-- before computing any caps, minimum bases or rounded contributions.
private def sliceBases (m r : Json) (slices : Array Slice) (dated : Array (Nat × String × Nat)) :
    R (Json × InsuredIncome × Json) := do
  let ym ← nat m "month"
  let mut start := ym*100+1
  let mut border := m.getObjValD "crossBorder"
  let mut bases : InsuredIncome := ⟨0,0,0⟩
  let mut wage := 0
  let mut harm := 0
  let mut fees := 0
  let mut audit := #[]
  for x in slices do
    ensure (x.first == start && x.last ≥ start && x.last/100 == ym && validDate x.last &&
      validDate x.confirmedOn && x.confirmedOn ≤ (← nat r "confirmedOn")) "annualSliceDates"
    start := x.last+1
    if border == Json.null then
      border := obj [("citizenship",toJson x.citizenship?),("workCountry",toJson "KZ")]
    if let some code := x.citizenship? then
      ensure (toJson code == border.getObjValD "citizenship") "annualCitizenship"
    let candidate := border.mergeObj (obj [("tax",r.getObjValD "tax"),("taxProof",r.getObjValD "document"),
      ("social",toJson x.social),("socialProof",toJson x.document)])
    let c ← foreignCoverage (← fromJson? candidate) {}
    let harmful := x.hazardous?.getD 0
    ensure (harmful ≤ x.wage) "annualSliceAmounts"
    let acts := dated.filter fun (day,_,_) => x.first ≤ day && day ≤ x.last
    let fee := (acts.toList.map (·.2.2)).sum
    wage := wage+x.wage
    harm := harm+harmful
    fees := fees+fee
    if c.social then
      border := candidate
      bases := ⟨bases.wage+x.wage,bases.fee+fee,bases.hazardous+harmful⟩
    else if audit.isEmpty then border := candidate
    audit := audit.push ((toJson x).mergeObj (obj [("covered",toJson c.social),
      ("services",toJson fee),("acts",toJson (acts.map (·.2.1)))]))
  ensure (!validDate start) "annualSliceDates"
  let gross ← if has m "contracts" then do pure (← (← rows m "contracts").mapM (nat · "gross")).sum
    else nat m "gross"
  let contract := (← str m "regime") == "contract"
  let service ← if contract then pure gross else opt (m.getObjValD "services") "fee" (0 : Nat)
  ensure (wage == (if contract then 0 else gross) && fees == service &&
    harm == (← opt m "hazardous" (0 : Nat))) "annualSliceAmounts"
  return (border,bases,toJson audit)

def replayPayroll (controls : PayControls) (actual : Array Json) (calculate : Json → Json) (source : OriginalLedger) (r : Json)
    (fees : Std.TreeMap Nat Nat) (dated : Array (Nat × String × Nat)) : R Json := do
  let year ← nat r "year"
  let policy := r.getObjValD "payroll"
  let basic ← field policy "basicMonths" (α := List Nat)
  let tax ← str r "tax"
  let resident := tax == "resident"
  ensure (basic.eraseDups.length == basic.length && (resident || basic.isEmpty)) "annualBasic"
  let mut coverage : Std.TreeMap Nat Json := {}
  for proof in ← opt policy "coverage" ([] : List Json) do
    let lo ← nat proof "first"
    let hi ← nat proof "last"
    let date ← nat proof "confirmedOn"
    discard (payText proof "document")
    discard (payText proof "social")
    ensure (validDate date && date ≤ (← nat r "confirmedOn") && lo ≤ hi &&
      year*100+1 ≤ lo && hi ≤ year*100+12) "annualCoverageDates"
    for ym in [lo:hi+1] do
      ensure (!coverage.contains ym) "annualCoverageOverlap"
      coverage := coverage.insert ym proof
  let mut slices : Std.TreeMap Nat (Array Slice) := {}
  for raw in ← opt policy "coverageSlices" ([] : List Json) do
    let x ← fromJson? (α := Slice) raw
    let ym := x.first/100
    ensure (toJson x == raw && validDate x.first && ym/100 == year) "annualSliceDates"
    ensure (!coverage.contains ym) "annualCoverageOverlap"
    slices := slices.insert ym ((slices.getD ym #[]).push x)
  let mut insurance : Std.TreeMap Nat InsuredIncome := {}
  let mut audits : Std.TreeMap Nat Json := {}
  let mut inputs := #[]
  let mut old := #[]
  let mut seen : Std.HashSet Nat := {}
  let ledger := source.request
  for m in ← rows ledger "months", a in source.assessed do
    let ym ← nat m "month"
    if ym/100 != year then continue
    seen := seen.insert ym
    let mut next ← without m ["residenceChange","servicePortions","collection"]
    next := next.setObjVal! "basic" (toJson (basic.contains ym))
    let mut border := m.getObjValD "crossBorder"
    if let some proof := coverage[ym]? then
      if !has m "crossBorder" then
        border := obj [("citizenship",toJson (← payText proof "citizenship")),("workCountry",toJson "KZ")]
      else if has proof "citizenship" then
        ensure (proof.getObjValD "citizenship" == border.getObjValD "citizenship") "annualCitizenship"
      border := border.mergeObj (obj [("social",proof.getObjValD "social"),("socialProof",proof.getObjValD "document")])
    if let some fee := fees[ym]? then
      if resident then
        if has m "services" then
          next := next.setObjVal! "services" ((m.getObjValD "services").setObjVal! "fee" (toJson fee))
        else next := next.setObjVal! "gross" (toJson fee)
    if let some parts := slices[ym]? then
      let (chosen,eligible,detail) ← sliceBases next r parts dated
      border := chosen
      insurance := insurance.insert ym eligible
      audits := audits.insert ym detail
      next := next.setObjVal! "matrix" (toJson false)
    if border != Json.null then
      let x := border
      let x ← if resident then without x ["treaty"] else pure x
      next := next.setObjVal! "crossBorder" (x.mergeObj (obj [("tax",toJson tax),("taxProof",r.getObjValD "document")]))
    else ensure resident "annualBorderRequired"
    inputs := inputs.push next
    old := old.push a
  ensure (coverage.keys.all seen.contains && slices.keys.all seen.contains) "annualCoverageMonths"
  ensure (!inputs.isEmpty && basic.all seen.contains) "annualPayrollMonths"
  let first := ((← rows ledger "months").headD Json.null)
  let opening := ledger.getObjValD "opening"
  if (← nat first "month")/100 == year then
    for k in ["basic","unused","tax","taxable"] do ensure ((← nat opening k) == 0) "annualOpening"
    ensure (!has ledger "credits" && !has ledger "aidOpening") "annualOpening"
  let request := obj [("mode",toJson "taxes"),("birthYear",ledger.getObjValD "birthYear"),
    ("opening",toJson (⟨0,0,0,0⟩ : Opening)),("months",toJson inputs)]
  let run ← if insurance.isEmpty then pure (calculate request) else do
    let q ← fromJson? (α := TaxLedger) (← supplyContracts request)
    match assessTaxes q [] insurance with
    | .ok result => pure result
    | .error reason => throw ("annualPayroll " ++ reason)
  if has run "error" then throw ("annualPayroll " ++ (← str run "error"))
  let target ← rows run "months"
  ensure (target.length == inputs.size) "annualPayrollMonths"
  let mut before := obj []
  let mut after := obj []
  let mut control := obj []
  let mut months := #[]
  for a in old, b in target, m in inputs do
    let ym ← nat m "month"
    let contract := (← str m "regime") == "contract"
    let x ← measures a contract
    let y ← measures b contract (if resident then none else fees[ym]?)
    let zup ← reported controls actual (← str r "person") (periodLabel ym)
    control ← combine control zup 1
    before ← combine before x 1
    after ← combine after y 1
    let border := m.getObjValD "crossBorder"
    let entry := obj [("month",toJson ym),("zup",zup),("againstZup",← combine y zup (-1)),("social",border.getObjValD "social"),
      ("socialProof",border.getObjValD "socialProof"),("original",x),("target",y),
      ("delta",← combine y x (-1)),("warnings",b.getObjValD "warnings")]
    months := months.push (if let some detail := audits[ym]? then
      entry.mergeObj (obj [("social",toJson "split"),("socialProof",Json.null),("coverageSlices",detail)])
      else entry)
  return obj [("zup",control),("againstZup",← combine after control (-1)),("original",before),("target",after),("delta",← combine after before (-1)),("months",toJson months)]

end Payroll.Domain.Existing
