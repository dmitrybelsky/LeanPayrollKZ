import LeanPayrollKZ.CashFx
import LeanPayrollKZ.Declaration

namespace Payroll.Domain.Existing
open Lean

private structure Correction where
  advance : String
  event : String
  action : String
  document : String
  approvedBy : String
  confirmedOn : Nat
  deriving FromJson, ToJson

-- An advance return is not a negative wage. Only an approved correction
-- releases taxable units. Unresolved movements remain visible at full value.
def reviseAdvances (policy : Json) (advances : List Json) (cash : Array Json) (asOf : Nat) : R (Array Json) := do
  let mut approvals : Std.TreeMap String Correction := {}
  for raw in ← opt policy "advanceCorrections" ([] : List Json) do
    let c ← fromJson? (α := Correction) raw
    ensure (toJson c == raw && !approvals.contains c.event && !c.document.trim.isEmpty &&
      !c.approvedBy.trim.isEmpty && ["correctOriginal","retain"].contains c.action &&
      validDate c.confirmedOn && c.confirmedOn ≤ asOf) "advanceCorrection"
    approvals := approvals.insert c.event c
  let mut offsets : Std.TreeMap String Json := {}
  for report in cash do
    for line in ← rows report "entries" do
      let proof := (line.getObjValD "fx").getObjValD "advance"
      if proof == Json.null then continue
      let key ← payText line "id"
      ensure (!offsets.contains key) "advanceOffsetAmbiguous"
      offsets := offsets.insert key (obj [("advance",proof.getObjValD "advanceRef"),
        ("act",report.getObjValD "act"),("actIpn",line.getObjValD "ipn"),
        ("actTaxable",line.getObjValD "taxable")])
  let mut results := #[]
  for a in advances do
    if !has a "assessment" then continue
    let tax := a.getObjValD "assessment"
    let sent ← nat a "issued"
    let id ← str tax "advance"
    let held ← nat tax "withheld"
    let mut units ← nat tax "foreignNet"
    let mut income ← nat tax "income"
    let mut ipn ← nat tax "ipn"
    let mut changes := #[]
    let mut pending := false
    let late ← field (a.getObjValD "recognition") "subsequent" (α := List String)
    for ev in ← rows a "events" do
      let key ← str ev "id"
      if !late.contains key then continue
      let n ← nat ev "foreignNet"
      let day ← nat ev "date"
      let mut item := obj [("event",toJson key),("date",toJson day),("kind",ev.getObjValD "kind"),
        ("foreignNet",toJson n),("action",toJson "pending")]
      let before := income
      let previous := ipn
      if let some c := approvals[key]? then
        ensure (c.advance == id && c.confirmedOn ≥ day &&
          c.confirmedOn ≥ (← nat tax "confirmedOn")) "advanceCorrectionScope"
        item := item.mergeObj (toJson c)
        approvals := approvals.erase key
        if c.action == "correctOriginal" then
          ensure (n ≤ units) "advanceCorrectionScope"
          units := units-n
          income ← residualValue tax sent units
          ipn := roundRatio income 5
      else pending := true
      if has ev "act" then
        let some link := offsets[key]? | throw "advanceOffsetMissing"
        ensure (link.getObjValD "act" == ev.getObjValD "act" &&
          link.getObjValD "advance" == toJson id) "advanceOffsetMismatch"
        -- This is the tax already counted by the cash ledger, never an
        -- additional payment or a second accrual in the advance return.
        let impact := (← field link "actIpn" (α := Int)) + ipn - previous
        item := (item.mergeObj link).setObjVal! "netIpnImpact" (toJson impact)
        if item.getObjValD "action" != toJson "correctOriginal" then pending := true
      changes := changes.push (item.mergeObj (obj [("incomeDelta",toJson ((income : Int)-before)),
        ("ipnDelta",toJson ((ipn : Int)-previous))]))
    results := results.push (tax.mergeObj (obj [("correctedIncome",toJson income),
      ("correctedIpn",toJson ipn),("overWithheld",toJson (held-ipn)),("shortfall",toJson (ipn-held)),
      ("pending",toJson pending),("changes",toJson changes)]))
  ensure approvals.isEmpty "advanceCorrectionScope"
  return results

private structure Amounts where
  initial : Nat := 0
  initialTax : Nat := 0
  revised : Nat := 0
  revisedTax : Nat := 0

private def Amounts.add (a : Amounts) (line : Json) : R Amounts := do
  return ⟨a.initial + (← nat line "income"), a.initialTax + (← nat line "ipn"),
    a.revised + (← nat line "correctedIncome"), a.revisedTax + (← nat line "correctedIpn")⟩

private structure Quarter where
  months : Array Amounts := #[{},{},{}]
  people : Std.TreeMap String Amounts := {}
  pending : Bool := false

private def chargeCodes := ["200.00.001","200.01.003"]
private def incomeCodes := ["200.01.001","200.01.007","200.01.008"]

-- The money was paid before recognition. Report the obligation once in the
-- approved recognition month. Actual withholding is reconciled separately.
private def monthlyTotals (year : Nat) (q : Quarter) (original : Bool) : R Json := do
  let income := q.months.map fun x => if original then x.initial else x.revised
  let tax := q.months.map fun x => if original then x.initialTax else x.revisedTax
  let raw := obj ((incomeCodes.map fun k => (k,toJson income)) ++
    (chargeCodes.map fun k => (k,toJson tax)))
  let t ← formTotals (obj [("year",toJson year),("monthly",raw),
    ("before",Json.arr #[]),("outstanding",Json.arr #[])])
  return t.getObjValD "lines"

-- Compute additional cells from the two displayed versions. Rounding the
-- individual tax corrections would not reproduce the effective declaration.
private def reportQuarter (year quarter : Nat) (q : Quarter) (original revised : Json)
    (version : String) : R Json := do
  let pick := fun (x y : Int) => if version == "initial" then x else
    if version == "forms" then y else y-x
  let mut lines := #[]
  for code in incomeCodes ++ chargeCodes do
    let prev ← field original code (α := List Int)
    let now ← field revised code (α := List Int)
    let values := prev.zipWith pick now
    lines := lines.push (code,toJson values)
    if code == "200.01.001" then lines := lines.push ("200.01.001.E",toJson (values.getLast?.getD 0))
  let mut persons := #[]
  for (person,x) in q.people do
    let kzt := fun (a b : Nat) => pick (roundSigned a 100) (roundSigned b 100)
    let gross := kzt x.initial x.revised
    let ipn := kzt x.initialTax x.revisedTax
    let cols := (nonresidentIncomeColumns year).zip [toJson gross,toJson ipn,toJson gross,toJson ipn]
    persons := persons.push (obj [("form",toJson "200.02"),("person",toJson person),
      ("category",toJson "2"),("columns",obj cols)])
  let warnings := if q.pending then ["advanceDecisionRequired"] else []
  return obj [("quarter",toJson (toString year ++ "-Q" ++ toString quarter)),
    ("edition",toJson (if year == 2025 then "39" else "695")),("warnings",toJson warnings),
    ("lines",obj lines.toList),("persons",toJson persons)]

def advanceDeclaration (org : String) (taxes : Array Json) (incomplete : Bool) : R Json := do
  let mut groups : Std.TreeMap (Nat × Nat) Quarter := {}
  for t in taxes do
    let d ← nat t "date"
    let m := d/100%100-1
    let key := (d/10000,m/3+1)
    let q := groups.getD key {}
    let person ← payText t "person"
    let prev := q.people.getD person {}
    let month := q.months[m%3]?.getD {}
    let pending ← field t "pending" (α := Bool)
    groups := groups.insert key { months := q.months.set! (m%3) (← month.add t)
                                  people := q.people.insert person (← prev.add t)
                                  pending := q.pending || pending }
  let mut versions := #[]
  let mut blocked := incomplete
  for ((year,quarter),q) in groups do
    let before ← monthlyTotals year q true
    let after ← monthlyTotals year q false
    versions := versions.push (year,quarter,q,before,after)
    blocked := blocked || q.pending
  let mut output := obj [("organization",toJson org),("status",toJson "review"),
    ("scope",toJson "advanceOnly"),("warnings",toJson ["advanceFilingReview"]),
    ("filingVerified",toJson false),("blocked",toJson blocked)]
  for v in ["initial","forms","additional"] do
    let forms ← versions.mapM fun (y,n,q,b,a) => reportQuarter y n q b a v
    output := output.setObjVal! v (toJson forms)
  return output

-- Only the replayed advance records are authoritative. Never add the
-- displayed totals of the stand-alone control to a company declaration.
def organizationPlan (result request events : Json) : R Json := do
  let scope := result.getObjValD "scope"
  let policy := request.getObjValD "policy"
  ensure (scope.getObjValD "organization" == request.getObjValD "organization" &&
    scope.getObjValD "asOf" == request.getObjValD "asOf" &&
    ["base","snapshot","revision"].all (fun k => scope.getObjValD k == policy.getObjValD k))
    "advanceOrganizationScope"
  discard (payText policy "document")
  discard (payText policy "approvedBy")
  ensure (policy.getObjValD "excludedFromPayroll" == toJson true) "advanceAlreadyIncluded"
  ensure (result.getObjValD "status" != toJson "different" &&
    (result.getObjValD "advance200").getObjValD "blocked" == toJson false) "advanceDecisionRequired"
  let quarters ← field request "quarters" (α := List String)
  let restricted ← opt policy "restrictedQuarters" ([] : List String)
  let movements ← field request "movementIds" (α := List String)
  ensure (restricted.all quarters.contains && quarters.all (fun q =>
    q.startsWith "2025-Q" || q.startsWith "2026-Q")) "advanceQuarterMissing"
  ensure ((← policy.getObj?).size == (if has policy "restrictedQuarters" then 8 else 7))
    "advanceOrganizationScope"
  let mut placements : Std.TreeMap String Json := {}
  for p in ← rows policy "placements" do
    let id ← payText p "advance"
    ensure (!placements.contains id) "duplicateAdvancePlacement"
    placements := placements.insert id p
  let mut entries := #[]
  let advances ← rows result "fxAdvances"
  -- Return bank references are available only on the original transfer.
  for wire in ← rows events "fxAdvances" do
    for k in ["id","operation"] do
      ensure (!movements.contains (← str wire k)) "advancePaymentDuplicate"
  for t in ← rows result "advanceTax" do
    let id ← payText t "advance"
    let some p := placements[id]? | throw "missingAdvancePlacement"
    placements := placements.erase id
    let day ← nat t "date"
    let tag := toString (day/10000) ++ "-Q" ++ toString ((day/100%100+2)/3)
    ensure (quarters.contains tag) "advanceQuarterMissing"
    if restricted.contains tag && t.getObjValD "correctedIncome" != t.getObjValD "income" then
      throw "advanceCorrectionRestricted"
    discard (payText p "basis")
    let cash ← str p "cash"
    ensure (["obligation","gph"].contains (← str p "classification") &&
      ["recognition","reported"].contains cash &&
      (cash == "reported") == has p "paymentEvidence") "advanceClassification"
    if cash == "reported" then discard (payText p "paymentEvidence")
    ensure ((← p.getObj?).size == (if cash == "reported" then 5 else 4)) "advanceClassification"
    let some source := advances.find? (fun a => a.getObjValD "id" == toJson id)
      | throw "advanceTaxScope"
    let deadline ← nat source "deadline"
    let (cutoff,recognition) ← expiryWindow deadline (← str t "timing")
    ensure (day == recognition) "advanceTaxPeriod"
    let delta := Int.ofNat (← nat t "income") - Int.ofNat (← nat t "book")
    entries := entries.push (t.mergeObj (obj [("quarter",toJson tag),("placement",p),
      ("calendarExpiry",toJson deadline),("performanceThrough",toJson cutoff),
      ("issueQuote",source.getObjValD "rate"),("valuationDelta",toJson delta),
      ("incomeCode",toJson "1050")]))
  ensure placements.isEmpty "unknownAdvancePlacement"
  return obj [("entries",toJson entries),("scope",scope),("restrictedQuarters",toJson restricted),
    ("document",policy.getObjValD "document"),
    ("approvedBy",policy.getObjValD "approvedBy")]

end Payroll.Domain.Existing
