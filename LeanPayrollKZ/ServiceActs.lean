import LeanPayrollKZ.PayrollEvidence
import LeanPayrollKZ.Allocation

namespace Payroll.Domain.Existing
open Lean

-- One monthly assessment. Every act still has its own qualification, date
-- and source document. The representative act is used only by assessTaxes.
def serviceMonth (ym asOf : Nat) (entries : List Json) (decision : Option Json) : R Json := do
  let key := fun (a : Json) => ((str a "contract").toOption.getD "", (str a "document").toOption.getD "")
  let acts := entries.mergeSort fun a b => compare (key a) (key b) != .gt
  let some first := acts.head? | throw "missingService"
  let terms := first.getObjValD "terms"
  let mut total := 0
  let mut portions : Array ServicePortion := #[]
  for a in acts do
    let t := a.getObjValD "terms"
    let x ← fromJson? (α := Services) t
    let act ← field a "act" (α := ServiceAct)
    ensure (toJson x == t && toJson act == a.getObjValD "act") "serviceFields"
    let date := act.signedOn
    ensure (validDate date && date / 100 == ym &&
      x.facts?.any (·.effectiveSigning ≤ date)) "invalidServiceAct"
    ensure ((← qualify ym x) == "independent") "contractReview"
    if let some z := x.treaty? then
      ensure (z.workDay ≤ date && date ≤ z.paidOn && z.paidOn ≤ asOf && z.received ≤ asOf) "actCertificateDate"
    portions := portions.push ⟨← payText a "document",x.fee,x.treaty?,
      ← opt a "cash" (none : Option (List Json)),← opt a "certificates" (none : Option (List ResidenceCertificate))⟩
    ensure (x.socialLimit?.all (fun z => ["shared","separate"].contains z) &&
      x.socialRounding?.all (fun z => ["sources","combined"].contains z.method &&
        !z.evidence.trim.isEmpty)) "invalidServiceMethod"
    ensure (decision.isSome || ["socialRounding","socialLimit"].all
      (fun k => t.getObjValD k == terms.getObjValD k)) "incompatibleActs"
    total := total + x.fee
  let data := obj [("acts",toJson acts),("act",first.getObjValD "act")]
  let terms := (Json.obj ((← terms.getObj?).erase compare "treaty")).setObjVal! "fee" (toJson total)
  let mut data := data.setObjVal! "terms" terms
  if let some d := decision then
    let method ← payText d "socialLimit"
    let date ← nat d "date"
    discard (payText d "document")
    discard (payText d "approvedBy")
    ensure (validDate date && date/100 ≥ ym && date ≤ asOf &&
      ["shared","separate"].contains method) "invalidServiceDecision"
    ensure (ym < 202601 || method == "shared") "sharedLimitRequired"
    let mut resolved := Json.obj ((← terms.getObj?).erase compare "socialRounding")
    if has d "socialRounding" then
      let r ← field d "socialRounding" (α := SocialRounding)
      ensure (toJson r == d.getObjValD "socialRounding") "invalidServiceDecision"
      resolved := resolved.setObjVal! "socialRounding" (toJson r)
    else ensure (method == "separate") "roundingDecisionRequired"
    data := data.mergeObj (obj [("decision",d),("terms",resolved.setObjVal! "socialLimit" (toJson method))])
  if portions.any (·.treaty?.isSome) then return data.setObjVal! "servicePortions" (toJson portions)
  return data

def byContract (entries : List Json) : R (List (String × List Json)) := do
  let mut groups : Std.TreeMap String (List Json) := {}
  for a in entries.reverse do
    let k ← payText a "contract"
    groups := groups.insert k (a :: groups.getD k [])
  return groups.toList

def actTotals (lines : List Json) : R Json := do
  let mut result := obj []
  for k in ["gross","opv","vosms","so","basic_deduction","taxable","ipn","withheld","net","collected"] do
    let total := (← lines.mapM (fun a => field a k (α := Int))).sum
    result := result.setObjVal! k (toJson total)
  return result

-- Allocate in canonical contract / document order. Each deduction consumes
-- only the remaining cash, so a rounding tie cannot overdraw a small act.
def splitActs (service source item : Json) (basic taxable ipn : Nat) : R (List Json) := do
  let acts ← rows service "acts"
  let gross ← acts.mapM fun a => nat (a.getObjValD "terms") "fee"
  let opv ← shareMoney (← nat source "opv") gross
  let after := gross.zipWith Nat.sub opv
  let health ← shareMoney (← nat source "vosms") after
  let available := after.zipWith Nat.sub health
  let social ← shareMoney (← nat source "so") available
  let cash := available.zipWith Nat.sub social
  let deductions ← shareMoney basic cash
  let weights := if taxable == gross.sum then gross else cash.zipWith Nat.sub deductions
  let reliefs ← opt item "actReliefs" ([] : List Json)
  let bases ← if has service "servicePortions" then do
      ensure (reliefs.map (·.getObjValD "document") == acts.map (·.getObjValD "document") &&
        (← reliefs.mapM (nat · "fee")) == gross) "actRelief"
      reliefs.mapM (nat · "taxable")
    else shareMoney taxable weights
  ensure (bases.sum == taxable) "actRelief"
  let mut taxes ← shareMoney ipn bases
  if reliefs.any (fun r => has (r.getObjValD "cashTax") "residentIpn") then
    let reserved ← reliefs.mapM (fun r => opt (r.getObjValD "cashTax") "residentIpn" (0 : Nat))
    let resident ← reliefs.mapM (fun r => opt (r.getObjValD "cashTax") "residentBase" (0 : Nat))
    ensure (reserved.sum ≤ ipn) "serviceAllocation"
    let ordinary ← shareMoney (ipn-reserved.sum) (bases.zipWith Nat.sub resident)
    taxes := ordinary.zipWith Nat.add reserved
  let mut result := #[]
  for (a,i) in acts.zipIdx do
    let held := opv[i]! + health[i]! + social[i]! + taxes[i]!
    ensure (held ≤ gross[i]!) "serviceAllocation"
    let mut line := obj [("contract",a.getObjValD "contract"),("document",a.getObjValD "document"),
      ("department",a.getObjValD "department"),("signedOn",(a.getObjValD "act").getObjValD "signedOn"),
      ("gross",toJson gross[i]!),("opv",toJson opv[i]!),("vosms",toJson health[i]!),
      ("so",toJson social[i]!),("basic_deduction",toJson deductions[i]!),("taxable",toJson bases[i]!),
      ("ipn",toJson taxes[i]!),("withheld",toJson held),("net",toJson (gross[i]!-held)),("collected",toJson 0)]
    if has service "decision" then
      let keys := ["limitApplied","rounding","wageBase","feeBase","ceiling","sharedBase","separateBase","so"]
      let methodInfo := obj (keys.map (fun k => (k,source.getObjValD k)))
      line := line.mergeObj (obj [("decision",service.getObjValD "decision"),("socialMethod",methodInfo)])
    if let some relief := reliefs[i]? then
      if has relief "cashTax" then
        let cashTax := relief.getObjValD "cashTax"
        ensure (taxes[i]! == (← nat cashTax "ipn")) "cashRounding"
        line := line.setObjVal! "cashTax" cashTax
      if has relief "treaty" then
        let z := (a.getObjValD "terms").getObjValD "treaty"
        line := line.mergeObj (obj [("treaty",relief.getObjValD "treaty"),("certificate",z.getObjValD "certificate"),
          ("paidOn",z.getObjValD "paidOn")])
    result := result.push line
  return result.toList

def joinActs (lines : List Json) : R (List Json) := do
  let mut out := #[]
  for (contract,acts) in ← byContract lines do
    let totals ← actTotals acts
    let first := acts.headD Json.null
    out := out.push (totals.mergeObj (obj [("contract",toJson contract),("department",first.getObjValD "department"),
      ("acts",toJson acts),("gross_plus_employer",totals.getObjValD "gross"),("opvr",toJson 0),
      ("oppv",toJson 0),("sn",toJson 0),("oosms",toJson 0),("employer",toJson 0)]))
  return out.toList


-- The approved list identifies employment only. The monthly total supplies
-- the existing tax engine; the per-contract amounts drive its allocation.
def hazardShares (m : Json) (parts : List Json) : R (List Json) := do
  let total ← opt m "hazardous" (0 : Nat)
  if total == 0 && !has m "hazardBases" then return parts
  discard (payText m "evidence")
  let mut bases ← indexLines (← opt m "hazardBases" ([] : List Json)) ["contract"]
  let mut sum := 0
  let mut out := #[]
  for part in parts do
    let contract ← payText part "contract"
    let mut amount := 0
    if let some b := bases[[contract]]? then
      discard (payText b "evidence")
      amount ← nat b "amount"
      bases := bases.erase [contract]
    else if parts.length == 1 && !has m "hazardBases" then amount := total
    ensure (amount ≤ (← nat part "gross")) "invalidHazardousBase"
    sum := sum + amount
    out := out.push (part.setObjVal! "hazardous" (toJson amount))
  ensure (bases.isEmpty && sum == total) "hazardAllocationMismatch"
  return out.toList

-- collectPay has already applied priorities and the monthly floor once.
-- Allocate its exact results, in priority order, over still available cash.
def distributeWrits (item input : Json) (sources : List Json) : R (List Json) := do
  if !has input "collection" then return sources
  let c := input.getObjValD "collection"
  let result ← item.getObjVal? "collection"
  let mut reserved : Std.TreeMap (String × String) Nat := {}
  for r in ← opt c "protected" ([] : List Json) do
    let contract ← payText r "contract"
    let key := (contract,← opt r "document" "")
    discard (payText r "basis")
    ensure (!reserved.contains key && (← nat r "amount") > 0) "duplicateProtection"
    reserved := reserved.insert key (← nat r "amount")
  ensure (reserved.values.sum == (← nat result "excluded")) "protectedAllocation"
  let mut lines := #[]
  let mut balances := #[]
  for source in sources do
    let key := (← payText source "contract",← opt source "document" "")
    let keep := reserved.getD key 0
    reserved := reserved.erase key
    let net ← nat source "net"
    ensure (keep ≤ net) "protectedExceedsSource"
    balances := balances.push (net-keep)
    lines := lines.push (source.mergeObj (obj [("protected",toJson keep),("orders",obj [])]))
  ensure (reserved.isEmpty && balances.toList.sum == (← nat result "cash")) "protectedSource"
  let orders ← rows result "orders"
  let mut taken := 0
  for o in orders do
    let n ← nat o "taken"
    let id ← payText o "id"
    ensure (n ≤ balances.toList.sum) "collectionAllocation"
    let due ← shareMoney n balances.toList
    for (part,i) in due.zipIdx do
      let line := lines[i]!
      let amounts := (line.getObjValD "orders").setObjVal! id (toJson part)
      ensure (part ≤ balances[i]!) "collectionAllocation"
      balances := balances.set! i (balances[i]!-part)
      lines := lines.set! i (line.mergeObj (obj [("orders",amounts),
        ("collected",toJson ((← nat line "collected")+part)),
        ("withheld",toJson ((← nat line "withheld")+part)),("net",toJson ((← nat line "net")-part))]))
    taken := taken + n
  ensure (taken == (← nat result "total")) "collectionAllocation"
  return lines.toList

def writComponents (line item : Json) : R Json := do
  if !has item "collection" || !(item.getObjValD "collection").getObj?.isOk then return line
  let detail := item.getObjValD "collection"
  let mut postings ← rows line "components"
  let mut orders := obj []
  for order in ← rows detail "orders" do
    let id ← payText order "id"
    let sources ← opt line "acts" [line]
    let amount := (← sources.mapM (fun s => nat (s.getObjValD "orders") id)).sum
    orders := orders.setObjVal! id (toJson amount)
    if amount > 0 then
      postings := postings ++ [obj [("document",toJson id),("kind",toJson "collection"),
        ("version",toJson "1"),("value",toJson amount)]]
  return line.mergeObj (obj [("orders",orders),("components",toJson postings),("monthlyCollection",detail)])

-- Contract payments may settle all acts together. A partial payment
-- without a document has no unique allocation, so leave it for review.
def actCash (line : Json) (payments : List Json) : R (Json × Bool) := do
  let acts ← rows line "acts"
  let index ← indexLines acts ["document"]
  let mut refs : Std.TreeMap String String := {}
  let mut paid : Std.TreeMap String Int := {}
  let mut returned : Std.TreeMap String Nat := {}
  let only ← if acts.length == 1 then payText (acts.headD Json.null) "document" else pure ""
  for e in payments do
    let mut doc ← opt e "act" only
    if has e "act" then discard (payText e "act")
    let amount ← nat e "amount"
    if (← str e "kind") == "return" then
      let some original := refs[← str e "original"]? | throw "missingPayment"
      ensure (!has e "act" || original == doc) "returnActMismatch"
      doc := original
      returned := returned.insert doc (returned.getD doc 0 + amount)
      paid := paid.insert doc (paid.getD doc 0 - amount)
    else
      ensure (doc.isEmpty || index.contains [doc]) "unknownPaymentAct"
      for a in acts do
        if doc.isEmpty || doc == (← str a "document") then
          if has a "paidOn" && !has a "cashTax" then ensure ((← nat e "date") == (← nat a "paidOn")) "actPaymentDate"
          ensure ((← nat e "date") ≥ (← nat a "signedOn")) "receiptBeforeAct"
      paid := paid.insert doc (paid.getD doc 0 + amount)
      refs := refs.insert (← payText e "id") doc
  let pooled := paid.contains ""
  ensure (!pooled || !acts.any (has · "cashTax")) "cashActRequired"
  if pooled && (paid.size > 1 || (← nat line "paid") != (← nat line "net") ||
      (← field line "opening" (α := Int)) != 0 || returned.contains "") then
    return (line.setObjVal! "cashByAct" (toJson "review"),true)
  let mut detail := #[]
  let mut sum : Int := 0
  for a in acts do
    let doc ← str a "document"
    let net ← nat a "net"
    let settled : Int := if pooled then net else paid.getD doc 0
    if has a "paidOn" && !has a "cashTax" then ensure (settled == net && !returned.contains doc) "actPaymentEvidence"
    if has a "cashTax" then
      let c := a.getObjValD "cashTax"
      ensure (settled == (← field c "paid" (α := Int))) "cashEvidence"
    sum := sum + settled
    let fx ← opt (a.getObjValD "cashTax") "fxDifference" (0 : Int)
    let a := if has (a.getObjValD "cashTax") "fxDifference" then a.setObjVal! "fxDifference" (toJson fx) else a
    detail := detail.push (a.mergeObj (obj [("paid",toJson settled),
      ("returned",toJson (returned.getD doc 0)),("balance",toJson ((net : Int)+fx-settled))]))
  ensure (sum == (← field line "paid" (α := Int))) "actSettlement"
  return (line.mergeObj (obj [("acts",toJson detail),
    ("cashByAct",toJson (if pooled then "combined" else "direct"))]),false)

end Payroll.Domain.Existing
