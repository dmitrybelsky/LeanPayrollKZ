import LeanPayrollKZ.Extensions
import LeanPayrollKZ.RuleInput

namespace Payroll
open Lean Domain

private structure Receipt where
  gross : Nat
  base : Nat
  eligible : Bool
  time : Nat
  paid : Nat
  received : Nat
  resident : Bool
  fx : Bool
  source : Json
  undone : Nat := 0
  relief : String := ""

private structure Returned where
  payment : String
  amount : Nat
  originalNet : Nat
  time : Nat

private structure CashBook where
  receipts : Std.TreeMap String Receipt := {}
  reissues : Std.TreeMap String (String × Nat × Nat) := {}
  topups : Std.TreeMap String (String × Nat × Nat) := {}
  other : Nat := 0
  returns : Std.TreeMap String Returned := {}
  refunds : Std.TreeMap String (Nat × Nat) := {}
  fxDifference : Int := 0
  gross : Nat := 0
  base : Nat := 0
  residentBase : Nat := 0
  residentTax : Nat := 0
  withheld : Nat := 0
  expired : Bool := false
  paid : Int := 0
  overpayment : Nat := 0
  actualPaid : Int := 0
  differences : Array Json := #[]
  entries : Array Json := #[]

private def CashBook.record (s : CashBook) (e : Json) (kind : String)
    (base tax amount : Int) (extra : List (String × Json) := []) : CashBook :=
  let fields := ["id","date","minute","operation","original","document","reissueOf","refundOf","approvedBy","reason"]
  let entry := obj ((fields.filter (has e)).map (fun k => (k,e.getObjValD k)) ++
    [("kind",toJson kind),("gross",toJson (if kind == "reverse" then -((nat e "gross").toOption.getD 0 : Int)
      else ((nat e "gross").toOption.getD 0 : Int))),("other",if has e "other" then e.getObjValD "other" else toJson 0),
     ("amount",toJson amount),
     ("taxable",toJson base),("ipn",toJson tax)] ++ extra)
  {s with entries := s.entries.push entry}

-- Split the original, rounded lot cumulatively. The last slice releases
-- exactly the remaining tiyn, even for non-unit currency quotations.
def reversedShare (payment reversal : Json) (used amount : Nat) : R Nat := do
  let fx := payment.getObjValD "cashFx"
  let total ← opt fx "foreignGross" (← nat payment "gross")
  let units ← opt reversal "foreignGross" (← nat reversal "gross")
  ensure (units > 0 && used+units ≤ total) "reversalScope"
  return roundRatio (amount*(total-used)) total - roundRatio (amount*(total-used-units)) total

def residentSlice (e undo : Json) (used : Nat) : R Nat := do
  let gross ← opt (e.getObjValD "cashFx") "taxGross" (← nat e "gross")
  let deduction ← opt e "deduction" (0 : Nat)
  return ← reversedShare e undo used (gross-deduction)

def residentTaxFor (ym n : Nat) : Nat :=
  let r := rulesFor ym true
  if r.legacy then roundRatio n 10 else roundRatio (annualNumerator n r.mrp) 100

private def applyDecision (s : CashBook) (e : Json) (time : Nat) : R CashBook := do
  let original ← str e "original"
  if (← str e "action") == "reverse" then
    let some ret := s.returns[original]? | throw "unknownCashReturn"
    let some lot := s.receipts[ret.payment]? | throw "unknownTaxPayment"
    let gross ← nat e "gross"
    let fx := lot.source.getObjValD "cashFx"
    let units ← opt e "foreignGross" gross
    let share := reversedShare lot.source e lot.undone
    let value ← share (← opt fx "value" (← nat lot.source "gross"))
    ensure (time > ret.time && gross > 0 && gross == (← share (← nat lot.source "gross")) &&
      lot.fx == has e "foreignGross" && value ≥ ret.originalNet && value ≤ lot.gross) "reversalScope"
    let basis ← if lot.resident then residentSlice lot.source e lot.undone
      else pure (if lot.base == 0 then 0 else value)
    ensure (basis ≤ lot.base) "reversalBase"
    let tax ← if lot.resident then do
        let prior ← nat (lot.source.getObjValD "cashResidence") "priorBase"
        let taxAt := residentTaxFor (lot.time/1440/100)
        pure (taxAt (prior+lot.base) - taxAt (prior+lot.base-basis))
      else pure (roundRatio s.base 5 - roundRatio (s.base-basis) 5)
    ensure ((← field e "ipn" : Int) == -(tax : Int) && value == ret.originalNet+tax) "reversalTax"
    let remaining := {lot with gross := lot.gross-value, base := lot.base-basis, undone := lot.undone+units}
    -- A reissued transfer can reopen a different KZT debt for the same
    -- currency units. Undo the debt at its latest carrying amount only.
    let delta := (gross : Int)-tax-ret.amount
    let rate := obj (["source","id","date","currency","scale","kind","numerator","denominator","nominal"].map
      fun k => (k,fx.getObjValD k))
    let evidence := if lot.fx then [("fx",rate.mergeObj (obj [("foreignGross",toJson units),
      ("value",toJson (-(value : Int))),("difference",toJson delta)])),("payment",toJson ret.payment)] else []
    let evidence := if lot.resident then
      [("residence",toJson "resident"),("residenceProof",(lot.source.getObjValD "cashResidence").getObjValD "document"),
       ("originalDate",toJson (lot.time/1440))] ++ evidence else evidence
    let next := s.record e "reverse" (-(basis : Int)) (-(tax : Int)) 0 evidence
    return {next with
      fxDifference := s.fxDifference+delta,
      residentBase := if lot.resident then s.residentBase-basis else s.residentBase,
      residentTax := if lot.resident then s.residentTax-tax else s.residentTax,
      base := if lot.resident then s.base else s.base-basis,
      gross := s.gross-gross, returns := s.returns.erase original,
      receipts := s.receipts.insert ret.payment remaining}
  let some lot := s.receipts[original]? | throw "unknownTaxPayment"
  ensure (!lot.resident) "residentTaxDecision"
  if (← str e "action") == "reinstate" then
    ensure (!has e "gross" && time > lot.time && lot.base == 0 && lot.gross > 0) "invalidTaxDecision"
    let tax := roundRatio (s.base+lot.gross) 5 - roundRatio s.base 5
    ensure (tax > 0 && (← field e "ipn" : Int) == tax) "adjustmentTax"
    let (stamp,left) := s.refunds.getD lot.relief (0,0)
    ensure (stamp < time && left ≤ tax) "reinstatementReview"
    let next := s.record e "reinstate" lot.gross tax 0
    return {next with
      base := s.base+lot.gross, overpayment := s.overpayment + tax-left,
      receipts := s.receipts.insert original {lot with base := lot.gross,eligible := false},
      refunds := s.refunds.erase lot.relief}
  ensure (!has e "gross" && time > lot.time && (← str e "action") == "relief" && lot.eligible && lot.base > 0 &&
    lot.received ≤ time/1440) "invalidTaxDecision"
  let base := s.base - lot.base
  let tax := roundRatio s.base 5 - roundRatio base 5
  ensure ((← field e "ipn" : Int) == -(tax : Int) && tax > 0) "adjustmentTax"
  let next := s.record e "relief" (-(lot.base : Int)) (-(tax : Int)) 0
  return {next with
    base, receipts := s.receipts.insert original {lot with base := 0,relief := ← str e "id"},
    refunds := s.refunds.insert (← str e "id") (time,tax)}

-- A returned net transfer reopens the cash debt. Only a linked, approved
-- reversal releases gross capacity and changes the withholding base.
private def receiveReturn (s : CashBook) (e : Json) (time : Nat) : R CashBook := do
  let ref ← str e "original"
  let amount ← nat e "amount"
  if let some (decision,stamp,left) := s.topups[ref]? then
    let some (_,due) := s.refunds[decision]? | throw "unknownTaxRefund"
    ensure (time > stamp && amount > 0 && amount ≤ left &&
      !["gross","ipn","other","refundOf","reissueOf"].any (has e)) "invalidCashReturn"
    let next := s.record e "refundReturn" 0 0 (-(amount : Int))
    return {next with
      topups := s.topups.insert ref (decision,stamp,left-amount),
      refunds := s.refunds.insert decision (time,due+amount), paid := s.paid-amount}
  let release ← opt (e.getObjValD "cashFx") "originalAmount" amount
  let (origin,stamp,left) ← if let some retry := s.reissues[ref]? then pure retry else do
      let some lot := s.receipts[ref]? | throw "unknownTaxPayment"
      pure (ref,lot.time,lot.paid)
  let some lot := s.receipts[origin]? | throw "unknownTaxPayment"
  ensure (time > stamp && amount > 0 && release > 0 && release ≤ left &&
    !["gross","ipn","refundOf","reissueOf"].any (has e)) "invalidCashReturn"
  let fx := if has e "cashFx" then [("fx",e.getObjValD "cashFx")] else []
  let originalNet ← if ref != origin && lot.fx then do
      let q := lot.source.getObjValD "cashFx"
      let units ← nat (e.getObjValD "cashFx") "foreignNet"
      pure (roundRatio (units * (← nat q "numerator") * 100)
        ((← nat q "scale") * (← nat q "denominator") * (← nat q "nominal")))
    else pure release
  let next := s.record e "return" 0 0 (-(amount : Int)) fx
  let next := if ref == origin then {next with receipts := s.receipts.insert ref {lot with paid := left-release}}
              else {next with reissues := s.reissues.insert ref (origin,stamp,left-release)}
  return {next with
    fxDifference := s.fxDifference+release-amount, paid := s.paid-amount,
    returns := s.returns.insert (← str e "id") ⟨origin,release,originalNet,time⟩}

-- The treaty for the work stays fixed. Renewals only document residence
-- at settlement and cannot change the country, PE or presence test.
private def paymentCertificate (p : ServicePortion) (z : Treaty) (e : Json)
    (d : Nat) : R (Option ResidenceCertificate) := do
  let first : ResidenceCertificate := ⟨z.certificate,z.country,z.validFrom,z.validThrough,z.received,z.review⟩
  let candidates := (first :: p.certificates?.getD []).filter (fun c => c.validFrom ≤ d && d ≤ c.validThrough)
  if has e "certificateRef" then
    let ref ← str e "certificateRef"
    let some cert := candidates.find? (·.certificate == ref) | throw "certificateReference"
    return some cert
  ensure (candidates.length ≤ 1) "ambiguousCertificate"
  return candidates.head?

private def credit (s : CashBook) (p : ServicePortion) (e : Json)
    (z : Treaty) (eligibility : TreatyResult) (time : Nat) : R CashBook := do
  let amount ← nat e "amount"
  let id ← str e "id"
  let d := time/1440
  ensure (["credit","cash"].contains (← str e "kind") && amount > 0 && !has e "original") "cashPayment"
  if has e "reissueOf" then
    let ref ← str e "reissueOf"
    let some ret := s.returns[ref]? | throw "unknownCashReturn"
    let release ← opt (e.getObjValD "cashFx") "originalAmount" amount
    ensure (ret.time < time && release == ret.amount && !["gross","ipn","refundOf"].any (has e)) "invalidReissue"
    let fx := if has e "cashFx" then [("fx",e.getObjValD "cashFx")] else []
    let next := s.record e "reissue" 0 0 amount fx
    return {next with
      returns := s.returns.erase ref, paid := s.paid+amount, fxDifference := s.fxDifference+amount-release,
      reissues := s.reissues.insert id (ret.payment,time,amount)}
  if has e "refundOf" then
    let ref ← str e "refundOf"
    let some (stamp,left) := s.refunds[ref]? | throw "unknownTaxRefund"
    ensure (stamp < time && amount ≤ left && !has e "gross" && !has e "ipn") "invalidTaxRefund"
    let next := s.record e "refund" 0 0 amount
    return {next with
      refunds := s.refunds.insert ref (stamp,left-amount), paid := s.paid+amount,
      topups := s.topups.insert id (ref,time,amount)}
  let gross ← nat e "gross"
  ensure (gross > 0 && s.gross+gross ≤ p.fee) "cashGross"
  ensure (!s.entries.isEmpty || d == z.paidOn) "firstPaymentDate"
  let deadline ← treatyDeadline {z with paidOn := d}
  let profile := e.getObjValD "cashResidence"
  let resident := profile.getObjValD "tax" == toJson "resident"
  let prior ← if resident then nat profile "priorBase" else pure 0
  let deduction ← opt e "deduction" (0 : Nat)
  let income ← opt (e.getObjValD "cashFx") "taxGross" gross
  ensure (deduction ≤ income && (resident || deduction == 0)) "residentDeduction"
  ensure (!resident || !has e "certificateRef") "residentCertificate"
  let cert ← if resident then pure none else paymentCertificate p z e d
  let received := (cert.map (·.received)).getD z.received
  let expired := eligibility.exempt && cert.isSome && received > deadline
  let eligible := eligibility.exempt && cert.isSome && !expired
  let value ← if has e "cashFx" then nat (e.getObjValD "cashFx") "value" else pure gross
  let base := if resident then income-deduction else if eligible && received ≤ d then 0 else value
  let annual := residentTaxFor (d/100)
  let tax := if resident then annual (prior+base) - annual prior
    else roundRatio (s.base+base) 5 - roundRatio s.base 5
  let other ← opt e "other" (0 : Nat)
  ensure (other + tax ≤ value) "cashOther"
  let mut differences := s.differences
  for (fieldName,expected) in [("ipn",tax),("amount",value-tax-other)] do
    let observed ← nat e fieldName
    if observed != expected then
      differences := differences.push (obj [("operation",toJson id),("date",toJson d),
        ("field",toJson fieldName),("lean",toJson expected),("zup",toJson observed),
        ("delta",toJson ((observed : Int)-expected))])
  let evidence := if p.certificates?.isSome || has e "certificateRef" then
      [("certificate",toJson (cert.map (·.certificate))),("received",toJson (cert.map (·.received))),
       ("workCertificate",toJson z.certificate)] else []
  let evidence := if !has e "cashResidence" then evidence else evidence ++
    [("residence",profile.getObjValD "tax"),("residenceProof",profile.getObjValD "document"),
     ("confirmedOn",profile.getObjValD "confirmedOn"),("priorBase",toJson prior),("deduction",toJson deduction)]
  let evidence := if !has e "cashFx" then evidence else ("fx",e.getObjValD "cashFx") :: evidence
  let next := s.record e "payment" base tax amount (evidence ++ [("deadline",toJson deadline),
    ("certificateLate",toJson (decide (received > d))),("exempt",toJson (base == 0)),
    ("deadlineMissed",toJson expired)])
  return {next with
    fxDifference := s.fxDifference+value-gross,
    gross := s.gross+gross, base := if resident then s.base else s.base+base,
    residentBase := s.residentBase + (if resident then base else 0),
    residentTax := s.residentTax + (if resident then tax else 0), withheld := s.withheld+tax,
    differences, expired := s.expired || expired, other := s.other+other, paid := s.paid+(value-tax-other), receipts := s.receipts.insert id ⟨value,base,eligible,time,amount,received,resident,has e "cashFx",e,0,""⟩}

-- Recompute withholding for the paid base. Corrections change the tax
-- position, while an actual refund alone changes money paid to the person.
def assessPortion (border : CrossBorder) (ym : Nat) (p : ServicePortion) : R ActRelief := do
  let decision ← treatyDecision {border with treaty? := p.treaty?} ym true p.cash?.isSome
  let some payments := p.cash? |
    return ⟨p.document,p.fee,if decision.any (·.exempt) then 0 else p.fee,decision,none⟩
  let some z := p.treaty? | throw "cashTreatyRequired"
  let some eligibility := decision | throw "cashTreatyRequired"
  let mut certificates := [z.certificate]
  for c in p.certificates?.getD [] do
    ensure (!c.certificate.trim.isEmpty && !c.review.trim.isEmpty && c.country == z.country &&
      validDate c.validFrom && validDate c.validThrough && validDate c.received && c.validFrom ≤ c.validThrough &&
      c.received ≥ c.validFrom && !certificates.contains c.certificate) "invalidCertificate"
    certificates := c.certificate :: certificates
  let mut seen : Std.HashSet String := {}
  let mut ordered := #[]
  for e in payments do
    let id ← str e "id"
    let d ← nat e "date"
    let minute ← nat e "minute"
    ensure (!id.trim.isEmpty && !seen.contains id && (← str e "act") == p.document) "cashIdentity"
    ensure (validDate d && d ≥ z.paidOn && d/10000 ≥ 2025 && d/10000 ≤ 2026 &&
      minute < 1440 && ((← opt e "currency" "KZT") == "KZT") == !has e "cashFx") "cashDate"
    seen := seen.insert id
    ordered := ordered.push ((d*1440+minute,id),e)
  let mut s : CashBook := {}
  for ((time,_),e) in ordered.toList.mergeSort (fun a b => compare a.1 b.1 != .gt) do
    let kind ← str e "kind"
    if has e "other" then ensure (has e "gross" && kind != "adjustment") "cashOther"
    if kind == "adjustment" then
      for k in ["document","approvedBy","reason"] do ensure (!(← str e k).trim.isEmpty) "cashAdjustment"
      s ← applyDecision s e time
    else if kind == "return" then
      s ← receiveReturn s e time
      s := {s with actualPaid := s.actualPaid-(← nat e "amount")}
    else
      s ← credit s p e z eligibility time
      s := {s with actualPaid := s.actualPaid+(← nat e "amount")}
  ensure (!s.entries.isEmpty) "missingActPayment"
  let possible := (s.receipts.values.filter (·.eligible) |>.map (·.base)).sum
  let tax := roundRatio s.base 5 + s.residentTax
  let refundDue := (s.refunds.values.map Prod.snd).sum
  let returned := (s.returns.values.map (·.amount)).sum
  ensure ((s.paid : Int)+tax+refundDue+returned+s.other == (s.gross : Int)+s.overpayment+s.fxDifference) "cashConservation"
  let report := obj [("entries",toJson s.entries),("settledGross",toJson s.gross),
    ("remainingGross",toJson (p.fee-s.gross)),("ipn",toJson tax),("paid",toJson s.actualPaid),("other",toJson s.other),
    ("differences",toJson s.differences),("overpayment",toJson s.overpayment),
    ("withheldAtPayment",toJson s.withheld),("refundDue",toJson refundDue),("unresolvedReturns",toJson returned),
    ("deadlineMissed",toJson s.expired),("pendingRelief",toJson (roundRatio s.base 5-roundRatio (s.base-possible) 5))]
  let report := if !payments.any (has · "cashResidence") then report else
    report.mergeObj (obj [("residentBase",toJson s.residentBase),("residentIpn",toJson s.residentTax)])
  let report := if !payments.any (has · "cashFx") then report else report.setObjVal! "fxDifference" (toJson s.fxDifference)
  return ⟨p.document,p.fee,s.base+s.residentBase,decision,some report⟩

end Payroll
