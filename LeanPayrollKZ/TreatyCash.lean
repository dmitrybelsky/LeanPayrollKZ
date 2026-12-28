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
  relief : String := ""

private structure Returned where
  payment : String
  amount : Nat
  time : Nat

private structure CashBook where
  receipts : Std.TreeMap String Receipt := {}
  topups : Std.TreeMap String (String × Nat × Nat) := {}
  other : Nat := 0
  returns : Std.TreeMap String Returned := {}
  refunds : Std.TreeMap String (Nat × Nat) := {}
  gross : Nat := 0
  base : Nat := 0
  withheld : Nat := 0
  expired : Bool := false
  paid : Nat := 0
  overpayment : Nat := 0
  actualPaid : Nat := 0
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

private def applyDecision (s : CashBook) (e : Json) (z : Treaty) (time : Nat) : R CashBook := do
  let original ← str e "original"
  if (← str e "action") == "reverse" then
    let some ret := s.returns[original]? | throw "unknownCashReturn"
    let some lot := s.receipts[ret.payment]? | throw "unknownTaxPayment"
    let gross ← nat e "gross"
    ensure (time > ret.time && gross ≥ ret.amount && gross ≤ lot.gross) "reversalScope"
    let basis := if lot.base == 0 then 0 else gross
    let tax := roundRatio s.base 5 - roundRatio (s.base-basis) 5
    ensure ((← field e "ipn" : Int) == -(tax : Int) && gross == ret.amount+tax) "reversalTax"
    let remaining := {lot with gross := lot.gross-gross, base := lot.base-basis}
    let next := s.record e "reverse" (-(basis : Int)) (-(tax : Int)) 0
    return {next with
      base := s.base-basis, gross := s.gross-gross, returns := s.returns.erase original,
      receipts := s.receipts.insert ret.payment remaining}
  let some lot := s.receipts[original]? | throw "unknownTaxPayment"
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
    z.received ≤ time/1440) "invalidTaxDecision"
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
  let some lot := s.receipts[ref]? | throw "unknownTaxPayment"
  ensure (time > lot.time && amount > 0 && amount ≤ lot.paid &&
    !["gross","ipn","refundOf","reissueOf"].any (has e)) "invalidCashReturn"
  let next := s.record e "return" 0 0 (-(amount : Int))
  return {next with
    receipts := s.receipts.insert ref {lot with paid := lot.paid-amount},
    paid := s.paid-amount, returns := s.returns.insert (← str e "id") ⟨ref,amount,time⟩}

private def credit (s : CashBook) (p : ServicePortion) (e : Json)
    (z : Treaty) (eligibility : TreatyResult) (time : Nat) : R CashBook := do
  let amount ← nat e "amount"
  let id ← str e "id"
  let d := time/1440
  ensure (["credit","cash"].contains (← str e "kind") && amount > 0 && !has e "original") "cashPayment"
  if has e "reissueOf" then
    let ref ← str e "reissueOf"
    let some ret := s.returns[ref]? | throw "unknownCashReturn"
    ensure (ret.time < time && amount == ret.amount && !["gross","ipn","refundOf"].any (has e)) "invalidReissue"
    let next := s.record e "reissue" 0 0 amount
    return {next with returns := s.returns.erase ref, paid := s.paid+amount}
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
  let expired := eligibility.exempt && d ≤ z.validThrough && z.received > deadline
  let eligible := eligibility.exempt && d ≤ z.validThrough && !expired
  let base := if eligible && z.received ≤ d then 0 else gross
  let tax := roundRatio (s.base+base) 5 - roundRatio s.base 5
  let other ← opt e "other" (0 : Nat)
  ensure (other + tax ≤ gross) "cashOther"
  let mut differences := s.differences
  for (fieldName,expected) in [("ipn",tax),("amount",gross-tax-other)] do
    let observed ← nat e fieldName
    if observed != expected then
      differences := differences.push (obj [("operation",toJson id),("date",toJson d),
        ("field",toJson fieldName),("lean",toJson expected),("zup",toJson observed),
        ("delta",toJson ((observed : Int)-expected))])
  let next := s.record e "payment" base tax amount [("deadline",toJson deadline),
    ("certificateLate",toJson (decide (z.received > d))),("exempt",toJson (base == 0)),
    ("deadlineMissed",toJson expired)]
  return {next with
    gross := s.gross+gross, base := s.base+base, withheld := s.withheld+tax,
    differences, expired := s.expired || expired, other := s.other+other, paid := s.paid+(gross-tax-other), receipts := s.receipts.insert id ⟨gross,base,eligible,time,amount,""⟩}

-- Recompute withholding for the paid base. Corrections change the tax
-- position, while an actual refund alone changes money paid to the person.
def assessPortion (border : CrossBorder) (ym : Nat) (p : ServicePortion) : R ActRelief := do
  let decision ← treatyDecision {border with treaty? := p.treaty?} ym true p.cash?.isSome
  let some payments := p.cash? |
    return ⟨p.document,p.fee,if decision.any (·.exempt) then 0 else p.fee,decision,none⟩
  let some z := p.treaty? | throw "cashTreatyRequired"
  let some eligibility := decision | throw "cashTreatyRequired"
  let mut seen : Std.HashSet String := {}
  let mut ordered := #[]
  for e in payments do
    let id ← str e "id"
    let d ← nat e "date"
    let minute ← nat e "minute"
    ensure (!id.trim.isEmpty && !seen.contains id && (← str e "act") == p.document) "cashIdentity"
    ensure (validDate d && d ≥ z.paidOn && d/10000 ≥ 2025 && d/10000 ≤ 2026 &&
      minute < 1440 && (← opt e "currency" "KZT") == "KZT") "cashDate"
    seen := seen.insert id
    ordered := ordered.push ((d*1440+minute,id),e)
  let mut s : CashBook := {}
  for ((time,_),e) in ordered.toList.mergeSort (fun a b => compare a.1 b.1 != .gt) do
    let kind ← str e "kind"
    if has e "other" then ensure (has e "gross" && kind != "adjustment") "cashOther"
    if kind == "adjustment" then
      for k in ["document","approvedBy","reason"] do ensure (!(← str e k).trim.isEmpty) "cashAdjustment"
      s ← applyDecision s e z time
    else if kind == "return" then
      s ← receiveReturn s e time
      s := {s with actualPaid := s.actualPaid-(← nat e "amount")}
    else
      s ← credit s p e z eligibility time
      s := {s with actualPaid := s.actualPaid+(← nat e "amount")}
  ensure (!s.entries.isEmpty) "missingActPayment"
  let possible := (s.receipts.values.filter (·.eligible) |>.map (·.base)).sum
  let tax := roundRatio s.base 5
  let refundDue := (s.refunds.values.map Prod.snd).sum
  let returned := (s.returns.values.map (·.amount)).sum
  ensure (s.paid+tax+refundDue+returned+s.other == s.gross+s.overpayment) "cashConservation"
  let report := obj [("entries",toJson s.entries),("settledGross",toJson s.gross),
    ("remainingGross",toJson (p.fee-s.gross)),("ipn",toJson tax),("paid",toJson s.actualPaid),("other",toJson s.other),
    ("differences",toJson s.differences),("overpayment",toJson s.overpayment),
    ("withheldAtPayment",toJson s.withheld),("refundDue",toJson refundDue),("unresolvedReturns",toJson returned),
    ("deadlineMissed",toJson s.expired),("pendingRelief",toJson (tax-roundRatio (s.base-possible) 5))]
  return ⟨p.document,p.fee,s.base,decision,some report⟩

end Payroll
