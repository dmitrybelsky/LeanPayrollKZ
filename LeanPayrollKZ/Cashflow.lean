import LeanPayrollKZ.RuleInput
import LeanPayrollKZ.Balances
namespace Payroll.Domain
open Lean

def sumColumn (xs : List Json) (k : String) : R Int := do
  let mut sum : Int := 0
  for x in xs do sum := sum + (← field x k : Int)
  return sum

def sumFields (j : Json) : R Json := do
  let xs ← rows j "rows"
  let keys : List String ← field j "fields"
  return obj (← keys.mapM fun k => do pure (k,toJson (← sumColumn xs k)))

private def movement (events : List Json) : R Json := do
  let mut out := []
  for k in ["ipn","opv","paidIncome","paid","returned","remitted"] do
    let mut total : Int := 0
    for e in events do
      let kind ← str e "kind"
      if k == "paid" || k == "returned" || k == "remitted" then
        if (k == "paid" && kind == "payment") || (k == "returned" && kind == "return") ||
            (k == "remitted" && kind == "remit") then total := total + (← nat e "amount")
      else if kind != "remit" then
        let value : Nat ← opt e k 0
        total := if kind == "return" then total - value else total + value
    out := (k,toJson total)::out
  return obj out

def cashMonth (j : Json) : R Json := do
  let b ← movement (← fromJson? j)
  let diff := (← field b "ipn" : Int) - (← nat b "remitted")
  return (b.setObjVal! "outstanding" (toJson diff.toNat)).setObjVal! "excess" (toJson (-diff).toNat)

private def recover (j : Json) (events : List Json) (remaining : Std.HashMap String Json)
    (paid returned : Nat) (net : Int) : R (List (String × Json) × Nat) := do
  let mut claimed := 0
  let mut recovered := 0
  let mut used := []
  let mut minimum := none
  for debt in ← opt j "claims" ([] : List Json) do
    let c ← debt.getObjVal? "claim"
    let ref ← str c "payment"
    let date ← nat c "date"
    let original ← nat c "paidNet"
    let some lot := remaining[ref]? | throw "leavePaymentEvidence"
    let mut balance : Int := 0
    let mut valid := false
    for e in events do
      let d ← nat e "date"
      let amount ← nat e "amount"
      if d > date then
        ensure (e.getObjValD "reference" != toJson ref) "leaveReturnTimingReview"
        continue
      if (← str e "id") == ref && amount == original then valid := true
      balance := if (← str e "kind") == "payment" then balance+amount else balance-amount
    ensure (valid && !used.contains ref && !(← opt j "opening" false) &&
      (← nat lot "amount") + (← nat c "returned") == original) "leavePaymentEvidence"
    used := ref :: used
    minimum := some (min (minimum.getD balance) balance)
    claimed := claimed + (← nat debt "principal")
    recovered := recovered + (← nat debt "taken")
  let some atAct := minimum | return ([],0)
  let mut same := 0
  for order in ← opt j "orders" ([] : List Json) do
    if (← str order "kind") == "recalledLeave" then same := same + (← nat order "taken")
  ensure (claimed ≤ (min atAct ((paid : Int)-returned) - net - same).toNat) "leaveOverpaymentReview"
  return ([("claimed",toJson claimed),("paidAtRecovery",toJson atAct),("recovered",toJson recovered)], recovered)

def cashflow (j : Json) : R Json := do
  let net : Int ← field j "net"
  let events ← rows j "events"
  let mut lots : Std.HashMap String Json := {}
  let mut warnings := []
  let mut running := net
  let mut income : Int := 0
  let mut trace := #[]
  for e in events do
    let amount ← nat e "amount"
    let kind ← str e "kind"
    ensure (amount > 0) "invalidAmount"
    let gross : Nat ← opt e "paidIncome" 0
    let taxes := (← opt e "opv" (0:Nat)) + (← opt e "ipn" (0:Nat))
    if kind == "payment" then
      let id ← str e "id"
      ensure (!lots.contains id) "conflictingDocument"
      lots := lots.insert id e
      running := running - amount
      income := income + gross
    else
      ensure (kind == "return") "invalidKind"
      let ref ← str e "reference"
      let some old := lots[ref]? | throw "invalidReturn"
      let mut lot := old
      for k in ["amount","ipn","opv","paidIncome"] do
        let a : Nat ← opt old k 0
        let b : Nat ← opt e k 0
        ensure (b ≤ a) "returnExceedsPayment"
        lot := lot.setObjVal! k (toJson (a-b))
      lots := lots.insert ref lot
      if gross + taxes > 0 then warnings := "returnTaxReview" :: warnings
      running := running + amount
      income := income - gross
    if taxes > gross || income > (← opt j "gross" income) then
      warnings := "incomeAllocationReview" :: warnings
    trace := trace.push running
  let b ← movement events
  let paid ← nat b "paid"
  let returned ← nat b "returned"
  let (detail,recovered) ← recover j events lots paid returned net
  let pair := cashBalance ⟨net + recovered,paid,returned⟩
  let mut account := detail ++ [("paid",toJson paid),("returned",toJson returned),
    ("paidIncome",toJson income),("due",toJson pair.due),("overpaid",toJson pair.overpaid),
    ("balance",toJson (running+recovered))]
  if pair.overpaid > 0 then warnings := "overpaymentReview" :: warnings
  for k in ["ipn","opv"] do
    let withheld : Int ← field b k
    let gap := (← field j k : Int) - withheld
    if gap < 0 || (gap != 0 && pair.due == 0) then warnings := "withholdingReview" :: warnings
    account := (k++"Paid",toJson withheld)::(k++"Pending",toJson gap)::account
  return obj [("account",obj account),("balances",toJson trace),("warnings",toJson warnings.eraseDups)]

end Payroll.Domain
