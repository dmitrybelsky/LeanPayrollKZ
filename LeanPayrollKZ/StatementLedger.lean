import LeanPayrollKZ.Assurance

namespace Payroll.Domain
open Lean

private def agree (a b : Json) (keys : List String) : Bool :=
  keys.all fun k => has a k && a.getObjValD k == b.getObjValD k

private abbrev Owner := String × String
private def owner (line : Json) : R Owner := do
  return (← payText line "person", ← payText line "contract")

private structure Totals where
  ordered : Nat := 0
  paid : Nat := 0
  deposited : Nat := 0
  returned : Nat := 0
  deriving Inhabited

-- Each statement is one organization, payroll month and immutable revision.
private def statementIndex (j s : Json) : R (Std.HashMap String Json) := do
  discard (payText s "id")
  discard (payText s "organization")
  let sent ← nat s "sent"
  let ym ← nat s "month"
  ensure (validDate sent && validDate (ym*100+1) &&
    (← nat s "revision") > 0) "statementScope"
  let lines ← rows s "lines"
  ensure (!lines.isEmpty) "emptyStatement"
  let mut index : Std.HashMap String Json := {}
  for line in lines do
    let key ← payText line "line"
    ensure (!index.contains key) "duplicateStatementLine"
    index := index.insert key line
    discard (owner line)
    ensure ((← nat line "amount") > 0 && validDate (← nat line "due")) "invalidStatementLine"
    match ← str line "channel" with
    | "bank" =>
      ensure (← paymentActive line sent) "inactiveAccount"
      ensure (kzIBAN (normalizedIBAN (← payText line "account"))) "invalidAccount"
      ensure (← projectActive (← rows j "projects") (← payText line "project") sent) "inactiveProject"
    | "cash" => discard (payText line "till")
    | _ => throw "invalidChannel"
  return index

def freezeStatement (j : Json) : R Json := do
  let s ← j.getObjVal? "statement"
  discard (statementIndex j s)
  return obj [("frozen",s),("projects",toJson (← rows j "projects"))]

def statementLedger (j : Json) : R Json := do
  let s ← j.getObjVal? "frozen"
  ensure (s == j.getObjValD "statement") "immutableStatement"
  let index ← statementIndex j s
  let id ← payText s "id"
  let date ← nat j "date"
  let sent ← nat s "sent"
  let ym ← nat s "month"
  let lines ← rows s "lines"
  ensure (validDate date && sent ≤ date) "statementScope"
  let mut docs : Std.HashMap String Json := {}
  for channel in ["bank","cash"] do
    for doc in ← rows j channel do
      let key ← payText doc "receipt"
      ensure (!docs.contains key && (← str doc "channel") == channel) "duplicateOrWrongChannel"
      docs := docs.insert key doc
  let mut used : Std.HashSet String := {}
  let mut ids : Std.HashSet String := {}
  let mut journal : Std.HashMap String (Array Json) := {}
  let mut returned := 0
  for e in ← rows j "events" do
    let key ← opt e "line" ""
    let some line := index[key]? | throw "eventIdentity"
    let bank := line.getObjValD "channel" == toJson "bank"
    let route := if bank then ["project","account"] else ["till"]
    ensure (agree line e (["person","contract","line","channel"] ++ route) &&
      agree s e ["organization","month","revision"] && e.getObjValD "statement" == toJson id) "eventIdentity"
    let kind ← str e "kind"
    ensure ((if bank then ["credit","rejected","return"] else ["cash","deposit","release","return"]).contains kind)
      "channelEvent"
    if kind == "credit" then ensure (← paymentActive line (← nat e "date")) "inactiveAccount"
    ensure ((← nat e "date") ≥ sent) "eventBeforeDispatch"
    let eid ← payText e "id"
    let receipt ← payText e "receipt"
    ensure (!ids.contains eid && !used.contains receipt) "duplicateExecution"
    ids := ids.insert eid
    used := used.insert receipt
    ensure (docs[receipt]? == some e) "paymentEvidence"
    if kind == "return" then returned := returned + (← nat e "amount")
    journal := journal.insert key ((journal.getD key #[]).push (e.setObjVal! "part" (toJson key)))
  ensure (docs.size == used.size) "unmatchedEvidence"
  let policy ← opt j "policy" ""
  let mut accounts : Std.HashMap Owner Totals := {}
  let mut issues := #[]
  let mut result := #[]
  let mut bankNet := 0
  let mut cashNet := 0
  for line in lines do
    let key ← str line "line"
    let amount ← nat line "amount"
    let events := journal.getD key #[]
    let execution ← payExecution (obj [("net",toJson amount),("asOf",toJson date),("month",toJson ym),
      ("due",line.getObjValD "due"),("events",toJson events),("policy",toJson policy),("strictLimit",toJson true)])
    let paid ← nat execution "settled"
    let deposit ← nat execution "deposited"
    let who ← owner line
    let prior := accounts.getD who {}
    let mut refunds := prior.returned
    for e in events do
      if e.getObjValD "kind" == toJson "return" then refunds := refunds + (← nat e "amount")
    accounts := accounts.insert who ⟨prior.ordered+amount,prior.paid+paid,prior.deposited+deposit,refunds⟩
    if (← str line "channel") == "bank" then bankNet := bankNet + paid else cashNet := cashNet + paid
    for i in ← rows execution "issues" do issues := issues.push (i.setObjVal! "line" (toJson key))
    if paid+deposit < amount then issues := issues.push (flagRow "V017" "unsettled" [("line",toJson key)])
    result := result.push (execution.setObjVal! "source" line)
  let mut balances := #[]
  for a in ← rows j "balances" do
    let who ← owner a
    let some total := accounts[who]? | throw "accountScope"
    accounts := accounts.erase who
    let net ← nat a "net"
    let computed := obj [("person",toJson who.1),("contract",toJson who.2),("net",toJson net),
      ("paid",toJson total.paid),("remaining",toJson (net-total.paid)),
      ("debt",toJson (total.paid-net)),("deposited",toJson total.deposited)]
    let refs := [("person",toJson who.1),("contract",toJson who.2)]
    if a != computed then issues := issues.push (flagRow "KZ20" "balanceMismatch" refs)
    if total.ordered != net then issues := issues.push (flagRow "V026" "allocationMismatch" refs)
    if total.paid > net then issues := issues.push (flagRow "ZU21" "belowPaid" refs)
    balances := balances.push (computed.setObjVal! "returned" (toJson total.returned))
  ensure (accounts.isEmpty) "missingBalance"
  return (resultOf issues).mergeObj (obj [("lines",toJson result),("balances",toJson balances),
    ("bankNet",toJson bankNet),("cashNet",toJson cashNet),("returned",toJson returned),
    ("automaticWithholding",toJson 0)])

private structure CashTotal where
  net : Int := 0
  paid : Nat := 0
  returned : Nat := 0
  deriving Inhabited

-- Compare each contract before collapsing department splits and then each person
-- before accepting the quarterly declaration. A return is a separate movement.
def filingBridge (j : Json) : R Json := do
  let ym ← nat j "month"
  ensure (validDate (ym*100+1)) "invalidMonth"
  let org ← payText j "organization"
  let period := toJson (periodLabel ym)
  let keys := ["person","contract","department"]
  let roster ← indexLines (← rows j "payroll") keys
  let contracts ← indexLines ((← rows j "contracts").filter (·.getObjValD "period" == period)) keys
  let balances ← indexLines (← rows j "balances") ["person","contract"]
  ensure (!roster.isEmpty && !balances.isEmpty) "emptyBridge"
  let mut issues := #[]
  let mut due : Std.HashMap (List String) Int := {}
  for (key,r) in roster do
    let net ← field r "net" (α := Int)
    let gross ← field r "gross" (α := Int)
    let k := key.take 2
    due := due.insert k (due.getD k 0 + net)
    let c := contracts.getD key Json.null
    if c.getObjValD "organization" != toJson org || c.getObjValD "net" != toJson net ||
        c.getObjValD "gross" != toJson gross then
      issues := issues.push (flagRow "KZ22" "contractMismatch")
  if roster.size != contracts.size then issues := issues.push (flagRow "KZ22" "contractCount")
  let mut totals : Std.HashMap String CashTotal := {}
  for (key,a) in balances do
    let person ← str a "person"
    let t := totals.getD person {}
    let net ← field a "net" (α := Int)
    if due[key]? != some net then issues := issues.push (flagRow "KZ20" "netMismatch")
    due := due.erase key
    totals := totals.insert person ⟨t.net+net,t.paid+(← nat a "paid"),t.returned+(← nat a "returned")⟩
  for (key,net) in due.toList do
    if net != 0 then issues := issues.push (flagRow "KZ20" "missingPayment")
    let person := key.headD ""
    if !totals.contains person then totals := totals.insert person {}
  let mut seen : Std.HashSet String := {}
  for account in ← rows j "accounts" do
    if account.getObjValD "period" != period then continue
    let person ← payText account "person"
    ensure (!seen.contains person) "duplicateAccount"
    seen := seen.insert person
    let t := totals.getD person {}
    let rest := t.net - t.paid
    if !totals.contains person || (← field account "net" : Int) != t.net ||
        (← nat account "paid") != t.paid+t.returned || (← nat account "returned") != t.returned ||
        (← nat account "due") != rest.toNat || (← nat account "overpaid") != (-rest).toNat then
      issues := issues.push (flagRow "KZ22" "settlementMismatch")
    totals := totals.erase person
  if !totals.isEmpty then issues := issues.push (flagRow "KZ22" "missingAccount")
  return resultOf issues

end Payroll.Domain
