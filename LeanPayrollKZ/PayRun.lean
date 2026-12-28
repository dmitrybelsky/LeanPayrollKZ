import LeanPayrollKZ.PayObligations
import LeanPayrollKZ.PayPlan

namespace Payroll.Domain
open Lean

private def runChecks (j : Json) (file : Array Json) (org : String) (d : Nat) : R (Array Json × Array Json) := do
  let mut issues := #[]
  let mut notices := #[]
  let mut owners : Std.TreeMap String (List String) := {}
  let mut total := 0
  let mut bank := false
  for p in file do
    total := total + (← nat p "amount")
    if (← str p "channel") != "bank" then continue
    bank := true
    let account ← str p "account"
    let names := owners.getD account []
    let who ← str p "person"
    if !names.contains who then owners := owners.insert account (who::names)
  if bank then
    let payer := j.getObjValD "payer"
    let acct := normalizedIBAN (← opt payer "account" "")
    if !kzIBAN acct || !((← opt payer "enabled" false)) || org != (← opt payer "organization" "") ||
        !((← paymentActive payer d)) || acct != normalizedIBAN (← opt payer "approved" "") then
      issues := issues.push (flagRow "V039" "payerAccount")
  let alert ← opt j "alertAt" 2
  let stop ← opt j "stopAt" 3
  ensure (alert ≥ 2 && stop ≥ alert)
  let exceptions ← opt j "exceptions" ([] : List Json)
  for (account,names) in owners.toList do
    if names.length < alert then continue
    let mut allowed := false
    for e in exceptions do
      let members : List String ← field e "people"
      if (← paymentActive e d) && normalizedIBAN (← opt e "account" "") == account &&
        members.mergeSort (· ≤ ·) == names.mergeSort (· ≤ ·) then
        discard (payText e "document")
        allowed := true
    let msg := flagRow "V044" "sharedAccount" [("people",toJson names.reverse),("exception",toJson allowed)]
    if names.length ≥ stop && !allowed then issues := issues.push msg else notices := notices.push msg
  let limit ← nat j "limit"
  if total > limit then
    issues := issues.push (flagRow "V045" "approvalRequired" [("total",toJson total),
      ("excess",toJson (total-limit)),("owner",j.getObjValD "owner")])
  return (issues,notices)

private def reconcilePart (r p result : Json) (asOf due : Nat) (stage : String) : R (Array Json × Nat) := do
  let id ← str p "id"
  let n ← nat p "amount"
  let channel ← str p "channel"
  let k := [("part",toJson id)]
  let mut issues := #[]
  let mut paid := 0
  let mut deposited := 0
  let mut refunded := 0
  let mut accepted := 0
  let mut denied := 0
  let issued ← opt r "issued" ""
  let cancelled ← opt r "cancelled" ""
  if issued != "" && channel == "bank" && !has r "sent" then
    issues := issues.push (flagRow "C011" "transferDate" k)
  if has r "orderDate" then
    let created ← nat r "orderDate"
    if !validDate created || created > asOf || created > (← opt r "sent" asOf) then
      issues := issues.push (flagRow "C011" "instructionDate" k)
  if has r "sent" then
    let sent ← nat r "sent"
    ensure (validDate sent && sent ≤ asOf && issued != "") "invalidDispatch"
  if cancelled != "" && issued == "" then issues := issues.push (flagRow "V031" "unknownCancellation" k)
  for e in ← rows result "audit" do
    if (← opt e "part" "") != id then continue
    let kind ← str e "kind"
    let amount ← nat e "amount"
    if (← nat e "date") < (← opt r "sent" 0) then
      issues := issues.push (flagRow "C011" "confirmationBeforeIssue" k)
    if kind == "rejected" then
      if channel != "bank" || (← str e "order") != issued then
        issues := issues.push (flagRow "V024" "unknownRejection" k)
      denied := denied+amount
      refunded := refunded+amount
      continue
    if kind == "return" then
      paid := paid-amount
      refunded := refunded+amount
      continue
    if kind == "deposit" then deposited := deposited+amount
    else
      paid := paid+amount
      if kind == "credit" && !has e "reference" then accepted := accepted+amount
      if kind == "release" then deposited := deposited-amount
      if has e "reference" && kind != "release" then refunded := refunded-amount
    if kind != "external" && (kind == "credit") != (channel == "bank") then
      issues := issues.push (flagRow "V024" "wrongChannel" k)
    if kind == "credit" then
      let acct := normalizedIBAN (← str e "account")
      let wanted := if has e "reference" then p.getObjValD "account" else
        if has r "issuedAccount" then toJson (normalizedIBAN ((r.getObjValD "issuedAccount").getStr?.toOption.getD "")) else p.getObjValD "account"
      if !kzIBAN acct || toJson acct != wanted then issues := issues.push (flagRow "V030" "wrongRecipient" k)
    if cancelled != "" then
      if (← opt e "replaces" "") != issued || kind != "external" then
        issues := issues.push (flagRow "V031" "replacementEvidence" k)
    else if issued != "" && (← opt e "order" "") != issued then
      issues := issues.push (flagRow "V017" "missingOrderLink" k)
  if accepted+denied > n then issues := issues.push (flagRow "KZ20" "conflictingBankResponses" k)
  if paid+deposited > n then issues := issues.push (flagRow "KZ20" "partExceeded" k)
  if paid == n then return (issues,0)
  let missing := n-paid
  let details := ("amount",toJson missing)::k
  if issued != "" && cancelled == "" && refunded == 0 then
    issues := issues.push (flagRow "V017" "awaitingConfirmation" details)
    return (issues,0)
  if deposited > 0 then issues := issues.push (flagRow "V024" "deposited" details)
  if stage == "reconcile" && asOf ≥ due then issues := issues.push (flagRow "V017" "unpaid" details)
  if cancelled != "" && !provided r "replacement" then
    issues := issues.push (flagRow "V031" "replacementRequired" details)
  if refunded > 0 && !provided r "retryApproval" then
    issues := issues.push (flagRow "KZ20" "returnReview" details)
  if paid > 0 && refunded == 0 && !provided r "partialApproval" then
    issues := issues.push (flagRow "V024" "partialReview" details)
  return (issues,missing-deposited)

private def offCycle (j r : Json) : R (Array Json) := do
  let cycle ← opt j "cycle" "regular"
  ensure (["regular","advance","adjustment","exit","interim"].contains cycle)
  let mut issues := #[]
  if !(← opt r "warnings" ([] : List Json)).isEmpty then
    issues := issues.push (flagRow "PCC08" "payrollReview" [("warnings",r.getObjValD "warnings")])
  if cycle == "regular" then return issues
  let proof := r.getObjValD "control"
  if !provided proof "reason" || (cycle == "exit" && !has r "exit") then
    return issues.push (flagRow "PCC08" "offCycleEvidence")
  let ym ← nat j "month"
  let first ← nat proof "fromMonth"
  let history ← rows r "history"
  let records := history.filter fun e =>
    match (e.getObjValD "month").getNat? with
    | .ok m => m/100 == ym/100 && m ≤ ym
    | _ => false
  if first/100 != ym/100 || first > ym || first%100 < 1 ||
      (← records.mapM (nat · "month")) != (List.range (ym-first+1)).map (first+·) then
    return issues.push (flagRow "PCC08" "incompleteYear")
  for fieldName in ["gross","ipn","net"] do
    let amounts : List Int ← records.mapM (fun e => field e fieldName)
    for (k,n) in [("month",amounts.getLast?.getD 0),("year",amounts.sum)] do
      let observed := (proof.getObjValD k).getObjValD fieldName
      if observed != toJson n then
        issues := issues.push (flagRow "PCC08" "accumulator" [("field",toJson fieldName),
          ("scope",toJson k),("expected",toJson n),("observed",observed)])
  return issues

private def advanceCredit (j r : Json) : R Nat := do
  let recorded ← opt r "paid" 0
  if !has j "earlyOrders" then return recorded
  let packet := j.getObjValD "earlyOrders"
  ensure (["advance","interim"].contains (← str packet "cycle") &&
    packet.getObjValD "organization" == j.getObjValD "organization" &&
    packet.getObjValD "month" == j.getObjValD "month") "advanceScope"
  let evidence := (← rows r "events").filter (fun e => e.getObjValD "kind" == toJson "advance")
  let mut total := 0
  for k in ["cash","bank"] do
    for p in ← rows packet k do
      if p.getObjValD "person" != r.getObjValD "person" then continue
      let [e] := evidence.filter (fun x => x.getObjValD "order" == p.getObjValD "order")
        | throw "advanceOrderRequired"
      ensure (p.getObjValD "amount" == e.getObjValD "amount" &&
        (← nat e "date") ≥ (← nat packet "date")) "advanceAmountMismatch"
      if k == "cash" then
        ensure ((← str e "ledgerAccount") == "1010" && (← opt e "signed" false)) "cashSignature"
      else
        ensure ((← str e "ledgerAccount") == "1030" &&
          normalizedIBAN (← str e "account") == (← str p "account")) "advanceRecipient"
      total := total + (← nat p "amount")
  if total == 0 then return recorded
  ensure (recorded == 0 || recorded == total) "advanceConflict"
  return total

private def payPerson (j r : Json) : R (Json × Array Json × Array Json) := do
  let date ← nat j "date"
  let asOf ← nat j "asOf"
  let stage ← str j "stage"
  let mut issues := #[]
  let mut file := #[]
  let net ← field r "net" (α := Int)
  let advance ← advanceCredit j r
  let cycle ← opt j "cycle" "regular"
  let partialRun := ["advance","interim"].contains cycle
  let installment ← opt r "installment" 0
  let amount := if partialRun then (installment:Int) else net-advance
  if (partialRun && (installment == 0 || installment+advance > net.toNat)) ||
      (!partialRun && has r "installment") then
    issues := issues.push (flagRow "F028" "installmentRequired")
  let expected := (← field r "gross" : Int) - (← field r "withheld" : Int) -
      (← opt r "noncash" (0:Int)) + (← opt r "compensation" (0:Int))
  if expected != net then
    issues := issues.push (flagRow "V025" "netMismatch" [("delta",toJson (net-expected))])
  if amount < 0 then issues := issues.push (flagRow "V060" "negative" [("amount",toJson amount)])
  issues := issues ++ (← offCycle j r) ++ (← payObligations r (← nat j "month"))
  let mut calendar := j
  for fieldName in ["day","week","exit"] do
    if has r fieldName then calendar := calendar.setObjVal! fieldName (r.getObjValD fieldName)
  let due ← (← payDeadline calendar).getNat?
  if has r "exit" then
    for part in ← rows r "parts" do
      if (← opt part "recurring" false) && (← opt part "end" 20271231) > (← nat r "exit") then
        issues := issues.push (flagRow "V059" "activeAfterExit" [("part",part.getObjValD "id")])
  let plan ← payPlan (obj [("date",toJson date),("newDocument",toJson (stage == "prepare")),
    ("projects",toJson (← opt j "projects" ([] : List Json))),("parts",r.getObjValD "parts"),("amount",toJson amount.toNat)])
  let runNet := if partialRun then amount+advance else net
  let cash ← payExecution (obj [("due",toJson due),("net",toJson runNet),("paid",toJson advance),
    ("month",j.getObjValD "month"),("events",r.getObjValD "events"),("asOf",toJson asOf),
    ("policy",toJson (← opt j "policy" ""))])
  issues := issues ++ (← rows plan "issues").toArray ++ (← rows cash "issues").toArray
  let parts ← rows plan "parts"
  for e in ← rows cash "audit" do
    if (← str e "kind") != "advance" && !parts.any (fun p => p.getObjValD "id" == e.getObjValD "part") then
      issues := issues.push (flagRow "KZ20" "unmatched" [("id",e.getObjValD "id")])
  let raw ← (← rows r "parts").filterM (paymentActive · date)
  for p in parts do
    let some input := raw.find? (fun a => a.getObjValD "id" == p.getObjValD "id") | throw "missingInstruction"
    let (findings,left) ← reconcilePart input p cash asOf due stage
    issues := issues ++ findings
    if left > 0 then
      if date > due && stage == "prepare" then issues := issues.push (flagRow "KZ19" "scheduledLate")
      file := file.push (p.setObjVal! "amount" (toJson left))
  let record := ((cash.setObjVal! "distribution" (toJson parts)).setObjVal! "due" (toJson due)).setObjVal!
    "issues" (toJson issues)
  let debt ← field cash "debt" (α := Int)
  let deposited ← nat cash "deposited"
  let settled ← nat cash "settled"
  let state := if debt < 0 then "recoveryReview"
    else if debt == 0 then "settled"
    else if deposited > 0 then "deposited"
    else if issues.any (fun f => f.getObjValD "code" == toJson "awaitingConfirmation") then "awaitingConfirmation"
    else if asOf > due then "overdue"
    else if settled > 0 then "partial"
    else "waiting"
  let record := record.setObjVal! "state" (toJson state)
  let (debts,repayments) ← employeeDebt r asOf
  return ((record.setObjVal! "employeeDebts" debts).setObjVal! "collections" repayments,issues,file)

def payRun (j : Json) : R Json := do
  let org ← payText j "organization"
  let run ← payText j "run"
  let version ← payText j "version"
  let stage ← str j "stage"
  ensure (["prepare","reconcile"].contains stage)
  let date ← nat j "date"
  let asOf ← nat j "asOf"
  let month ← nat j "month"
  ensure (validDate date && validDate asOf && validDate (month*100+1))
  let mut issues := #[]
  let mut file := #[]
  let mut archive := #[]
  let mut people : Std.HashSet String := {}
  let mut ids : Std.HashSet String := {}
  let mut receipts : Std.HashSet String := {}
  for r in ← rows j "people" do
    let person ← payText r "person"
    ensure (!people.contains person) "duplicateEmployee"
    people := people.insert person
    let bind := fun (x : Json) => x.setObjVal! "person" (toJson person)
    for e in (← rows r "events") ++ (← opt r "collections" ([] : List Json)) do
      let id ← payText e "id"
      let receipt ← payText e "receipt"
      ensure (!ids.contains id && !receipts.contains receipt) "duplicateExecution"
      ids := ids.insert id
      receipts := receipts.insert receipt
    let (record,findings,parts) ← payPerson j r
    issues := issues ++ findings.map bind
    file := file ++ parts.map bind
    archive := archive.push (bind record)
  ensure (!people.isEmpty) "emptyBatch"
  let (controls,notices) ← runChecks j file org date
  issues := issues ++ controls
  return obj [("cycle",toJson (← opt j "cycle" "regular")),("organization",toJson org),("run",toJson run),("version",toJson version),
    ("month",toJson month),("date",toJson date),("ready",toJson issues.isEmpty),
    ("issues",toJson issues),("notices",toJson notices),("archive",toJson archive),
    ("file",toJson (if issues.isEmpty && stage == "prepare" then file else #[]))]


-- A new run id is insufficient. The old order and the statement must identify
-- the same payment. A retry spends the old order once, also across DB sessions.
def payRetry (j : Json) : R Json := do
  let old ← j.getObjVal? "previous"
  let report ← j.getObjVal? "report"
  let who ← str j "person"
  let part ← str j "part"
  ensure (old.getObjValD "organization" == report.getObjValD "organization" &&
    old.getObjValD "month" == report.getObjValD "month") "retryScope"
  let some person := (← rows report "archive").find? (fun r => r.getObjValD "person" == toJson who)
    | throw "retryPerson"
  let select := fun (r : Json) => r.getObjValD "person" == toJson who && r.getObjValD "id" == toJson part
  let some order := (← rows old "bank").find? select | throw "retryOrder"
  let id ← payText order "order"
  let some replacement := (← rows report "file").find? select | throw "retryMissing"
  let mut received := 0
  let mut returned := 0
  let mut ids := []
  let mut receipts := #[]
  for event in ← rows person "audit" do
    if event.getObjValD "part" != toJson part then continue
    if event.getObjValD "order" == toJson id && event.getObjValD "kind" == toJson "rejected" then
      ensure (normalizedIBAN (← str event "account") == (← str order "account")) "retryAccount"
      received := received+(← nat event "amount")
      returned := returned+(← nat event "amount")
      receipts := receipts.push (← str event "receipt")
    if event.getObjValD "order" == toJson id && event.getObjValD "kind" == toJson "credit" then
      ensure (normalizedIBAN (← str event "account") == (← str order "account")) "retryAccount"
      received := received+(← nat event "amount")
      ids := (← str event "id")::ids
    if event.getObjValD "kind" == toJson "return" && ids.contains (← opt event "reference" "") then
      returned := returned+(← nat event "amount")
      receipts := receipts.push (← str event "receipt")
  ensure (received == (← nat order "amount") && returned > 0 && returned == (← nat replacement "amount"))
    "retryAmount"
  return obj [("order",toJson id),("receipts",toJson receipts)]

end Payroll.Domain
