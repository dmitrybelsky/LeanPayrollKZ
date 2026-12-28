import LeanPayrollKZ.Execution

namespace Payroll.Domain
open Lean

-- Aggregate only within one writ and one recipient. A transfer reversal consumes
-- its original line and can never redirect money between writs.
def payObligations (r : Json) (month : Nat) : R (Array Json) := do
  let mut issues := #[]
  let mut transferred : Std.TreeMap (String × String) Int := {}
  let mut ids : Std.HashMap String (String × String × Nat) := {}
  for t in ← opt r "remittances" ([] : List Json) do
    let id ← payText t "id"
    let doc ← payText t "document"
    let who ← payText t "recipient"
    let n ← nat t "amount"
    ensure (!ids.contains id && n > 0) "duplicateRemittance"
    let refund := has t "reference"
    if refund then
      let origin ← payText t "reference"
      let some (d,p,left) := ids[origin]? | throw "unknownRemittance"
      ensure (doc == d && who == p && n ≤ left) "invalidRemittanceReturn"
      ids := ids.insert origin (d,p,left-n)
    ids := ids.insert id (doc,who,if refund then 0 else n)
    let key := (doc,who)
    transferred := transferred.insert key (transferred.getD key 0 + if refund then -(n:Int) else n)
  let mut docs : Std.HashMap String Nat := {}
  let mut total := 0
  let mut loan := false
  for w in ← opt r "obligations" ([] : List Json) do
    let doc ← payText w "document"
    ensure (!docs.contains doc) "duplicateObligation"
    let n ← nat w "taken"
    total := total+n
    docs := docs.insert doc n
    let meta := [("document",toJson doc)]
    let k ← opt w "kind" "writ"
    ensure (k == "writ" || k == "loan")
    if k == "writ" then
      let who ← payText w "recipient"
      let key := (doc,who)
      let delta := transferred.getD key 0 - ((← opt w "priorUnremitted" (0:Nat))+n : Nat)
      if delta != 0 then
        issues := issues.push (flagRow "V027" "remittance" (meta ++ [("recipient",toJson who),("delta",toJson delta)]))
      transferred := transferred.erase key
    else
      loan := true
      let opening ← nat w "opening"
      if !provided w "consent" || n > opening || opening-n != (← nat w "closing") || !has w "planned" then
        issues := issues.push (flagRow "F104" "loanBalance" meta)
    let planned ← opt w "planned" n
    let short := planned-n
    let next ← opt w "nextMonth" 0
    if n > planned || short != (← opt w "carry" 0) ||
        (short > 0 && (!provided w "reason" || next ≤ month || next%100 < 1 || next%100 > 12)) then
      issues := issues.push (flagRow "V041" "carry" (("remaining",toJson short)::meta))
  for ((doc,who),value) in transferred.toList do
    issues := issues.push (flagRow "V027" "unmatchedTransfer" [("document",toJson doc),
      ("recipient",toJson who),("delta",toJson value)])
  let collected := r.getObjValD "collection"
  for w in ← opt collected "orders" ([] : List Json) do
    let d ← str w "document"
    if docs[d]? != some (← nat w "taken") then
      issues := issues.push (flagRow "V027" "writMissing" [("document",toJson d)])
  -- Check the aggregate against pay before these deductions. More restrictive
  -- collection priorities and protected income remain in Collections.lean.
  if loan then
    let available := ((← field r "net" : Int)+total).toNat
    if total > available/2 then
      issues := issues.push (flagRow "V041" "deductionLimit" [("maximum",toJson (available/2)),
        ("taken",toJson total),("excess",toJson (total-available/2))])
  if (total:Int) > (← field r "withheld" : Int) then issues := issues.push (flagRow "V025" "unfundedDeductions")
  if has r "exit" then
    let last ← nat r "exit"
    let mut seen := []
    for t in ← opt r "reimbursements" ([] : List Json) do
      let id ← payText t "id"
      let date ← nat t "date"
      ensure (validDate date && !seen.contains id) "invalidReimbursement"
      seen := id::seen
      let amount ← nat t "amount"
      let repeatAfter := date > last && (← opt t "repeat" false) && !provided t "basis"
      if repeatAfter || amount != (← opt t "paid" 0) then
        issues := issues.push (flagRow "V059" (if repeatAfter then "stopRepeat" else "pendingReimbursement")
          [("document",toJson id),("amount",toJson amount)])
  if has r "correction" && ((← opt r "correction" "") != "completed" || !provided r "newResult") then
    issues := issues.push (flagRow "V031" "recalculate")
  return issues


def employeeDebt (r : Json) (asOf : Nat) : R (Json × Json) := do
  let mut debts : Std.TreeMap String (String × Nat) := {}
  let mut collections := #[]
  for d in ← opt r "employeeDebts" ([] : List Json) do
    let id ← payText d "document"
    discard (payText d "basis")
    let account ← payText d "account"
    ensure (!debts.contains id && !["3350","1010","1030"].contains account) "invalidEmployeeDebt"
    debts := debts.insert id (account,← nat d "opening")
  for e in ← opt r "collections" ([] : List Json) do
    let doc ← payText e "document"
    let some (acct,left) := debts[doc]? | throw "unknownEmployeeDebt"
    let date ← nat e "date"
    let n ← nat e "amount"
    ensure ((← str e "kind") == "repay" && validDate date && date ≤ asOf && 0 < n && n ≤ left &&
      ["1010","1030"].contains (← str e "ledgerAccount")) "employeeReturn"
    debts := debts.insert doc (acct,left-n)
    collections := collections.push (e.setObjVal! "account" (toJson acct))
  let balances := debts.toList.map fun (doc,acct,n) => obj [("document",toJson doc),
    ("account",toJson acct),("remaining",toJson n)]
  return (toJson balances,toJson collections)

end Payroll.Domain
