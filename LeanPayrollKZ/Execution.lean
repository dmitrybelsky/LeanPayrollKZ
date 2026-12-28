import LeanPayrollKZ.PayDates
import LeanPayrollKZ.TimecardRules

namespace Payroll.Domain
open Lean

def payText (x : Json) (fieldName : String) : R String := do
  let s ← str x fieldName
  ensure (!s.trim.isEmpty && s.trim == s) "blankPaymentKey"
  return s

-- Positive amounts only. The effect is determined by the document, never by a user-supplied sign.
def executePayments (j : Json) (withRevisions : Bool) : R Json := do
  let net ← field j "net" (α := Int)
  let asOf ← nat j "asOf"
  let due ← nat j "due"
  let ym ← nat j "month"
  ensure (validDate (ym*100+1) && validDate asOf && validDate due)
  let mut sources : Std.HashMap String (String × String × Nat) := {}
  let mut receipts : Std.HashSet String := {}
  let mut parts : Std.TreeMap String Nat := {}
  let mut settled := 0
  let mut deposited := 0
  let mut advance := 0
  let mut previous := 0
  let mut audit := #[]
  let mut issues := #[]
  let mut delayed := #[]
  let events ← rows j "events"
  for e in events do
    let id ← payText e "id"
    let k ← str e "kind"
    let part ← if k == "advance" then pure "" else payText e "part"
    let amount ← nat e "amount"
    let d ← nat e "date"
    ensure (validDate d && previous ≤ d && d ≤ asOf && amount > 0) "executionOrder"
    previous := d
    let receipt ← payText e "receipt"
    ensure (!sources.contains id && !receipts.contains receipt) "duplicateExecution"
    receipts := receipts.insert receipt
    let ref ← opt e "reference" ""
    let mut origin := ""
    if ref != "" then
      let some (kind,p,left) := sources[ref]? | throw "executionReference"
      ensure (p == part && amount ≤ left) "executionExhausted"
      origin := kind
      sources := sources.insert ref (kind,p,left-amount)
    if k == "rejected" then
      ensure (ref == "") "rejectionReference"
      discard (payText e "order")
      discard (payText e "account")
    else if k == "return" then
      ensure (["credit","cash","release","external"].contains origin) "returnReference"
      settled := settled-amount
      parts := parts.insert part (parts.getD part 0 - amount)
    else if k == "deposit" then
      ensure (ref == "") "depositReference"
      deposited := deposited+amount
    else
      if k == "release" then
        ensure (origin == "deposit") "releaseReference"
        deposited := deposited-amount
      else if k == "advance" then
        ensure (ref == "") "advanceReference"
        advance := advance+amount
      else
        ensure (["credit","cash","external"].contains k && ["","return","rejected"].contains origin)
      if k == "credit" then discard (payText e "account")
      if ["cash","release"].contains k then
        ensure (← opt e "signed" false) "cashSignature"
        if has e "agent" then discard (payText e "agentReport")
      if part != "" then parts := parts.insert part (parts.getD part 0 + amount)
      settled := settled+amount
    if withRevisions then
      -- Only the statement book supplies limits, from the archived instruction.
      ensure (settled+deposited ≤ (← nat e "revisionLimit")) "excessCredit"
    else if (← opt j "strictLimit" false) then
      ensure (settled+deposited ≤ net.toNat) "excessCredit"
    sources := sources.insert id (k,part,amount)
    audit := audit.push (e.setObjVal! "balance" (toJson (net-settled)))
  if withRevisions then ensure (settled+deposited ≤ net.toNat) "excessCredit"
  if advance != (← opt j "paid" 0) then issues := issues.push (flagRow "KZ20" "advanceEvidence")
  if settled+deposited > net.toNat then issues := issues.push (flagRow "KZ20" "excessPayment")
  for e in events do
    let id ← str e "id"
    let some (k,_,left) := sources[id]? | throw "unknownExecution"
    if ["deposit","return","rejected"].contains k || left == 0 || (← nat e "date") ≤ due then continue
    let mut req := obj [("date",e.getObjValD "date"),("due",toJson due),("amount",toJson left),
      ("policy",toJson (← opt j "policy" ""))]
    if has e "rateBP" then
      req := (req.setObjVal! "rateBP" (e.getObjValD "rateBP")).setObjVal! "basis" (e.getObjValD "basis")
    let mut fee := (← wageDelay req).setObjVal! "id" (toJson id)
    if has e "reference" || k == "release" then
      fee := fee.setObjVal! "review" (toJson "liabilityReview")
    delayed := delayed.push fee
  let overdue := if asOf > due then net.toNat-settled else 0
  if overdue > 0 || !delayed.isEmpty then
    issues := issues.push (flagRow "KZ19" "late" [("outstanding",toJson overdue)])
  return obj [("settled",toJson settled),("debt",toJson (net-settled)),("deposited",toJson deposited),
    ("advance",toJson advance),("parts",obj (parts.toList.map fun (p,n) => (p,toJson n))),
    ("delays",toJson delayed),("audit",toJson audit),("issues",toJson issues)]

def payExecution (j : Json) : R Json := executePayments j false

end Payroll.Domain
