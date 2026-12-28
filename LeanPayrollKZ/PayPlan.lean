import LeanPayrollKZ.Execution
import LeanPayrollKZ.Allocation

namespace Payroll.Domain
open Lean

def normalizedIBAN (s : String) := String.mk (s.toList.filter (· != ' ')) |>.toUpper

-- Kazakhstan format. Ownership and access to the account need independent evidence.
def kzIBAN (s : String) : Bool := Id.run do
  let cs := s.toList
  if cs.length != 20 || !s.startsWith "KZ" || !((cs.drop 2).take 5).all Char.isDigit then return false
  let mut r := 0
  for c in cs.drop 4 ++ cs.take 4 do
    if c.isDigit then r := (r*10 + (c.toNat-48))%97
    else if c ≥ 'A' && c ≤ 'Z' && !['I','Q','O'].contains c then r := (r*100 + (c.toNat-55))%97
    else return false
  return r == 1

def paymentActive (p : Json) (d : Nat) : R Bool := do
  let a ← opt p "start" 20230101
  let b ← opt p "end" 20271231
  ensure (a ≤ b && (Staff.dateJson (toJson a)).isOk) "instructionDate"
  ensure (Staff.dateJson (toJson b)).isOk "instructionDate"
  return a ≤ d && d ≤ b

def projectActive (projects : List Json) (id : String) (date : Nat) : R Bool := do
  let mut found : Option Bool := none
  for r in projects do
    if (← payText r "id") == id && (← paymentActive r date) then
      ensure found.isNone "ambiguousProject"
      found := some (← opt r "active" true)
  return found.getD false

def payPlan (j : Json) : R Json := do
  let date ← nat j "date"
  let amount ← nat j "amount"
  ensure (validDate date)
  let active ← (← rows j "parts").filterM (paymentActive · date)
  let mut fixed := 0
  let mut rest := 0
  let mut weights := #[]
  let mut issues := #[]
  let mut ids := []
  for p in active do
    let id ← payText p "id"
    ensure (!ids.contains id) "duplicateInstruction"
    ids := id::ids
    let k ← str p "channel"
    ensure (["cash","bank"].contains k)
    if k == "bank" then
      if has p "project" && (← opt j "newDocument" true) then
        if !(← projectActive (← opt j "projects" []) (← payText p "project") date) then
          issues := issues.push (flagRow "ZU25" "inactiveProject" [("part",toJson id)])
      let acct := normalizedIBAN (← opt p "account" "")
      let key := [("part",toJson id)]
      if acct.isEmpty then issues := issues.push (flagRow "C009" "missingAccount" key)
      else if !kzIBAN acct then issues := issues.push (flagRow "V028" "invalidAccount" key)
      if acct != normalizedIBAN (← opt p "approved" "") then
        issues := issues.push (flagRow "V030" "reapprove" key)
    let remainder ← opt p "rest" false
    let bp ← opt p "bp" 0
    let n ← opt p "fixed" 0
    if [remainder,decide (bp > 0),decide (n > 0)].count true != 1 then
      issues := issues.push (flagRow "V029" "ambiguousInstruction")
    fixed := fixed+n
    if remainder then rest := rest+1
    weights := weights.push bp
  let total := weights.toList.sum
  if rest > 1 || (rest > 0 && total > 0) then issues := issues.push (flagRow "V029" "exclusive")
  if active.isEmpty && amount > 0 then issues := issues.push (flagRow "V016" "missingDistribution" [("amount",toJson amount)])
  if fixed > amount || (total != 0 && total != 10000) || (fixed < amount && rest == 0 && total == 0) then
    issues := issues.push (flagRow "V026" "unbalanced" [("bp",toJson total)])
  let shares ← shareMoney (if total == 10000 then amount-fixed else 0) weights.toList
  let mut parts := #[]
  for p in active, share in shares do
    let id ← str p "id"
    let n ← if (← opt p "rest" false) then pure (amount-fixed) else opt p "fixed" share
    let reported ← opt p "reported" n
    let info := [("part",toJson id),("expected",toJson n),("actual",toJson reported)]
    if reported != n then issues := issues.push (flagRow "V026" "wrongPart" info)
    if reported == 0 && has p "reported" && (← str p "channel") == "bank" then
      issues := issues.push (flagRow "V040" "zeroTransfer" info)
    if n > 0 then
      let mut row := obj [("id",toJson id),("channel",p.getObjValD "channel"),("amount",toJson n)]
      if (← str p "channel") == "bank" then
        row := row.setObjVal! "account" (toJson (normalizedIBAN (← opt p "account" "")))
      parts := parts.push row
  return obj [("parts",toJson parts),("issues",toJson issues)]

end Payroll.Domain
