import LeanPayrollKZ.RuleInput
import LeanPayrollKZ.TimecardRules
namespace Payroll.Domain
open Lean

def claims (j : Json) : R Json := do
  let t ← j.getObjVal? "tax"
  let ym ← nat j "month"
  let mut issues := #[]
  if (← opt t "country" "KZ") != (← opt t "workCountry" "KZ") && !provided t "residenceDocument" then
    issues := issues.push (flagRow "C004" "residenceEvidence")
  for a in ← opt t "reliefs" ([] : List Json) do
    if !provided a "basis" || !provided a "document" ||
        !["opv","ipn","vosms","sn","so","opvr","oppv","oosms"].contains (← opt a "payment" "") ||
        (← opt a "end" (0:Nat))/100 < ym || (← opt a "start" (0:Nat))/100 > ym then
      issues := issues.push (flagRow "C019" "reliefEvidence")
  if has t "annualLimit" then
    if (← nat t "claimed") + (← nat t "used") > (← nat t "annualLimit") then
      issues := issues.push (flagRow "C020" "annualClaim")
  let mut active := []
  for a in ← opt t "applications" ([] : List Json) do
    if (← str a "kind") != "basic" then
      issues := issues.push (flagRow "C019" "unknownApplication")
      continue
    let d ← Staff.dateField a "start"
    if has a "revoked" then
      let stop ← Staff.dateField a "revoked"
      ensure (stop ≥ d)
      if stop/100 == ym && stop%100 != 1 then issues := issues.push (flagRow "C020" "midMonthWithdrawal")
      if stop/100 ≤ ym then continue
    if d/100 ≤ ym then active := (← str a "agent")::active
  if active.length > 1 then issues := issues.push (flagRow "C020" "duplicateApplication")
  return obj [("active",toJson (active == [← str j "org"])),("issues",toJson issues)]

def serviceFee (j : Json) : R Json := do
  let plan ← j.getObjVal? "plan"
  let ym ← nat j "month"
  let schedule ← str plan "schedule"
  let acts ← rows plan "acts"
  ensure (["monthly","final"].contains schedule && !acts.isEmpty)
  let signed ← nat (plan.getObjValD "facts") "signedOn"
  let last ← if schedule == "final" then Staff.dateField plan "end" else pure 0
  let mut fee := 0
  for a in acts do
    let m ← nat a "month"
    let amount ← nat a "amount"
    ensure (m%100 > 0 && m%100 ≤ 12 && amount > 0 && signed/100 ≤ m && (last == 0 || m ≤ last/100))
    if (if last == 0 then m else last/100) == ym then fee := fee + amount
  return toJson fee

private def evidence (x : Json) (ym : Nat) : R Bool := do
  if !provided x "original" || !provided x "recalculation" then return false
  let m ← nat x "original"
  ensure (m%100 > 0 && m%100 ≤ 12)
  return 202301 ≤ m && m ≤ ym

def withholdings (j : Json) : R Json := do
  let t ← j.getObjVal? "tax"
  let ym ← nat j "month"
  let mut issues := #[]
  if has t "ipnRefund" then
    let r := t.getObjValD "ipnRefund"
    if (← nat r "amount") == 0 || !(← evidence r ym) || !provided r "posting" then
      issues := issues.push (flagRow "C034" "unlinkedIPN")
  let mut taken := 0
  let mut balances : Std.HashMap String (Int × Nat) := {}
  let mut result := #[]
  for x in ← opt t "deductions" ([] : List Json) do
    let id := ("id", ← x.getObjVal? "id")
    let k ← str x "kind"
    if ["union","party","voluntary"].contains k && !provided x "consent" then
      issues := issues.push (flagRow "F168" "consent" [id])
    let reverse ← opt x "refund" false
    if reverse && !(← evidence x ym) then issues := issues.push (flagRow "C040" "unlinkedRefund" [id])
    let mut values := #[]
    for (key,sign,code) in [("input",(1:Int),"C033"),("posted",-1,"C040")] do
      let direction ← opt x (key++"Sign") sign
      ensure (direction.natAbs == 1)
      let value := (← field x key : Int)*direction
      if (if reverse then -value else value) < 0 then issues := issues.push (flagRow code "sign" [id])
      values := values.push value
    let raw := values[0]!
    let actual := values[1]!
    if raw != actual && !provided x "differenceOrder" then
      issues := issues.push (flagRow "F103" "withholdingDifference" [id])
    if has x "cap" then
      let kind ← opt x "accumulator" k
      let cap ← nat x "cap"
      let (prior,limit) := balances.getD kind (↑(← nat x "used"),cap)
      ensure (cap == limit)
      let closing := if reverse then prior-actual.natAbs else prior+actual.natAbs
      if (← nat x "year") != ym/100 || closing < 0 || closing > cap then
        issues := issues.push (flagRow "C046" "annualLimit" [id,("closing",toJson closing)])
      balances := balances.insert kind (closing,cap)
    taken := taken + actual.toNat
    result := result.push (obj [id,("expected",toJson raw),("actual",toJson actual)])
  let gross ← nat j "gross"
  if taken > gross then issues := issues.push (flagRow "C037" "excess" [("amount",toJson (taken-gross))])
  return obj [("issues",toJson issues),("rows",toJson result)]

end Payroll.Domain
