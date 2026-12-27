import LeanPayrollKZ.RuleInput
import LeanPayrollKZ.TimecardRules
namespace Payroll.Domain
open Lean

private def checkAbsence (j clock : Json) : R (Array Json) := do
  let mut issues := #[]
  if !has j "paidAbsences" then return issues
  let orders : List (String × String) ← field j "orders"
  let coverage : List (Nat × Nat) ← field clock "coverage"
  ensure (orders.length == coverage.length)
  let mut checked := []
  for paid in ← rows j "paidAbsences" do
    let ref := (← str paid "order",← str paid "kind")
    let order := ("order",toJson ref.1)
    if !orders.contains ref || checked.contains ref then
      issues := issues.push (flagRow "C029" "paymentSource" [order])
      continue
    checked := ref::checked
    let unit ← str paid "unit"
    if !["hours","minutes","days"].contains unit ||
        (unit != (← opt paid "sourceUnit" unit) && !provided paid "conversion") then
      issues := issues.push (flagRow "V055" "unitMismatch" [order])
      continue
    let (days,minutes) := coverage[orders.idxOf ref]!
    let key := if unit == "days" then "days" else "minutes"
    let expected := if unit == "days" then days else minutes
    let amount := (← nat paid "value") * (if unit == "hours" then 60 else 1)
    if amount != expected then
      issues := issues.push (flagRow "V033" "paidAbsence" [order,(key,toJson ((amount:Int)-expected))])
  for ref in orders do
    if !checked.contains ref && ["annual","sick","additional"].contains ref.2 then
      issues := issues.push (flagRow "C029" "missingPayment" [("order",toJson ref.1)])
  return issues

def timeTotals (j : Json) : R Json := do
  let clock ← j.getObjVal? "clock"
  let planned : Bool ← field j "planned"
  let lines ← rows j "lines"
  let mut issues ← checkAbsence j clock
  let norm ← nat clock "norm"
  let declared ← opt j "expectedMinutes" norm
  let expected := if planned then norm else declared
  if norm != declared && planned then
    issues := issues.push (flagRow "C015" "normMismatch" [("minutes",toJson ((declared:Int)-norm))])
  if lines.isEmpty && expected > 0 && provided j "actual" then
    issues := issues.push (flagRow "C015" "noHours" [("minutes",toJson expected)])
  let limits ← workLimits (obj [("norms",clock.getObjValD "norms"),("lines",toJson lines),
    ("expected",toJson expected),("planned",toJson planned),("limits",← opt j "limits" (obj []))])
  for (d,diff) in ← field limits "days" (α := List (Nat × Nat)) do
    issues := issues.push (flagRow "F161" "dayLimit" [("date",toJson d),("minutes",toJson diff)])
  if !provided j "period" && (← nat limits "month") > 0 then
    issues := issues.push (flagRow "F161" "monthLimit" [("minutes",limits.getObjValD "month")])
  let mut result := [("norm",toJson expected),("shortfall",limits.getObjValD "shortfall"),("issues",toJson issues)]
  for k in ["minutes","night","base","special"] do
    result := (k,toJson (← sumColumn lines k))::result
  return obj result

private def monthRow (j : Json) (ym : Nat) : R Json := do
  for m in ← rows j "months" do
    if (← nat m "month") == ym then return m
  throw "missingMonth"

def periodCheck (j : Json) : R Json := do
  let result ← j.getObjVal? "result"
  let p ← j.getObjVal? "period"
  let ym ← nat j "month"
  let lines ← rows j "lines"
  let month ← monthRow result ym
  let terms ← monthRow p ym
  ensure ((← field month "actual" : Int) == (← sumColumn lines "minutes"))
  let mut issues := #[]
  if (← field month "special" : Int) != (← sumColumn lines "special") ||
    (← field month "night" : Int) != (← sumColumn lines "night") ||
    j.getObjValD "schedule" != p.getObjValD "schedule" then
    issues := issues.push (flagRow "F087" "differentSchedule")
  let ref := (← field (month.getObjValD "slip") "gross" : Int) -
    (← field month "overtimePremium" : Int) - (← field terms "adjustment" : Int)
  let priced := (← sumColumn lines "base") + (← sumColumn lines "premium")
  if ref != priced then issues := issues.push (flagRow "V052" "periodTariff"
    [("expected",toJson ref),("amount",toJson (priced-ref))])
  for w in ← rows result "warnings" do
    issues := issues.push (flagRow "F087" "periodReview" [("reason",w)])
  let windows ← opt result "windows" ([] : List Json)
  let mut closing := 0
  for w in windows do
    if (← nat w "through")/100 == ym && provided w "overtime" then closing := closing + (← nat w "overtime")
  if windows.isEmpty && (← nat p "last")/100 == ym && provided result "overtime" then
    closing ← nat result "overtime"
  let limit ← opt (j.getObjValD "limits") "month" closing
  if closing > limit then issues := issues.push (flagRow "F161" "monthLimit" [("minutes",toJson (closing-limit))])
  return toJson issues

def averagePool (j : Json) : R Json := do
  let mut amount : Int := 0
  let mut minutes := 0
  for line in ← j.getArr? do
    amount := amount+(← field line "amount" : Int)
    minutes := minutes+(← nat line "minutes")
  let hourly := if minutes == 0 then Json.null else toJson (roundSigned (amount*60) minutes)
  return obj [("amount",toJson amount),("minutes",toJson minutes),("hourly",hourly)]

end Payroll.Domain
