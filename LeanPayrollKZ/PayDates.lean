import LeanPayrollKZ.RuleInput
import LeanPayrollKZ.Funds

namespace Payroll.Domain
open Lean

-- Article 113. Wage dates move back, the final settlement counts forward.
def payDeadline (j : Json) : R Json := do
  let ym ← nat j "month"
  let week ← opt j "week" 5
  ensure (validDate (ym*100+1) && validSchedule week 40)
  let working := fun d => dayNorm d week 40 > 0
  if has j "exit" then
    let d ← nat j "exit"
    ensure (validDate d && d/100 == ym)
    let some last := (allDates.filter fun x => x > d && working x)[2]? | throw "calendarRequired"
    return toJson last
  let dom ← nat j "day"
  ensure (dom ≥ 1 && dom ≤ 10) "contractDay"
  let d := anniversary (ym*100+dom) 1
  ensure (validDate d) "calendarRequired"
  let some due := allDates.reverse.find? (fun x => x ≤ d && working x) | throw "calendarRequired"
  return toJson due


-- Each settled tranche uses one rate for its entire delay, unlike fund arrears.
def wageDelay (j : Json) : R Json := do
  let due ← nat j "due"
  let d ← nat j "date"
  let n ← nat j "amount"
  ensure (validDate due && validDate d && n > 0)
  let days := ordinal d - ordinal due
  let mut out := obj [("days",toJson days),("amount",toJson n),("date",toJson d)]
  let mut bp := ((bankRates.reverse.find? fun x => x.1 ≤ d).map Prod.snd).getD 0
  if d > 20261228 then
    if days == 0 then return out.setObjVal! "fee" (toJson 0)
    if !has j "rateBP" || (← opt j "basis" "").trim.isEmpty then
      return out.setObjVal! "review" (toJson "rateRequired")
    bp ← nat j "rateBP"
    ensure (bp > 0 && bp ≤ 10000)
    out := out.setObjVal! "basis" (j.getObjValD "basis")
  out := out.setObjVal! "rateBP" (toJson bp)
  if days == 0 then return out.setObjVal! "fee" (toJson 0)
  let policy ← opt j "policy" ""
  if !["365","actual"].contains policy then return out.setObjVal! "review" (toJson "dayBasisRequired")
  let leap := if policy == "actual" then
    min (ordinal d) (ordinal 20241231) - max (ordinal due) (ordinal 20231231) else 0
  let weighted := (days-leap)*366 + leap*365
  let fee := roundRatio (n*bp*5*weighted) (4*10000*365*366)
  return (out.setObjVal! "fee" (toJson fee)).setObjVal! "policy" (toJson policy)

end Payroll.Domain
