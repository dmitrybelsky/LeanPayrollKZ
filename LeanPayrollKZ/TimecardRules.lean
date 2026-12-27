import LeanPayrollKZ.RuleInput
import LeanPayrollKZ.Cashflow
import LeanPayrollKZ.Pricing
import LeanPayrollKZ.ScheduleRules
namespace Payroll.Domain
open Lean

def flagRow (rule code : String) (extra : List (String × Json) := []) :=
  obj ([("rule",toJson rule),("code",toJson code)] ++ extra)

def paymentControls (j : Json) : R Json := do
  let mut issues := #[]
  let a := j.getObjValD "advance"
  let lines ← rows j "lines"
  if has a "fixed" then
    ensure (!has a "minutes")
    let fixed ← nat a "fixed"
    let posted ← opt a "posted" fixed
    if fixed != posted then
      issues := issues.push (flagRow "V043" "fixedAdvance" [("amount",toJson ((posted:Int)-fixed))])
  else if provided j "advance" then
    let delta := ((← nat a "minutes"):Int) - (← sumColumn lines "minutes") + (← opt a "correction" (0:Int))
    if delta != 0 then
      let amount := roundSigned (delta*(← nat a "hour")) 60
      issues := issues.push (flagRow "V043" "hourlyAdvance" [("minutes",toJson delta),("amount",toJson amount)])
  if !has j "paid" then return toJson issues
  let mut covered := []
  for paid in ← rows j "paid" do
    let k ← str paid "kind"
    let sid ← str paid "shift"
    let amount ← nat paid "amount"
    let matched := lines.filter fun x => x.getObjValD "shift" == toJson sid &&
      (!has paid "date" || x.getObjValD "date" == paid.getObjValD "date")
    let shift := ("shift",toJson sid)
    if matched.isEmpty then
      if k == "bonus" && provided paid "priorMonth" && provided paid "document" then continue
      issues := issues.push (flagRow "V046" "unknownShift" [shift])
      continue
    let mut keys := []
    for line in matched do
      let d ← nat line "date"
      keys := (sid,d,k)::keys
      if k != "base" && has j "codes" then
        let mut active := false
        for c in ← rows j "codes" do
          if (← str c "kind") == k && (← Staff.dateField c "from") ≤ d && d ≤ (← Staff.dateField c "to") then
            active := true
            break
        if !active then
          let duration ← nat line (if k == "night" then "night" else "minutes")
          issues := issues.push (flagRow "V005" "inactiveCode" [("kind",toJson k),("date",toJson d),
            ("minutes",toJson duration)])
    if keys.any covered.contains then
      issues := issues.push (flagRow "V050" "duplicatePayment" [shift,("amount",toJson amount)])
      continue
    covered := keys ++ covered
    if k == "base" then
      let expected ← sumColumn matched "base"
      if amount == 0 && expected > 0 then issues := issues.push (flagRow "C038" "zeroPayment" [shift])
      if (amount:Int) != expected then
        let rule := if matched.any (provided · "monthly") then "V051" else "V052"
        issues := issues.push (flagRow rule "tariff" [shift,("amount",toJson ((amount:Int)-expected)),
          ("expected",toJson expected)])
  for line in lines do
    let sid ← str line "shift"
    let d ← nat line "date"
    if !covered.contains (sid,d,"base") then
      issues := issues.push (flagRow "C038" "missingPay" [("shift",toJson sid),
        ("date",toJson d),("minutes",line.getObjValD "minutes")])
  return toJson issues

def priceLines (j : Json) : R Json := do
  let rates ← rows j "rates"
  let actual ← j.getObjVal? "actual"
  let first ← nat j "first"
  let last ← nat j "last"
  let mut issues := #[]
  let mut recalc := []
  let mut priced := #[]
  let mut inputs := []
  for part in ← rows j "lines" do
    let sid ← str part "shift"
    let item ← actual.getObjVal? sid
    let d ← nat part "date"
    let m ← nat part "minutes"
    let details := [("date",toJson d),("minutes",toJson m)]
    if d < first || d > last then
      issues := issues.push (flagRow "V006" "outsideContract" details)
      continue
    if (← Staff.optDate item "received" d) > last then recalc := sid::recalc
    if has j "terms" then
      let active ← (← rows j "terms").filterM fun t => do
        let l ← Staff.dateField t "from"
        let r ← Staff.dateField t "to"
        return l ≤ d && d ≤ r
      let [term] := active | do
        issues := issues.push (flagRow "V046" "termsGap" details)
        continue
      let codes : List String ← field term "codes"
      if !codes.contains (← opt item "codePay" "base") then
        issues := issues.push (flagRow "V005" "payCode" details)
    let mut selected := Json.null
    let mut previous := 0
    for r in rates do
      let start ← Staff.dateField r "from"
      ensure (start > previous)
      previous := start
      if start ≤ d then selected := r
    if selected == Json.null || (← Staff.optDate selected "to" 20271231) < d then
      issues := issues.push (flagRow "V052" "missingRate" details)
      continue
    let dayConfig := (j.getObjValD "calendar").setObjVal! "date" (toJson d)
    let special := if (← dayType dayConfig) == toJson true then m else 0
    let line := part.mergeObj (obj [("special",toJson special),("monthly",toJson (has selected "monthly")),
      ("order",selected.getObjValD "order")])
    let input := line.mergeObj (obj [("rate",selected),("item",item)])
    inputs := (d,sid,priced.size,input)::inputs
    priced := priced.push line
  let ordered := inputs.mergeSort fun a b => a.1 < b.1 || (a.1 == b.1 && a.2.1 ≤ b.2.1)
  let values ← price (toJson (ordered.map fun x => x.2.2.2))
  for (d,_,i,_) in ordered, v in ← values.getArr? do
    if provided v "review" then issues := issues.push (flagRow "F094" "premiumRate" [("date",toJson d)])
    priced := priced.set! i (priced[i]!.mergeObj (obj [("premium",v.getObjValD "premium"),("base",v.getObjValD "base")]))
  return obj [("lines",toJson priced),("issues",toJson issues),("recalc",toJson recalc.eraseDups)]



def clockMarks (j : Json) : R Json := do
  let tickets ← j.getObjVal? "tickets"
  let plan ← j.getObjVal? "plan"
  let person ← str j "person"
  let mut used := []
  let mut issues := #[]
  let mut actual := #[]
  let mut notices := #[]
  for m in ← rows j "marks" do
    let sid ← str m "id"
    let qr ← str m "qr"
    let ticket := tickets.getObjValD qr
    let d ← nat m "date"
    let start ← nat m "start"
    let shift := [("shift",toJson sid)]
    if ticket == Json.null || used.contains qr || (← str m "profile") != person ||
        ticket.getObjValD "person" != toJson person || ticket.getObjValD "date" != toJson d then
      issues := issues.push (flagRow "F089" "qrRejected" shift)
      continue
    if start < (← nat ticket "start") || start ≥ (← nat ticket "end") then
      issues := issues.push (flagRow "F089" "qrRejected" shift)
      continue
    used := qr::used
    let v := plan.getObjValD sid
    if v.getObjValD "date" != toJson d || !["mobile","browser"].contains (← opt m "channel" "") ||
        (← nat m "distance") > (← nat j "radius") then
      issues := issues.push (flagRow "F158" "locationOrPlan" shift)
      continue
    if !has m "end" then
      notices := notices.push (obj (shift ++ [("proposedEnd",v.getObjValD "end"),("order",m.getObjValD "closeOrder")]))
      if !provided m "closeOrder" then
        issues := issues.push (flagRow "F158" "missingCheckout" shift)
        continue
    let stop ← opt m "end" (← nat v "end")
    if ((← nat v "start") != start || (← nat v "end") != stop) && !provided m "deviationOrder" then
      issues := issues.push (flagRow "F158" "markDeviation" shift)
    actual := actual.push ((v.setObjVal! "start" (toJson start)).setObjVal! "end" (toJson stop))
  return obj [("issues",toJson issues),("notices",toJson notices),("actual",toJson actual)]

end Payroll.Domain
