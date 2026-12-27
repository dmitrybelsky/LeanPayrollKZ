import LeanPayrollKZ.RuleInput
import LeanPayrollKZ.Extensions
namespace Payroll.Domain
open Lean

-- Domestic windows end in the selected year. Treaty windows have different endpoints.
def presenceDays (j : Json) : R Json := do
  let year ← nat j "year"
  let cutoff ← nat j "cutoff"
  ensure (validDate cutoff && supportedYear year) "invalidPresenceDate"
  let first := year*10000+101
  let last := min cutoff (year*10000+1231)
  ensure (first ≤ last) "futureCorrection"
  let mut spans := []
  let mut ends := [first]
  let mut prior := 0
  for (lo,hi) in ← field j "stays" (α := List (Nat × Nat)) do
    ensure (evidenceDate lo && evidenceDate hi && lo ≥ 20220101 && hi ≤ cutoff) "invalidPresenceDate"
    ensure (lo ≤ hi && prior < lo) "invalidPresence"
    prior := hi
    spans := (serialDay lo, serialDay hi + 1)::spans
    if hi ≥ first then ends := min hi last :: ends
  let mut best := 0
  for stop in ends do
    let prev := if stop%10000 == 229 then stop-10001 else stop-10000
    best := max best (present spans (serialDay prev + 1) (serialDay stop + 1))
  return toJson best

private def removeField (x : Json) (k : String) : R Json := do
  return obj ((← x.getObj?).fold (fun acc name value => if name == k then acc else (name,value)::acc) [])

private def statusOf (m : Json) : Json :=
  let b := m.getObjValD "crossBorder"
  if has b "tax" then b.getObjValD "tax" else toJson "resident"

def reclassify (j : Json) : R Json := do
  let event ← j.getObjVal? "event"
  let date ← nat event "date"
  let c ← event.getObjVal? "residence"
  let first ← nat c "fromMonth"
  let last ← nat c "throughMonth"
  ensure (first/100 == last/100 && first ≤ last && last ≤ date/100 &&
    validDate (first*100+1) && validDate (last*100+1)) "invalidResidencePeriod"
  let border ← c.getObjVal? "crossBorder"
  let prev ← str c "previous"
  ensure (border.getObj?.isOk && ["resident","nonresident"].contains prev) "invalidResidenceCorrection"
  if has border "treaty" then
    ensure (first == last && (← nat (border.getObjValD "treaty") "received") ≤ date) "futureTreatyEvidence"
  let mut result := #[]
  let mut prior := none
  let mut touched := []
  for m in ← rows j "months" do
    let ym ← nat m "month"
    let active := first ≤ ym && ym ≤ last
    let mut current := m
    if active then
      ensure (!touched.contains ym) "missingResidenceMonth"
      touched := ym::touched
      ensure (statusOf m == toJson prev && ["company","contract"].contains (← str m "regime")) "staleResidence"
      current := m.setObjVal! "crossBorder" border
      if border.getObjValD "tax" == toJson "resident" && has m "services" then
        current := current.setObjVal! "services" (← removeField (m.getObjValD "services") "treaty")
    if let some (month,before) := prior then
      if active || month == last then
        if before != statusOf current && (ym%100 != 1 || has current "residenceChange") then
          current := current.setObjVal! "residenceChange" (obj [("previous",before),
            ("effective",toJson (ym*100+1)),("confirmedOn",toJson date),("document",event.getObjValD "id")])
        else current ← removeField current "residenceChange"
    prior := some (ym,statusOf current)
    result := result.push current
  ensure (touched.length == last-first+1) "missingResidenceMonth"
  return toJson result

def annexCode (j : Json) : R Json := do
  let status ← j.getObjVal? "status"
  let foreign ← if (← nat j "year") < 2026 then pure ((← str status "citizenship") != "KZ")
    else pure ((← str status "tax") == "nonresident")
  return toJson (if foreign then "200.02" else "200.05")

def affectedForms (j : Json) : R Json := do
  let final ← j.getObjVal? "final"
  let cutoff ← nat j "cutoff"
  let events ← rows j "events"
  let mut out := []
  for v in ← rows j "versions" do
    for c in ← opt v "routes" ([] : List Json) do
      let p ← str c "period"
      let year := p.take 4
      let some y := year.toNat? | throw "invalidPeriod"
      let a ← str c "before"
      let b ← str c "after"
      if (a == "200.05" || b == "200.05") && y ≥ 2025 && (has final year || cutoff ≥ y*10000+1231) then
        out := (← opt final year (year++"-Q4"))::out
      if a == b then continue
      for e in events do
        if e.getObjValD "person" == v.getObjValD "person" && e.getObjValD "period" == toJson p &&
           ["payment","return"].contains (← str e "kind") then
          let d ← nat e "date"
          out := (toString (d/10000) ++ "-Q" ++ toString ((d/100%100-1)/3+1)) :: out
  return toJson out.eraseDups

end Payroll.Domain
