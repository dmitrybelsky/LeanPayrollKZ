import LeanPayrollKZ.TimeTotals
import LeanPayrollKZ.Extensions
import LeanPayrollKZ.Execution

namespace Payroll.Domain
open Lean

def contractDecision (j : Json) : R Json := do
  let ym ← nat j "month"
  let service : Services ← field j "service"
  ensure (validDate (ym*100+1) && service.independent && service.facts?.isSome) "contractFactsRequired"
  match qualify ym service with
  | .ok _ => return obj [("regime",toJson "contract"), ("gross",toJson service.fee),
    ("contractFacts",toJson service.facts?)]
  | .error code => return obj [("error",toJson code)]


def agentBases (j : Json) : R Json := do
  let agents ← j.getObjVal? "agents"
  let names : List String ← field j "order"
  ensure (names.length == (← agents.getObj?).size && names.length ≥ 2) "certificateScope"
  let excluded := ["otherHealthBase","healthCertificate","crossBorder","services","segments",
    "expenses","earnings","targetNet","familyClaim","personal","medical","mortgage","preliminary",
    "family","voluntary","dependants","source"]
  let mut prior := 0
  let mut claimed := false
  let mut bases := obj []
  for name in names do
    ensure (has agents name && !has bases name) "certificateScope"
    let m := agents.getObjValD name
    if (← field m "basic" : Bool) then
      ensure (!claimed) "duplicateBasic"
      claimed := true
    ensure ((← str m "regime") == "company" && (← str m "status") == "ordinary" &&
      !excluded.any (has m)) "agentProfileReview"
    bases := bases.setObjVal! name (toJson prior)
    let amounts ← if has m "gross" then pure [m] else rows m "contracts"
    for part in amounts do prior := prior + (← nat part "gross")
  return bases


def payBases (j : Json) : R Json := do
  let mut totals := obj []
  let mut byKey : Std.HashMap (String × String) Json := {}
  let mut sources := #[]
  let mut issues := #[]
  let mut pooled := #[]
  for r in ← rows j "rows" do
    let name ← payText r "person"
    let c ← payText r "contract"
    ensure (!byKey.contains (name,c)) "duplicateContract"
    let mut t := if has totals name then totals.getObjValD name else obj []
    for k in ["gross","minutes","norm"] do
      t := t.setObjVal! k (toJson ((← opt t k (0:Int)) + (← field r k : Int)))
    totals := totals.setObjVal! name t
    let mut base := obj [("amount",r.getObjValD "averageBase"),("minutes",r.getObjValD "minutes")]
    let mut order := Json.null
    if has r "manualAverage" then
      let manual := r.getObjValD "manualAverage"
      if (← opt manual "order" "") == "" then
        issues := issues.push (flagRow "F100" "manualBasis" [("person",toJson name),("contract",toJson c)])
      else
        ensure ((← nat manual "minutes") > 0) "invalidPersonnel"
        base := obj [("amount",toJson (← nat manual "amount")),("minutes",manual.getObjValD "minutes")]
        order := manual.getObjValD "order"
    byKey := byKey.insert (name,c) base
    let row := obj [("person",toJson name),("contract",toJson c),("manualOrder",order)]
    sources := sources.push (row.mergeObj (← averagePool (toJson [base])))
  for group in ← rows j "pools" do
    let name ← payText group "person"
    let cs : List String ← field group "contracts"
    ensure (cs.length > 1 && cs.eraseDups.length == cs.length) "invalidPersonnel"
    let parts := cs.filterMap fun c => byKey[(name,c)]?
    if (← opt group "basis" "") == "" || (← opt group "mode" "") != "parallel" ||
        parts.length != cs.length then
      issues := issues.push (flagRow "F101" "poolReview" [("person",toJson name)])
    else
      let info := obj [("id",group.getObjValD "id"),("basis",group.getObjValD "basis")]
      pooled := pooled.push (info.mergeObj (← averagePool (toJson parts)))
  return obj [("totals",totals),("averageSources",toJson sources),("pooled",toJson pooled),
    ("issues",toJson issues)]

end Payroll.Domain
