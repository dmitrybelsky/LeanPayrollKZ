import LeanPayrollKZ.ControlRules
import LeanPayrollKZ.Assurance

namespace Payroll.Domain
open Lean

-- Expectations are loaded from the operator's pinned policy, never from the run.
def runReadiness (j : Json) : R Json := do
  let m := j.getObjValD "manifest"
  let ym ← scopeMonth m
  let p := j.getObjValD "policy"
  let c := j.getObjValD "controls"
  let first ← nat c "start"
  let last ← nat c "end"
  let start ← nat p "start"
  ensure (validDate start && validDate first && validDate last && first ≤ last &&
    first/100 ≥ ym && sameScope p m && sameScope c m) "controlScope"
  let mut gaps := #[]
  discard (payText p "change")
  if start > first || (← payText p "version") != (← payText c "version") then
    gaps := gaps.push "PCC01"
  if (← payText c "timeVersion") != (← payText p "timeVersion") then
    gaps := gaps.push "PCC02"
  let law := toJson (rulesFor ym true).version
  if ["law","targetLaw"].any (fun k => c.getObjValD k != law) then gaps := gaps.push "F183"
  let leave ← field c "leaveOrders" (α := List Nat)
  ensure (leave.all validDate) "orderDate"
  if leave.any (fun d => first ≤ d && d ≤ last) then gaps := gaps.push "F022"
  let required ← rows p "required"
  let runs ← rows c "executions"
  let mut ids : Std.HashSet String := {}
  let mut incomplete := required.isEmpty || required.length != runs.length
  for r in required do
    let code ← payText r "code"
    let stage ← payText r "stage"
    for k in ["owner","source"] do discard (payText r k)
    let limit ← nat r "thresholdKZT"
    let supported := (stage == "P48" && code == "KZ01" && limit == 0) ||
      (stage == "P57" && reviewCodes.contains code)
    if !supported || r.getObjValD "version" != toJson "v1" then incomplete := true
    if ratioCodes.contains code then
      if limit != 0 || !(nat r "thresholdBps").isOk then incomplete := true
    if code == "C044" && (limit != 0 || !(nat r "thresholdDays").isOk) then incomplete := true
    let digest := ((str (m.getObjValD "inputs") stage).toOption.getD "")
    let hits := runs.filter (fun x => x.getObjValD "code" == toJson code)
    if ids.contains code || !Transport.lowerHex digest || hits.length != 1 then
      incomplete := true
    ids := ids.insert code
    let x := hits.headD Json.null
    if x.getObjValD "enabled" != toJson true || x.getObjValD "status" != toJson "executed" ||
        x.getObjValD "input" != toJson digest ||
        ["version","owner","source","stage","thresholdKZT","thresholdBps","thresholdDays"].any
          (fun k => x.getObjValD k != r.getObjValD k) then
      incomplete := true
  if incomplete then gaps := gaps.push "V001"
  return obj [("ready",toJson gaps.isEmpty),("issues",toJson gaps)]

-- Only aggregate verdicts leave the gate. Rights are evaluated within this exact run.
def runRights (p m approval replay : Json) (today : Nat) : R Unit := do
  ensure (sameScope p m && (← field p "protected" (α := Bool)) &&
    ["removed","retainedByAgreement"].contains (← str p "temporaryCopies"))
  if (← str p "temporaryCopies") == "retainedByAgreement" then discard (payText p "agreement")
  if ← field replay "remote" (α := Bool) then
    ensure (!(← field p "siteOnly" (α := Bool)))
    discard (payText p "remoteAuthority")
  let day ← nat approval "signedOn"
  let departments ← field p "departments" (α := List String)
  ensure (!departments.isEmpty && departments == departments.eraseDups)
  for r in ← rows p "roster" do
    ensure (departments.contains (← payText r "department"))
  for (name, role) in [("author","payroll"),("reviewer","reviewer")] do
    let subject ← payText approval name
    let mut found := false
    for a in ← rows p "access" do
      if (← payText a "subject") != subject then continue
      let start ← nat a "start"
      let stop ← nat a "end"
      ensure (civilStamp start && civilStamp stop && start ≤ stop)
      if start > day || day > stop then continue
      let allowed ← field a "departments" (α := List String)
      ensure (!found && (← str a "role") == role && departments.all allowed.contains)
      if has a "revokedOn" then
        let revoked ← nat a "revokedOn"
        ensure (civilStamp revoked && revoked > today)
      found := true
    ensure found

private def rosterKeys (xs : List Json) : R (List (List String)) := do
  let keys ← xs.mapM fun r => ["person","contract","department"].mapM (payText r)
  let sorted := keys.mergeSort (· ≤ ·)
  ensure (!keys.isEmpty && sorted.eraseDups == sorted)
  return sorted

def coverageMatches (p sources : Json) : R Unit := do
  let expected ← rosterKeys (← rows p "roster")
  for k in ["P47","P48"] do
    let data := ((sources.getObjValD k).getObjValD "request").getObjValD "data"
    ensure ((← rosterKeys (← rows (data.getObjValD "control") "roster")) == expected)
  let time := ((sources.getObjValD "P51").getObjValD "request").getObjValD "data"
  ensure ((← payText time "version") == (← payText p "timeVersion"))

end Payroll.Domain
