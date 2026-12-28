import LeanPayrollKZ.Cutover
import LeanPayrollKZ.SnapshotInventory
import LeanPayrollKZ.ControlRules

namespace Payroll.Domain
open Lean

private def byId (items : List Json) : R (Std.TreeMap String Json) := do
  let mut m := ({} : Std.TreeMap String Json)
  for r in items do
    let id ← payText r "id"
    ensure (!m.contains id) "duplicateCheck"
    m := m.insert id r
  return m

private def reconcileNet (money : Json) : R Unit := do
  let gross : Int ← field money "gross"
  let net : Int ← field money "net"
  let withheld ← nat money "withheld"
  let advance ← nat money "advance"
  ensure (net == gross - withheld - advance)
  if net == 0 then
    let reason := if gross == 0 then "noAccrual" else if advance == 0 then "withholding"
      else if withheld == 0 then "advance" else "combined"
    ensure ((← payText money "reason") == reason)

-- One plan line per change. The month sequence is derived, never supplied
-- as a second list of "expected" months by the executor.
private def reconcileChange (x f : Json) : R Unit := do
  let first ← nat (x.getObjValD "entry") "first"
  let ym := (← nat x "date") / 100
  ensure (first ≥ 202201 && first ≤ ym && evidenceDate (first*100+1))
  let count := (ym/100-first/100)*12+ym%100-first%100+1
  let effects ← rows f "effects"
  let results ← byId (← rows (x.getObjValD "entry") "results")
  ensure (effects.length == count && results.size == count)
  let mut total : Int := 0
  for e in effects, i in [:count] do
    ensure ((← nat e "month") == anniversary (first*100+1) i / 100 &&
      e.getObjValD "change" == x.getObjValD "line" &&
      e.getObjValD "document" == x.getObjValD "document")
    let some r := results[← payText e "result"]? | throw "missingEffect"
    ensure (assignmentKeys.all (fun k => x.getObjValD k == r.getObjValD k &&
        (!has e k || e.getObjValD k == r.getObjValD k)) &&
      ["month","change","document","before","after","expectedDelta","reason"].all
        (fun k => r.getObjValD k == e.getObjValD k))
    let delta := (← field e "after" : Int) - (← field e "before" : Int)
    ensure (delta == (← field e "expectedDelta" : Int))
    if delta == 0 then discard (payText e "reason")
    total := total + delta
  ensure (total == (← field f "delta" : Int))

private def evaluateCheck (x : Json) (close today : Nat) : R Json := do
  let code ← payText x "rule"
  let f := x.getObjValD "fact"
  let money := f.getObjValD "money"
  let issue := fun kind => obj [("rule",toJson code),("kind",toJson (kind : String))]
  match code with
  | "C010" => return if ← field f "blocked" (α := Bool) then issue "blocked" else Json.null
  | "C028" =>
    discard money.getObj?
    if !has money "net" then return issue "noNet"
    return if (reconcileNet money).isOk then Json.null else issue "unexplainedNet"
  | "C031" => return if (← field money "gross" (α := Int)) < 0 then issue "negativeGross" else Json.null
  | "C045" =>
    let messages ← field f "messages" (α := List String)
    ensure (messages.all fun m => !m.trim.isEmpty) "emptyMessage"
    return if messages.isEmpty then Json.null else
      (issue "payrollMessage").setObjVal! "messages" (toJson messages.eraseDups)
  | "C047" | "V015" =>
    let state ← payText f "state"
    ensure (["calculated","done","rejected","failed","pending","retry","notStarted","blocked","deferred"].contains state)
    return if ["calculated","done"].contains state then Json.null else issue state
  | "V007" =>
    if !(← field f "deferred") then return Json.null
    let due ← nat f "due"
    ensure (civilStamp due)
    discard (payText f "reason")
    return (issue "deferredChange").setObjVal! "overdue" (toJson (decide (today > due)))
  | "V009" =>
    return if (reconcileChange x f).isOk then Json.null else issue "lostChange"
  | "ZU24" =>
    if !(← field f "recalculate") then return Json.null
    let since ← nat f "fromMonth"
    discard (payText f "reason")
    ensure (evidenceDate (since * 100 + 1) && since < (← nat x "date") / 100)
    return issue "recalculationRequired"
  | _ => pure ()
  if code == "V032" then
    let position ← payText (x.getObjValD "entry") "position"
    let eligible ← field x "eligible" (α := List String)
    if !eligible.contains position then return issue "ineligiblePosition"
  let limit ← nat x "threshold"
  let cfg := obj [("limits",obj [(code,toJson limit)]),("months",toJson (← opt x "months" 3))]
  let query := x.setObjVal! "config" cfg |>.setObjVal! "required" (toJson [code])
  let mut query := query
  if code == "C044" then
    let retro ← nat x "retroFrom"
    ensure (validDate retro && retro ≤ close) "retroDate"
    query := query.setObjVal! "closeDay" (toJson (ordinal close))
      |>.setObjVal! "retroDay" (toJson (ordinal retro))
  let results ← fromJson? (α := List Json) (← thresholds query)
  let finding := results.headD Json.null
  ensure (finding.getObjValD "rule" != toJson "V014" &&
    finding.getObjValD "kind" != toJson "missingMetric") "incompleteRule"
  return finding

-- Decisions are attestations in the operator's independent register. Their
-- payload includes the exact rule, input facts, dated assignment and finding.
private def authorizedDecision (plan d signal : Json) (today : Nat) : R Unit := do
  let author ← payText d "author"
  let day ← nat d "date"
  let expiry ← nat d "until"
  discard (payText d "reason")
  let approvals := (← rows plan "approvals").filter (fun r => r.getObjValD "id" == d.getObjValD "id")
  ensure (d.getObjValD "signal" == signal && author != (← payText signal "owner") &&
    civilStamp day && civilStamp expiry && (← nat signal "date") ≤ day &&
    day ≤ today && today ≤ expiry && approvals == [d])
  let mut found := false
  for a in ← rows plan "access" do
    if a.getObjValD "subject" != toJson author ||
      a.getObjValD "group" != signal.getObjValD "group" ||
      a.getObjValD "department" != signal.getObjValD "department" then continue
    let first ← nat a "start"
    let last ← nat a "end"
    ensure (civilStamp first && civilStamp last && first ≤ last)
    if first > day || last < day then continue
    ensure (!found && (← payText a "role") == "controller")
    if has a "revokedOn" then
      let revoked ← nat a "revokedOn"
      ensure (civilStamp revoked && revoked > today)
    found := true
  ensure found

-- Dates alone only establish chronology across distinct days.
def beforeExecution (decision receipt : Json) : R Unit := do
  let signed ← nat decision "date"
  let executed ← nat receipt "date"
  ensure (civilStamp signed && civilStamp executed && signed ≤ executed) "lateDecision"
  if signed == executed then
    let a ← nat decision "minute"
    let b ← nat receipt "minute"
    ensure (a < b && b < 1440) "lateDecision"

def decisionTiming (data execution : Json) : R Unit := do
  for d in ← rows data "decisions" do
    let signal ← d.getObjVal? "signal"
    if (← payText signal "priority") != "P1" then continue
    let key ← ["person","contract"].mapM (payText signal)
    for receipt in ← rows execution "receipts" do
      if (← str receipt "kind") == "return" then continue
      for part in ← rows receipt "allocations" do
        if (← ["person","contract"].mapM (payText part)) == key then
          beforeExecution d receipt

def controlReview (j : Json) : R Json := do
  let plan := j.getObjValD "plan"
  let ym ← scopeMonth plan
  let today ← nat j "asOf"
  ensure (civilStamp today && today/100 ≥ ym && sameScope plan j) "reviewScope"
  let checks ← byId (← rows plan "checks")
  let groups ← byId (← rows plan "groups")
  ensure (!checks.isEmpty) "emptyPlan"
  let runs ← rows j "runs"
  let mut runIndex : Std.HashMap String (List Json) := {}
  for run in runs do
    let id ← payText run "id"
    runIndex := runIndex.insert id (run :: runIndex.getD id [])
  let mut signals := #[]
  let mut faults := #[]
  if has j "execution" && !(decisionTiming j (j.getObjValD "execution")).isOk then
    faults := faults.push "PCC07"
  let mut results := #[]
  if runs.length != checks.size then faults := faults.push "runCount"
  let mut identity : Std.HashSet (List String) := {}
  for (id,x) in checks do
    let key ← (assignmentKeys ++ ["group","rule","line","document"]).mapM (payText x)
    ensure (!identity.contains key) "duplicateCheckLine"
    identity := identity.insert key
    for k in ["organization","month","snapshot","release","revision"] do
      ensure (!has x k || x.getObjValD k == plan.getObjValD k) "checkScope"
    discard (payText x "owner")
    ensure (reviewCodes.contains (← payText x "rule") && (← payText x "version") == "v1") "unknownRule"
    let some g := groups[← payText x "group"]? | throw "missingGroup"
    let date ← nat x "date"
    let first ← nat x "start"
    let last ← nat x "end"
    let close ← nat g "close"
    ensure (validDate date && date ≤ today && date/100 == ym && validDate first && validDate last &&
      first ≤ date && date ≤ last && civilStamp close && close/100 ≥ ym && (← nat x "lead") ≤ ordinal close &&
      ["P0","P1","P2","P3"].contains (← payText x "priority")) "ruleScope"
    let finding ← evaluateCheck x close today
    let outcome := if finding == Json.null then "clear" else "signal"
    let hits := runIndex.getD id []
    let run := hits.headD Json.null
    if ["owner","version"].any (fun k => run.getObjValD k != x.getObjValD k) ||
        hits.length != 1 || run.getObjValD "status" != toJson "executed" ||
        run.getObjValD "revision" != plan.getObjValD "revision" ||
        run.getObjValD "result" != toJson outcome then
      faults := faults.push id
    results := results.push (obj [("id",toJson id),("status",run.getObjValD "status"),
      ("result",toJson outcome)])
    if finding != Json.null then
      let scope := obj (["organization","month","snapshot","release","revision"].map
        fun k => (k,plan.getObjValD k))
      signals := signals.push ((x.mergeObj scope).setObjVal! "finding" finding |>.setObjVal! "close" (toJson close))
  let actions ← byId (← rows j "decisions")
  let current ← byId signals.toList
  let previous ← byId (← rows plan "previous")
  let mut resolved := #[]
  for (id,old) in previous do
    let some x := checks[id]? | throw "lostCheck"
    ensure (["organization","month"].all (fun k => plan.getObjValD k == old.getObjValD k) &&
      (← nat old "revision") ≤ (← nat plan "revision") &&
      (assignmentKeys ++ ["rule","line","group"]).all (fun k => x.getObjValD k == old.getObjValD k) &&
      old.getObjValD "finding" != Json.null) "recheckScope"
    if current.contains id then continue
    let d := actions.getD id Json.null
    let changed := ["version","threshold","months","start","end"].any
      (fun k => x.getObjValD k != old.getObjValD k)
    let kind := if changed then "changedPolicy" else "corrected"
    if d.getObjValD "action" == toJson kind && d.getObjValD "recheck" == x &&
        (authorizedDecision plan d old today).isOk && ((nat d "date").toOption.getD 0) ≥ (← nat x "date") &&
        !faults.contains id then
      resolved := resolved.push (obj [("id",toJson id),("action",toJson kind)])
    else faults := faults.push id
  let mut waived := #[]
  for (id,d) in actions do
    let some signal := current[id]? | do
      ensure (previous.contains id) "orphanDecision"
      continue
    if !faults.contains id && !["C028","V009"].contains (← payText signal "rule") &&
        (authorizedDecision plan d signal today).isOk && (← payText d "action") == "waive" &&
        signal.getObjValD "priority" != toJson "P0" then
      waived := waived.push (signal.mergeObj (obj [("author",d.getObjValD "author"),
        ("reason",d.getObjValD "reason"),("action",toJson "waive"),("until",d.getObjValD "until")]))
    else faults := faults.push id
  let report ← signalReview (obj [("groups",plan.getObjValD "groups"),("asOf",toJson today),
    ("signals",toJson signals),("decisions",toJson waived)])
  let missingProof := signals.filter (fun s =>
    ["C028","V009"].contains ((str s "rule").toOption.getD ""))
  let matched := faults.isEmpty && missingProof.isEmpty && report.getObjValD "matched" == toJson true
  let quality := if has j "qualityCases" then
      ((anomalyPilot (obj [("month",toJson ym),("cases",j.getObjValD "qualityCases")])).toOption.getD Json.null).getObjValD "population"
    else Json.null
  return report.mergeObj (obj [("matched",toJson matched),("failedRuns",toJson faults),
    ("missingProof",toJson (missingProof.map (·.getObjValD "id"))),
    ("quality",quality),("automaticDecision",toJson false),
    ("signals",toJson signals),("resolved",toJson resolved),("results",toJson results)])

end Payroll.Domain
