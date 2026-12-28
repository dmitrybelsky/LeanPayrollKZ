import LeanPayrollKZ.RunControls
import LeanPayrollKZ.Institution

namespace Payroll.Domain
open Lean

private def ledgerShape (ym : Nat) (r : Json) : R Unit := do
  ensure (has r "period") "missingResult"
  ensure (r.getObjValD "period" == toJson (periodLabel ym)) "periodMismatch"
  let .ok n := nat r "rows" | throw "invalidRows"
  ensure (n > 0) "emptyCalculation"
  ensure (r.getObjValD "version" == toJson (rulesFor ym true).version) "editionMismatch"

private def acceptedReport (stage : String) (m r : Json) : R Bool := do
  if stage == "P49" then
    let ym ← nat m "month"
    let q := toString (ym / 100) ++ "-Q" ++ toString ((ym % 100 - 1) / 3 + 1)
    let receipt := r.getObjValD "receipt"
    let scope := r.getObjValD "scope"
    return (← opt r "quarter" "") == q &&
      ["organization","snapshot","release"].all (fun k => scope.getObjValD k == m.getObjValD k) &&
      receipt.getObjValD "revision" == m.getObjValD "revision" &&
      ["linked","accepted","authenticated","trusted"].all (fun k => receipt.getObjValD k == toJson true) &&
      (← opt r "endToEnd" false) && (← opt r "evidence" "") == "export" &&
      (← opt r "filingVerified" false) && (← opt r "warnings" ([] : List Json)).isEmpty
  if !(← rows r "issues").isEmpty then return false
  if ["P53","P54"].contains stage && !(← opt r "controlled" false) then return false
  if stage == "P52" then
    if !(← rows r "warnings").isEmpty then return false
  if stage == "P47" && !(← opt r "separateRoster" false) then return false
  let key := match stage with
    | "P46" => "ready"
    | "P52" => "reconciled"
    | "P55" => "costMatched"
    | _ => "matched"
  return (← opt r key false)

private def runScope (m : Json) :=
  obj (["organization","month","snapshot","release","revision"].map
    (fun k => (k,m.getObjValD k)))

private def recompute (k : String) (m data derived : Json) : R Json := do
  let ym ← nat m "month"
  match k with
  | "P46" =>
    ensure (derived.getObjValD "organization" == m.getObjValD "organization" &&
      (← nat derived "asOf") / 100 == ym && !(← rows derived "history").isEmpty)
    return derived
  | "P47" =>
    ensure (sameScope m (data.getObjValD "source") && has data "control")
    snapshotCheck data
  | "P49" =>
    let scope := derived.getObjValD "scope"
    ensure (["organization","snapshot","release"].all (fun k => scope.getObjValD k == m.getObjValD k) &&
      derived.getObjValD "manifestSHA256" == data.getObjValD "manifest" &&
      (← nat scope "asOf") / 100 ≥ ym)
    return derived
  | "P50" =>
    let st := data.getObjValD "statement"
    ensure (st.getObjValD "month" == toJson ym && has data "frozen" && has st "sent")
    for e in ← rows data "events" do
      ensure (["person","contract"].all (fun key => e.getObjValD key == st.getObjValD key))
    statementCheck data
  | "P51" =>
    let report ← shiftAudit data
    let pieces ← rows report "pieces"
    ensure (pieces.any (fun p => ((nat p "date").toOption.getD 0) / 100 == ym) &&
      (← field report "periodsPinned" (α := Bool)))
    return report
  | "P52" =>
    ensure (derived.getObjValD "month" == toJson ym &&
      derived.getObjValD "organization" == m.getObjValD "organization" &&
      !(← rows derived "entries").isEmpty && has data "actual" && has data "draft")
    return derived
  | "P53" | "P54" =>
    let dispatch := data.getObjValD "dispatch"
    let response := derived.getObjValD "response"
    let context := derived.getObjValD "trust"
    let purpose := if k == "P53" then "delivery" else "exchange"
    ensure (sameScope dispatch m && ((← str dispatch "route") == "payslip") == (k == "P53") &&
      context.getObjValD "payload" == data.getObjValD "response" &&
      signedGrant context response (runScope m) purpose "gateway" (← str (m.getObjValD "inputs") k))
    for line in ← rows dispatch "items" do
      ensure ((← nat line "sent") ≤ (← nat response "signedOn"))
    deliveryCheck (obj [("dispatch",dispatch),("response",response)])
  | "P55" =>
    ensure (data.getObjValD "month" == toJson ym &&
      data.getObjValD "parent" == m.getObjValD "organization")
    workforce data
  | "P57" =>
    ensure ((← nat data "asOf") / 100 == ym && !(← rows data "groups").isEmpty)
    let signals ← rows data "signals"
    for choice in ← rows data "decisions" do
      ensure (signals.any (fun s => s.getObjValD "id" == choice.getObjValD "id"))
    signalReview data
  | "P48" =>
    ensure (has data "control") "missingRoster"
    ledgerCheck (obj [("target",m),("source",data.getObjValD "source"),
      ("control",data.getObjValD "control"),("actual",derived)])
  | _ => throw "missingReplay"

private def reproduce (k : String) (m entry material : Json) : R Unit := do
  let request := material.getObjValD "request"
  let input := (m.getObjValD "inputs").getObjValD k
  ensure (has material "request" && input == entry.getObjValD "input" &&
    Transport.lowerHex (input.getStr?.toOption.getD "") &&
    Transport.lowerHex ((str (m.getObjValD "reports") k).toOption.getD "")) "missingInput"
  ensure (sameScope m request && request.getObjValD "stage" == toJson k &&
    request.getObjValD "evidence" == toJson "export") "inputScope"
  let .ok actual := recompute k m (request.getObjValD "data") (material.getObjValD "derived")
    | throw "invalidSource"
  ensure (actual == entry.getObjValD "result") "replayMismatch"

private def authorisedRun (j m a : Json) (refs : List String) : R Unit := do
  let scope := runScope m
  ensure (signedGrant (j.getObjValD "trust") a scope "acceptance" "reviewer" (← str j "pin") &&
    (← payText a "signer") == (← payText a "reviewer") &&
    (← nat a "signedOn") ≥ anniversary ((← nat m "month")*100+1) 1)
  let acts := j.getObjValD "acts"
  ensure (!refs.isEmpty && (← acts.getObj?).size == refs.eraseDups.length)
  for ref in refs.eraseDups do
    let act := acts.getObjValD ref
    ensure (sameScope m act && (← payText act "reference") == ref &&
      (← str act "archive") == (← str m "archive") && (← str act "decision") == "approved")

-- Host verifies the signature and file digests and replays the actual pilot archive.
-- This decision only concerns the submitted evidence; never issue a live authorization.
def acceptanceGate (j : Json) : R Json := do
  let m := j.getObjValD "manifest"
  let ym ← scopeMonth m
  let a := j.getObjValD "approval"
  let profile ← payText m "profile"
  ensure (["company","institution"].contains profile && sameScope m a &&
    (← payText a "manifest") == (← payText j "pin") &&
    (← payText a "author") != (← payText a "reviewer")) "approvalScope"
  let replay := j.getObjValD "replay"
  let restored ← field replay "reproduced" (α := Bool)
  let mut blocked := #[]
  let mut missing := #[]
  let mut reasons := obj []
  let mut reproduced := #[]
  let stages := ["P46","P47","P48","P49","P50","P51","P52","P53","P54","P57"] ++
    if profile == "institution" then ["P55"] else []
  let scope := replay.getObjValD "scope"
  let refs ← field replay "references" (α := List String)
  let registry := (j.getObjValD "trust").getObjValD "registry"
  let policy := registry.getObjValD "policy"
  let readiness := (runReadiness (obj [("manifest",m),("policy",policy),
    ("controls",m.getObjValD "controls")])).toOption.getD
    (obj [("ready",toJson false),("issues",toJson ["invalidControls"])])
  if readiness.getObjValD "ready" != toJson true then
    blocked := blocked.push "P58"
    reasons := reasons.setObjVal! "P58" (readiness.getObjValD "issues")
  let coverage := (coverageMatches policy (j.getObjValD "sources")).isOk
  if !coverage then
    blocked := blocked.push "V002"
    reasons := reasons.setObjVal! "V002" (toJson "coverageUnconfirmed")
  let trusted := (authorisedRun j m a refs).isOk && (runRights policy m a replay ((nat registry "asOf").toOption.getD 0)).isOk
  if !trusted then
    blocked := blocked.push "P71"
    reasons := reasons.setObjVal! "P71" (toJson "untrustedApproval")
  let proofs := m.getObjValD "proofs"
  let hashes := refs.eraseDups.filterMap fun ref => (str proofs ref).toOption
  let complete := !refs.isEmpty && hashes.all Transport.lowerHex &&
    hashes.eraseDups.length == refs.eraseDups.length
  if !complete || !sameScope scope m || scope.getObjValD "evidence" != toJson "export" ||
      !restored || !(← field replay "eligible" (α := Bool)) ||
      (← nat replay "lastMonth") != ym || (← field replay "organizations" (α := List String)).eraseDups !=
        [← payText m "organization"] then
    blocked := blocked.push "P45"
  let reports := j.getObjValD "reports"
  for k in stages do
    if !has reports k then
      missing := missing.push k
      continue
    let entry := reports.getObjValD k
    ensure (sameScope m entry && (← payText entry "stage") == k) "reportScope"
    let r := entry.getObjValD "result"
    if k == "P49" && [r, r.getObjValD "scope", r.getObjValD "receipt"].any
        (fun x => has x "revision" && x.getObjValD "revision" != m.getObjValD "revision") then
      blocked := blocked.push k
      reasons := reasons.setObjVal! k (toJson "revisionMismatch")
      continue
    if k == "P48" then
      if let .error reason := ledgerShape ym r then
        blocked := blocked.push k
        reasons := reasons.setObjVal! k (toJson reason)
        continue
    if let .error reason := reproduce k m entry ((j.getObjValD "sources").getObjValD k) then
      blocked := blocked.push k
      reasons := reasons.setObjVal! k (toJson reason)
      continue
    reproduced := reproduced.push k
    if k == "P48" then
      let material := (j.getObjValD "sources").getObjValD k
      let data := (material.getObjValD "request").getObjValD "data"
      if (recompute k m data (replay.getObjValD "ledger")).toOption != some r then
        blocked := blocked.push k
        reasons := reasons.setObjVal! k (toJson "archiveConflict")
        continue
    if !(acceptedReport k m r).toOption.getD false then
      blocked := blocked.push k
      reasons := reasons.setObjVal! k (toJson "reportFailed")
  let packageComplete := complete && missing.isEmpty && stages.all
    (fun k => has (j.getObjValD "sources") k)
  let replayMatched := restored && !reproduced.isEmpty && reproduced.size + missing.size == stages.length
  let matched := packageComplete && replayMatched && blocked.isEmpty
  let context := j.getObjValD "trust"
  let event := obj [("action", toJson "gate"), ("manifest",j.getObjValD "pin"),
    ("key",context.getObjValD "key"),("asOf",context.getObjValD "asOf"),
    ("result",toJson (if matched then "matched" else "blocked"))]
  return obj [("matched",toJson matched),("audit",event),
    ("packageComplete",toJson packageComplete),("replayMatched",toJson replayMatched),("restored",toJson restored),
    ("notApplicable",toJson (if profile == "company" && has reports "P55" then ["P55"] else [])),
    ("authorityVerified",toJson trusted),("reproduced",toJson reproduced),("reasons",reasons),("blocked",toJson blocked),("missing",toJson missing),("productionApproved",toJson false)]

end Payroll.Domain
