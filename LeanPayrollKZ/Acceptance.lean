import LeanPayrollKZ.StatementBook
import LeanPayrollKZ.PayrollEvidence
import LeanPayrollKZ.ChannelTrial
import LeanPayrollKZ.ReportRelease
import LeanPayrollKZ.StatementLedger
import LeanPayrollKZ.ShiftControls
import LeanPayrollKZ.ControlReview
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
      (← opt r "reconciledAndAccepted" false) && (← opt r "endToEnd" false) && (← opt r "evidence" "") == "export" &&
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
    if data.getObjValD "book" == toJson true then
      return ← statementBook (obj [("month",toJson ym),("organization",m.getObjValD "organization"),
        ("date",data.getObjValD "date"),("policy",toJson (← opt data "policy" "")),
        ("archive",derived.getObjValD "archive"),("execution",derived.getObjValD "execution"),
        ("prior",toJson (← opt derived "prior" ([] : List Json)))])
    let st := data.getObjValD "statement"
    if has data "archive" then
      ensure (["month","organization","revision"].all fun x => st.getObjValD x == m.getObjValD x)
      let archive ← derived.getObjVal? "archive"
      let execution ← derived.getObjVal? "execution"
      ensure ((← archive.getObj?).size == 2 && ["frozen","projects"].all (has archive) &&
        (← execution.getObj?).size == 3 && ["bank","cash","balances"].all (has execution) &&
        !["frozen","projects","bank","cash","balances"].any (has data))
      return ← statementLedger ((data.mergeObj archive).mergeObj execution)
    ensure (st.getObjValD "month" == toJson ym && has data "frozen" && has st "sent")
    for e in ← rows data "events" do
      ensure (["person","contract"].all (fun key => e.getObjValD key == st.getObjValD key))
    statementCheck data
  | "P51" =>
    ensure (!has data "archive")
    let report ← if has data "correction" then
      shiftJournal (obj [("history",derived.getObjValD "history"),("request",data)])
      else shiftAudit data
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
    if k == "P54" && has dispatch "interfaces" then
      ensure (sameScope dispatch m)
      return ← channelEvidence (derived.mergeObj (obj [("manifest",(m.getObjValD "inputs").getObjValD k),
        ("request",m.mergeObj (obj [("stage",toJson k),("data",data),("evidence",toJson "export")])),
        ("prior",toJson (← opt derived "prior" ([] : List Json)))]))
    let purpose := if k == "P53" then "delivery" else "exchange"
    ensure (sameScope dispatch m && ((← str dispatch "route") == "payslip") == (k == "P53") &&
      context.getObjValD "payload" == data.getObjValD "response" &&
      signedGrant context response (runScope m) purpose "gateway" (← str (m.getObjValD "inputs") k))
    for line in ← rows dispatch "items" do
      ensure ((← nat line "sent") ≤ (← nat response "signedOn"))
    if k == "P53" && has data "reportPin" then
      return ← reportDelivery (derived.mergeObj (obj [("dispatch",dispatch),("reportPin",data.getObjValD "reportPin"),
        ("manifest",(m.getObjValD "inputs").getObjValD k)])) (historicalReplay := true)
    deliveryCheck (obj [("dispatch",dispatch),("response",response)])
  | "P55" =>
    ensure (data.getObjValD "month" == toJson ym &&
      data.getObjValD "parent" == m.getObjValD "organization")
    if has data "staffing" then
      let resp := derived.getObjValD "response"
      let context := derived.getObjValD "trust"
      ensure (sameScope resp m && context.getObjValD "payload" == data.getObjValD "response" &&
        (← nat resp "signedOn") ≥ anniversary (ym*100+1) 1 &&
        resp.getObjValD "flows" == data.getObjValD "flows" &&
        signedGrant context resp (runScope m) "workforce" "controller" (← str (m.getObjValD "inputs") k))
    workforce data
  | "P57" =>
    if has data "plan" then return ← controlReview data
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

private def stageData (sources : Json) (stage : String) : Json :=
  ((sources.getObjValD stage).getObjValD "request").getObjValD "data"

-- The operator independently fixes the HR journal, time inputs and the
-- dependent payroll. Re-signing a changed pilot does not refresh those pins.
private def approvedStage (policy manifest : Json) (stage : String) : Bool :=
  let expected := (policy.getObjValD "approvedInputs").getObjValD stage
  Transport.lowerHex (expected.getStr?.toOption.getD "") &&
    expected == (manifest.getObjValD "inputs").getObjValD stage

private def personnelEvidence (p m sources : Json) : R Unit := do
  ensure (approvedStage p m "P46")
  let data := stageData sources "P46"
  let policy := data.getObjValD "personnelPolicy"
  discard (payText policy "decision")
  discard (nat policy "numberHoldDays")
  let fields ← field policy "requiredFields" (α := List String)
  ensure (["birth","sex","iin","citizenship","identity"].all fields.contains)
  let catalog ← rows policy "classifiers"
  for f in ["sex","citizenship","position","grade","group","cost","department"] do
    ensure (catalog.any fun row => row.getObjValD "field" == toJson f)
  discard (field policy "signers" (α := List String))
  let files ← rows policy "files"
  let ym ← nat m "month"
  let history ← rows ((sources.getObjValD "P46").getObjValD "derived") "history"
  let staff ← inventoryIndex "staff" (← rows (p.getObjValD "inventory") "staff")
  let mut current : Std.HashSet (List String) := {}
  for term in history do
    if (← nat term "date") / 100 ≤ ym && ym ≤ (← nat term "through") / 100 then
      let key ← assignmentKeys.mapM (payText term)
      ensure (staff.contains key)
      current := current.insert key
      ensure (files.any fun f => ["person","contract"].all
        (fun k => f.getObjValD k == term.getObjValD k) &&
        Transport.lowerHex ((str f "sha256").toOption.getD ""))
  for (key,r) in staff do
    if r.getObjValD "status" != toJson "excluded" then ensure (current.contains key)

private def roleDepartments (register : List Json) (m : Json) (approver role : String)
    (day : Nat) : R (List String) := do
  let grants := register.filter fun g =>
    g.getObjValD "subject" == toJson approver && g.getObjValD "organization" == m.getObjValD "organization" &&
    (nat g "start").toOption.getD 99999999 ≤ day && day ≤ (nat g "end").toOption.getD 0
  ensure (grants.length == 1)
  let g := grants.headD Json.null
  ensure ((← payText g "role") == role && civilStamp (← nat g "start") && civilStamp (← nat g "end"))
  if has g "revokedOn" then
    let revoked ← nat g "revokedOn"
    ensure (civilStamp revoked && day < revoked)
  let depts ← field g "departments" (α := List String)
  return depts

def absenceDelivery (j : Json) : R Json := do
  let expected ← indexLines (← rows j "export") ["request"]
  let mut seen : Std.HashSet String := {}
  let mut issues := #[]
  let mut remaining := expected
  for r in ← rows j "receipts" do
    let id ← payText r "request"
    let receipt ← payText r "receipt"
    let dates ← field r "dates" (α := List Nat)
    for f in ["order","person","contract","kind","department"] do discard (payText r f)
    if dates.isEmpty || !dates.all validDate || dates.eraseDups != dates ||
        seen.contains receipt || remaining[[id]]? != some (Json.obj ((← r.getObj?).erase compare "receipt")) then
      issues := issues.push (flagRow "F154" "absenceReceiptMismatch" [("request",toJson id)])
    remaining := remaining.erase [id]
    seen := seen.insert receipt
  if !remaining.isEmpty then issues := issues.push (flagRow "F154" "missingAbsenceReceipt")
  return resultOf issues

private def personnelAuthority (p m sources : Json) : R Unit := do
  let data := stageData sources "P46"
  let policy := data.getObjValD "personnelPolicy"
  let report := (sources.getObjValD "P46").getObjValD "derived"
  ensure ((← field report "caseFilesVerified" : Bool) && (← field policy "eventControl" : Bool) &&
    (← field report "ready" : Bool) && (← payText data "organization") == (← payText m "organization"))
  let delivered ← absenceDelivery (obj [("export",report.getObjValD "export"),
    ("receipts",toJson (← opt p "absenceReceipts" ([] : List Json)))])
  ensure (delivered.getObjValD "matched" == toJson true)
  let requests ← indexLines (← opt data "requests" ([] : List Json)) ["id"]
  for sent in ← rows report "export" do
    let some req := requests[[← payText sent "request"]]? | throw "absenceOrder"
    let approved ← nat req "approvedOn"
    let departments ← roleDepartments (← rows p "absenceAccess") m
      (← payText req "actor") "leaveApprover" approved
    ensure (validDate approved && approved ≤ (← nat report "asOf") &&
      departments.contains (← payText sent "department"))
  let day ← nat policy "decisionDate"
  let approver ← payText policy "authorizedBy"
  ensure (validDate day && day ≤ (← nat report "asOf"))
  let depts ← roleDepartments (← rows p "access") m approver "hr" day
  for r in ← rows report "history" do ensure (depts.contains (← payText r "department"))

private def timeEvidence (p m sources : Json) : R Unit := do
  ensure (["P46","P48","P51"].all (approvedStage p m))
  let data := stageData sources "P51"
  let history ← rows ((sources.getObjValD "P46").getObjValD "derived") "history"
  let next ← opt p "nextTerms" ([] : List Json)
  let tomorrow := anniversary ((← nat m "month")*100+1) 1
  for term in next do
    ensure ((← nat term "date") == tomorrow && (← nat term "through") == tomorrow)
  ensure (has data "calculation" && (← rows data "terms") == history ++ next)

-- This grant pins the independent export, including the conversion links.
-- The reviewer of the package cannot also certify its source material.
private def sourceEvidence (j p m sources : Json) : R Json := do
  let material := (sources.getObjValD "P47").getObjValD "derived"
  let att := material.getObjValD "response"
  let ctx := material.getObjValD "trust"
  let approval := j.getObjValD "approval"
  let day ← nat att "signedOn"
  let signer ← payText att "signer"
  ensure (sameScope att m && att.getObjValD "profile" == m.getObjValD "profile" &&
    day / 100 > (← nat m "month") && day ≤ (← nat approval "signedOn") &&
    signer != (← payText approval "author") && signer != (← payText approval "reviewer") &&
    ["registry","asOf"].all (fun k => ctx.getObjValD k == (j.getObjValD "trust").getObjValD k) &&
    ctx.getObjValD "key" != (j.getObjValD "trust").getObjValD "key" &&
    signedGrant ctx att (runScope m) "inventory" "custodian" (← str (m.getObjValD "inputs") "P47"))
  let c := p.getObjValD "inventory"
  ensure (att.getObjValD "inventory" == c && has c "average" && has c "orders")
  return att

private def catalogueEvidence (att p m : Json) : R Unit := do
  let required ← rows p "required"
  ensure (required.any (fun x => x.getObjValD "code" == toJson "KZ01") &&
    att.getObjValD "required" == toJson required &&
    att.getObjValD "checks" == (p.getObjValD "reviewPlan").getObjValD "checks" &&
    ["start","end","version","timeVersion","leaveOrders"].all (fun k =>
      (att.getObjValD "window").getObjValD k == (m.getObjValD "controls").getObjValD k))
  for k in ["P46","P48","P51","P57"] do
    let digest ← str (att.getObjValD "inputs") k
    ensure (Transport.lowerHex digest && digest == (← str (m.getObjValD "inputs") k))

private def inventoryEvidence (p sources : Json) : R Unit := do
  let c := p.getObjValD "inventory"
  ensure (sameScope c p)
  let snapshot := stageData sources "P47"
  let input := snapshot.getObjValD "inventory"
  ensure (!has input "control" && (← inventoryCheck (input.setObjVal! "control" c)).getObjValD "matched" == toJson true)
  let ledger := (stageData sources "P48").getObjValD "source"
  let journal ← inventoryIndex "documents" (← rows c "documents")
  for src in [snapshot.getObjValD "source",ledger] do
    ensure ((← inventoryIndex "documents" (← rows src "documents")).toList == journal.toList &&
      (!has src "base" || src.getObjValD "base" == c.getObjValD "base"))
  for (bucket,src) in [("payroll",ledger),("t13",stageData sources "P51")] do
    ensure ((← inventoryIndex bucket (← rows c bucket)).toList ==
      (← inventoryIndex bucket (← rows src bucket)).toList)

-- Reconcile posted shift amounts separately from non-time accruals. Carry
-- the repeated hour in February, and other overtime at the period close.
private def timePayEvidence (p m sources report : Json) : R Unit := do
  let data := stageData sources "P51"
  ensure ((← payText data "organization") == (← payText m "organization") &&
    (← field report "matched" : Bool) && has data "windows")
  let ym ← nat m "month"
  ensure (has p "approvedNorms" && p.getObjValD "approvedNorms" == data.getObjValD "approvedNorms")
  let c := data.getObjValD "confirmation"
  let day ← nat c "approvedOn"
  for (k,role) in [("owner","timekeeper"),("approvedBy","timeApprover")] do
    let departments ← roleDepartments (← rows p "timeAccess") m (← payText c k) role day
    for part in ← rows report "pieces" do ensure (departments.contains (← payText part "department"))
  let charges ← rows report "charges"
  let mut expected : Std.TreeMap (List String) Int := {}
  let mut actual : Std.TreeMap (List String) Int := {}
  for charge in charges do
    let last ← nat (charge.getObjValD "window") "periodEnd"
    let parts ← rows charge "pieces"
    let rollback ← nat charge "rollbackPremium"
    for part in parts, i in [:parts.length] do
      let key := (← assignmentKeys.mapM (payText part)) ++ [toString last]
      let minuteMonth := (← nat part "date") / 100
      if minuteMonth == ym then
        let extra := if (← nat part "rollbackMinutes") > 0 then rollback else 0
        expected := expected.insert key (expected.getD key 0 + (← nat part "amount") + extra)
      if i + 1 == parts.length && last/100 == ym then
        let extra := (← nat charge "overtimePremium") - rollback
        expected := expected.insert key (expected.getD key 0 + extra)
  for line in ← rows (p.getObjValD "inventory") "registers" do
    if line.getObjValD "kind" != toJson "shift" then continue
    let key := (← assignmentKeys.mapM (payText line)) ++ [toString (← nat line "periodEnd")]
    actual := actual.insert key (actual.getD key 0 + (← field line "value" : Int))
  ensure (!expected.isEmpty && expected.toList == actual.toList)

private def paymentEvidence (p m sources : Json) : R Unit := do
  ensure (approvedStage p m "P50")
  let data := stageData sources "P50"
  let material := (sources.getObjValD "P50").getObjValD "derived"
  let inv := p.getObjValD "inventory"
  ensure (sameScope inv m && (← str data "archive") != (← str data "execution") &&
    ["archive","execution"].all (fun k => Transport.lowerHex ((str data k).toOption.getD "")))
  let mut net : Std.HashMap (String × String) Int := {}
  for row in ← rows inv "payroll" do
    let key := (← payText row "person",← payText row "contract")
    net := net.insert key (net.getD key 0 + (← field row "net" : Int))
  for a in ← rows (material.getObjValD "execution") "balances" do
    let key := (← payText a "person",← payText a "contract")
    ensure (net[key]? == some (← field a "net" : Int))
    net := net.erase key
  ensure (net.toList.all (fun x => x.2 == 0))

private def filingEvidence (p m sources reports : Json) : R Unit := do
  ensure (["P49","P50","P51"].all (approvedStage p m))
  let material := sources.getObjValD "P49"
  let report := material.getObjValD "derived"
  let scope := report.getObjValD "scope"
  let inventory := p.getObjValD "inventory"
  ensure (sameScope inventory m && (← payText inventory "base") == (← payText scope "base") &&
    (← field report "templateVerified" : Bool) && (← field report "reconciledAndAccepted" : Bool))
  let payment := stageData sources "P50"
  ensure (payment.getObjValD "date" == scope.getObjValD "asOf")
  let balances ← (reports.getObjValD "P50" |>.getObjValD "result").getObjVal? "balances"
  let data := (material.getObjValD "bridge").mergeObj (obj [
    ("month",m.getObjValD "month"),("organization",m.getObjValD "organization"),
    ("balances",balances),("payroll",inventory.getObjValD "payroll")])
  ensure ((← filingBridge data).getObjValD "matched" == toJson true)

private def reviewEvidence (p sources registry : Json) : R Unit := do
  let data := stageData sources "P57"
  let plan := p.getObjValD "reviewPlan"
  ensure (sameScope data p && data.getObjValD "plan" == plan &&
    data.getObjValD "asOf" == registry.getObjValD "asOf")
  let checks ← rows plan "checks"
  let payroll ← inventoryIndex "payroll" (← rows (p.getObjValD "inventory") "payroll")
  let required := (← rows p "required").filter (fun x => x.getObjValD "stage" == toJson "P57")
  ensure (!required.isEmpty)
  let mut covered : Std.HashSet (String × List String) := {}
  for x in checks do
    let key ← assignmentKeys.mapM (payText x)
    let some row := payroll[key]? | throw "reviewRoster"
    let code ← payText x "rule"
    let some r := required.find? (fun r => r.getObjValD "code" == toJson code) | throw "unknownRule"
    ensure (["owner","version"].all (fun k => x.getObjValD k == r.getObjValD k))
    let money := (x.getObjValD "fact").getObjValD "money"
    for k in ["gross","net"] do
      ensure (!has money k || money.getObjValD k == row.getObjValD k)
    if ["C026","C027","C030","C039","C041","C042","V012","V032"].contains code then
      ensure ((← nat x "threshold") == (← nat r "thresholdKZT") * 100)
    if ratioCodes.contains code then
      ensure ((← nat x "threshold") == (← nat r "thresholdBps"))
    if code == "C044" then ensure ((← nat x "threshold") == (← nat r "thresholdDays"))
    covered := covered.insert (code,key)
  for (key,row) in payroll do
    let net : Int ← field row "net"
    if net == 0 then ensure (covered.contains ("C028",key))
  for r in required do
    for key in payroll.keys do ensure (covered.contains (← payText r "code",key))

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
def acceptanceGate (calculate : Json → Json) (j : Json) : R Json := do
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
  let sources := j.getObjValD "sources"
  if has sources "P46" && !(personnelAuthority policy m sources).isOk then
    blocked := blocked.push "P75"
    reasons := reasons.setObjVal! "P75" (toJson "caseOrAuthorityUnconfirmed")
  if has sources "P46" && !(personnelEvidence policy m sources).isOk then
    blocked := blocked.push "P60"
    reasons := reasons.setObjVal! "P60" (toJson "personnelUnconfirmed")
  if has sources "P52" then
    let pin := (stageData sources "P52").getObjValD "trialPin"
    if !approvedStage policy m "P52" || pin != policy.getObjValD "trialPin" ||
        !Transport.lowerHex (pin.getStr?.toOption.getD "") ||
        ((sources.getObjValD "P52").getObjValD "derived").getObjValD "trialVerified" != toJson true then
      blocked := blocked.push "P67"
      reasons := reasons.setObjVal! "P67" (toJson "trialUnconfirmed")
  if has sources "P49" && !(filingEvidence policy m sources (j.getObjValD "reports")).isOk then
    blocked := blocked.push "P65"
    reasons := reasons.setObjVal! "P65" (toJson "filingChainUnconfirmed")
  if has sources "P50" && !(paymentEvidence policy m sources).isOk then
    blocked := blocked.push "P64"
    reasons := reasons.setObjVal! "P64" (toJson "paymentUnconfirmed")
  if has sources "P51" && !(timeEvidence policy m sources).isOk then
    blocked := blocked.push "P61"
    reasons := reasons.setObjVal! "P61" (toJson "timeUnconfirmed")
  let inventoryOk := (inventoryEvidence policy sources).isOk
  let att := (sourceEvidence j policy m sources).toOption.getD Json.null
  if has sources "P47" && (!inventoryOk || att == Json.null) then
    blocked := blocked.push "P74"
    reasons := reasons.setObjVal! "P74" (toJson (if att == Json.null then
      "unconfirmedSource" else "inventoryMismatch"))
  if has sources "P47" && !inventoryOk then
    blocked := blocked.push "P59"
    reasons := reasons.setObjVal! "P59" (toJson "inventoryUnconfirmed")
  if has sources "P57" && has sources "P50" &&
      !(decisionTiming (stageData sources "P57")
        (((sources.getObjValD "P50").getObjValD "derived").getObjValD "execution")).isOk then
    blocked := blocked.push "PCC07"
    reasons := reasons.setObjVal! "PCC07" (toJson "paymentBeforeDecisionOrTimeUnknown")
  let reviewed := (reviewEvidence policy sources registry).isOk
  if has sources "P57" && (!reviewed || readiness.getObjValD "ready" != toJson true ||
      !(catalogueEvidence att policy m).isOk) then
    blocked := blocked.push "P73"
    reasons := reasons.setObjVal! "P73" (toJson "unconfirmedControls")
  if has sources "P57" && !reviewed then
    blocked := blocked.push "P66"
    reasons := reasons.setObjVal! "P66" (toJson "reviewUnconfirmed")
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
    let repeated := reproduce k m entry (sources.getObjValD k)
    if k == "P52" then
      let pin := (stageData sources k).getObjValD "journalPin"
      if blocked.contains "P67" || !repeated.isOk || !approvedStage policy m k ||
          !Transport.lowerHex (pin.getStr?.toOption.getD "") || pin != policy.getObjValD "journalPin" ||
          r.getObjValD "journalVerified" != toJson true then
        blocked := blocked.push "P83"
        reasons := reasons.setObjVal! "P83" (toJson "journalUnconfirmed")
    if k == "P48" then
      let data := stageData sources k
      let register := data.getObjValD "register"
      let inv := policy.getObjValD "inventory"
      let bound := repeated.isOk && inventoryOk && approvedStage policy m k &&
        has att "inputs" && (att.getObjValD "inputs").getObjValD k == (m.getObjValD "inputs").getObjValD k &&
        register.getObjValD "organization" == m.getObjValD "organization"
      let evidence := obj [("register",register),("month",toJson ym),("asOf",att.getObjValD "signedOn"),
        ("taxProfiles",inv.getObjValD "taxProfiles")]
      let evidence := if has data "taxProofs" then
        evidence.setObjVal! "taxProofs" (data.getObjValD "taxProofs") else evidence
      if !bound || (taxAcceptance calculate evidence).toOption.map (·.getObjValD "blocked") != some (.arr #[]) then
        blocked := blocked.push "P77"
        reasons := reasons.setObjVal! "P77" (toJson "taxProfilesUnconfirmed")
      if !bound || !(benefitAcceptance calculate (obj [("register",register),("inventory",inv),
          ("asOf",att.getObjValD "signedOn")])).isOk then
        blocked := blocked.push "P78"
        reasons := reasons.setObjVal! "P78" (toJson "benefitsUnconfirmed")
    if k == "P50" then
      let material := (sources.getObjValD k).getObjValD "derived"
      let archive := material.getObjValD "archive"
      let catalogue := policy.getObjValD "paymentCatalogue"
      if !repeated.isOk || (stageData sources k).getObjValD "book" != toJson true ||
          !has material "prior" || !Transport.lowerHex ((str policy "paymentHistory").toOption.getD "") ||
          ((nat (stageData sources k) "date").toOption.getD 0 > (nat a "signedOn").toOption.getD 0) ||
          !(paymentEvidence policy m sources).isOk || r.getObjValD "matched" != toJson true ||
          !["banks","projects"].all (fun name =>
            has catalogue name && catalogue.getObjValD name == archive.getObjValD name) then
        blocked := blocked.push "P79"
        reasons := reasons.setObjVal! "P79" (toJson "paymentBookUnconfirmed")
    if k == "P51" && (!repeated.isOk || !(timePayEvidence policy m sources r).isOk) then
      blocked := blocked.push "P76"
      reasons := reasons.setObjVal! "P76" (toJson "timePayUnconfirmed")
    if k == "P54" then
      let material := (sources.getObjValD k).getObjValD "derived"
      let routes := (stageData sources k).getObjValD "dispatch"
      if !repeated.isOk || !has material "prior" || !has routes "interfaces" ||
          !Transport.lowerHex ((str policy "channelArchive").toOption.getD "") ||
          routes.getObjValD "interfaces" != policy.getObjValD "interfaces" ||
          r.getObjValD "matched" != toJson true || !has r "results" then
        blocked := blocked.push "P80"
        reasons := reasons.setObjVal! "P80" (toJson "channelHistoryUnconfirmed")
    if k == "P54" && (!approvedStage policy m k || !repeated.isOk ||
        !has ((stageData sources k).getObjValD "dispatch") "interfaces" ||
        r.getObjValD "routes" != policy.getObjValD "routes" ||
        r.getObjValD "matched" != toJson true) then
      blocked := blocked.push "P69"
      reasons := reasons.setObjVal! "P69" (toJson "channelsUnconfirmed")
    if k == "P55" then
      let response := ((sources.getObjValD k).getObjValD "derived").getObjValD "response"
      if !approvedStage policy m k || !repeated.isOk || r.getObjValD "basisVerified" != toJson true ||
          policy.getObjValD "workforceBasis" != (stageData sources k).getObjValD "basis" ||
          response.getObjValD "breakdown" != r.getObjValD "breakdown" then
        blocked := blocked.push "P84"
        reasons := reasons.setObjVal! "P84" (toJson "workforceBasisUnconfirmed")
    if k == "P55" && (!approvedStage policy m k || !repeated.isOk ||
        r.getObjValD "fundVerified" != toJson true) then
      blocked := blocked.push "P70"
      reasons := reasons.setObjVal! "P70" (toJson "fundUnconfirmed")
    if k == "P53" && (!approvedStage policy m k || !repeated.isOk ||
        !has policy "reportIssue" || r.getObjValD "issueVerified" != toJson true) then
      blocked := blocked.push "P82"
      reasons := reasons.setObjVal! "P82" (toJson "reportIssueUnconfirmed")
    if k == "P53" && (!approvedStage policy m k || !has (stageData sources k) "reportPin" ||
        r.getObjValD "issued" != toJson true ||
        !repeated.isOk) then
      blocked := blocked.push "P68"
      reasons := reasons.setObjVal! "P68" (toJson "reportDeliveryUnconfirmed")
    if k == "P49" && (!repeated.isOk || !has policy "filingDossier" ||
        (r.getObjValD "dossier").getObjValD "verified" != toJson true ||
        !(acceptedReport k m r).toOption.getD false ||
        !(filingEvidence policy m sources reports).isOk) then
      blocked := blocked.push "P81"
      reasons := reasons.setObjVal! "P81" (toJson "filingDossierUnconfirmed")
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
    if let .error reason := repeated then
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
  if has reports "P49" && !blocked.contains "P81" &&
      (["P50","P51"].any (fun k => !reproduced.contains k || blocked.contains k) ||
       blocked.contains "P79" || blocked.contains "P76") then
    blocked := blocked.push "P81"
    reasons := reasons.setObjVal! "P81" (toJson "paymentOrTimeUnconfirmed")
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
