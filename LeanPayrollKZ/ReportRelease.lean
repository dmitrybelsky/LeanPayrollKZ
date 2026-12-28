import LeanPayrollKZ.Assurance

namespace Payroll.Domain
open Lean

private def reportFields (kind : String) : R (List String) := do
  let common := ["organization","month","run","version","person","contract","department","name",
    "gross","withheld","net","opv","ipn","vosms"]
  match kind with
  | "income" => return common
  | "sheet" => return common ++ ["paid","balance"]
  | "slip" => return common ++ ["paid","balance","opvTransferred","opvTransfer","items","grounds","orders"]
  | _ => throw "unknownForm"

private def checkContent (book : Json) : R Unit := do
  let slips ← rows book "slips"
  ensure (!slips.isEmpty) "emptyBook"
  let mut persons : Std.HashSet String := {}
  let mut gross := 0
  let mut net : Int := 0
  let period := periodLabel (← nat book "month")
  for s in slips do
    let who ← payText s "person"
    ensure (who != "*" && !persons.contains who && (← str s "period") == period &&
      s.getObjValD "organization" == book.getObjValD "organization") "reportPerson"
    persons := persons.insert who
    for k in ["contract","department","name"] do discard (payText s k)
    for k in ["opv","ipn","vosms","paid"] do discard (nat s k)
    let n ← field s "net" (α := Int)
    let g ← nat s "gross"
    let tr := s.getObjValD "opvTransfer"
    discard (payText tr "document")
    ensure ((← nat s "opvTransferred") == (← nat tr "amount") &&
      n == (g:Int) - (← nat s "withheld") && !(← rows s "items").isEmpty &&
      ["opv","ipn","vosms"].all (fun k => (payText (s.getObjValD "grounds") k).isOk)) "reportContent"
    discard (field s "balance" (α := Int))
    discard (rows s "orders")
    gross := gross + g
    net := net + n
  let totals := book.getObjValD "totals"
  ensure ((← nat totals "gross") == gross && (← field totals "net" : Int) == net) "reportTotals"

def reportRelease (j : Json) : R Json := do
  let a ← j.getObjVal? "approval"
  let book ← j.getObjVal? "book"
  let month ← scopeMonth a
  let approved ← nat a "approvedOn"
  let archive ← payText j "archive"
  discard (payText a "run")
  ensure (civilStamp approved && approved / 100 ≥ month && Transport.lowerHex archive &&
    (← str a "archive") == archive && (← nat a "version") > 0 &&
    ["organization","month","version","run"].all (fun k => a.getObjValD k == book.getObjValD k)) "archiveMismatch"
  checkContent book
  let slips ← rows book "slips"
  let catalog ← indexLines (← rows a "catalog") ["id"]
  let grants ← indexLines (← rows a "mandates") ["id"]
  let items ← rows a "items"
  ensure (!items.isEmpty) "emptyDispatch"
  discard (indexLines items ["id"])
  discard (indexLines items ["kind","person","recipient","channel","language"])
  let mut proofs : Std.HashSet String := {}
  let mut result := #[]
  for i in items do
    let sent ← nat i "sent"
    let kind ← payText i "kind"
    let who ← payText i "person"
    let template ← payText i "template"
    let fields ← reportFields kind
    for k in ["address","channel","recipient"] do discard (payText i k)
    let layout := catalog.getD [template] Json.null
    let auth := grants.getD [← payText i "authority"] Json.null
    let history ← opt i "history" ([] : List Json)
    ensure ((← nat i "attempt") == history.length + 1) "reportAttempt"
    let mut last := approved
    let mut previous := ""
    for (h,n) in history.zipIdx do
      let atDay ← nat h "sent"
      let back ← nat h "returnedOn"
      let old := grants.getD [← payText h "authority"] Json.null
      ensure ((← nat h "attempt") == n+1 && (← str h "previous") == previous &&
        (← str h "status") == "returned" && civilStamp atDay && civilStamp back &&
        last ≤ atDay && atDay ≤ back && back ≤ sent) "reportHistory"
      ensure (["kind","person","language","recipient"].all (fun k => old.getObjValD k == i.getObjValD k) &&
        ["recipient","channel","address"].all (fun k => old.getObjValD k == h.getObjValD k) &&
        (← deliveryActive old atDay) && (← deliveryActive layout atDay)) "invalidMandate"
      for k in ["sentReceipt","receipt"] do
        let ref ← payText h k
        ensure (!proofs.contains ref) "reusedReceipt"
        proofs := proofs.insert ref
      previous ← payText h "receipt"
      last := back
    ensure (civilStamp sent && approved ≤ sent &&
      (if kind == "sheet" then who == "*" else slips.any (fun r => r.getObjValD "person" == toJson who)))
      "releaseScope"
    let required ← field layout "required" (α := List String)
    ensure (["ru","kk"].contains (← str i "language") && (← nat i "edition") > 0 &&
      ["kind","language","edition"].all (fun k => i.getObjValD k == layout.getObjValD k) &&
      !required.isEmpty && required.eraseDups == required && required.all fields.contains && (← deliveryActive layout sent)) "invalidLayout"
    ensure (["kind","person","recipient","channel","address","language"].all
      (fun k => i.getObjValD k == auth.getObjValD k) && (← deliveryActive auth sent)) "invalidMandate"
    let item := i.mergeObj (obj [("archive",toJson archive),("fields",toJson fields),
      ("run",a.getObjValD "run"),("version",a.getObjValD "version")])
    result := result.push item
  return (a.setObjVal! "items" (toJson result)).mergeObj (obj [("route",toJson "payslip"),
    ("templates",toJson (catalog.keys.map (·.headD "")))])

private def checkPlan (dispatch policy : Json) : R Unit := do
  let issue ← policy.getObjVal? "reportIssue"
  let latest := issue.getObjValD "latest"
  ensure (["organization","month","run","version","archive","snapshot","release","revision"].all
    (fun k => has latest k && latest.getObjValD k == dispatch.getObjValD k)) "obsoleteReport"
  ensure (["catalog","mandates"].all (fun k => issue.getObjValD k == dispatch.getObjValD k)) "reportPolicy"
  let keys := ["kind","person","recipient","language"]
  let mut prior ← indexLines (← rows issue "prior") keys
  let revoked ← indexLines (← opt policy "reportRevocations" ([] : List Json)) ["authority"]
  for item in ← rows dispatch "items" do
    let key ← keys.mapM (payText item)
    let history ← opt item "history" ([] : List Json)
    if let some old := prior[key]? then
      ensure (!history.isEmpty && history == (← rows old "history")) "attemptReplay"
    else ensure history.isEmpty "missingReturns"
    prior := prior.erase key
    for event in item :: history do
      if let some stop := revoked[[← payText event "authority"]]? then
        let cutoff ← nat stop "revokedOn"
        ensure (civilStamp cutoff && (← nat event "sent") < cutoff) "revokedDispatch"
  ensure prior.isEmpty "extraReturns"

def reportPreflight (j : Json) : R Json := do
  let trust := j.getObjValD "trust"
  let registry := trust.getObjValD "registry"
  let policy := registry.getObjValD "policy"
  let d := j.getObjValD "dispatch"
  let today ← nat trust "asOf"
  ensure (civilStamp today && (← nat registry "asOf") == today &&
    (← str registry "environment") == "production" &&
    (← str policy "reportPin") == (← str j "reportPin")) "reportRegistry"
  checkPlan d policy
  for item in ← rows d "items" do
    ensure ((← nat item "sent") == today) "reportDispatchDate"
  return obj [("ready",toJson true)]

-- The independent send ledger and the signed receipt are different evidence.
private def checkIssue (dispatch response policy : Json) : R Unit := do
  let issue ← policy.getObjVal? "reportIssue"
  checkPlan dispatch policy
  let sends ← rows issue "dispatches"
  let items ← rows dispatch "items"
  ensure (sends.length == items.length) "dispatchCoverage"
  let answers ← indexLines (← rows response "answers") ["id"]
  let mut refs : Std.HashSet String := {}
  for a in ← rows response "answers" do
    refs := refs.insert (← payText a "receipt")
  for send in sends, item in items do
    ensure (send.getObjValD "item" == item) "differentDispatch"
    let mut previous := ""
    for h in ← opt item "history" ([] : List Json) do
      for k in ["sentReceipt","receipt"] do
        let ref ← payText h k
        ensure (!refs.contains ref) "reusedReceipt"
        refs := refs.insert ref
      previous ← payText h "receipt"
    let ref ← payText send "sentReceipt"
    let some ack := answers[[← payText item "id"]]? | throw "missingReceipt"
    ensure (!refs.contains ref && (← str send "previous") == previous &&
      (← opt send "status" "sent") == "sent" &&
      ack.getObjValD "sentReceipt" == toJson ref) "dispatchReceipt"
    refs := refs.insert ref

-- The signature authenticates the answer, not the contents of the delivered files.
def reportDelivery (j : Json) (historicalReplay : Bool := false) : R Json := do
  let dispatch ← j.getObjVal? "dispatch"
  let proof ← j.getObjVal? "proof"
  let response ← j.getObjVal? "response"
  let context ← j.getObjVal? "trust"
  let policy := (context.getObjValD "registry").getObjValD "policy"
  let pin ← payText j "reportPin"
  let scope := obj (["organization","month","snapshot","release","revision"].map
    (fun k => (k,dispatch.getObjValD k)))
  let base ← deliveryCheck j
  let mut issues := (← rows base "issues").toArray
  if !Transport.lowerHex pin || policy.getObjValD "reportPin" != toJson pin ||
      !signedGrant context response scope "delivery" "gateway" (← payText j "manifest") then
    issues := issues.push (flagRow "V019" "untrustedRelease")
  let items ← rows dispatch "items"
  let files ← field proof "artifacts" (α := Array String)
  if dispatch != proof.getObjValD "expected" || files.size != items.length then
    issues := issues.push (flagRow "V018" "archiveMismatch")
  -- The trusted registry can record a revocation after the archive was sealed.
  let revocations ← indexLines (← opt policy "reportRevocations" ([] : List Json)) ["authority"]
  let answers ← indexLines (← rows response "answers") ["id"]
  let grants ← indexLines (← rows dispatch "mandates") ["id"]
  for (item,i) in items.zipIdx do
    let id ← payText item "id"
    let attrs := [("id",toJson id)]
    if files[i]? != some (← payText item "digest") then
      issues := issues.push (flagRow "V018" "fileMismatch" attrs)
    let some ack := answers[[id]]? | continue
    let auth := grants.getD [← payText item "authority"] Json.null
    let day ← opt ack "receivedOn" 0
    if !["kind","person","address","language","edition","archive","run","version","attempt"].all
        (fun k => has item k && item.getObjValD k == ack.getObjValD k) then
      issues := issues.push (flagRow "V019" "wrongReport" attrs)
    if let some revoked := revocations[[← payText item "authority"]]? then
      let cutoff ← nat revoked "revokedOn"
      ensure (civilStamp cutoff) "revocationDate"
      if day ≥ cutoff then
        issues := issues.push (flagRow "V019" "revokedBeforeReceipt" attrs)
    if !civilStamp day || day < (← nat item "sent") || day > (← nat response "signedOn") ||
        !(← deliveryActive auth day) then
      issues := issues.push (flagRow "V019" "receiptDate" attrs)
  -- A legacy P53 transcript can be reproduced, but cannot pass the P82 gate.
  let strict := !historicalReplay || has policy "reportIssue"
  if strict then
    if let .error code := checkIssue dispatch response policy then
      issues := issues.push (flagRow "V019" code)
  let outcome := (base.mergeObj (resultOf issues)).setObjVal! "issued" (toJson issues.isEmpty)
  if strict then return outcome.setObjVal! "issueVerified" (toJson issues.isEmpty)
  return outcome

end Payroll.Domain
