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
    ensure (civilStamp sent && approved ≤ sent && (← nat i "attempt") > 0 &&
      (if kind == "sheet" then who == "*" else slips.any (fun r => r.getObjValD "person" == toJson who)))
      "releaseScope"
    let required ← field layout "required" (α := List String)
    ensure (["ru","kk"].contains (← str i "language") && (← nat i "edition") > 0 &&
      ["kind","language","edition"].all (fun k => i.getObjValD k == layout.getObjValD k) &&
      !required.isEmpty && required.all fields.contains && (← deliveryActive layout sent)) "invalidLayout"
    ensure (["kind","person","recipient","channel","address","language"].all
      (fun k => i.getObjValD k == auth.getObjValD k) && (← deliveryActive auth sent)) "invalidMandate"
    let item := i.mergeObj (obj [("archive",toJson archive),("fields",toJson fields),
      ("run",a.getObjValD "run"),("version",a.getObjValD "version")])
    result := result.push item
  return (a.setObjVal! "items" (toJson result)).mergeObj (obj [("route",toJson "payslip"),
    ("templates",toJson (catalog.keys.map (·.headD "")))])

-- The signature authenticates the answer, not the contents of the delivered files.
def reportDelivery (j : Json) : R Json := do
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
  return (base.mergeObj (resultOf issues)).setObjVal! "issued" (toJson issues.isEmpty)

end Payroll.Domain
