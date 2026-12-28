import LeanPayrollKZ.Execution
import LeanPayrollKZ.ExchangeRows

namespace Payroll.Domain
open Lean

-- Separate identity from a reusable display number. Test retention at assignment,
-- even if both employment records have since moved to the archive.
def numberIssues (j : Json) : R (Array Json) := do
  let policy := j.getObjValD "personnelPolicy"
  let today ← nat j "asOf"
  let hold ← if has policy "numberHoldDays" then do
      discard (payText policy "decision")
      pure (some (← nat policy "numberHoldDays"))
    else pure none
  let mut profiles : Std.HashMap String String := {}
  for p in ← rows j "people" do
    if (payText p "number").isOk then
      profiles := profiles.insert (← payText p "id") (← payText p "number")
  let mut assigned : Std.HashMap (String × String) String := {}
  let archive ← rows j "archive"
  let assignments ← opt j "history" (archive ++ (← rows j "active"))
  let mut exits : Std.HashSet (String × String) := {}
  for r in archive do
    exits := exits.insert (← payText r "person",← opt r "contract" "")
  let mut history : Std.HashMap String (List (String × Nat × Nat × Bool)) := {}
  let mut issues := #[]
  let mut reported : Std.HashSet (String × String) := {}
  for r in assignments do
    let id ← payText r "person"
    let job := (id, (str r "contract").toOption.getD "")
    let number ← opt r "number" (assigned.getD job (profiles.getD id ""))
    assigned := assigned.insert job number
    if number.isEmpty then continue
    ensure (number == number.trim) "invalidNumber"
    let start ← opt r "date" (← opt r "start" today)
    let last ← opt r "through" (← opt r "exit" today)
    let archived := exits.contains job
    let prior := history.getD number []
    for (owner,first,stop,old) in prior do
      if owner == id then continue
      let apart := if first ≤ start then Staff.serial start - Staff.serial stop
        else Staff.serial first - Staff.serial last
      if hold.any (fun days => apart > days) then continue
      if reported.contains job then break
      reported := reported.insert job
      let code := if old || archived then "archivedPersonnelNumber" else "duplicatePersonnelNumber"
      issues := issues.push (flagRow "ZU12" code [("person",toJson id),
        ("contract",r.getObjValD "contract"),("date",toJson (max first start))])
      break
    history := history.insert number ((id,start,last,archived)::prior)
  return issues

def checkHandover (j order : Json) : R (Option Json) := do
  let id := order.getObjValD "handover"
  let p := j.getObjValD "personnelPolicy"
  let issue := fun code => flagRow "ZU23" code [("person",order.getObjValD "person"),
    ("contract",order.getObjValD "contract"),("document",order.getObjValD "id")]
  if !(payText order "handover").isOk then return some (issue "handoverRequired")
  if !has p "signers" && !has j "handovers" then return none
  let acts := (← opt j "handovers" ([] : List Json)).filter (fun a => a.getObjValD "id" == id)
  let signers ← opt p "signers" ([] : List String)
  let a := acts.headD Json.null
  if acts.length != 1 || a.getObjValD "organization" != j.getObjValD "organization" ||
      a.getObjValD "order" != order.getObjValD "id" || a.getObjValD "balance" != toJson 0 ||
      !(payText a "signer").toOption.any signers.contains ||
      ["person","contract","date"].any (fun k => a.getObjValD k != order.getObjValD k) then
    return some (issue "handoverMismatch")
  return none

private def fileIndex (files : List Json) : R (Std.TreeMap (List String) String) := do
  let mut ix := ({} : Std.TreeMap (List String) String)
  for f in files do
    let key ← ["person","contract","id"].mapM (payText f)
    let hash ← payText f "sha256"
    ensure (!ix.contains key && Transport.lowerHex hash) "caseFileKey"
    ix := ix.insert key hash
  return ix

-- The HR adapter supplies the effective order journal. Each exit archives only
-- its contract. A later hire must restore all earlier contracts of this person.
def caseFileIssues (j : Json) : R (Array Json) := do
  let p := j.getObjValD "personnelPolicy"
  if !has p "files" && !has j "fileChecks" then return #[]
  let files ← opt p "files" ([] : List Json)
  let checks ← opt j "fileChecks" ([] : List Json)
  let today ← nat j "asOf"
  let mut grouped : Std.HashMap (String × String) (List Json) := {}
  let mut closed : Std.HashMap String (List Json) := {}
  let mut records : Std.HashMap String (List Json) := {}
  let mut issues := #[]
  let issue := fun r => flagRow "F081" "caseFileMismatch"
    [("person",Json.getObjValD r "person"),("contract",r.getObjValD "contract"),
     ("document",r.getObjValD "id")]
  for f in files do
    let k := (← payText f "person", ← payText f "contract")
    grouped := grouped.insert k (f :: grouped.getD k [])
  for c in checks do
    let id ← payText c "order"
    records := records.insert id (c :: records.getD id [])
  for o in ← rows j "orders" do
    if (← nat o "date") > today then continue
    let kind ← payText o "kind"
    if kind == "transfer" then continue
    let person ← payText o "person"
    let contract ← payText o "contract"
    let id ← payText o "id"
    let own := grouped.getD (person,contract) []
    let prior := closed.getD person []
    if kind == "hire" && prior.isEmpty then
      if own.isEmpty || !(fileIndex own).isOk then issues := issues.push (issue o)
      continue
    let expected := if kind == "exit" then own else own ++ prior
    let hits := records.getD id []
    records := records.erase id
    let c := hits.headD Json.null
    let index := (fileIndex expected).toOption
    let actual := (rows c "files" >>= fileIndex).toOption
    if own.isEmpty || hits.length != 1 || c.getObjValD "person" != toJson person ||
        c.getObjValD "contract" != toJson contract || index.isNone ||
        index.map (·.toList) != actual.map (·.toList) then
      issues := issues.push (issue o)
    if kind == "exit" then closed := closed.insert person (own ++ prior)
  for (_,extra) in records do issues := issues.push (issue (extra.headD Json.null))
  return issues


-- Compare the entire employment interval with the union of dated entries.
-- A mid-interval change may be contiguous, but not ambiguous.
def classificationIssues (j : Json) : R (Array Json) := do
  let p := j.getObjValD "personnelPolicy"
  let fields ← opt p "requiredFields" ([] : List String)
  let values ← opt p "classifiers" ([] : List Json)
  let mut index : Std.HashMap (String × String) (List (Nat × Nat)) := {}
  let mut keys : List String := []
  for c in values do
    let k ← payText c "field"
    let key := (k,← payText c "value")
    let a ← Staff.dateField c "start"
    let b ← Staff.dateField c "end"
    ensure (a ≤ b) "classifierDates"
    if !keys.contains k then keys := k :: keys
    index := index.insert key ((a,b) :: index.getD key [])
  let mut people : Std.HashMap String Json := {}
  for v in ← rows j "people" do people := people.insert (← payText v "id") v
  let mut issues := #[]
  for r in ← opt j "history" ([] : List Json) do
    let who ← payText r "person"
    let v := people.getD who Json.null
    let first ← nat r "date"
    let last ← nat r "through"
    let problem := fun rule code k => flagRow rule code [("person",toJson who),
      ("contract",r.getObjValD "contract"),("field",toJson (k : String)),("document",r.getObjValD "id")]
    for k in fields do
      let rule := match k with
        | "birth" => "ZU03" | "iin" => "ZU04" | "sex" => "ZU05"
        | "citizenship" => "ZU06" | "identity" => "ZU07" | _ => "C016"
      let valid := if k == "birth" then (Staff.dateField v k).toOption.any (· ≤ first)
        else (payText v k).isOk
      if !valid then issues := issues.push (problem rule "missingPersonnelField" k)
      else if k == "identity" && (Staff.dateField v "identityUntil").toOption.getD 0 < last then
        issues := issues.push (problem rule "expiredIdentity" k)
    for k in keys do
      let src := if ["sex","citizenship"].contains k then v else r
      let value := (payText src k).toOption.getD ""
      let intervals := index.getD (k,value) []
      let mut cursor := first
      for (start,stop) in intervals.mergeSort (fun a b => a.1 ≤ b.1) do
        if stop < first || start > last then continue
        let lo := max first start
        if lo < cursor then issues := issues.push (problem "F002" "classifierOverlap" k)
        if lo > cursor then issues := issues.push (problem "F002" "classifierGap" k)
        cursor := max cursor (Staff.nextDay stop)
      if cursor ≤ last then issues := issues.push (problem "F002" "classifierGap" k)
  return issues

end Payroll.Domain
