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
  -- File names are positional. No HR identifier becomes a filesystem path.
  if has j "observedFiles" then
    let actual := j.getObjValD "observedFiles"
    let mut expected := obj []
    for f in files, i in [:files.length] do
      expected := expected.setObjVal! s!"original-{i}" (f.getObjValD "sha256")
    for check in checks, i in [:checks.length] do
      let restored ← rows check "files"
      for f in restored, n in [:restored.length] do
        expected := expected.setObjVal! s!"check-{i}-{n}" (f.getObjValD "sha256")
    if files.isEmpty || actual != expected then
      return #[flagRow "F081" "caseFileBytesMismatch"]
  let mut owners : Std.HashSet (String × String) := {}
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
    if kind == "hire" then owners := owners.insert (person,contract)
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
  for (owner,_) in grouped do
    if !owners.contains owner then issues := issues.push (flagRow "F081" "orphanCaseFile")
  for (_,extra) in records do issues := issues.push (issue (extra.headD Json.null))
  return issues


-- Re-evaluate staffing at changes of the post or its occupants, including
-- contracts already closed on the report date.
private def eventPositions (j : Json) : R (Array Json) := do
  let mut issues := #[]
  let mut periods : Std.HashMap String (List Json) := {}
  let mut jobs : Std.HashMap String (List Json) := {}
  for p in ← rows j "positions" do
    let id ← payText p "id"
    periods := periods.insert id (p :: periods.getD id [])
  for r in ← rows j "history" do
    let id ← payText r "position"
    jobs := jobs.insert id (r :: jobs.getD id [])
  for (id,lines) in jobs do
    let posts := periods.getD id []
    let mut dates : Std.TreeSet Nat := {}
    for p in posts do
      dates := dates.insert (← nat p "start") |>.insert (Staff.nextDay (← opt p "end" 20271231))
    for r in lines do dates := dates.insert (← nat r "date")
    for day in dates do
      let covers := fun (x : Json) a b =>
        (nat x a).toOption.getD 0 ≤ day && day ≤ (nat x b).toOption.getD 20271231
      let active := lines.filter (fun r => covers r "date" "through")
      if active.isEmpty then continue
      let entries := posts.filter (fun p => covers p "start" "end")
      let refs := [("position",toJson id),("date",toJson day)]
      if entries.length != 1 then
        issues := issues.push (flagRow "F002" "positionCoverage" refs)
        continue
      let post := entries.headD Json.null
      let used := (← active.mapM (nat · "fte")).sum
      if used > (← nat post "capacity") then
        issues := issues.push (flagRow "F004" "positionCapacity" refs)
      for r in active do
        let detail := refs ++ [("person",r.getObjValD "person"),("contract",r.getObjValD "contract")]
        if (← payText r "department") != (← payText post "department") then
          issues := issues.push (flagRow "F002" "positionDepartment" detail)
        if (← nat r "salary") != (← nat post "salary") && !(payText r "salaryBasis").isOk then
          issues := issues.push (flagRow "F003" "unexplainedSalary" detail)
  return issues

private def identityAt (v : Json) (first last : Nat) : R Unit := do
  let number ← payText v "identity"
  ensure (number.toList.any Char.isAlphanum)
  discard (payText v "identityKind")
  discard (payText v "identityIssuer")
  ensure ((← Staff.dateField v "identityIssued") ≤ first && last ≤ (← Staff.dateField v "identityUntil"))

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
  let strict ← opt p "eventControl" false
  if strict then issues := issues ++ (← eventPositions j)
  for r in ← opt j "history" ([] : List Json) do
    let who ← payText r "person"
    let v := people.getD who Json.null
    let first ← nat r "date"
    let last ← nat r "through"
    let problem := fun rule code k => flagRow rule code [("person",toJson who),
      ("contract",r.getObjValD "contract"),("field",toJson (k : String)),("document",r.getObjValD "id")]
    if has v "identity" && !(identityAt v first last).isOk then
      issues := issues.push (problem "ZU07" "identityEvidence" "identity")
    if strict then
      let mut cursor := first
      let mut ranges := []
      for addr in ← opt v "addresses" ([] : List Json) do
        if addr.getObjValD "kind" != toJson "primary" || !(payText addr "address").isOk then continue
        let start ← Staff.dateField addr "start"
        let stop ← Staff.optDate addr "end" 20271231
        ensure (start ≤ stop)
        if stop ≥ first && start ≤ last then ranges := (max first start,stop) :: ranges
      for (start,stop) in ranges.mergeSort (fun a b => a.1 ≤ b.1) do
        if start != cursor then issues := issues.push (problem "C008" "primaryAddress" "address")
        cursor := Staff.nextDay stop
      if cursor ≤ last then issues := issues.push (problem "C008" "primaryAddress" "address")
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

-- Credentials stay in the host. Project only approved fields, before returning
-- anything to the caller. Decision date belongs to the external access register.
def personnelView (j : Json) : R Json := do
  let grant := j.getObjValD "grant"
  let report := j.getObjValD "report"
  let org ← payText report "organization"
  let day ← nat grant "decisionDate"
  let a ← nat grant "start"
  let b ← nat grant "end"
  ensure (org == (← payText grant "organization") && validDate day &&
    validDate a && validDate b && a ≤ day && day ≤ b && day ≥ (← nat report "asOf")) "accessDenied"
  if has grant "revokedOn" then
    let revoked ← nat grant "revokedOn"
    ensure (validDate revoked && day < revoked) "accessDenied"
  let project := fun (r : Json) (fields : List String) =>
    obj ((fields.filter (has r)).map fun k => (k,r.getObjValD k))
  let role ← payText grant "role"
  let mut out := project report ["organization","asOf"]
  if role == "employee" then
    let who ← payText grant "person"
    let history ← rows report "history"
    ensure (history.any (fun r => r.getObjValD "person" == toJson who)) "accessDenied"
    for (name,fields) in [
        ("balances",["contract","kind","year","opening","accrued","remaining","used"]),
        ("notices",["schedule","ack","start"]),
        ("documents",["kind","contract","document","text","draft"]),
        ("certificates",["kind","contract","document","text","draft"]),
        ("issues",["rule","code","contract"])] do
      let owned := (← rows report name).filter (fun r => r.getObjValD "person" == toJson who)
      out := out.setObjVal! name (toJson (owned.map (project · fields)))
    return out.setObjVal! "person" (toJson who)
  ensure (["hr","payroll"].contains role) "accessDenied"
  let departments ← field grant "departments" (α := List String)
  ensure (!departments.isEmpty && departments.all (fun k => !k.trim.isEmpty)) "accessDenied"
  let mut allowedRows := #[]
  let fields := ["person","contract","department","group","position","date","through","fte"] ++
    (if role == "payroll" then ["salary","payFte","cost"] else ["grade","id"])
  for term in ← rows report "history" do
    if departments.contains (← payText term "department") then allowedRows := allowedRows.push (project term fields)
  return out.mergeObj (obj [("assignments",toJson allowedRows),("issues",toJson (#[] : Array Json))])

end Payroll.Domain
