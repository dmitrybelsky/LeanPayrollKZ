import LeanPayrollKZ.Assurance

namespace Payroll.Domain
open Lean

def assignmentKeys := ["person","contract","department"]

def inventoryIndex (bucket : String) (items : List Json) :
    R (Std.TreeMap (List String) Json) := do
  let mut result := ({} : Std.TreeMap (List String) Json)
  for item in items do
    let mut key ← (match bucket with
      | "payroll" | "staff" => assignmentKeys
      | "t13" => ["person","contract","shift"]
      | _ => ["id"]).mapM (payText item)
    if bucket == "t13" then
      key := key ++ [toString (← nat item "date"), toString (← nat item "start")]
    ensure (!result.contains key) "duplicateInventoryKey"
    result := result.insert key item
  return result

def inventoryCheck (j : Json) : R Json := do
  let c := j.getObjValD "control"
  let ym ← scopeMonth c
  let staff ← inventoryIndex "staff" (← rows c "staff")
  let payroll ← inventoryIndex "payroll" (← rows c "payroll")
  let docs ← inventoryIndex "documents" (← rows c "documents")
  ensure (!staff.isEmpty) "emptyStaff"
  for (k,r) in staff do
    let status ← payText r "status"
    ensure (["active","zero","exit","transfer","excluded"].contains status) "staffStatus"
    if status != "active" then discard (payText r "reason")
    if status == "transfer" then
      let dest ← payText r "toDepartment"
      let nextKey := [← payText r "person",← payText r "contract",dest]
      let date ← nat r "date"
      let some doc := docs[[← payText r "document"]]? | throw "transferDocument"
      ensure (validDate date && date/100 == ym && nextKey != k && staff.contains nextKey &&
        doc.getObjValD "deleted" == toJson false) "transferTarget"
    if status == "excluded" then ensure (!payroll.contains k) "unexpectedResult"
    if !payroll.contains k then
      ensure (["exit","transfer","excluded"].contains status) "missingResult"
    else if status == "zero" then
      ensure ((← field (payroll.getD k Json.null) "gross" (α := Int)) == 0) "notZero"
  let base ← payText c "base"
  let mut issues := #[]
  let prior := c.getObjValD "previous"
  let prev ← nat prior "month"
  ensure (evidenceDate (prev*100+1) && anniversary (prev*100+1) 1 == ym*100+1 &&
    (← nat prior "revision") > 0 && (← payText prior "organization") == (← payText c "organization") &&
    (← payText prior "snapshot") != (← payText c "snapshot")) "priorScope"
  if (← payText prior "release") != (← payText c "release") || (← payText prior "base") != base then
    discard (payText prior "mapping")
  let closing ← inventoryIndex "balances" (← rows prior "balances")
  let opening ← inventoryIndex "balances" (← rows c "balances")
  let mut changes : Std.HashMap String Int := {}
  for movement in ← rows c "movements" do
    let id ← payText movement "balance"
    let some balance := opening[[id]]? | throw "missingBalance"
    ensure (assignmentKeys.all (fun k => balance.getObjValD k == movement.getObjValD k)) "movementOwner"
    changes := changes.insert id (changes.getD id 0 + (← field movement "value" (α := Int)))
  for (key,line) in opening do
    let initial ← field line "value" (α := Int)
    let final ← field line "closing" (α := Int)
    if initial + changes.getD (key.headD "") 0 != final then
      issues := issues.push (flagRow "F059" "turnoverMismatch" [("key",toJson key)])
  for key in Std.TreeSet.ofList (closing.keys ++ opening.keys) do
    let final := closing[key]?
    let initial := opening[key]?
    if final.any (fun r => has r "closing") ||
        final.map (·.setObjVal! "closing" Json.null) != initial.map (·.setObjVal! "closing" Json.null) then
      issues := issues.push (flagRow "F052" "carryMismatch" [("key",toJson key)])
  let mut counts := obj []
  for bucket in ["staff","t13","documents","registers","movements","balances","payroll"] do
    let expected ← inventoryIndex bucket (← rows c bucket)
    if expected.isEmpty then discard (payText (c.getObjValD "emptyReasons") bucket)
    for r in expected.values do
      for f in ["base","month","snapshot","release","organization","revision"] do
        ensure (!has r f || r.getObjValD f == c.getObjValD f) "inventoryLineScope"
      if bucket == "documents" then
        ensure ((← nat r "month") == ym) "documentMonth"
        let posted ← field r "posted" (α := Bool)
        let deleted ← field r "deleted" (α := Bool)
        if !posted && !deleted then
          issues := issues.push (flagRow "ZU08" "unposted" [("document",r.getObjValD "id")])
        continue
      let key ← assignmentKeys.mapM (payText r)
      ensure (staff.contains key) "unknownAssignment"
      if bucket == "balances" then
        discard (payText r "account")
        discard (field r "value" (α := Int))
      if bucket == "payroll" then discard (field r "gross" (α := Int))
      if bucket == "t13" then
        let d ← nat r "date"
        ensure (validDate d && d/100 == ym) "timeScope"
        discard (paidSpans (← nat r "start") (← nat r "stop") (← opt r "breaks" []))
      if ["registers","movements"].contains bucket then
        let some doc := docs[[← payText r "document"]]? | throw "missingDocument"
        ensure (doc.getObjValD "deleted" == toJson false) "deletedDocument"
        discard (field r "value" (α := Int))
    counts := counts.setObjVal! bucket (toJson expected.size)
    for side in ["source","target","repeat"] do
      let x := j.getObjValD side
      ensure (sameScope c x && (← payText x "base") == base) "inventoryScope"
      let observed ← inventoryIndex bucket (← rows x bucket)
      for key in Std.TreeSet.ofList (expected.keys ++ observed.keys) do
        if expected[key]? != observed[key]? then
          let kind := if !expected.contains key then "extra" else
            if !observed.contains key then "missing" else "difference"
          issues := issues.push (flagRow "F139" kind [("side",toJson side),
            ("section",toJson bucket),("key",toJson key)])
  return obj [("matched",toJson issues.isEmpty),("issues",toJson issues),("counts",counts)]

end Payroll.Domain
