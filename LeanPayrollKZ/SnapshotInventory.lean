import LeanPayrollKZ.Assurance

namespace Payroll.Domain
open Lean

def assignmentKeys := ["person","contract","department"]

def inventoryIndex (bucket : String) (items : List Json) :
    R (Std.TreeMap (List String) Json) := do
  let mut result := ({} : Std.TreeMap (List String) Json)
  for item in items do
    let mut key ← (match bucket with
      | "payroll" | "staff" | "average" => assignmentKeys
      | "t13" => ["person","contract","shift"]
      | _ => ["id"]).mapM (payText item)
    if bucket == "average" then key := key ++ [toString (← nat item "month")]
    if bucket == "t13" then
      key := key ++ [toString (← nat item "date"), toString (← nat item "start")]
    ensure (!result.contains key) "duplicateInventoryKey"
    result := result.insert key item
  return result

-- Mapping is part of the custodian-signed inventory at acceptance. Only
-- identity fields may change. In particular, no link can rewrite the value.
private def carryRows (prior c : Json) : R (List Json) := do
  let old ← inventoryIndex "balances" (← rows prior "balances")
  if (← payText prior "release") == (← payText c "release") &&
      (← payText prior "base") == (← payText c "base") && !has prior "mapping" then
    return old.values
  let m := prior.getObjValD "mapping"
  ensure m.getObj?.isOk "mappingRequired"
  discard (payText m "decision")
  for (fromKey,toKey,k) in [("fromBase","toBase","base"),("fromRelease","toRelease","release")] do
    ensure ((← payText m fromKey) == (← payText prior k) &&
      (← payText m toKey) == (← payText c k)) "mappingScope"
  let current ← inventoryIndex "balances" (← rows c "balances")
  let links ← rows m "links"
  ensure (!links.isEmpty && links.length == old.size && links.length == current.size) "mappingCoverage"
  let keys := assignmentKeys ++ ["account","id"]
  let mut seen : Std.HashSet String := {}
  let mut mapped := #[]
  for link in links do
    let a := link.getObjValD "old"
    let b := link.getObjValD "new"
    let id ← payText a "id"
    let some line := old[[id]]? | throw "unknownOldKey"
    let some next := current[[← payText b "id"]]? | throw "unknownNewKey"
    ensure (!seen.contains id && (← a.getObj?).size == keys.length &&
      (← b.getObj?).size == keys.length) "ambiguousMapping"
    seen := seen.insert id
    for k in keys do
      ensure ((← payText a k) == (← payText line k) &&
        (← payText b k) == (← payText next k)) "mappingIdentity"
    mapped := mapped.push (line.mergeObj b)
  return mapped.toList

-- The opening of January 2023 includes the twelve months of 2022.
-- One explicit row per assignment and month, even before the hire.
private def primaryRows (c : Json) (ym staffCount : Nat) : R Unit := do
  let history ← rows c "average"
  ensure (history.length == staffCount * 12) "averageCoverage"
  for r in history do
    let m ← nat r "month"
    ensure (evidenceDate (m*100+1) && m ≥ ym-100 && m < ym) "averageMonth"
    let money : Int ← field r "earnings"
    let minutes ← nat r "minutes"
    if minutes == 0 || money == 0 then discard (payText r "reason")
  let registers ← inventoryIndex "registers" (← rows c "registers")
  let orders ← rows c "orders"
  ensure (orders.length == registers.size) "orderCoverage"
  let mut seen : Std.HashSet String := {}
  for line in orders do
    let id ← payText line "register"
    let some r := registers[[id]]? | throw "unknownRegister"
    let date ← nat line "date"
    ensure (!seen.contains id && validDate date && date/100 == ym &&
      (assignmentKeys ++ ["document","value"]).all
        (fun k => line.getObjValD k == r.getObjValD k)) "orderMismatch"
    seen := seen.insert id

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
  let mut accrued : Std.TreeMap (List String) Int := {}
  for line in ← rows c "registers" do
    let k ← assignmentKeys.mapM (payText line)
    ensure (payroll.contains k) "orphanAccrual"
    accrued := accrued.insert k (accrued.getD k 0 + (← field line "value" : Int))
  for (k,row) in payroll do
    let gross : Int ← field row "gross"
    let explicitZero := (staff.getD k Json.null).getObjValD "status" == toJson "zero"
    if accrued.getD k 0 != gross || (!explicitZero && !accrued.contains k) then
      issues := issues.push (flagRow "F059" "registerMismatch" [("key",toJson k),
        ("gross",toJson gross),("registered",toJson accrued[k]?)])
  let prior := c.getObjValD "previous"
  let prev ← nat prior "month"
  ensure (evidenceDate (prev*100+1) && anniversary (prev*100+1) 1 == ym*100+1 &&
    (← nat prior "revision") > 0 && (← payText prior "organization") == (← payText c "organization") &&
    (← payText prior "snapshot") != (← payText c "snapshot")) "priorScope"
  let closing ← inventoryIndex "balances" (← carryRows prior c)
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
  let primary := has c "average" || has c "orders"
  if primary then primaryRows c ym staff.size
  let buckets := ["staff","t13","documents","registers","movements","balances","payroll"] ++
    (if primary then ["average","orders"] else [])
  for bucket in buckets do
    let expected ← inventoryIndex bucket (← rows c bucket)
    if expected.isEmpty then discard (payText (c.getObjValD "emptyReasons") bucket)
    for r in expected.values do
      for f in ["base","month","snapshot","release","organization","revision"] do
        if bucket == "average" && f == "month" then continue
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
  return obj [("matched",toJson issues.isEmpty),("issues",toJson issues),("counts",counts),
    ("primaryCompared",toJson primary)]

end Payroll.Domain
