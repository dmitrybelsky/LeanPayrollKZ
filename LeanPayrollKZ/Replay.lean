import LeanPayrollKZ.RuleInput
namespace Payroll.Domain
open Lean

private def keysOf (j : Json) : R (List String) := do
  return (← j.getObj?).fold (fun keys k _ => k::keys) []

private def validateEdit (e : Json) : R Unit := do
  for k in ["id","reason"] do ensure (!(← str e k).trim.isEmpty)
  let keys := ((← keysOf e).filter fun k => k != "id" && k != "reason").mergeSort (· ≤ ·)
  match keys with
  | ["shifts"] => discard (rows e "shifts")
  | ["amount","month"] | ["amount","month","segmentStart"] | ["month","serviceAmount"] =>
    for k in keys do ensure ((← field e k : Int) != 0)
  | ["funds","month"] | ["month","serviceDecision"] =>
    discard (nat e "month")
    let service := has e "serviceDecision"
    let fields ← keysOf (e.getObjValD (if service then "serviceDecision" else "funds"))
    ensure (!fields.isEmpty)
    if service then ensure (fields.contains "facts" &&
      fields.all ["facts","review","independent","socialLimit"].contains)
  | _ => throw "invalidInput"

private def withoutApproval (p : Json) : R Json := do
  return obj ((← p.getObj?).fold (fun xs k v => if k == "overtimeApproval" then xs else (k,v)::xs) [])

private def taxEdit (p m e : Json) : R Json := do
  if has e "funds" then
    ensure (has m "segments") "invalidCorrection"
    return m.setObjVal! "funds" (e.getObjValD "funds")
  if has e "serviceDecision" || has e "serviceAmount" then
    ensure (has m "services") "invalidCorrection"
    let services ← m.getObjVal? "services"
    let fee : Int ← field services "fee"
    if has e "serviceDecision" then
      return m.setObjVal! "services" ((e.getObjValD "serviceDecision").setObjVal! "fee" (toJson fee))
    let amount := fee+(← field e "serviceAmount" : Int)
    ensure (amount > 0) "invalidCorrection"
    return m.setObjVal! "services" (services.setObjVal! "fee" (toJson amount))
  ensure (!has p "source") "sourceConflict"
  let amount : Int ← field e "amount"
  let mut result := m
  if has m "segments" || has e "segmentStart" then
    let mut found := false
    let mut parts := #[]
    for part in ← opt m "segments" ([] : List Json) do
      if part.getObjValD "start" == e.getObjValD "segmentStart" then
        let value := (← field part "gross" : Int)+amount
        ensure (value ≥ 0 && !found) "invalidCorrection"
        found := true
        parts := parts.push (part.setObjVal! "gross" (toJson value))
      else parts := parts.push part
    ensure found "invalidCorrection"
    result := m.setObjVal! "segments" (toJson parts)
  let gross := (← field m "gross" : Int)+amount
  ensure (gross ≥ 0) "negativeGross"
  return result.setObjVal! "gross" (toJson gross)

private def applyEdit (p e : Json) : R Json := do
  let tax := p.getObjValD "mode" == toJson "taxes"
  if has e "shifts" then
    ensure (!tax) "invalidCorrection"
    let shifts ← e.getObjVal? "shifts"
    if shifts == p.getObjValD "shifts" then return p
    return (← withoutApproval p).setObjVal! "shifts" shifts
  ensure (tax || (has e "amount" && !has e "segmentStart")) "invalidCorrection"
  let mut found := false
  let mut months := #[]
  for m in ← rows p "months" do
    if m.getObjValD "month" != e.getObjValD "month" then
      months := months.push m
      continue
    found := true
    if tax then months := months.push (← taxEdit p m e)
    else
      let n := (← opt m "adjustment" (0:Int))+(← field e "amount" : Int)
      months := months.push (m.setObjVal! "adjustment" (toJson n))
  ensure found "invalidInput"
  let updated := p.setObjVal! "months" (toJson months)
  if !tax && has (p.getObjValD "overtimeApproval") "snapshot" then withoutApproval updated
  else return updated

private def slipFields (m : Json) : R Json := do
  let slip ← m.getObjVal? "slip"
  if !has m "oppv" then return slip
  return slip.mergeObj (obj [("oppv",m.getObjValD "oppv"),("additional",m.getObjValD "additional"),
    ("service_so",toJson (← opt (m.getObjValD "services") "so" (0:Int))),
    ("single_due",toJson (← opt (m.getObjValD "single") "due" (0:Int)))])

private def diffFields (old new : Json) : Nat → R Json
  | 0 => throw "invalidInput"
  | n+1 => do
    let mut fields := []
    for k in ← keysOf new do
      let a := old.getObjValD k
      let b := new.getObjValD k
      let mut v := b
      if k != "period" then
        if let (.ok x,.ok y) := (a.getInt?,b.getInt?) then v := toJson (y-x)
        else if a.getObj?.isOk && b.getObj?.isOk then v ← diffFields a b n
      fields := (k,v)::fields
    return obj fields

private def version (p e prior result : Json) : R Json := do
  let mut changes := #[]
  let mut quarters := []
  for a in ← rows prior "months", b in ← rows result "months" do
    let before ← slipFields a
    let after ← slipFields b
    changes := changes.push (← diffFields before after 32)
    if before != after then
      let period ← str after "period"
      let some month := (period.drop 5).toNat? | throw "invalidPeriod"
      quarters := (period.take 4 ++ "-Q" ++ toString ((month-1)/3+1))::quarters
  return obj [("input",p),("result",result),("id",e.getObjValD "id"),("reason",e.getObjValD "reason"),
    ("changes",toJson changes),("quarters",toJson (quarters.eraseDups.mergeSort (· ≤ ·)))]

def replayLedger (evaluate : Json → Json) (j : Json) : R Json := do
  ensure ((← keysOf j).length == 3)
  let mut p ← j.getObjVal? "original"
  ensure (["period","taxes"].contains (← str p "mode"))
  let edits ← rows j "corrections"
  let mut result := evaluate p
  if has result "error" then return result
  let mut versions := #[← version p Json.null result result]
  let mut seen : Std.HashMap String Json := {}
  let mut duplicates := #[]
  for e in edits do
    let .ok _ := validateEdit e | throw "invalidInput"
    let id ← str e "id"
    if let some prior := seen[id]? then
      ensure (prior == e) "conflictingId"
      duplicates := duplicates.push id
      continue
    seen := seen.insert id e
    p ← applyEdit p e
    let next := evaluate p
    if has next "error" then return next
    versions := versions.push (← version p e result next)
    result := next
  return obj [("versions",toJson versions),("duplicates",toJson duplicates)]
end Payroll.Domain
