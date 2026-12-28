import LeanPayrollKZ.Execution

namespace Payroll.Domain
open Lean

private def routeFields : String → List String
  | "bus.accounting" => ["document","debit","credit","amount"]
  | "docs.request" => ["document","person","kind"]
  | "docs.result" => ["document","decision"]
  | "minhealth" => ["person","certificate","date","end"]
  | "education" => ["person","present"]
  | "eks" => ["person","unit","position"]
  | "hcm.unit" => ["unit","parent"]
  | "hcm.schedule" | "hcm.attendance" | "hcm.time" => ["person","date","minutes"]
  | "hcm.absence" => ["person","date","kind"]
  | "sap.center" => ["center","name"]
  | "sap.order" => ["order","center"]
  | "sap.vendor" => ["person","contract","date"]
  | "sap.finance" => ["person","document","kind","amount"]
  | "meals" => ["person","date","amount"]
  | "bank" => ["document","beneficiary","amount"]
  | "bank.statement" => ["document","result","amount"]
  | "warehouse" => ["unit","headcount","gross"]
  | "enbek" => ["person","contract","action","date"]
  | _ => []

-- Rule 353, paragraphs 7–13-1. No invented deadline for supplemental leave data.
private def enbekLimit (p : Json) (week : Nat) : R Json := do
  let start ← nat p "date"
  let action ← str p "action"
  let n ← match action with
    | "hire" => pure 5
    | "terminate" => pure 3
    | "amend" | "extend" => pure 15
    | "correct" => pure 30
    | "reinstate" => pure 10
    | "careLeave" | "maternity" | "adoption" => pure 0
    | _ => throw "payloadKind"
  if n == 0 then return Json.null
  ensure (week == 5 || week == 6) "schedule"
  let mut left := n
  for d in allDates do
    if d > start then
      let work := dayNorm d week 40 > 0
      if work || action == "amend" then left := left - 1
      if left == 0 && work then return toJson d
  throw "calendarBeyondHorizon"

private def checkEnum (p : Json) (k : String) (allowed : List String) : R Unit := do
  ensure (allowed.contains (← str p k)) "payloadKind"

def routeCheck (j : Json) : R Json := do
  let route ← payText j "route"
  let ym ← nat j "month"
  let keys := routeFields route
  ensure (validDate (ym*100+1) && !keys.isEmpty) "unsupportedRoute"
  if ["minhealth","education"].contains route then
    ensure (!(← opt j "basis" "").trim.isEmpty) "basisRequired"
  let mut limits := #[]
  for row in ← rows j "rows" do
    let p ← row.getObjVal? "payload"
    ensure ((← p.getObj?).size == keys.length && keys.all (has p)) "payloadFields"
    for k in keys do
      match k with
      | "date" =>
        let d ← nat p k
        ensure (validDate d && d/100 == ym) "payloadDate"
      | "end" =>
        let d ← nat p k
        ensure (validDate d && d ≥ (← nat p "date")) "payloadDate"
      | "minutes" => ensure ((← nat p k) ≤ 1440) "payloadMinutes"
      | "amount" | "gross" | "headcount" => discard <| nat p k
      | "present" => discard <| field (α := Bool) p k
      | _ => discard <| payText p k
    match route with
    | "hcm.unit" => ensure ((← str p "unit") != (← str p "parent")) "unitCycle"
    | "docs.request" => checkEnum p "kind" ["application","order","trip"]
    | "docs.result" => checkEnum p "decision" ["approved","rejected"]
    | "hcm.absence" => checkEnum p "kind" ["sick","leave","trip","other"]
    | "sap.finance" => checkEnum p "kind" ["gross","withheld","paid"]
    | "bank" => ensure ((← nat p "amount") > 0) "paymentAmount"
    | "bank.statement" => checkEnum p "result" ["executed","returned","rejected"]
    | "enbek" =>
      let due ← enbekLimit p (← opt j "week" 5)
      limits := limits.push (obj [("id",row.getObjValD "id"),("due",due)])
    | _ => pure ()
  return obj [("deadlines",toJson limits)]


private def contractsByKey (j : Json) (k : String) : R (Std.TreeMap (String × String) Json) := do
  let mut index := {}
  for row in ← rows j k do
    ensure (["organization","month"].all fun key => j.getObjValD key == row.getObjValD key) "contractScope"
    let key := (← payText row "person",← payText row "contract")
    checkEnum row "state" ["active","closed"]
    ensure (!index.contains key && (← row.getObj?).size == 5) "contractConflict"
    index := index.insert key row
  return index

def enbekCompare (j : Json) : R Json := do
  let _ ← payText j "organization"
  ensure ((← str j "route") == "enbek" && validDate ((← nat j "month")*100+1)) "contractScope"
  let left ← contractsByKey j "local"
  let right ← contractsByKey j "remote"
  let mut restore := #[]
  let mut diff := #[]
  let mut keys := left
  for (k,v) in right.toList do keys := keys.insert k v
  for (k,row) in keys.toList do
    if left[k]? == right[k]? then continue
    let active := row.getObjValD "state" == toJson "active"
    let action := if left.contains k && right.contains k then "reviewTermination"
      else if !active then "reviewHistory"
      else if right.contains k then "restoreCandidate" else "confirmResubmit"
    if action == "restoreCandidate" then restore := restore.push row
    diff := diff.push (obj [("person",toJson k.1),("contract",toJson k.2),("action",toJson action)])
  return obj [("differences",toJson diff),("restore",toJson restore)]


-- Only trusted evidence from a verifier, never a signature supplied by the caller.
def signatureCheck (j : Json) : R Json := do
  let s := j.getObjValD "evidence"
  ensure (has s "id") "signatureRequired"
  let id ← payText s "id"
  let signed ← nat s "signed"
  let today ← nat j "today"
  let last ← nat s "validTo"
  let digital := signed ≥ 20260712
  let root ← opt s "rootAuthority" false
  ensure (validDate signed && validDate today && signed ≤ today && today ≤ last &&
    (← payText s "signer") == (← payText j "actor") && (← str s "method") == "eMobile" &&
    (← field s "biometric") && (← field s "certValid") && !(← field s "revoked") &&
    (← field s "authorized") && (!digital || root)) "invalidSignature"
  return obj [("id",toJson id),("law",toJson (if digital then "255" else "370"))]

end Payroll.Domain
