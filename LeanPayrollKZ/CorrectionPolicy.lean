import LeanPayrollKZ.FilingWindow
import LeanPayrollKZ.Recognition
import LeanPayrollKZ.Execution

namespace Payroll.Domain
open Lean

-- A correction is effective only after the payment day. Preserve input order on ties.
def fundProjection (j : Json) : R Json := do
  let mut edits : Std.HashMap (String × String) (Array (Nat × String × Json)) := {}
  let mut previous := 0
  for v in ← rows j "versions" do
    let d ← nat v "date"
    ensure (previous ≤ d) "correctionOrder"
    previous := d
    for c in ← rows v "changes" do
      let k := (← str v "person", ← str c "period")
      edits := edits.insert k ((edits.getD k #[]).push (d,← str v "id",c))
  let events ← rows j "events"
  let mut counts : Std.HashMap (String × String × String) Nat := {}
  for e in events do
    if ["payment","return"].contains (← str e "kind") then
      for kind in ["*",← opt e "incomeType" ""] do
        let k := (← str e "person", ← str e "period",kind)
        counts := counts.insert k (counts.getD k 0 + 1)
  let mut result := #[]
  let mut log := #[]
  for e in events do
    let mut current := e
    if (← str e "kind") == "payment" then
      let name ← str e "person"
      let p ← str e "period"
      let d ← nat e "date"
      let kind ← opt e "incomeType" ""
      let only := counts.getD (name,p,"*") 0 == 1
      let separate := ["wage","contract"].contains kind && counts.getD (name,p,kind) 0 == 1
      let changes := (edits.getD (name,p) #[]).filter (·.1 > d)
      if (only || separate) && !changes.isEmpty then
        let some a := changes[0]? | throw "missingChange"
        let some b := changes.back? | throw "missingChange"
        let r ← restatePayment (obj [("event",e),("before",a.2.2.getObjValD "before"),
          ("after",b.2.2.getObjValD "after"),("only",toJson only),("separate",toJson separate)])
        current := r.getObjValD "event"
        if has r "log" then
          log := log.push ((r.getObjValD "log").mergeObj (obj [("payment",e.getObjValD "id"),
            ("corrections",toJson (changes.map (·.2.1)))]))
    result := result.push current
  return obj [("events",toJson result),("log",toJson log)]


def reversePermission (j : Json) : R Json := do
  let target ← payText j "target"
  let d ← nat j "date"
  let reversed : List String ← opt j "reversed" []
  ensure (!reversed.contains target) "alreadyReversed"
  ensure (validDate d && monthKey (d/100) > (← str j "closed") && d ≥ (← nat j "asOf")) "closedDocument"
  let active := (← rows j "active").filter fun e => !reversed.contains ((str e "id").toOption.getD "")
  let some item := active.find? (fun e => e.getObjValD "id" == toJson target) | throw "unknownReversal"
  if !(has item "kind") then
    ensure (!has j "mistakenImport") "journalRequest"
    let date ← nat item "date"
    let mut found := false
    for e in active do
      if e == item then found := true
      else if !has e "kind" && e.getObjValD "person" == item.getObjValD "person" then
        let other ← nat e "date"
        ensure (other < date || (other == date && !found)) "reverseLaterFirst"
    return obj [("bank",toJson false)]
  for e in active do
    for c in ← opt e "recover" ([] : List Json) do
      ensure (c.getObjValD "payment" != toJson target) "leaveRecoveryDependency"
  ensure (has j "mistakenImport") "bankReversalEvidence"
  ensure (["payment","return"].contains (← str item "kind") &&
    !active.any (fun e => e.getObjValD "reference" == toJson target)) "reverseDependency"
  return obj [("bank",toJson true),("original",item)]


private def withBalance (r : Json) (sent : Int) : R Json := do
  let x := r.setObjVal! "remitted" (toJson sent)
  if r.getObjValD "ipn" == Json.null then
    return (x.setObjVal! "outstanding" Json.null).setObjVal! "excess" Json.null
  let diff := (← field r "ipn" : Int) - sent
  return (x.setObjVal! "outstanding" (toJson diff.toNat)).setObjVal! "excess" (toJson (-diff).toNat)

def ipnReconcile (j : Json) : R Json := do
  let mut cash ← j.getObjVal? "cash"
  let mut dates ← j.getObjVal? "remittedByDate"
  let mut recognizedRows ← j.getObjVal? "recognized"
  let mut warnings : List String ← field j "warnings"
  let mut posted := Std.HashMap.emptyWithCapacity (α := String × Bool) (β := Json × Json × String × Json)
  for item in ← rows j "items" do
    if (← str item "fund") != "ipn" then continue
    let k := monthKey (← nat item "month")
    for e in ← rows item "events" do
      let kind ← str e "kind"
      let id ← str e "id"
      if id.startsWith "remit/" || kind.startsWith "penalty" then continue
      ensure (!id.trim.isEmpty && id.trim == id && ["pay","refund","offsetIn","offsetOut"].contains kind)
      -- A transfer has two legitimate sides under the same identifier.
      let key := (id,kind == "offsetOut")
      let signature := (item.getObjValD "person",item.getObjValD "period",k,e)
      if let some previous := posted[key]? then
        ensure (previous == signature) "duplicateRemittance"
        continue
      posted := posted.insert key signature
      let n ← nat e "amount"
      if kind == "pay" then
        let m := monthKey ((← nat e "date")/100)
        dates := dates.setObjVal! m (toJson ((← opt dates m 0) + n))
      if has cash k then
        let old := cash.getObjValD k
        let delta := if ["refund","offsetOut"].contains kind then -(n:Int) else (n:Int)
        cash := cash.setObjVal! k (← withBalance old ((← field old "remitted" : Int) + delta))
  for (k,r) in (← cash.getObj?).fold (fun acc k v => (k,v)::acc) [] do
    if (← field r "remitted" : Int) != 0 && !has recognizedRows k then
      recognizedRows := recognizedRows.setObjVal! k (obj [("ipn",toJson 0),("opv",toJson 0),("paidIncome",toJson 0)])
  if (← rows j "journal").any (fun e => e.getObjValD "treatment" == toJson "original") then
    warnings := warnings.filter (· != "remittanceReview")
  for (k,r) in (← recognizedRows.getObj?).fold (fun acc k v => (k,v)::acc) [] do
    let next ← withBalance r (← field (cash.getObjValD k) "remitted")
    if next.getObjValD "excess" != Json.null && (next.getObjValD "excess").getNat?.toOption.getD 0 > 0 &&
        !warnings.contains "remittanceReview" then warnings := warnings ++ ["remittanceReview"]
    recognizedRows := recognizedRows.setObjVal! k next
  return obj [("cash",cash),("recognized",recognizedRows),("remittedByDate",dates),("warnings",toJson warnings)]


def correctGross (j : Json) : R Json := do
  let d ← nat j "date"
  let m ← nat j "month"
  let amount : Int ← field j "amount"
  ensure (amount != 0 && validDate d) "invalidCorrection"
  let mut result := #[]
  let mut found := false
  for row in ← rows j "months" do
    if (← nat row "month") != m then result := result.push row
    else
      ensure (!found && has row "gross" && !has row "segments") "replaceLedgerRequired"
      ensure (m ≤ d/100) "futureCorrection"
      found := true
      let newGross := Int.ofNat (← nat row "gross") + amount
      ensure (newGross ≥ 0) "negativeGross"
      result := result.push (row.setObjVal! "gross" (toJson newGross))
  ensure found "replaceLedgerRequired"
  return toJson result

end Payroll.Domain
