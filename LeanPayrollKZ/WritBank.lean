import LeanPayrollKZ.PayrollEvidence

namespace Payroll.Domain.Existing
open Lean

private def bankTime (r : Json) (key : String) (asOf : Nat) : R Nat := do
  let d ← nat r key
  let minute ← nat r "minute"
  ensure (civilStamp d && d ≤ asOf && minute < 1440) "bankDate"
  return d * 1440 + minute

private structure Transfer where
  plan : Json
  issued : Nat
  gross : Nat := 0
  returned : Nat := 0
  unresolved : Bool := false
  operations : Array Json := #[]
  deriving Inhabited

-- Only the approved instructions identify the creditor. Never infer that
-- identity or the expected amount from a statement of actual transactions.
def checkBank (j scope : Json) (orders : Array Json) (result : Json)
    (warnings : Array Json) : R (Json × Array Json) := do
  if !has j "bank" && !has scope "writBank" then return (result,warnings)
  ensure (has j "bank" && has scope "writBank") "missingBank"
  let bank := j.getObjValD "bank"
  let statement ← payText bank "statement"
  let asOf ← nat scope "asOf"
  ensure (["base","release","snapshot","organization","revision"].all
    (fun k => scope.getObjValD k == bank.getObjValD k)) "bankScope"
  let mut approved ← indexLines (← rows scope "writBank") ["transferRef"]
  let mut transfers : Std.TreeMap String Transfer := {}
  for o in orders do
    let ref ← payText o "transferRef"
    let some a := approved[[ref]]? | throw "missingBankInstruction"
    approved := approved.erase [ref]
    let issued ← bankTime a "issuedOn" asOf
    discard (payText a "recipient")
    discard (payText a "account")
    ensure ((← str a "currency") == "KZT" && (← nat a "issuedOn") / 100 ≥ (← nat o "month") &&
      a.getObjValD "order" == o.getObjValD "id" &&
      ["document","person","month"].all (fun k => a.getObjValD k == o.getObjValD k)) "bankInstruction"
    let plan := obj ([("expected",o.getObjValD "transferred"),("taken",o.getObjValD "taken"),
      ("priorUnremitted",o.getObjValD "priorUnremitted")] ++
      ["transferRef","order","document","month","person","account","recipient","currency","issuedOn","minute"].map
        (fun k => (k,a.getObjValD k)))
    transfers := transfers.insert ref {plan,issued}
  ensure (approved.isEmpty && !transfers.isEmpty) "bankInventory"
  let mut seen : Std.HashSet String := {}
  let mut originals : Std.TreeMap String (String × Nat × Nat) := {}
  let mut issues := #[]
  let mut executed := 0
  let mut unresolved := false
  let mut entries := #[]
  for line in ← rows bank "rows" do
    let time ← bankTime line "date" asOf
    entries := entries.push ((time,← payText line "id"),line)
  for ((time,id),line) in entries.toList.mergeSort (fun a b => compare a.1 b.1 != .gt) do
    let ref ← payText line "transferRef"
    let status ← payText line "status"
    let n ← nat line "amount"
    ensure (!seen.contains id) "duplicateBankOperation"
    ensure (n > 0) "bankAmount"
    seen := seen.insert id
    let some t := transfers[ref]? | throw "unexpectedBankTransfer"
    let a := t.plan
    let meta := [("transferRef",toJson ref),("operation",toJson id)]
    ensure (time ≥ t.issued) "bankBeforeInstruction"
    ensure (["executed","returned","pending","partial","rejected"].contains status) "bankStatus"
    ensure ((status == "returned") == has line "original") "bankReturn"
    if !["person","order","document","month","account","recipient","currency"].all
        (fun k => a.getObjValD k == line.getObjValD k) then
      issues := issues.push (obj (("code",toJson "wrongBeneficiaryOrWrit") :: meta))
      transfers := transfers.insert ref {t with unresolved := true}
      continue
    let fields := ["id","status","amount","date","minute"] ++ if status == "returned" then ["original"] else []
    let t := {t with operations := t.operations.push (obj (fields.map (fun k => (k,line.getObjValD k))))}
    if status == "executed" then
      originals := originals.insert id (ref,time,n)
      executed := executed + 1
      transfers := transfers.insert ref {t with gross := t.gross+n}
    else if status == "returned" then
      let original ← payText line "original"
      let some (prior,atTime,left) := originals[original]? | throw "unknownBankOriginal"
      ensure (ref == prior && time > atTime && n ≤ left) "bankReturn"
      originals := originals.insert original (ref,atTime,left-n)
      transfers := transfers.insert ref {t with returned := t.returned+n}
    else
      unresolved := true
      transfers := transfers.insert ref {t with unresolved := true}
      issues := issues.push (obj (("code",toJson status) :: meta))
  let mut details := #[]
  let mut total := 0
  let mut short := false
  let mut blocked : Std.TreeSet (String × String) := {}
  for (ref,t) in transfers do
    let a := t.plan
    let net := t.gross-t.returned
    let expected ← nat a "expected"
    let delta : Int := (net : Int)-expected
    let matched := delta == 0 && !t.unresolved
    total := total + net
    if !matched then
      blocked := blocked.insert (← str a "person",periodLabel (← nat a "month"))
    if delta != 0 then
      short := true
      issues := issues.push (obj [("code",toJson "bankAmount"),("transferRef",toJson ref),("delta",toJson delta)])
    let obligation := (← nat a "taken") + (← nat a "priorUnremitted")
    let safe := Json.obj ((← a.getObj?).erase compare "account")
    details := details.push (safe.mergeObj (obj [("gross",toJson t.gross),("returned",toJson t.returned),
      ("confirmed",toJson net),("outstanding",toJson (obligation-net)),("excess",toJson (net-obligation)),
      ("operations",toJson t.operations),("delta",toJson delta),("matched",toJson matched)]))
  let wrong := issues.any fun i => i.getObjValD "code" == toJson "wrongBeneficiaryOrWrit"
  let report := obj [("verified",toJson issues.isEmpty),("statement",toJson statement),("confirmed",toJson total),
    ("executed",toJson executed),("transfers",toJson details),("issues",toJson issues)]
  let remaining := warnings.filter fun w =>
    w.getObjValD "warning" != toJson "transferEvidenceReview" ||
    blocked.contains ((str w "person").toOption.getD "",(str w "period").toOption.getD "")
  let mut checked := result.setObjVal! "bankCheck" report
  if short || wrong then checked := checked.setObjVal! "status" (toJson "different")
  else if unresolved && (← str checked "status") == "matched" then
    checked := checked.setObjVal! "status" (toJson "review")
  return (checked,remaining)

def preserveBank (prior current : Json) : R Unit := do
  if !has prior "bank" then return
  ensure (has current "bank") "changedBankOperation"
  for (blockName,items,key) in [("bank","rows","id"), ("scope","writBank","transferRef")] do
    let newer ← indexLines (← rows (current.getObjValD blockName) items) [key]
    for r in ← rows (prior.getObjValD blockName) items do
      ensure (newer[[← payText r key]]? == some r) "changedBankOperation"

end Payroll.Domain.Existing
