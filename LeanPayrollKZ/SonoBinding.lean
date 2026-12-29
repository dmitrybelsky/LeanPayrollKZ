import LeanPayrollKZ.SonoFormula

namespace Payroll.Domain.SonoBinding
open Lean

-- Script numbers refer only to the digest-checked v33 r142 package.
private def absentPages := [23,54,83,84,291,341,343,348,376,401,411,425,475,525,557,573,585,621,627,654]
private def fifthSlots := [159,171,172,229,245,402,550,626,672]
private def retiredTotals := [248,288,346,364,451,540]
private def duplicateSums := [(37,658),(258,623),(263,580),(287,498),(592,214)]

private def classify (entry : Json) : R Json := do
  let i ← nat entry "id"
  let page ← field (α := Bool) entry "pageExists"
  let targets ← field (α := List String) entry "sameSectionTargets"
  let missing ← field (α := List String) entry "missingOperands"
  ensure (page != absentPages.contains i) "pageInventoryChanged"
  if let some (_,other) := duplicateSums.find? (·.1 == i) then
    -- Both formulae must refer to the same three monthly cells. The existing
    -- live calculation owns the result. Never write to a guessed destination.
    let pair ← entry.getObjVal? "equivalent"
    ensure ((← nat pair "id") == other && missing.isEmpty) "sumInventoryChanged"
    return (entry.setObjVal! "reason" (toJson "existingSum")).setObjVal! "coveredBy" (toJson other)
  let reason ← if !page then pure "absentPage"
    else if fifthSlots.contains i then pure "noFifthSlot"
    else if retiredTotals.contains i then pure "absentBranchTotal"
    else if i == 269 then pure "absentDate"
    else if i == 419 then pure "noMonthlyBreakdown"
    else if i == 544 && targets.length == 1 then pure "differentOperands"
    else if [111,155,530].contains i && !missing.isEmpty && targets.length == 1 then pure "missingOperands"
    else throw "unknownUnboundScript"
  return entry.setObjVal! "reason" (toJson reason)

private def radioAudit (j : Json) : R Json := do
  let controls ← rows j "controls"
  ensure (controls.length == 2) "radioInventory"
  for control in controls, name in ["Struct1","Struct2"] do
    ensure ((← str control "fieldName") == name && (← str control "fieldType") == "RADIO" &&
      (← str control "groupId") == "2" && (← str control "editable") == "true" &&
      (← str control "autocalc") == "false") "radioMetadata"
  let ids ← field (α := List Nat) j "ids"
  ensure (ids == [9,201]) "radioInventory"
  let predictions ← (← sonoEval j).getArr?
  ensure (predictions.size == 2) "radioInventory"
  let suggested ← predictions.mapM fun p => do
    let n ← str p "text"
    ensure (n == "0" || n == "1") "radioPrediction"
    pure (if n == "1" then 1 else 0 : Nat)
  let left ← field (α := Bool) j "left"
  let right ← field (α := Bool) j "right"
  let valid := left != right && (!(← field j "branch" : Bool) || left)
  let selected := if !valid then "" else if left then "Struct1" else "Struct2"
  return obj [("simulated",toJson ids),("suggested",toJson suggested),
    ("conflict",toJson (suggested[0]? == suggested[1]?)),("group",toJson 2),
    ("autocalc",toJson false),("valid",toJson valid),("selected",toJson selected)]

def audit (j : Json) : R Json := do
  ensure ((← nat j "revision") == 142) "bindingRevision"
  let entries ← rows j "entries"
  let ids ← entries.mapM (nat · "id")
  ensure (ids.length == 46 && ids.eraseDups == ids) "bindingInventory"
  let decisions ← entries.mapM classify
  return obj [("decisions",toJson decisions),("classified",toJson decisions.length),
    ("radio",← radioAudit (← j.getObjVal? "radio")),("fullyClassified",toJson true)]

end Payroll.Domain.SonoBinding

namespace Payroll.Domain.SonoBinding
open Lean

-- In the 2025 KGD client file, row 000001 is a control total.
-- Sum only detail rows and preserve absence independently of zero.
def clientSummary (j : Json) : R Json := do
  let code ← str j "code"
  let keys ← match code with
    | "02" => pure "P R S T U W Y Z AA AB AC AD AE AF AG AH AI AJ AK AL AM"
    | "05" => pure "H J K L N P Q R S T U V W X Y Z AA AB AC AD"
    | _ => throw "unsupportedSummary"
  let people ← rows j "details"
  ensure (!people.isEmpty) "emptyAnnex"
  let mut totals := obj []
  for key in keys.splitOn " " do
    let mut total := 0
    let mut supplied := false
    for person in people do
      if person.getObjValD key != Json.null then
        total := total + (← nat person key)
        supplied := true
    if supplied then totals := totals.setObjVal! key (toJson total)
  return totals

-- A reported amount constrained to equal the annex subtotal cannot also
-- contain a strictly positive amount outside that annex.
theorem disjoint_scope (reported annex outside : Nat)
    (ledger : reported = annex + outside) (extra : outside > 0) :
    reported ≠ annex := by omega

end Payroll.Domain.SonoBinding
