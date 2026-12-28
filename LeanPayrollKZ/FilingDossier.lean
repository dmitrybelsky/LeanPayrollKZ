import LeanPayrollKZ.StatementLedger
import LeanPayrollKZ.FilingWindow

namespace Payroll.Domain
open Lean

private def cellNumber (s : String) : Bool :=
  let unsigned := if s.startsWith "-" then s.drop 1 else s
  match unsigned.splitOn "." with
  | [n] => n.toNat?.isSome
  | [n,d] => n.toNat?.isSome && d.length ≤ 2 && d.toNat?.isSome
  | _ => false

-- Restrict coordinates to the projection actually produced by the adapters.
private def validCoordinate (year n : Nat) (code line slot : String) (c : Json) : Bool := Id.run do
  if [2,5,6].contains n then
    if line != code || ((nat c "row").toOption.getD 0) == 0 then return false
    let cols := if n == 6 then ["D","E","F","G","H","I","J","K","L","M"]
      else if n == 2 then
        if year ≥ 2026 then ["O","Q","R","S","U","V","W","X","Y","Z","AA","AB","AC","AD","AE","AF","AG","AH","AI"]
        else ["P","T","U","Z","AA","AB","AC","AD","AI","AJ","AK","AL","AM"]
      else if year ≥ 2026 then ["G","H","J","K","L","N","O","P","Q","R","S","T","U","V","W","X","Y","Z","AA"]
      else ["G","H","K","L","Q","R","S","T","U","Z","AA","AB","AC","AD"]
    return cols.contains slot
  let number := (line.drop 7).toNat?.getD 0
  let limit := match n with
    | 0 => if year ≥ 2026 then 15 else 14
    | 1 => 21
    | 3 => 9
    | 4 => 3
    | _ => 0
  return line.startsWith (code ++ ".") && line.length == 10 && number > 0 && number ≤ limit &&
    (["I","II","III","total","value"].contains slot || (n == 1 && number == 1 && ["A","B","C","D","E"].contains slot))

private def sectionCount (r proof bridge : Json) : R Nat := do
  let year ← nat (proof.getObjValD "template") "year"
  let decl ← r.getObjVal? "declaration"
  let app ← decl.getObjVal? "applicability"
  let cells ← bridge.getObjVal? "cells"
  ensure (cells == bridge.getObjValD "computedCells") "cellSource"
  let coverage ← decl.getObjVal? "coverage"
  ensure (proof.getObjValD "applicability" == app && proof.getObjValD "cells" == cells &&
    (← cells.getObj?).size == 7 && (← coverage.getObj?).size == 7) "sectionInventory"
  for k in ["missingRequired","incompleteRequired","unconfirmed","conflicts"] do
    ensure (← rows app k).isEmpty "sectionScope"
  let required ← field app "required" (α := List String)
  let all := required ++ (← field app "notApplicable" (α := List String)) ++
    (← field app "outsidePeriod" (α := List String))
  ensure (all.length == 7 && required.contains "200.00" && required.contains "200.01") "sectionScope"
  let mut total := 0
  for n in [:7] do
    let code := "200.0" ++ toString n
    let row ← coverage.getObjVal? code
    let actual ← rows cells code
    ensure (all.contains code && (← nat row "compared") == actual.length &&
      ["missing","unsupported","different"].all (fun k => row.getObjValD k == toJson 0)) "cellCoverage"
    if required.contains code then
      ensure (!actual.isEmpty && (← str row "status") == "matchedCells") "missingSection"
      let mut seen : Std.HashSet String := {}
      for c in actual do
        let line ← payText c "line"
        let coord := (c.setObjVal! "value" Json.null).compress
        ensure (!seen.contains coord) "duplicateCoordinate"
        seen := seen.insert coord
        let slot ← payText c "slot"
        ensure (validCoordinate year n code line slot c) "cellSection"
        let value ← payText c "value"
        let flag := line == "200.05" && slot == "G" || line == "200.06" && slot == "D"
        ensure (cellNumber value || (flag && ["True","False"].contains value)) "cellValue"
    else ensure actual.isEmpty "unexpectedSection"
    total := total + actual.length
  ensure ((← nat decl "compared") == total) "cellCount"
  return total

private def submissions (proof r receipt : Json) : R Unit := do
  let artifacts ← r.getObjVal? "artifacts"
  let supplements ← opt (r.getObjValD "declaration") "amendments" ([] : List Json)
  let history ← rows receipt "submissions"
  ensure (proof.getObjValD "submissions" == receipt.getObjValD "submissions" &&
    history.length == supplements.length+1 && (← str receipt "status") == "accepted" &&
    (← nat receipt "revision") == (← nat proof "revision") && (← nat proof "revision") > 0)
    "filingRevision"
  let mut last := ""
  let mut lastDay ← nat (r.getObjValD "scope") "asOf"
  let mut seen : Std.HashSet String := {}
  for (row,n) in history.zipIdx do
    let role := if n == 0 then "declaration" else "additional" ++ toString n
    let digest ← payText row "sha256"
    let id ← payText row "receipt"
    let day ← nat row "signedOn"
    ensure ((← str row "role") == role && (← str row "previous") == last &&
      digest == (← str artifacts role) && Transport.lowerHex digest && !seen.contains id &&
      (← str row "status") == "accepted" && civilStamp day && lastDay ≤ day &&
      day ≤ (← nat receipt "signedOn")) "amendmentChain"
    if n > 0 then
      let some amendment := supplements[n-1]? | throw "amendmentGap"
      ensure ((← nat amendment "revision") == n && (← nat amendment "cells") > 0) "amendmentGap"
    last := digest
    lastDay := day
    seen := seen.insert id
  let keys : List String := (← artifacts.getObj?).fold (fun acc k _ => k :: acc) []
  ensure ((keys.filter (·.startsWith "additional")).length == supplements.length &&
    (history.getLast?.getD Json.null).getObjValD "receipt" == receipt.getObjValD "id") "receiptChain"

private def sourceCheck (proof r t : Json) : R Unit := do
  let scope ← r.getObjVal? "scope"
  let y := (← nat scope "asOf") / 10000
  let fmt := if y < 2026 then "sono" else "isna"
  ensure (validDate (← nat scope "asOf") && proof.getObjValD "scope" == scope &&
    (← payText proof "manifest") == (← str r "manifestSHA256") &&
    proof.getObjValD "artifacts" == r.getObjValD "artifacts" &&
    (← str r "evidence") == "export") "filingSource"
  ensure (["acceptanceVerified","templateVerified","applicableSectionsMatch"].all
    (fun k => r.getObjValD k == toJson true) &&
    ["payroll","settlement"].all (fun k => (r.getObjValD k).getObjValD "status" == toJson "matched") &&
    ["noEvidence","matched"].contains (← str (r.getObjValD "carry") "status") &&
    ["review","matchedCells"].contains (← str (r.getObjValD "declaration") "status")) "filingUnconfirmed"
  ensure (proof.getObjValD "template" == t && (← nat t "year") == y &&
    (← str t "format") == fmt && Transport.lowerHex (← payText t "sha256")) "filingTemplate"
  if y == 2027 then
    let prior ← proof.getObjVal? "priorTemplate"
    ensure ((← nat prior "year") == 2026 && (← str prior "format") == "isna" &&
      Transport.lowerHex (← payText prior "sha256") && (← str prior "sha256") != (← str t "sha256") &&
      (← payText prior "edition") != (← payText t "edition")) "independentTemplate"
  let decl := r.getObjValD "declaration"
  let app := decl.getObjValD "applicability"
  ensure (["matched","review"].contains (← str r "status")) "comparisonFailed"
  for k in ["sourceIssues","differences","missing","unsupported"] do
    ensure (← opt decl k ([] : List Json)).isEmpty "sourceConflict"
  let absent := (← rows app "notApplicable") ++ (← rows app "outsidePeriod")
  for warning in ← field r "warnings" (α := List String) do
    ensure ((warning == "incompleteSectionCoverage" && !absent.isEmpty) ||
      (warning == "additionalReturnReview" && has (r.getObjValD "artifacts") "additional1")) "unresolvedFiling"

-- P65 covers the selected payroll run. Replay the other months too.
private def checkQuarter (proof scope bridge : Json) : R Unit := do
  let org ← payText scope "organization"
  let day ← nat scope "asOf"
  let y := day/10000
  let q := (day/100%100+2)/3
  let label := toString y ++ "-Q" ++ toString q
  let request ← bridge.getObjVal? "request"
  ensure ((← str scope "quarter") == label && (← str request "quarter") == label) "filingQuarter"
  let window ← filingWindow (request.mergeObj (obj [("year",toJson y),("quarter",toJson q),("asOf",toJson day)]))
  ensure ((← nat window "last") == day) "filingCutoff"
  let periods ← rows proof "months"
  let first := y*100 + q*3 - 2
  ensure (periods.length == day/100-first+1) "periodCoverage"
  let contracts ← rows bridge "contracts"
  let accounts ← rows bridge "accounts"
  for (period,n) in periods.zipIdx do
    let ym := first+n
    ensure ((← nat period "month") == ym) "periodCoverage"
    let label := toJson (periodLabel ym)
    if (← rows period "payroll").isEmpty then
      ensure ((← rows period "balances").isEmpty &&
        !(contracts ++ accounts).any (fun x => x.getObjValD "period" == label)) "missingMonth"
    else
      let matchResult ← filingBridge (obj [("organization",toJson org),("month",toJson ym),
        ("balances",period.getObjValD "balances"),("payroll",period.getObjValD "payroll"),
        ("contracts",toJson contracts),("accounts",toJson accounts)])
      ensure (matchResult.getObjValD "matched" == toJson true) "quarterMismatch"

private def checkDossier (j : Json) : R Json := do
  ensure (j.getObjValD "dossier" != Json.null) "missingDossier"
  let proof ← j.getObjVal? "dossier"
  let r ← j.getObjVal? "report"
  sourceCheck proof r (← j.getObjVal? "template")
  submissions proof r (← j.getObjVal? "receipt")
  checkQuarter proof (r.getObjValD "scope") (j.getObjValD "bridge")
  let count ← sectionCount r proof (j.getObjValD "bridge")
  return obj [("verified",toJson true),("cells",toJson count),
    ("resolvedWarnings",r.getObjValD "warnings")]

def filingDossier (j : Json) : R Json := do
  let observed ← (j.getObjValD "bridge").getObjVal? "cells"
  let mut sections := obj []
  let mut total := 0
  for n in [:7] do
    let code := "200.0" ++ toString n
    let count := (← rows observed code).length
    sections := sections.setObjVal! code (toJson count)
    total := total+count
  let summary := obj [("cells",toJson total),("sections",sections)]
  match checkDossier j with
  | .ok result =>
    let decision := obj [("status",toJson "matched"),("comparisonMatched",toJson true),
      ("reconciledAndAccepted",toJson true),("endToEnd",toJson true),("warnings",.arr #[])]
    return (summary.mergeObj result).setObjVal! "decision" decision
  | .error reason =>
    let different := (j.getObjValD "report").getObjValD "status" == toJson "different"
    let decision := obj [("status",toJson (if different then "different" else "review")),
      ("reconciledAndAccepted",toJson false),("endToEnd",toJson false)]
    return summary.mergeObj (obj [("verified",toJson false),("reason",toJson reason),("decision",decision)])

end Payroll.Domain
