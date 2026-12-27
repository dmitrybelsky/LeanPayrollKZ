import LeanPayrollKZ.RuleInput
import LeanPayrollKZ.LeaveRights
namespace Payroll.Domain
open Lean

private def reportIssue (rule kind : String) (extra : List (String × Json) := []) :=
  obj ([("rule",toJson rule),("kind",toJson kind)] ++ extra)
private abbrev Findings := Array Json
private def tagged (rule kind key : String) := reportIssue rule kind [("field",toJson key)]

private def compareObserved (out : Findings) (rule key : String) (a b : Json) : Findings := Id.run do
  if a == b then return out
  let diff := match a.getInt?,b.getInt? with
    | .ok u,.ok v => toJson (v-u)
    | _,_ => Json.null
  return out.push (reportIssue rule "difference" [("field",toJson key),("actual",b),("expected",a),("delta",diff)])

private def checkProof (entry fact row : Json) (ym : Nat) : R Findings := do
  let src ← row.getObjVal? "controlSource"
  let actual : List String ← opt fact "proofs" []
  let mut out := #[]
  let mut granted := []
  let mut ids := []
  for p in ← opt entry "proofs" ([] : List Json) do
    let doc ← str p "document"
    ids := doc::ids
    let k ← str p "kind"
    let payment ← str p "payment"
    let code := if k == "basic" then "KZ03" else if k == "hazard" then "KZ07" else "KZ04"
    let d ← nat p "date"
    let first ← nat p "start"
    let last ← nat p "end"
    ensure (validDate first && validDate last && validDate d)
    if d/100 != ym || d < first || d > last || !actual.contains doc then
      out := out.push (reportIssue code "expiredOrMissingProof" [("field",toJson payment),("basis",toJson doc)])
    else granted := (k,payment)::granted
  if ids.mergeSort (· ≤ ·) != actual.mergeSort (· ≤ ·) then
    out := out.push (reportIssue "KZ04" "documentMismatch")
  if provided src "basic" then
    if !granted.contains ("basic","ipn") then out := out.push (reportIssue "KZ03" "deductionEvidence")
    if entry.getObjValD "soleAgentConfirmed" != toJson true then out := out.push (reportIssue "KZ03" "otherAgentsUnknown")
  if provided row "oppv" && !granted.contains ("hazard","oppv") then
    out := out.push (reportIssue "KZ07" "occupationEvidence")
  if (src.getObjValD "status" != toJson "ordinary" || provided src "segments") &&
      !(granted.any fun p => p.1 == "relief") then out := out.push (reportIssue "KZ04" "statusEvidence")
  return out

private def checkEffects (entry fact : Json) (ym : Nat) (initial : Findings) : R Findings := do
  let mut out := initial
  let effects ← opt fact "effects" ([] : List Json)
  let mut ids := (← effects.mapM fun e => str e "id").eraseDups
  if ids.length != effects.length then out := out.push (reportIssue "KZ24" "duplicateEffect")
  for c in ← opt entry "changes" ([] : List Json) do
    let id ← str c "id"
    if !ids.contains id then
      if has c "deferUntil" then
        out := out.push (reportIssue "V007" "deferredChange" [("field",toJson id),("until",← c.getObjVal? "deferUntil"),
          ("before",← c.getObjVal? "old"),("after",← c.getObjVal? "new"),("reason",← c.getObjVal? "reason")])
      else out := out.push (tagged "V009" "lostChange" id)
      continue
    ids := ids.erase id
    let some e := effects.reverse.find? (fun x => x.getObjValD "id" == toJson id) | throw "missingEffect"
    let first ← nat c "first"
    ensure (first ≤ ym && validDate (first*100+1) && validDate (ym*100+1))
    let required := (List.range ((ym/100-first/100)*12+ym%100-first%100+1)).map fun i =>
      anniversary (first*100+1) i / 100
    let actual : List Nat ← field e "months"
    if actual != required then
      out := out.push (reportIssue "V008" "dependentMonths" [("field",toJson id),
        ("missing",toJson (required.filter fun m => !actual.contains m)),("expected",toJson required),("actual",toJson actual)])
    let delta : Int ← field e "delta"
    let reason := (e.getObjValD "reason").getStr?.toOption.getD ""
    if delta == 0 && reason.trim.isEmpty then out := out.push (tagged "V009" "zeroWithoutReason" id)
    if has c "expectedDelta" then out := compareObserved out "KZ24" id (c.getObjValD "expectedDelta") (toJson delta)
  for id in ids do out := out.push (tagged "V009" "unlinkedEffect" id)
  return out

private def checkLeave (entry fact : Json) (seen : List Nat) (initial : Findings) : R Findings := do
  let mut out := initial
  let mut used := seen
  let mut dates := []
  let leave ← opt entry "leave" ([] : List Json)
  for r in leave do
    let d ← nat r "date"
    ensure (validDate d)
    if dates.contains d then out := out.push (tagged "KZ16" "duplicateEntitlement" (toString d))
    else dates := d::dates
  for v in ← opt fact "leave" ([] : List Json) do
    let d ← nat v "date"
    ensure (validDate d)
    if used.contains d then
      out := compareObserved out "KZ16" ("duplicateLeave."++toString d) (toJson 0) (toJson (← nat v "amount"))
      continue
    used := d::used
    let r := (leave.reverse.find? fun x => x.getObjValD "date" == toJson d).getD Json.null
    if !dates.contains d || r.getObjValD "id" != v.getObjValD "id" then
      out := out.push (tagged "KZ16" "leaveDocument" (toString d))
    else out := compareObserved out "KZ16" ("leave."++toString d) (toJson (← nat r "amount")) (toJson (← nat v "amount"))
    dates := dates.erase d
  for d in dates.reverse do out := out.push (tagged "KZ16" "missingLeave" (toString d))
  return out

def evidenceCheck (j : Json) : R Json := do
  let e ← j.getObjVal? "entry"
  let f ← j.getObjVal? "fact"
  let ym ← nat e "month"
  let proofs ← checkProof e f (← j.getObjVal? "row") ym
  let effects ← checkEffects e f ym proofs
  let mut out ← checkLeave e f (← field j "seen") effects
  let actual ← opt f "accumulators" ([] : List Json)
  let mut ids := (← actual.mapM fun r => str r "payment").eraseDups
  if ids.length != actual.length then out := out.push (reportIssue "V013" "duplicateAccumulator")
  for r in ← opt e "accumulators" ([] : List Json) do
    let k ← str r "payment"
    if !ids.contains k then
      out := out.push (tagged "V013" "missingAccumulator" k)
      continue
    ids := ids.erase k
    let some a := actual.reverse.find? (fun t => t.getObjValD "payment" == toJson k) | throw "missingAccumulator"
    if ym != (← opt r "month" ym) || ym != (← nat a "month") then
      out := out.push (tagged "V013" "incompatiblePeriod" k)
      continue
    let sign : Int ← field r "sign"
    ensure (sign.natAbs == 1)
    let value := sign * (← field a "amount" : Int)
    if value < 0 then out := out.push (reportIssue "V042" "negativeAccumulator" [("field",toJson k),
      ("actual",toJson value),("basis",← a.getObjVal? "document")])
    out := compareObserved out "V013" k (toJson (← nat r "amount")) (toJson value)
  for k in ids do out := out.push (tagged "V013" "unlinkedAccumulator" k)
  return toJson out



private def taxRule (key : String) :=
  match key with
  | "ipn" | "taxable" => "KZ02"
  | "basic_deduction" => "KZ03"
  | "opv" => "KZ05"
  | "opvr" => "KZ06"
  | "oppv" => "KZ07"
  | "so" => "KZ08"
  | "vosms" => "KZ09"
  | "oosms" => "KZ10"
  | "sn" => "KZ11"
  | "net" | "paid" => "C028"
  | "gross" => "C031"
  | "balance" => "C032"
  | _ => "PCC05"

def coverage (j : Json) : R Json := do
  let g ← j.getObjVal? "policy"
  let e ← j.getObjVal? "entry"
  let issues ← rows j "issues"
  let mut applied := ["KZ01","KZ02","KZ03","KZ04","KZ05","KZ06","KZ07","KZ08","KZ09",
    "KZ10","KZ11","KZ24","V013","C028","C031","C032","C045"]
  if has e "work" && !issues.any (fun i => i.getObjValD "kind" == toJson "invalidNorms") then
    applied := ["KZ12","KZ13","KZ14"] ++ applied
    if provided (e.getObjValD "work") "exit" then applied := "KZ17"::applied
  if provided j "hasTime" then applied := ["KZ13","KZ14"] ++ applied
  for (k,code) in [("intervals","KZ23"),("collection","KZ18"),("average","KZ15"),("leave","KZ16")] do
    if provided e k then applied := code::applied
  if provided e "changes" then applied := ["V008","V009"] ++ applied
  let checks : List String ← opt g "checks" []
  let required := (checks ++ (← opt g "receipts" []) ++ (← opt g "disabled" [])).eraseDups.mergeSort (· ≤ ·)
  let gaps := (checks.eraseDups.filter fun k => !applied.contains k).mergeSort (· ≤ ·)
  let mut failed := if gaps.isEmpty then [] else ["V001"]
  let mut missing := gaps
  for i in issues do
    let code ← str i "rule"
    failed := code::failed
    if code == "V001" then
      if let .ok k := str i "field" then missing := k::missing
  if !provided j "hasBases" then
    missing := ["KZ02","KZ05","KZ06","KZ07","KZ08","KZ09","KZ10","KZ11"] ++ missing
  let absent := required.filter missing.contains
  let mut status := []
  for k in (applied ++ failed ++ required).eraseDups do
    let state := if missing.contains k then "missing" else if failed.contains k then "failed" else "passed"
    status := (k,toJson state)::status
  let counts := obj [("required",toJson required.length),("executed",toJson (required.length-absent.length)),
    ("missing",toJson absent)]
  let extra := if required.isEmpty then [] else [("ruleCoverage",counts)]
  return obj (extra ++ [("gaps",toJson gaps),("checks",obj status)])

private def itemsOf (x : Json) : R (List (String × Json)) := do
  return ((← x.getObj?).fold (fun acc k v => (k,v)::acc) []).reverse

def controlAmounts (j : Json) : R Json := do
  let f ← j.getObjVal? "fact"
  let assessment ← j.getObjVal? "assessment"
  let slip ← assessment.getObjVal? "slip"
  let mut issues := compareObserved #[] "KZ01" "version" (slip.getObjValD "version") (f.getObjValD "version")
  issues := compareObserved issues "KZ24" "revision" (j.getObjValD "revision") (f.getObjValD "revision")
  let matrix := assessment.getObjValD "matrix"
  let bases := provided matrix "totals" && has f "bases"
  if !bases then issues := issues.push (reportIssue "V001" "missingBases")
  else
    for (k,n) in ← itemsOf (matrix.getObjValD "totals") do
      issues := compareObserved issues (taxRule k) ("bases."++k) n ((f.getObjValD "bases").getObjValD k)
  for (k,n) in ← itemsOf (slip.getObjValD "closing") do
    let observed := (f.getObjValD "closing").getObjValD k
    issues := compareObserved issues "V013" ("closing."++k) n observed
    if observed.getInt?.toOption.getD 0 < 0 then
      issues := issues.push (reportIssue "V042" "negativeAccumulator" [("field",toJson k),("actual",observed)])
  let money := f.getObjValD "money"
  let net := money.getObjValD "net"
  let state := if net == Json.null then "missingNet"
    else if net == toJson 0 then (if money.getObjValD "gross" == toJson 0 then "zeroGross" else "withheld")
    else if money.getObjValD "paid" == net then
      (if f.getObjValD "advanceApplied" == net then "settledByAdvance" else "settled")
    else "open"
  if !has money "net" then issues := issues.push (reportIssue "C028" "noNet")
  if (← opt money "gross" (0:Int)) < 0 then issues := issues.push (reportIssue "C031" "negativeGross")
  if (← opt money "balance" (0:Int)) < 0 then issues := issues.push (reportIssue "C032" "debt")
  let part ← j.getObjVal? "part"
  for k in ← field j "fields" (α := List String) do
    issues := compareObserved issues (taxRule k) k (part.getObjValD k) (money.getObjValD k)
  return obj [("issues",toJson issues),("netState",toJson state),("hasBases",toJson bases)]

def writCap (j : Json) : R Json := do
  let bp ← nat j "capBP"
  ensure (bp ≤ 10000) "cap"
  let deductions : List (String × Nat) ← field j "deductions"
  let ids := deductions.map Prod.fst
  let docs : List String ← field j "documents"
  let matched := ids.eraseDups.length == ids.length && ids.mergeSort (· ≤ ·) == docs.mergeSort (· ≤ ·)
  return obj [("matched",toJson matched),("maximum",toJson ((← nat j "base")*bp/10000)),
    ("total",toJson (deductions.map Prod.snd).sum)]

end Payroll.Domain
