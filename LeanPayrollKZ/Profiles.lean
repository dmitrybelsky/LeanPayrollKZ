import LeanPayrollKZ.RuleInput

namespace Payroll.Domain
open Lean

def exactKeys (j : Json) (keys : List String) : R Unit := do
  let attrs ← j.getObj?
  ensure (attrs.size == keys.length && keys.all (has j))

def reference (j : Json) (k : String) : R String := do
  let v ← str j k
  ensure (!v.trim.isEmpty && v == v.trim) "missingReference"
  return v

private def taxFields := ["gross","opv","opvr","so","sn","vosms","oosms","taxable",
  "basic_deduction","ipn","net","oppv","ytdBase","ytdTax","ytdBasic","unused"]

private def verifyProfile (evaluate : Json → Json) (p : Json) : R Json := do
  let decisions ← opt p "decisions" ([] : List Json)
  let receipts ← opt p "receipts" ([] : List Json)
  let sources := ["agent","person","ledger","document"] ++ (if has p "receipts" then ["receipts"] else [])
  exactKeys p (["id","approved","expected"] ++ sources ++
    (if has p "decisions" then ["decisions"] else []))
  for k in ["person","agent","document"] do discard (reference p k)
  let q ← p.getObjVal? "ledger"
  ensure ((← str q "mode") == "taxes")
  ensure (obj (sources.map fun k => (k,p.getObjValD k)) == p.getObjValD "approved") "sourceMismatch"
  let mut documents := []
  for payment in receipts do
    exactKeys payment ["month","date","amount","document"]
    let doc ← reference payment "document"
    ensure (!documents.contains doc && validDate (← nat payment "date") &&
      (← nat payment "amount") > 0) "invalidReceipt"
    documents := doc :: documents
  let mut matched := 0
  let result := evaluate q
  if has result "error" then throw (← str result "error")
  let actual ← rows result "months"
  let controls ← rows p "expected"
  ensure (!actual.isEmpty && actual.length == controls.length) "incompleteControls"
  let mut diffs := #[]
  let mut pending := #[]
  let mut periods := #[]
  let mut used := 0
  for a in actual, c in controls do
    let ym ← nat a "month"
    ensure (ym == (← nat c "month")) "controlPeriod"
    let slip ← a.getObjVal? "slip"
    for w in (← field a "warnings" : List String) do
      let decisionsHere := decisions.filter fun d =>
        d.getObjValD "month" == toJson ym && d.getObjValD "warning" == toJson w
      if let [d] := decisionsHere then
        exactKeys d ["month","warning","document","date"]
        discard (reference d "document")
        let date ← nat d "date"
        ensure (validDate date && date/100 ≥ ym) "invalidDecisionDate"
        used := used + 1
      else pending := pending.push (obj [("month",toJson ym),("warning",toJson w)])
    let mut fields := taxFields
    let mut amounts := slip.setObjVal! "oppv" (← a.getObjVal? "oppv")
    let closing ← slip.getObjVal? "closing"
    for (key,source) in [("ytdBase","taxable"),("ytdTax","tax"),("ytdBasic","basic"),("unused","unused")] do
      amounts := amounts.setObjVal! key (← closing.getObjVal? source)
    if has a "services" then
      let services ← a.getObjVal? "services"
      for (key,source) in [("serviceSO","so"),("serviceIPN","ipn"),("totalSO","totalSO")] do
        fields := key :: fields
        amounts := amounts.setObjVal! key (← services.getObjVal? source)
    if has a "serviceTiming" then
      let act := (a.getObjValD "serviceTiming").getObjValD "act"
      let signed ← opt act "signedOn" 0
      if signed == 0 then pending := pending.push (obj [("month",toJson ym),("warning",toJson "missingAct")])
      else
        let mut sum := 0
        let mut months := []
        for payment in receipts do
          if (← nat payment "month") != ym then continue
          let date ← nat payment "date"
          ensure (date ≥ signed) "receiptBeforeAct"
          matched := matched+1
          months := date/100 :: months
          sum := sum + (← nat payment "amount")
        let fee ← if has a "services" then nat (a.getObjValD "services") "fee" else nat slip "gross"
        ensure (sum ≤ fee) "receiptMismatch"
        if sum < fee then pending := pending.push (obj [("month",toJson ym),("warning",toJson "openReceipt")])
        let timing := a.getObjValD "serviceTiming"
        periods := periods.push (obj [("month",toJson ym),("act",act),
          ("soMonth",if timing.getObjValD "soTrigger" == toJson "act" then toJson ym else Json.null),
          ("vosmsMonths",toJson (months.eraseDups.mergeSort (· ≤ ·))),
          ("beforeClarification",toJson (signed ≥ 20250101 && signed < 20250208))])
    exactKeys c ("month" :: fields)
    for k in fields do
      let delta := Int.ofNat (← nat amounts k) - Int.ofNat (← nat c k)
      if delta != 0 then
        diffs := diffs.push (obj [("month",toJson ym),("field",toJson k),("delta",toJson delta)])
  ensure (matched == receipts.length) "unmatchedReceipt"
  ensure (used == decisions.length) "unmatchedDecision"
  return obj [("blocked",toJson (!diffs.isEmpty || !pending.isEmpty)),
    ("pending",toJson pending),("servicePeriods",toJson periods),("differences",toJson diffs),
    ("calculation",result)]

def taxProfiles (evaluate : Json → Json) (j : Json) : R Json := do
  exactKeys j ["mode","profiles"]
  let profiles ← rows j "profiles"
  ensure (!profiles.isEmpty)
  let mut seen := []
  let mut blocked := #[]
  let mut results := #[]
  for p in profiles do
    let id ← reference p "id"
    ensure (!seen.contains id) "duplicateProfile"
    seen := id :: seen
    let result := match verifyProfile evaluate p with
      | .ok r => r
      | .error e => obj [("blocked",toJson true),("error",toJson e)]
    if (← field result "blocked" : Bool) then blocked := blocked.push id
    results := results.push (result.setObjVal! "id" (toJson id))
  return obj [("blocked",toJson blocked),("results",toJson results)]

end Payroll.Domain
