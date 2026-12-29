import LeanPayrollKZ.RuleInput

namespace Payroll.Domain.EpfChain
open Lean

-- A comparison has exactly one quarter and one pinned EPF source.
def bind (j : Json) : R Json := do
  let start ← nat j "start"
  let stop ← nat j "stop"
  let year := stop / 100
  let q := stop % 100 / 3
  ensure ((year == 2025 || year == 2026) && 1 ≤ q && q ≤ 4 &&
    stop == year * 100 + 3*q && (start == year * 100 + 1 || start + 2 == stop) &&
    (← str j "quarter") == s!"{year}-Q{q}") "epfQuarter"
  let spec ← j.getObjVal? "descriptor"
  let fmt ← str j "format"
  ensure (fmt == (← str spec "format") && ["LeanPayrollKZ.EPF/1","LeanPayrollKZ.EPF/2","LeanPayrollKZ.EPF/3"].contains fmt) "epfChainFormat"
  ensure ((← str spec "catalogSHA256") == (← str j "catalogSHA256")) "epfCatalogChanged"
  ensure ((← str spec "sourceSHA256") == (← str j "sourceSHA256")) "epfSourceChanged"
  let resumed := fmt == "LeanPayrollKZ.EPF/3"
  if resumed then
    ensure ((← field j "coverageMatched") && (← str spec "referenceSHA256") ==
      (← str j "referenceSHA256")) "epfCoverageMismatch"
  else
    ensure (!(has spec "referenceSHA256") && !(has spec "run") && !(has spec "pageSize")) "epfMixedEvidence"
  return obj [("start",toJson start),("stop",toJson stop),("format",toJson fmt),("sourceSHA256",toJson (← str j "sourceSHA256")),
    ("catalogSHA256",toJson (← str j "catalogSHA256")),("coverageMatched",toJson resumed),
    ("returnFormat",toJson (if year == 2025 then "SONO XML" else "ISNA JSON"))]

-- Accruals belong to the earning month. Cash belongs to the actual bank date.
-- Never add a debt carried from an earlier period to current payroll.
private def monthly (j epf : Json) : R (Array Json) := do
  let first := (← nat epf "stop") - 2
  let accounts ← rows j "accounts"
  let cash ← j.getObjVal? "cash"
  let journal ← rows j "journal"
  let mut result := #[]
  for i in [:3] do
    let m := first % 100 + i
    let period := s!"{first / 100}-{if m < 10 then "0" else ""}{m}"
    let mut count := 0
    let mut totals : Std.TreeMap String Int := {}
    for account in accounts do
      if (← str account "period") != period then continue
      count := count + 1
      for key in ["gross","net","ipn","opv","paid","returned","balance","due","overpaid"] do
        let value : Int ← field account key
        totals := totals.insert key (totals.getD key 0 + value)
    let sum := fun (key : String) => totals.getD key 0
    let mut priorPaid := 0
    let mut priorReturned := 0
    for event in journal do
      if (← nat event "date") / 100 != first + i then continue
      let kind ← str event "kind"
      if !["payment","return"].contains kind then continue
      if (← str event "period") < period then
        if kind == "payment" then priorPaid := priorPaid + (← nat event "amount")
        else priorReturned := priorReturned + (← nat event "amount")
    let events := cash.getObjValD period
    let byDate := fun (key : String) => opt events key (0 : Int)
    ensure (sum "net" - sum "paid" + sum "returned" == sum "balance" &&
      sum "balance" == sum "due" - sum "overpaid") "epfSettlementIdentity"
    result := result.push (obj [
      ("period",toJson period),("accounts",toJson count),("gross",toJson (sum "gross")),
      ("net",toJson (sum "net")),("ipn",toJson (sum "ipn")),("opv",toJson (sum "opv")),
      ("paidForPeriod",toJson (sum "paid")),("returnedForPeriod",toJson (sum "returned")),
      ("priorPaidByDate",toJson priorPaid),("priorReturnedByDate",toJson priorReturned),
      ("paidByDate",toJson (← byDate "paid")),("returnedByDate",toJson (← byDate "returned")),
      ("ipnByDate",toJson (← byDate "ipn")),("opvByDate",toJson (← byDate "opv")),
      ("balance",toJson (sum "balance")),("due",toJson (sum "due")),("overpaid",toJson (sum "overpaid"))])
  return result

def finish (j : Json) : R Json := do
  let decision ← j.getObjVal? "decision"
  let epf ← j.getObjVal? "epf"
  let mut issues := #[]
  for key in ["payroll","settlement","declaration","carry"] do
    if (← str j key) == "different" then issues := issues.push key
  let numeric := issues.isEmpty && (← field decision "computedCellsMatch") &&
    (← field decision "applicableSectionsMatch") && (← nat j "cells") > 0
  let complete := numeric && (← field decision "endToEnd") && (← field epf "coverageMatched")
  return obj [("months",toJson (← monthly j epf)),("numericMatch",toJson numeric),("differentStages",toJson issues),
    ("endToEnd",toJson complete),("filingVerified",toJson false),
    ("status",toJson (if !issues.isEmpty then "different" else if complete then "matched" else "review"))]

-- Same-year cumulative extracts repeat already reported months. Compare
-- their historical payroll and dated movements rather than carrying debt twice.
def history (j : Json) : R Json := do
  let prev ← j.getObjVal? "previous"
  let now ← j.getObjVal? "current"
  let stop ← nat prev "stop"
  ensure ((← nat now "stop") == stop + 3 && (← nat now "start") == (← nat prev "start") &&
    (← nat now "start") % 100 == 1) "wrongPriorScope"
  let old ← prev.getObjVal? "history"
  let current ← j.getObjVal? "history"
  let mut issues := #[]
  for key in ["payroll","opening","events","corrections"] do
    if (← str old key) != (← str current key) then
      issues := issues.push (obj [("field",toJson key),("period",toJson stop)])
  return obj [("status",toJson (if issues.isEmpty then "matched" else "different")),
    ("mode",toJson "cumulative"),("differences",toJson issues),("compared",toJson 4)]

def series (j : Json) : R Json := do
  let qs ← rows j "quarters"
  ensure (!qs.isEmpty && qs.length ≤ 8) "epfSeriesLength"
  let mut gross : Int := 0
  let mut net : Int := 0
  let mut paid : Int := 0
  let mut returned : Int := 0
  let mut same := true
  let mut verified := true
  let mut different := false
  let mut last := 0
  for q in qs do
    let stop ← nat (← q.getObjVal? "epf") "stop"
    let serial := stop / 100 * 12 + stop % 100
    ensure (last == 0 || serial == last + 3) "wrongPriorScope"
    last := serial
    let ms ← rows q "months"
    ensure (ms.length == 3) "epfSeriesMonths"
    for m in ms do
      gross := gross + (← field m "gross" : Int)
      net := net + (← field m "net" : Int)
      paid := paid + (← field m "paidByDate" : Int)
      returned := returned + (← field m "returnedByDate" : Int)
    if (← str q "status") == "different" then different := true
    if !(← field q "numericMatch") then same := false
    if !(← field q "endToEnd") then verified := false
  return obj [("monthCount",toJson (qs.length * 3)),("gross",toJson gross),("net",toJson net),
    ("paidByDate",toJson paid),("returnedByDate",toJson returned),("numericMatch",toJson same),
    ("endToEnd",toJson verified),("filingVerified",toJson false),
    ("status",toJson (if different then "different" else if verified then "matched" else "review"))]

-- Index both sides by the same keys. Never expose a person or document ID in a difference.
private abbrev Pair := Option Json × Option Json
private abbrev Index := Std.TreeMap (String × String) Pair

private def put (idx : Index) (key : String × String) (row : Json)
    (left : Bool) (err : String) : R Index := do
  let (a,b) := idx.getD key (none,none)
  ensure (if left then a.isNone else b.isNone) err
  return idx.insert key (if left then (some row,b) else (a,some row))

private def indexRows (data : Json) (area : String) : R Index := do
  let mut idx : Index := {}
  for (side,left) in [("actual",true),("control",false)] do
    let part ← data.getObjVal? side
    if area == "cash" then
      for (period,r) in (← (← part.getObjVal? "cash").getObj?).fold (fun xs k v => (k,v)::xs) [] do
        idx ← put idx ("",period) r left "duplicateCash"
    else if area == "accounts" then
      for r in ← rows part "accounts" do
        idx ← put idx (← str r "person",← str r "period") r left "duplicateBalance"
    else
      for r in ← rows part (if left then "journal" else "movements") do
        let id ← str r "id"
        ensure (!id.trim.isEmpty) "invalidIdentifier"
        idx ← put idx (id,"") r left "duplicateMovement"
  return idx

private def amount? (r : Option Json) (k : String) : Option Int := do
  let cell ← (← r).getObjVal? k |>.toOption
  cell.getInt?.toOption

def balances (j : Json) : R Json := do
  let mut compared := 0
  let mut movements := 0
  let mut diffs := #[]
  for (area,fields) in [
      ("accounts",["net","paid","returned","due","overpaid","balance","ipnPaid","opvPaid","paidIncome"]),
      ("cash",["paid","returned","paidIncome","ipn","opv","remitted"])] do
    for ((key,(a,b)),i) in (← indexRows j area).toList.zipIdx do
      for k in fields do
        let ref := [("section",toJson area),("row",toJson (i+1)),("period",toJson key.2),("field",toJson k)]
        match amount? a k, amount? b k with
        | some x, some y =>
          compared := compared + 1
          if x != y then
            diffs := diffs.push (obj (ref ++ [("expected",toJson x),("actual",toJson y),("delta",toJson (y-x))]))
        | _, _ => diffs := diffs.push (obj (("reason",toJson "missingOrInvalid")::ref))
  if has (← j.getObjVal? "control") "movements" then
    for ((_,pair),i) in (← indexRows j "movements").toList.zipIdx do
      let diff := fun (k : String) => obj [("section",toJson "movements"),("row",toJson (i+1)),("field",toJson k)]
      match pair with
      | (some a,some b) =>
        movements := movements + 1
        -- The running balance is optional in the independent journal.
        let keys := ((← a.getObj?).fold (fun xs k _ => k::xs) []).erase "balance" ++
          (← b.getObj?).fold (fun xs k _ => k::xs) []
        for k in keys.eraseDups.mergeSort (· ≤ ·) do
          if !has a k || !has b k || a.getObjValD k != b.getObjValD k then
            diffs := diffs.push (diff k)
      | _ => diffs := diffs.push (diff "missingMovement")
  return obj [("compared",toJson compared),("movementRows",toJson movements),
    ("differences",toJson diffs),("status",toJson (if diffs.isEmpty then "matched" else "different"))]

end Payroll.Domain.EpfChain
