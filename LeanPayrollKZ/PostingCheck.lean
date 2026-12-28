import LeanPayrollKZ.Execution

namespace Payroll.Domain
open Lean

private def postingIssue (rule code field side : String) (e observed : Json) : Json :=
  flagRow rule code [("field",toJson field),("side",toJson side),("document",e.getObjValD "document"),
    ("person",e.getObjValD "person"),("id",e.getObjValD "id"),("kind",e.getObjValD "kind"),
    ("amount",e.getObjValD "amount"),("receipt",observed.getObjValD "receipt"),
    ("expected",e.getObjValD field),("actual",observed.getObjValD field)]

private def dimensions := ["organization","month","person","document","kind","amount","debit","credit",
  "contract","department","project","program","source","date","center","operation","origin","order","sourceLine"]

private def compareSide (temporaryAccounts : List String) (side : String)
    (expected observed : List Json) : R (Array Json) := do
  let mut issues := #[]
  let mut index : Std.TreeMap String Json := {}
  for row in observed do
    let id ← payText row "id"
    if index.contains id then
      issues := issues.push (postingIssue "PCC09" "duplicate" "id" side row row)
      continue
    index := index.insert id row
  for e in expected do
    let id ← str e "id"
    let k ← str e "kind"
    let some a := index[id]? | do
      let code := if k.startsWith "payment:" then "V020" else "KZ21"
      issues := issues.push (postingIssue code "missing" "id" side e Json.null)
      continue
    index := index.erase id
    if side == "actual" && (← opt a "receipt" "").trim.isEmpty then
      issues := issues.push (postingIssue "PCC09" "receipt" "receipt" side e a)
    if (← opt a "temporary" false) then
      issues := issues.push (postingIssue "V022" "temporary" "temporary" side e a)
    for field in dimensions do
      let account := field == "debit" || field == "credit"
      if account then
        let value ← opt a field ""
        if value.trim.isEmpty || temporaryAccounts.contains value then
          issues := issues.push (postingIssue "V022" "suspense" field side e a)
          continue
      if field == "project" && k == "gross" && (← opt a "project" "").trim.isEmpty then
        issues := issues.push (postingIssue "C018" "missingCentre" field side e a)
        continue
      if e.getObjValD field != a.getObjValD field then
        issues := issues.push (postingIssue "KZ21" "difference" field side e a)
  for (_,a) in index.toList do
    issues := issues.push (postingIssue "KZ21" "unexpected" "id" side a a)
  return issues

private def accountIndex (xs : List Json) : R (Std.TreeMap String Json) := do
  let mut result := {}
  for a in xs do
    let code ← payText a "account"
    ensure (!result.contains code && ["debit","credit"].contains (← str a "normal")) "balanceScope"
    result := result.insert code a
  return result

private def movementIndex (xs : List Json) : R (Std.HashMap String Json) := do
  let mut lines : Std.HashSet (String × String) := {}
  let mut result : Std.HashMap String Json := {}
  for e in xs do
    let key := (← payText e "receipt", ← payText e "line")
    let id ← payText e "id"
    ensure (!lines.contains key) "duplicateDocumentLine"
    ensure (!result.contains id) "duplicateMovement"
    lines := lines.insert key
    result := result.insert id e
  return result

private def verifyMovements (t : Json) (expected actual : List Json) : R (Array Json) := do
  let mut issues := #[]
  let mut records ← movementIndex (← rows t "movements")
  let postings ← movementIndex actual
  for (id,e) in postings do
    if records[id]? != some e then
      issues := issues.push (postingIssue "KZ21" "movementMismatch" "id" "ledger" e (records.getD id Json.null))
    records := records.erase id
  for (_,e) in records do
    issues := issues.push (postingIssue "KZ21" "unexpectedMovement" "id" "ledger" e e)
  for e in expected do
    if e.getObjValD "kind" == toJson "penalty" && !(payText e "sourceLine").isOk then
      issues := issues.push (postingIssue "F109" "missingRecognition" "sourceLine" "plan" e Json.null)
  for spec in ← opt t "required" ([] : List Json) do
    let kind ← payText spec "kind"
    let fields ← field spec "fields" (α := List String)
    ensure (!fields.isEmpty && fields.all dimensions.contains) "dimensionScope"
    for e in expected do
      if kind != "*" && e.getObjValD "kind" != toJson kind then continue
      for k in fields do
        if !has e k || e.getObjValD k == Json.null || ((e.getObjValD k).getStr?.toOption.getD "x").trim.isEmpty then
          issues := issues.push (postingIssue "F111" "missingDimension" k "plan" e Json.null)
  return issues

-- Plan openings are signed in each account's normal direction. Never net the two turnovers.
private def checkTrial (j : Json) (expected actual : List Json) : R (Array Json) := do
  let t ← j.getObjVal? "trial"
  ensure (["organization","month"].all (fun k => t.getObjValD k == j.getObjValD k)) "trialScope"
  let plan ← accountIndex (← rows t "plan")
  let balances ← accountIndex (← rows t "balances")
  let mut issues ← verifyMovements t expected actual
  let mut sums : Std.HashMap String (Nat × Nat) := {}
  for e in expected do
    for side in ["debit","credit"] do
      let code ← str e side
      if !plan.contains code then
        issues := issues.push (flagRow "KZ21" "unplannedAccount" [("account",toJson code),("id",e.getObjValD "id")])
  for e in actual do
    let n ← nat e "amount"
    let d ← str e "debit"
    let c ← str e "credit"
    let (dd,dc) := sums.getD d (0,0)
    sums := sums.insert d (dd+n,dc)
    let (cd,cc) := sums.getD c (0,0)
    sums := sums.insert c (cd,cc+n)
  for code in Std.TreeSet.ofList (plan.keys ++ balances.keys) do
    let attrs := [("account",toJson code)]
    let some p := plan[code]? | do
      issues := issues.push (flagRow "KZ21" "unexpectedAccount" attrs)
      continue
    let some b := balances[code]? | do
      issues := issues.push (flagRow "KZ21" "missingAccount" attrs)
      continue
    let opening ← field p "opening" (α := Int)
    if b.getObjValD "normal" != p.getObjValD "normal" || (← field b "opening" : Int) != opening then
      issues := issues.push (flagRow "KZ21" "opening" attrs)
    let (d,c) := sums.getD code (0,0)
    let dt := (d : Int) - (← nat b "debit")
    let ct := (c : Int) - (← nat b "credit")
    if dt != 0 || ct != 0 then
      issues := issues.push (flagRow "KZ21" "turnover" (attrs ++ [("debitDelta",toJson dt),("creditDelta",toJson ct)]))
    let net := (d : Int) - c
    let delta := opening + (if (← str p "normal") == "debit" then net else -net) - (← field b "closing" : Int)
    if delta != 0 then
      issues := issues.push (flagRow "KZ21" "closingBalance" (("delta",toJson delta)::attrs))
  return issues

def postingCheck (j : Json) : R Json := do
  let month ← nat j "month"
  ensure (validDate (month*100+1)) "invalidMonth"
  let org ← payText j "organization"
  let temporaryAccounts ← opt j "temporaryAccounts" ([] : List String)
  let expected ← rows j "expected"
  ensure (!expected.isEmpty) "missingExpected"
  let mut ids : Std.HashSet String := {}
  for e in expected do
    let id ← payText e "id"
    ensure (!ids.contains id && (← nat e "amount") > 0 && (← opt e "month" month) == month &&
      (← opt e "organization" org) == org) "invalidExpected"
    ids := ids.insert id
    for k in ["person","document","kind","debit","credit"] do discard (payText e k)
  let draft ← compareSide temporaryAccounts "draft" expected (← rows j "draft")
  let actual ← compareSide temporaryAccounts "actual" expected (← rows j "actual")
  let mut issues := draft ++ actual
  if has j "trial" then issues := issues ++ (← checkTrial j expected (← rows j "actual"))
  let mut balances : Std.HashSet String := {}
  for row in ← opt j "rollforward" ([] : List Json) do
    let account ← payText row "account"
    let normal ← payText row "normal"
    ensure (!balances.contains account && ["debit","credit"].contains normal) "balanceScope"
    balances := balances.insert account
    if !expected.any (fun e => ["debit","credit"].any (fun k => e.getObjValD k == toJson account)) then
      issues := issues.push (flagRow "KZ21" "unexpectedAccount" [("account",toJson account)])
    let mut closing ← field row "opening" (α := Int)
    for entry in ← rows j "actual" do
      let n ← nat entry "amount"
      for side in ["debit","credit"] do
        if (← str entry side) == account then
          closing := closing + (if normal == side then (n:Int) else -(n:Int))
    let delta := closing - (← field row "closing" (α := Int))
    if delta != 0 then issues := issues.push (flagRow "KZ21" "closingBalance"
      [("account",toJson account),("delta",toJson delta)])
  -- Dispatch only the absent lines, never resend an accepted line to fix another.
  let allowed := draft.isEmpty && issues.all (fun f => f.getObjValD "code" == toJson "missing")
  let missing := actual.toList.map (·.getObjValD "id")
  let pending := if allowed then expected.filter (fun e => missing.contains (e.getObjValD "id")) else []
  return obj [("ready",toJson issues.isEmpty),("issues",toJson issues),("pending",toJson pending)]

private structure CostRow where
  person : String
  kind : String
  amount : Int

private structure CostPeriod where
  month : Nat
  rows : List CostRow

private def parseCostRow (j : Json) : R CostRow := do
  pure { person := ← payText j "person", kind := ← payText j "kind"
         amount := ← (field j "amount" : R Int) }

private def parseCostPeriod (j : Json) : R CostPeriod := do
  let month ← nat j "month"
  ensure (validDate (month * 100 + 1)) "invalidMonth"
  pure { month := month, rows := ← (← rows j "rows").mapM parseCostRow }

private def previousMonth (month : Nat) : Nat :=
  if month % 100 == 1 then (month / 100 - 1) * 100 + 12 else month - 1

private def costKeys (ps : List CostPeriod) : List (String × String) :=
  ps.foldl (fun keys p => p.rows.foldl (fun ks r =>
    let key := (r.person, r.kind)
    if ks.contains key then ks else ks ++ [key]) keys) []

private def costSum (p : CostPeriod) (key : String × String) : Int :=
  p.rows.foldl (fun total r =>
    if r.person == key.1 && r.kind == key.2 then total + r.amount else total) 0

def costHistory (j : Json) : R Json := do
  let month ← nat j "month"
  ensure (validDate (month * 100 + 1)) "invalidMonth"
  let periods ← (← rows j "periods").mapM parseCostPeriod
  let m1 := previousMonth month
  let m2 := previousMonth m1
  let m3 := previousMonth m2
  ensure (periods.map CostPeriod.month == [m3, m2, m1, month]) "invalidPeriods"
  let result := (costKeys periods).foldl (fun out key =>
    let amounts := periods.map (fun p => costSum p key)
    let series := obj [("person", toJson key.1), ("kind", toJson key.2),
                       ("amounts", toJson amounts)]
    match amounts with
    | [_, _, previous, current] =>
      let changes := if current == previous then out.2 else out.2 ++ [
        obj [("person", toJson key.1), ("kind", toJson key.2),
             ("previous", toJson previous), ("current", toJson current),
             ("change", toJson (current - previous))]]
      (out.1 ++ [series], changes)
    | _ => (out.1 ++ [series], out.2)) (([], []) : List Json × List Json)
  pure (obj [("month", toJson month), ("periods", toJson [m3, m2, m1, month]),
             ("series", toJson result.1), ("changes", toJson result.2)])

end Payroll.Domain
