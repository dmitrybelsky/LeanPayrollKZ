import LeanPayrollKZ.Execution

namespace Payroll.Domain
open Lean

private def postingIssue (rule code field side : String) (e observed : Json) : Json :=
  flagRow rule code [("field",toJson field),("side",toJson side),("document",e.getObjValD "document"),
    ("person",e.getObjValD "person"),("id",e.getObjValD "id"),("kind",e.getObjValD "kind"),
    ("amount",e.getObjValD "amount"),("receipt",observed.getObjValD "receipt"),
    ("expected",e.getObjValD field),("actual",observed.getObjValD field)]

private def dimensions := ["organization","month","person","document","kind","amount","debit","credit",
  "contract","department","project","program","source","date","center","operation","origin","order"]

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
  let mut balances : Std.HashSet String := {}
  for row in ← opt j "rollforward" ([] : List Json) do
    let account ← payText row "account"
    let normal ← payText row "normal"
    ensure (!balances.contains account && ["debit","credit"].contains normal) "balanceScope"
    balances := balances.insert account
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
