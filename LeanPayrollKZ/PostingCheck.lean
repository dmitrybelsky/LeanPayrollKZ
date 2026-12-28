import LeanPayrollKZ.Inventory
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

private def differingField (a b : Json) : String :=
  ((dimensions ++ ["receipt","line","reverses"]).find? fun k =>
    a.getObjValD k != b.getObjValD k).getD "id"

private def verifyMovements (t : Json) (expected actual : List Json) : R (Array Json) := do
  let mut issues := #[]
  let mut records ← movementIndex (← rows t "movements")
  let postings ← movementIndex actual
  for (id,e) in postings do
    if records[id]? != some e then
      let observed := records.getD id Json.null
      issues := issues.push (postingIssue "KZ21" "movementMismatch" (differingField e observed) "ledger" e observed)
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

-- Cancelled pairs stay in the general ledger. Only surviving entries match payroll.
-- Rebuild the liability using leave books, average earnings and the incremental
-- employer charges. Equal turnovers alone cannot identify the correct holder.
private def reserveInventory (journal change : Json) (active : Std.HashMap String Json) : R Unit := do
  let ym ← nat journal "month"
  let close := ym*100 + ((monthLengths (ym/100))[ym%100-1]?).getD 0
  let account ← payText change "liability"
  let mut movements : Std.TreeMap (String × String) Int := {}
  for id in ← field change "ids" (α := List String) do
    let some e := active[id]? | throw "reserveDocument"
    let key := (← payText e "person",← payText e "contract")
    let amount ← nat e "amount"
    let delta := if e.getObjValD "credit" == toJson account then (amount:Int) else -(amount:Int)
    movements := movements.insert key (movements.getD key 0 + delta)
  let mut opening : Int := 0
  let mut closing : Int := 0
  let mut people : Std.HashSet String := {}
  for raw in ← rows change "inventories" do
    let q ← fromJson? (α := Inventory) raw
    ensure (toJson q == raw && q.asOf == close && !people.contains q.person) "reserveScope"
    people := people.insert q.person
    let result ← runInventory q
    ensure (result.getObjValD "status" == toJson "ready") "reserveReview"
    for row in ← rows result "items" do
      let key := (q.person,← payText row "contract")
      let start : Int ← field row "opening"
      let target := (← field row "value" : Int) + (← field row "burden" : Int)
      ensure (target-start == movements.getD key 0) "reserveMovement"
      movements := movements.erase key
      opening := opening + start
      closing := closing + target
  ensure (!people.isEmpty && movements.isEmpty && (← field change "opening" : Int) == opening &&
    (← field change "closing" : Int) == closing) "reserveTotal"

private def liabilityChanges (journal : Json) (chart : Std.TreeMap String Json)
    (active : Std.HashMap String Json) : R Unit := do
  let mut seen : Std.HashSet String := {}
  let mut accounts : Std.HashSet String := {}
  for change in ← rows journal "changes" do
    let account ← payText change "liability"
    let ids ← field change "ids" (α := List String)
    let a := chart.getD account Json.null
    ensure (!accounts.contains account && !ids.isEmpty && a.getObjValD "normal" == toJson "credit" &&
      a.getObjValD "opening" == change.getObjValD "opening") "liabilityScope"
    accounts := accounts.insert account
    let mut total ← field change "opening" (α := Int)
    for id in ids do
      let some e := active[id]? | throw "liabilityScope"
      let plus := e.getObjValD "credit" == toJson account
      ensure (!seen.contains id && (plus != (e.getObjValD "debit" == toJson account))) "liabilityScope"
      seen := seen.insert id
      let n ← nat e "amount"
      total := total + if plus then (n:Int) else -(n:Int)
    ensure (total == (← field change "closing" : Int)) "liabilityChange"
    if has change "inventories" then reserveInventory journal change active
  for (id,e) in active do
    let k ← payText e "kind"
    if k.startsWith "reserve" || k.startsWith "special:" || k.startsWith "chargeUse:" ||
        ["leaveUse","penalty"].contains k ||
        accounts.contains (← str e "debit") || accounts.contains (← str e "credit") then
      ensure (seen.contains id) "missingLiability"

private def verifyJournal (j : Json) (actual : List Json) : R (Array Json) := do
  let journal := j.getObjValD "journal"
  let t := j.getObjValD "trial"
  let ym ← nat j "month"
  ensure (ym ≥ 202301 && ["month","organization"].all (fun k =>
    journal.getObjValD k == j.getObjValD k)) "journalScope"
  let first := ym*100+1
  let last := ym*100+((monthLengths (ym/100))[ym%100-1]?).getD 0
  let chart ← accountIndex (← rows journal "chart")
  let plan ← accountIndex (← rows t "plan")
  ensure (chart.keys == plan.keys) "chartMismatch"
  for (code,a) in chart.toList do
    let p := plan.getD code Json.null
    let start ← nat a "start"
    let stop ← nat a "end"
    ensure (validDate start && validDate stop && start ≤ stop && start ≤ last && first ≤ stop &&
      ["opening","normal"].all (fun k => a.getObjValD k == p.getObjValD k)) "chartMismatch"
  let docs ← rows journal "documents"
  discard <| movementIndex docs
  let history ← rows journal "history"
  ensure (docs.take history.length == history) "journalHistory"
  let mut index : Std.HashMap String Json := {}
  let temporary ← opt j "temporaryAccounts" ([] : List String)
  for e in docs do
    let day ← opt e "date" last
    ensure (validDate day && day/100 == ym && (← nat e "amount") > 0 &&
      ["month","organization"].all (fun k => e.getObjValD k == j.getObjValD k)) "documentScope"
    for key in ["document","kind","person"] do discard <| payText e key
    let kind ← str e "kind"
    if kind.startsWith "payment:" || kind.startsWith "offset:" || kind == "penalty" then
      ensure (has e "date") "paymentDate"
    if has e "project" || kind == "gross" || kind.startsWith "reserve" then
      for key in ["center","program","source"] do discard <| payText e key
    ensure (!(← opt e "temporary" false) && (← str e "debit") != (← str e "credit")) "documentScope"
    for side in ["debit","credit"] do
      ensure (!temporary.contains (← str e side)) "temporaryAccount"
      let a := chart.getD (← payText e side) Json.null
      ensure (a != Json.null && (← nat a "start") ≤ day && day ≤ (← nat a "end")) "accountDate"
    if has e "reverses" then
      let id ← payText e "reverses"
      let some prior := index[id]? | throw "invalidReversal"
      ensure ((← opt prior "date" last) ≤ day && e.getObjValD "credit" == prior.getObjValD "debit" &&
        e.getObjValD "debit" == prior.getObjValD "credit" &&
        dimensions.all (fun k => ["credit","debit","date","document"].contains k ||
          e.getObjValD k == prior.getObjValD k)) "invalidReversal"
      index := index.erase id
    else
      index := index.insert (← payText e "id") e
  liabilityChanges journal chart index
  let mut issues ← checkTrial j docs docs
  let posted ← movementIndex actual
  for id in Std.TreeSet.ofList (index.keys ++ posted.keys) do
    let e := index.getD id Json.null
    let a := posted.getD id Json.null
    if e == Json.null then
      issues := issues.push (postingIssue "PCC09" "unexpectedPosting" "id" "journal" a e)
    else if e != a then
      issues := issues.push (postingIssue "PCC09" "journalMismatch" (differingField e a) "journal" e a)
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
  if has j "journal" then issues := issues ++ (← verifyJournal j (← rows j "actual"))
  else if has j "trial" then issues := issues ++ (← checkTrial j expected (← rows j "actual"))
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
  let allowed := !has j "journal" && draft.isEmpty && issues.all (fun f => f.getObjValD "code" == toJson "missing")
  let missing := actual.toList.map (·.getObjValD "id")
  let pending := if allowed then expected.filter (fun e => missing.contains (e.getObjValD "id")) else []
  let result := obj [("ready",toJson issues.isEmpty),("issues",toJson issues),("pending",toJson pending)]
  return if has j "journal" then result.setObjVal! "journalVerified" (toJson issues.isEmpty) else result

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
    let pairs := ([m3,m2,m1].zip [m2,m1,month]).zip (amounts.zip amounts.tail)
    let changes := pairs.filterMap fun ((prev,on),(a,b)) =>
      if a == b then none else some (obj [
        ("person",toJson key.1),("kind",toJson key.2),
        ("previousMonth",toJson prev),("month",toJson on),
        ("previous",toJson a),("current",toJson b),("change",toJson (b-a))])
    (out.1 ++ [series], out.2 ++ changes)) (([], []) : List Json × List Json)
  pure (obj [("month", toJson month), ("periods", toJson [m3, m2, m1, month]),
             ("series", toJson result.1), ("changes", toJson result.2)])

end Payroll.Domain
