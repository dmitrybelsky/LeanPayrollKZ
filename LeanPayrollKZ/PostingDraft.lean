import LeanPayrollKZ.PayPlan
import LeanPayrollKZ.Journal

namespace Payroll.Domain
open Lean

-- More specific rules win. Ties at the winning level require a decision.
private def routingRule (e : Json) (rules : List Json) (d : Nat) : R (Option Json) := do
  let mut rank := 0
  let mut chosen := none
  for r in rules do
    if !(← paymentActive r d) then continue
    if ["person","kind","project","department","contract"].any
        (fun k => has r k && r.getObjValD k != e.getObjValD k) then continue
    let weight := 1 + (if has r "person" then 16 else 0) + (if has r "kind" then 8 else 0) +
      (if has r "contract" then 4 else 0) + (if has r "department" then 2 else 0) +
      (if has r "project" then 1 else 0)
    if weight == rank then chosen := none
    if weight > rank then
      rank := weight
      chosen := some r
  return chosen

private def executionEntries (j : Json) (ym : Nat) : R (Array Json) := do
  let mut result := #[]
  let mut sources : Std.HashMap String (String × String × Nat × Nat) := {}
  let mut receipts : Std.HashSet String := {}
  for e in ← opt j "payments" ([] : List Json) do
    let d ← nat e "date"
    let id ← payText e "id"
    let who ← payText e "person"
    let receipt ← payText e "receipt"
    let k ← str e "kind"
    let n ← nat e "amount"
    ensure (!sources.contains id && !receipts.contains receipt && n > 0 && validDate d) "executionEvidence"
    receipts := receipts.insert receipt
    if k == "rejected" then continue
    let mut debit := "3350"
    let mut credit := "1030"
    let mut remaining := n
    if k == "return" || k == "release" then
      let ref ← payText e "reference"
      let some (owner,acct,left,when) := sources[ref]? | throw "unknownPayment"
      ensure (owner == who && n ≤ left && when ≤ d) "reversalMismatch"
      sources := sources.insert ref (owner,acct,left-n,when)
      if k == "release" then
        debit ← payText j "depositAccount"
        ensure (acct == debit) "wrongDeposit"
        credit := "1010"
      else
        ensure (acct == "1030" || acct == "1010") "wrongReversal"
        debit := acct
        credit := "3350"
        remaining := 0
    else if k == "repay" then
      debit ← payText e "ledgerAccount"
      credit ← payText e "account"
      ensure (["1010","1030"].contains debit && !["3350","1010","1030"].contains credit) "repaymentAccount"
      remaining := 0
    else if k == "deposit" then
      credit ← payText j "depositAccount"
      ensure (!["3350","1030","1010"].contains credit) "depositAccount"
    else if k == "cash" then credit := "1010"
    else if k == "advance" || k == "external" then
      credit ← payText e "ledgerAccount"
      ensure (["1030","1010"].contains credit) "executionAccount"
    else ensure (k == "credit") "unknownExecution"
    sources := sources.insert id (who,credit,remaining,d)
    if d/100 == ym then
      result := result.push (obj [("kind",toJson ("payment:"++k)),("person",toJson who),
        ("date",toJson d),("origin",toJson id),("document",toJson receipt),("amount",toJson n),
        ("debit",toJson debit),("credit",toJson credit)])
  return result

-- The payroll liability already exists. Using a special provision credits
-- the expense already charged in payroll, never a second credit to 3350.
private def specialReserves (items entries : List Json) (ym : Nat) : R (Array Json × Array Json) := do
  let mut postings := #[]
  let mut issues := #[]
  let mut seen := []
  let mut available : Std.HashMap (String × String × String × String) Nat := {}
  for e in entries do
    if (← str e "kind") == "gross" then
      let key := (← str e "person",← str e "contract",← str e "project",← str e "debit")
      available := available.insert key (available.getD key 0 + (← nat e "amount"))
  for r in items do
    let who ← payText r "person"
    let contract ← payText r "contract"
    let project ← payText r "project"
    let k ← str r "kind"
    let doc ← payText r "document"
    let d ← nat r "date"
    let cost ← payText r "expense"
    let reserve ← payText r "liability"
    let key := (who,contract,project,cost)
    let used ← nat r "used"
    let opening ← nat r "opening"
    let next ← nat r "target"
    ensure (["wellness","retirementService"].contains k && validDate d && d/100 == ym &&
      !seen.contains (key,k)) "specialReserveScope"
    seen := (key,k)::seen
    if !provided r "basis" || (k == "retirementService" && !provided r "retirement") ||
        used > opening || (used > 0 && !provided r "usage") || used > available.getD key 0 ||
        !available.contains key || cost == reserve || reserve == "3350" then
      issues := issues.push (flagRow "F105" "specialReserveEvidence"
        [("person",toJson who),("document",toJson doc),("kind",toJson k)])
      continue
    available := available.insert key (available.getD key 0 - used)
    let adjustment := (next:Int) - (opening-used : Nat)
    for (what,n) in [("use",-(used:Int)),(if adjustment > 0 then "increase" else "release",adjustment)] do
      if n == 0 then continue
      let (dt,ct) := if n > 0 then (cost,reserve) else (reserve,cost)
      postings := postings.push (obj [("kind",toJson ("special:"++k++":"++what)),("person",toJson who),
        ("date",toJson d),("contract",toJson contract),("project",toJson project),("document",toJson doc),
        ("origin",r.getObjValD (if what == "use" then "usage" else "basis")),
        ("debit",toJson dt),("credit",toJson ct),("amount",toJson n.natAbs)])
  return (postings,issues)

def postingDraft (j : Json) : R Json := do
  let org ← payText j "organization"
  let month ← nat j "month"
  ensure (validDate (month*100+1))
  let last := month*100+((monthLengths (month/100))[month%100-1]?).getD 0
  let mappings ← opt j "mappings" ([] : List Json)
  let funding ← opt j "funding" false
  let mut issues := #[]
  let mut entries := #[]
  let rowsIn ← rows j "entries"
  let payments ← executionEntries j month
  ensure (payments.isEmpty || !rowsIn.any (fun e => e.getObjValD "kind" == toJson "payment:salary"))
    "doublePaymentSource"
  let mut identities : Std.HashSet String := {}
  let mut seq : Std.HashMap String Nat := {}
  let (special,flags) ← specialReserves (← opt j "supplements" ([] : List Json)) rowsIn month
  issues := issues ++ flags
  for e in rowsIn ++ special.toList ++ payments.toList do
    let doc ← payText e "document"
    let person ← payText e "person"
    let k ← payText e "kind"
    let d ← opt e "date" last
    ensure (validDate d && d/100 == month && (← nat e "amount") > 0) "postingPeriod"
    let group := (toJson [org,toString month,doc,person,k]).compress
    let i := seq.getD group 0 + 1
    seq := seq.insert group i
    -- Explicit source lines distinguish equal instalments without relying on input order.
    let mut key := group ++ "/" ++ toString i
    let mut identity := (e.setObjVal! "id" Json.null).compress
    if has e "sourceLine" then
      let line ← payText e "sourceLine"
      key := group ++ "/line/" ++ line
      identity := (toJson [doc,line]).compress
    ensure (!identities.contains identity) "duplicateSourceLine"
    identities := identities.insert identity
    let mut row := ((e.setObjVal! "organization" (toJson org)).setObjVal! "month" (toJson month)).setObjVal!
      "id" (toJson key)
    if !k.startsWith "payment:" then
      let mut m := obj []
      if !mappings.isEmpty then
        match ← routingRule e mappings d with
        | none => issues := issues.push (flagRow "C018" "ambiguousOrMissing" [("id",toJson key),("person",toJson person)])
        | some chosen => m := chosen
      for name in ["center","program","source"] do
        if has m name then row := row.setObjVal! name (toJson (← payText m name))
      if has e "project" && !has row "center" && mappings.isEmpty then
        row := row.setObjVal! "center" (e.getObjValD "project")
      if (k == "gross" || has e "project") && !provided row "center" then
        issues := issues.push (flagRow "C018" "missingCentre" [("id",toJson key),("person",toJson person)])
      if funding && (!provided row "source" || !provided row "program") then
        issues := issues.push (flagRow "F111" "funding" [("id",toJson key),("person",toJson person)])
    entries := entries.push row
  return obj [("organization",toJson org),("month",toJson month),("entries",toJson entries),
    ("ready",toJson issues.isEmpty),("issues",toJson issues)]


def costScope (j : Json) : R Json := do
  let mut issues := #[]
  let rules ← rows j "rules"
  let balances ← rows j "balances"
  let mut used : Std.HashSet Nat := {}
  for e in balances do
    let dims := ["person","contract","department"].map fun k => (k,e.getObjValD k)
    let candidates := rules.zipIdx.filter fun (r,_) => dims.all fun (k,v) => r.getObjValD k == v
    let gross ← nat e "gross"
    let some (rule,i) := candidates.head? | do
      issues := issues.push (flagRow "C018" "noAllocation" (("amount",toJson gross)::dims))
      continue
    used := used.insert i
    let mut total := 0
    let mut seen := []
    for target in ← rows rule "targets" do
      let bp ← nat target "bp"
      let key := (← opt target "project" "", ← opt target "cost" "")
      if key.1.trim.isEmpty || !["sales","admin","production","auxiliary","overhead"].contains key.2 ||
          bp == 0 || seen.contains key then
        issues := issues.push (flagRow "C018" "invalidTarget" dims)
      seen := key::seen
      total := total+bp
    if total != 10000 then
      let remaining := roundSigned ((10000-(total:Int))*gross) 10000
      issues := issues.push (flagRow "V021" "shares" ([("bp",toJson total),("remaining",toJson remaining)] ++ dims))
  for (r,i) in rules.zipIdx do
    if !used.contains i then issues := issues.push (flagRow "C018" "unusedRule" [("person",r.getObjValD "person")])
  return obj [("ready",toJson issues.isEmpty),("issues",toJson issues)]


private def levyKey (x : Json) : R (String × String × Nat × Nat) := do
  return (← payText x "person", ← payText x "fund", ← nat x "period", ← nat x "month")

-- The event month selects the chart. The accrual period stays on each posting.
def fundPostings (j : Json) : R Json := do
  let ym ← nat j "month"
  let q ← field j "ledger" (α := FundLedger)
  ensure (q.asOf/100 == ym && q.mode == "funds" && !q.items.isEmpty) "fundScope"
  let ledger ← runFunds q
  let chart := (← journalBasis (obj [("month",toJson ym),("people",toJson ([] : List Json))])).getObjValD "chart"
  let mut prior : Std.HashMap (String × String × Nat × Nat) Nat := {}
  for p in ← rows j "prior" do
    let key ← levyKey p
    ensure (!prior.contains key) "duplicatePrior"
    prior := prior.insert key (← nat p "amount")
  let mut entries := #[]
  let mut recognitions : Std.HashMap (String × String × Nat × Nat) (Array Json) := {}
  let mut lines : Std.HashSet (String × String) := {}
  for r in ← opt j "recognitions" ([] : List Json) do
    let key ← levyKey r
    let line := (← payText r "document", ← payText r "line")
    let d ← nat r "date"
    ensure (validDate d && d/100 == ym && d ≤ q.asOf && !lines.contains line) "recognitionScope"
    lines := lines.insert line
    recognitions := recognitions.insert key ((recognitions.getD key #[]).push r)
  for item in ← rows ledger "items" do
    let key ← levyKey item
    let fund ← str item "fund"
    let base ← if fund == "ep" then payText j "singleAccount" else payText chart fund
    let dims := [("person",item.getObjValD "person"),("operation",toJson fund),
      ("origin",toJson ((toString (← nat item "period")) ++ "/" ++ toString (← nat item "month")))]
    let post := fun (k doc dt ct : String) (n d : Nat) => obj (dims ++
      [("kind",toJson k),("document",toJson doc),("amount",toJson n),("date",toJson d),
       ("debit",toJson dt),("credit",toJson ct)])
    for e in ← rows item "events" do
      let d ← nat e "date"
      if d/100 != ym then continue
      let k ← str e "kind"
      let id ← payText e "id"
      if k.startsWith "offset" then
        let via ← payText j "offsetAccount"
        let (dt,ct) := if k == "offsetIn" then (base,via) else (via,base)
        entries := entries.push (post ("offset:"++k) id dt ct (← nat e "amount") d)
        continue
      let acct ← if k.startsWith "penalty" then payText j "penaltyAccount" else pure base
      let (dt,ct) := if ["refund","penaltyRefund"].contains k then ("1030",acct) else (acct,"1030")
      entries := entries.push (post ("payment:"++k) id dt ct (← nat e "amount") d)
    let delta := ((← nat item "penalty"):Int) - prior.getD key 0
    prior := prior.erase key
    if delta != 0 then
      let cost ← payText j "expense"
      let acct ← payText j "penaltyAccount"
      let (dt,ct) := if delta > 0 then (cost,acct) else (acct,cost)
      if has j "recognitions" then
        let mut total := 0
        for r in recognitions.getD key #[] do
          let signed ← field r "amount" (α := Int)
          ensure (signed * delta > 0) "recognitionSign"
          total := total + signed
          let entry := post "penalty" (← payText r "document") dt ct signed.natAbs (← nat r "date")
          entries := entries.push (entry.setObjVal! "sourceLine" (r.getObjValD "line"))
        ensure (total == delta) "recognitionTotal"
        recognitions := recognitions.erase key
      else
        entries := entries.push (post "penalty" (← payText j "document") dt ct delta.natAbs q.asOf)
  ensure (recognitions.isEmpty) "unusedRecognition"
  ensure (prior.isEmpty) "unusedPrior"
  return ledger.setObjVal! "entries" (toJson entries)

end Payroll.Domain
