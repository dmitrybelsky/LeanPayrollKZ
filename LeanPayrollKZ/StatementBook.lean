import LeanPayrollKZ.StatementLedger

namespace Payroll.Domain
open Lean

private abbrev Claim := String × String × String
private abbrev Leg := String × String
private def claimKey (x : Json) : R Claim := do
  return (← payText x "person", ← payText x "contract", ← payText x "obligation")

private structure Orders where
  versions : Std.HashMap String Nat := {}
  legs : Std.TreeMap Leg Json := {}
  banks : Std.HashMap Leg String := {}
  limits : Std.HashMap (Leg × Nat) Nat := {}
  dates : Std.HashMap (String × Nat) Nat := {}

-- Revisions are complete snapshots. A new instruction needs a new line.
private def instructions (j archive : Json) (day : Nat) : R Orders := do
  let mut book : Orders := {}
  for s in ← rows archive "statements" do
    let id ← payText s "id"
    let rev ← nat s "revision"
    let sent ← nat s "sent"
    ensure (s.getObjValD "organization" == j.getObjValD "organization" &&
      s.getObjValD "month" == j.getObjValD "month" && sent ≤ day &&
      book.dates.getD (id,rev-1) 0 ≤ sent && rev == book.versions.getD id 0 + 1) "statementRevision"
    discard (freezeStatement (archive.setObjVal! "statement" s))
    let mut legs := book.legs
    let mut banks := book.banks
    let mut limits := book.limits
    let lines ← rows s "lines"
    let count := (book.legs.keys.filter (·.1 == id)).length
    for line in lines do
      let key := (id,← payText line "line")
      if rev > 1 then ensure (lines.length == count && legs.contains key) "changedInstruction"
      if (← str line "channel") == "bank" then
        let code := ((normalizedIBAN (← str line "account")).drop 4).take 3
        ensure (← projectActive (← rows archive "banks") code sent) "inactiveBank"
        for project in ← rows archive "projects" do
          if project.getObjValD "id" == line.getObjValD "project" && (← paymentActive project sent) then
            ensure ((← payText project "bank") == code) "bankProject"
        banks := banks.insert key code
      if let some old := legs[key]? then
        ensure (old.setObjVal! "amount" (line.getObjValD "amount") == line) "changedInstruction"
      limits := limits.insert (key,rev) (← nat line "amount")
      legs := legs.insert key line
    book := ⟨book.versions.insert id rev,legs,banks,limits,book.dates.insert (id,rev) sent⟩
  ensure (!book.legs.isEmpty) "emptyStatement"
  return book

private abbrev Events := Std.HashMap Leg (Array Json)

-- Verify every cited revision before collapsing a repeated external receipt.
private def allocations (execution : Json) (book : Orders) : R (Events × Nat) := do
  let mut proofs : Std.HashMap String Json := {}
  let mut ops : Std.HashSet String := {}
  let mut events : Events := {}
  let mut ids : Std.HashSet String := {}
  for r in ← rows execution "receipts" do
    let receipt ← payText r "receipt"
    let operation ← payText r "operation"
    let bank := (← str r "channel") == "bank"
    let kinds := if bank then ["credit","return","rejected"] else ["cash","deposit","release","return"]
    ensure (kinds.contains (← str r "kind")) "channelEvent"
    let parts ← rows r "allocations"
    let mut normalized := #[]
    let mut total := 0
    for p in parts do
      let st ← payText p "statement"
      let rev ← nat p "revision"
      let some sent := book.dates[(st,rev)]? | throw "unknownRevision"
      let some line := book.legs[(st,← payText p "line")]? | throw "unknownLine"
      -- A later revision may cite the original credit, never create it retroactively.
      ensure ((← claimKey p) == (← claimKey line) &&
        (proofs.contains receipt || sent ≤ (← nat r "date"))) "allocationScope"
      if bank then
        ensure (book.banks[(st,← str p "line")]? == some (← payText r "bank")) "bankProject"
        if (← str r "kind") == "credit" then ensure (← paymentActive line (← nat r "date")) "inactiveAccount"
      let route := if bank then ["project","account"] else ["till"]
      ensure (("channel" :: route).all (fun k => line.getObjValD k == r.getObjValD k)) "paymentRoute"
      total := total + (← nat p "amount")
      normalized := normalized.push (p.setObjVal! "revision" (toJson 0))
    ensure (total > 0 && total == (← nat r "amount")) "receiptAmount"
    let proof := r.setObjVal! "allocations" (toJson normalized)
    if let some old := proofs[receipt]? then
      ensure (old == proof) "receiptConflict"
      continue
    ensure (!ops.contains operation) "duplicateOperation"
    ops := ops.insert operation
    proofs := proofs.insert receipt proof
    for p in parts do
      let key := (← str p "statement",← str p "line")
      let id ← payText p "id"
      ensure (!ids.contains id) "duplicateAllocation"
      ids := ids.insert id
      let some limit := book.limits[(key,← nat p "revision")]? | throw "unknownRevision"
      let mut e := obj [("revisionLimit",toJson limit),("part",toJson key.2),("id",toJson id),("amount",p.getObjValD "amount")]
      for k in ["kind","date","receipt","account","order","agent","agentReport","signed","rateBP","basis"] do
        if has r k then e := e.setObjVal! k (r.getObjValD k)
      if has p "reference" then e := e.setObjVal! "reference" (p.getObjValD "reference")
      events := events.insert key ((events.getD key #[]).push e)
  return (events,proofs.size)

private structure Total where
  ordered : Nat := 0
  paid : Nat := 0
  deposited : Nat := 0
  returned : Nat := 0

private def Total.add (x y : Total) : Total :=
  ⟨x.ordered+y.ordered,x.paid+y.paid,x.deposited+y.deposited,x.returned+y.returned⟩

-- Each import is cumulative within its source month. The journal keeps
-- previous source months too, so a different period cannot reuse a debit.
private def paymentHistory (j archive execution : Json) : R Unit := do
  let org ← payText j "organization"
  let receipts ← rows execution "receipts"
  let mut names : Std.HashSet String := {}
  let mut operations : Std.HashSet String := {}
  for r in receipts do
    names := names.insert (← payText r "receipt")
    operations := operations.insert (← payText r "operation")
  for old in ← opt j "prior" ([] : List Json) do
    ensure ((← payText old "organization") == org) "paymentHistory"
    let last ← rows (old.getObjValD "execution") "receipts"
    if old.getObjValD "month" == j.getObjValD "month" then
      let prev ← rows (old.getObjValD "archive") "statements"
      ensure ((← nat old "date") ≤ (← nat j "date") && receipts.take last.length == last &&
        (← rows archive "statements").take prev.length == prev) "paymentHistory"
    else
      for r in last do
        ensure (!names.contains (← payText r "receipt") &&
          !operations.contains (← payText r "operation")) "reusedPayment"

def statementBook (j : Json) : R Json := do
  let archive ← j.getObjVal? "archive"
  let execution ← j.getObjVal? "execution"
  let day ← nat j "date"
  let ym ← nat j "month"
  paymentHistory j archive execution
  let book ← instructions j archive day
  let (journal,count) ← allocations execution book
  let mut sums : Std.HashMap Claim Total := {}
  let mut claims : Std.TreeMap Claim Json := {}
  for c in ← rows archive "obligations" do
    let key ← claimKey c
    ensure (!claims.contains key) "duplicateObligation"
    claims := claims.insert key c
  let mut issues := #[]
  let mut bank := 0
  let mut cash := 0
  let mut lines := #[]
  for (key,line) in book.legs do
    let k ← claimKey line
    let some claim := claims[k]? | throw "unknownObligation"
    ensure (line.getObjValD "due" == claim.getObjValD "due") "obligationDate"
    let events := journal.getD key #[]
    let result ← executePayments (obj [("net",line.getObjValD "amount"),("asOf",toJson day),
      ("month",toJson ym),("due",line.getObjValD "due"),("events",toJson events),
      ("policy",toJson (← opt j "policy" ""))]) true
    let paid ← nat result "settled"
    if (← str line "channel") == "bank" then bank := bank+paid else cash := cash+paid
    let mut returned := 0
    for e in events do
      if (← str e "kind") == "return" then returned := returned + (← nat e "amount")
    let t : Total := ⟨← nat line "amount",paid,← nat result "deposited",returned⟩
    sums := sums.insert k ((sums.getD k {}).add t)
    issues := issues ++ (← rows result "issues").toArray
    lines := lines.push (obj [("statement",toJson key.1),("line",toJson key.2),("execution",result)])
  let mut totals : Std.TreeMap Leg (Nat × Total) := {}
  let mut obligations := #[]
  for (k,c) in claims do
    let t := sums.getD k {}
    let net ← nat c "net"
    ensure (t.ordered ≤ net) "overAllocation"
    if t.paid+t.deposited < net then issues := issues.push (flagRow "V017" "unsettled")
    let owner := (k.1,k.2.1)
    let (n,prior) := totals.getD owner (0,{})
    totals := totals.insert owner (n+net,prior.add t)
    obligations := obligations.push (c.mergeObj (obj [("paid",toJson t.paid),
      ("remaining",toJson (net-t.paid)),("deposited",toJson t.deposited),("returned",toJson t.returned)]))
  let mut controls ← indexLines (← rows execution "balances") ["person","contract"]
  let mut balances := #[]
  let mut returned := 0
  for (k,(net,t)) in totals do
    let key := [k.1,k.2]
    let row := obj [("person",toJson k.1),("contract",toJson k.2),("net",toJson net),
      ("paid",toJson t.paid),("remaining",toJson (net-t.paid)),("deposited",toJson t.deposited),
      ("debt",toJson (t.paid-net))]
    if controls[key]? != some row then issues := issues.push (flagRow "KZ20" "balanceMismatch")
    controls := controls.erase key
    balances := balances.push (row.setObjVal! "returned" (toJson t.returned))
    returned := returned+t.returned
  ensure controls.isEmpty "accountScope"
  return (resultOf issues).mergeObj (obj [("balances",toJson balances),("receipts",toJson count),
    ("obligations",toJson obligations),("lines",toJson lines),("bankNet",toJson bank),
    ("cashNet",toJson cash),("returned",toJson returned),("automaticWithholding",toJson 0)])

end Payroll.Domain
