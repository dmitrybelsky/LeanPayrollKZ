import LeanPayrollKZ.Family
import LeanPayrollKZ.Profiles

namespace Payroll.Domain
open Lean

private structure Account where
  employer : String
  contract : String
  month : Nat
  deriving BEq, ToJson

private structure Accrual where
  leave : Int := 0
  sickness : Int := 0
  compensation : Int := 0
  deriving BEq, ToJson, Inhabited

private def Accrual.total (a : Accrual) := a.leave + a.sickness + a.compensation

private abbrev Books := List (Account × Accrual)

private def uniqueDocuments (items : List Json) : R (List Json) := do
  let mut seen := []
  for item in items do
    let id ← reference item "id"
    ensure (validDate (← nat item "date")) "invalidDocumentDate"
    if let some prev := seen.lookup id then
      ensure (prev == item) "duplicateRevision"
    else seen := (id,item) :: seen
  return seen.reverse.map Prod.snd

private def readLeave (r : Json) (order : String) : R (Books × List (String × String)) := do
  let mut books : Books := []
  let mut owners := []
  for job in ← rows r "jobs" do
    ensure ((← str (job.getObjValD "event") "id") == order) "wrongOrder"
    let employer ← reference job "employer"
    let contract ← reference job "contract"
    owners := (employer,contract) :: owners
    for part in ← rows (job.getObjValD "orderBalance") "parts" do
      let key : Account := ⟨employer,contract,← nat part "month"⟩
      let a := (books.lookup key).getD {}
      let b : Accrual := ⟨a.leave + (← nat part "leave"),
        a.sickness + (← nat part "sickness"), a.compensation + (← nat part "compensation")⟩
      books := (key,b) :: books.filter (·.1 != key)
  ensure (!owners.isEmpty && owners.eraseDups == owners) "invalidOwners"
  return (books,owners)

private def changesFor (keys : List Account) (before after : Books) : Array Json := Id.run do
  let mut items := #[]
  for k in keys do
    let a := (before.lookup k).getD {}
    let b := (after.lookup k).getD {}
    if a != b then
      let delta : Accrual := ⟨b.leave-a.leave,b.sickness-a.sickness,b.compensation-a.compensation⟩
      items := items.push (obj [("month",toJson k.month),("contract",toJson k.contract),
        ("employer",toJson k.employer),("leave",toJson delta.leave),
        ("sickness",toJson delta.sickness),("compensation",toJson delta.compensation),
        ("total",toJson delta.total)])
  return items

-- The ordinal is assigned by the source, not by the file reader.
def revisionTime (r : Json) (day : Nat) (timed : Bool) : R (Nat × Nat) := do
  ensure (has r "minute" == timed && has r "sequence" == timed) "incompleteTimestamp"
  if !timed then return (day*1440+1439,0)
  let minute ← nat r "minute"
  let seq ← nat r "sequence"
  ensure (minute < 1440 && seq > 0) "invalidTimestamp"
  return (day*1440+minute,seq)

def benefitRevisions (evaluate : Json → Json) (j : Json) : R Json := do
  exactKeys j ["mode","person","order","versions","payments"]
  let person ← reference j "person"
  let order ← reference j "order"
  let versions ← uniqueDocuments (← rows j "versions")
  ensure (!versions.isEmpty)
  let mut prev := ""
  let timed := has (versions.headD Json.null) "minute"
  let mut last : Nat × Nat := (0,0)
  let mut books : Books := []
  let mut known := []
  let mut owners := []
  let mut current := Json.null
  let mut changes := #[]
  for v in versions do
    let id ← str v "id"
    let date ← nat v "date"
    let time ← revisionTime v date timed
    exactKeys v (["id","date","request"] ++ (if timed then ["minute","sequence"] else []) ++
      (if prev.isEmpty then [] else ["parent"]))
    ensure ((compare time last == .gt || (!timed && time == last)) && (← opt v "parent" "") == prev) "brokenRevision"
    let q ← v.getObjVal? "request"
    ensure (["singleLeave","concurrentLeave"].contains (← str q "mode"))
    current := evaluate q
    if has current "error" then throw (← str current "error")
    let (next,who) ← readLeave current order
    ensure (prev.isEmpty || owners == who) "changedOwners"
    owners := who
    known := (known ++ next.map Prod.fst).eraseDups
    let stamp := if timed then ["minute","sequence"].map (fun k => (k,v.getObjValD k)) else []
    changes := changes.push (obj (stamp ++ [("id",toJson id),("date",toJson date),
      ("jobs",current.getObjValD "jobs"),("warnings",current.getObjValD "warnings"),
      ("items",toJson (changesFor known books next))]))
    books := next
    prev := id
    last := time
  let payments ← uniqueDocuments (← rows j "payments")
  let mut paid : List (Account × Nat) := []
  for p in payments do
    exactKeys p ["id","date","employer","contract","month","amount"]
    let k : Account := ⟨← reference p "employer",← reference p "contract",← nat p "month"⟩
    let amount ← nat p "amount"
    ensure (known.contains k && amount > 0) "unmatchedPayment"
    paid := (k,amount + (paid.lookup k).getD 0) :: paid
  let mut balances := #[]
  for k in known do
    let gross := ((books.lookup k).getD {}).total
    let amount := (paid.lookup k).getD 0
    balances := balances.push (obj [("month",toJson k.month),("employer",toJson k.employer),
      ("contract",toJson k.contract),("gross",toJson gross),("paid",toJson amount),
      ("balance",toJson (gross-amount))])
  return obj [("person",toJson person),("order",toJson order),("changes",toJson changes),
    ("balances",toJson balances),("payments",toJson payments),("current",current)]

-- Compare documented full monthly awards. The floor alone never authorizes a payment.
def familyReview (j : Json) : R Json := do
  exactKeys j ["mode","birth","child","grants","care"]
  let birth ← nat j "birth"
  let child ← nat j "child"
  ensure (validDate birth && child > 0) "invalidFamilyClaim"
  let grants ← uniqueDocuments (← rows j "grants")
  let care ← rows j "care"
  ensure (!care.isEmpty || !grants.isEmpty)
  ensure (grants.length ≤ 1) "duplicateGrant"
  let mut grant := 0
  let mut blocked := false
  for g in grants do
    exactKeys g ["id","date","amount"]
    let date ← nat g "date"
    ensure (date ≥ birth) "invalidDocumentDate"
    grant := benefitMrp (birth/100) * (if child < 4 then 38 else 63)
    if grant != (← nat g "amount") || date/10000 != birth/10000 then blocked := true
  let mut months := #[]
  let mut last := 0
  for a in care do
    let revised := has a "revision"
    exactKeys a (["month","gross","opv","paidOn","document"] ++ (if revised then ["revision"] else []))
    let document ← reference a "document"
    let ym ← nat a "month"
    let paid ← nat a "paidOn"
    let gross ← nat a "gross"
    let opv ← nat a "opv"
    ensure (validDate (ym*100+1) && ym > last && ym ≥ birth/100 &&
      ym ≤ anniversary birth 18 / 100 && validDate paid && paid/100 ≥ ym && paid ≥ birth &&
      gross > 0 && opv ≤ gross) "invalidAwardMonth"
    last := ym
    let (minimum,floor) := careMinimum ym child
    let mut corrected := gross
    if revised then
      let rev ← a.getObjVal? "revision"
      exactKeys rev ["date","document","gross"]
      let date ← nat rev "date"
      ensure (validDate date && date ≥ paid && (← reference rev "document") != document)
        "invalidAwardRevision"
      corrected ← nat rev "gross"
    let ceiling := fundMaximum (birth/100)*4/10
    let review := corrected < floor || corrected > ceiling || opv != roundRatio gross 10
    if review then blocked := true
    let delta : Int := if review then 0 else Int.ofNat corrected - gross
    let pension : Int := if review then 0 else Int.ofNat (roundRatio corrected 10) - opv
    months := months.push (obj [("source",a),("minimum",toJson minimum),("floor",toJson floor),
      ("gap",toJson (floor-gross)),("blocked",toJson review),("grossDelta",toJson delta),
      ("opvDelta",toJson pension),("netDelta",toJson (delta-pension))])
  return obj [("grant",toJson grant),("grants",toJson grants),("months",toJson months),
    ("blocked",toJson blocked)]

end Payroll.Domain
