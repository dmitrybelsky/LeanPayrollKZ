import LeanPayrollKZ.RuleInput
import LeanPayrollKZ.LeaveRights
namespace Payroll.Domain
open Lean

private def components := ["amount","ipn","opv","paidIncome"]

private def ceilings (r : Json) (regime : String) : R Json := do
  let gross : Int ← field r "gross"
  let net : Int ← field r "net"
  let ipn : Int ← field r "ipn"
  let opv : Int ← field r "opv"
  let part := fun (a b c d : Int) => obj [("amount",toJson a),("ipn",toJson b),
    ("opv",toJson c),("paidIncome",toJson d)]
  if !provided r "services" then
    ensure (regime != "single") "singleSplitReview"
    return obj [(if regime == "contract" then "contract" else "wage",part net ipn opv gross)]
  let s ← r.getObjVal? "services"
  let fee : Int ← field s "fee"
  let tax : Int ← field s "ipn"
  let pension : Int ← field s "opv"
  let amount := fee - tax - pension - (← field s "so" : Int) - (← field s "vosms" : Int)
  return obj [("contract",part amount tax pension fee),("wage",part (net-amount) (ipn-tax) (opv-pension) (gross-fee))]

private def openingLots (r : Json) : R Json := do
  let parts ← r.getObjVal? "components"
  ensure (r.getObjValD "incomeType" == toJson "mixed" && (← parts.getObj?).size == 2) "openingComponents"
  let a ← parts.getObjVal? "wage"
  let b ← parts.getObjVal? "contract"
  ensure ((← a.getObj?).size == 4 && (← b.getObj?).size == 4) "openingComponents"
  for k in components do
    let total := (← nat a k)+(← nat b k)
    if k != "paidIncome" then ensure (total == (← nat r (if k == "amount" then "net" else k))) "openingComponents"
  return parts

def incomeLots (j : Json) : R Json := do
  let r ← j.getObjVal? "row"
  let regime ← opt j "regime" ""
  let initial ← if has r "components" then openingLots r else ceilings r regime
  let history : List Json ← opt j "history" []
  let mut lots := initial
  for e in ← opt j "events" ([] : List Json) do
    ensure (has e "incomeType" && components.all (has e)) "incompleteSplit"
    let kind ← str e "incomeType"
    ensure (has lots kind) "invalidIncomeType"
    let mut part ← lots.getObjVal? kind
    let back := (← str e "kind") == "return"
    let mut original := Json.null
    if let some last := history.getLast? then
      let date ← nat e "date"
      let mut src ← last.getObjVal? "after"
      for h in history do
        if (← nat h "date") > date then
          src ← h.getObjVal? "before"
          break
      original := (← ceilings src regime).getObjValD kind
    for k in components do
      let v : Int ← field e k
      let balance := (← field part k : Int) + (if back then v else -v)
      if !history.isEmpty && (k == "amount" || k == "ipn") then
        if !back && v != 0 then
          let paid := (← field (initial.getObjValD kind) k : Int) - balance
          ensure (paid ≤ (← opt original k (0:Int))) "splitExceedsAccrual"
      else ensure (balance ≥ 0) "splitExceedsAccrual"
      part := part.setObjVal! k (toJson balance)
    lots := lots.setObjVal! kind part
  return lots

def recognized (j : Json) : R Json := do
  let events : List Json ← fromJson? j
  let mut out := []
  for k in ["ipn","opv","paidIncome"] do
    let mut value : Int := 0
    let mut missing := false
    for e in events do
      if !has e k then
        missing := true
        break
      let n : Int ← field e k
      value := if (← str e "kind") == "return" then value-n else value+n
    out := (k,if missing then Json.null else toJson value)::out
  return obj out

def fundSummary (j : Json) : R Json := do
  let mut items := #[]
  let mut totals := obj [("byFund",obj []),("byPerson",obj []),("byPeriod",obj [])]
  let postings := [("pay","paid"),("refund","refunded"),("offsetIn","offsetIn"),("offsetOut","offsetOut")]
  let fields := postings.map Prod.snd ++ ["amount","debt","overdue","overpaid","penalty",
    "penaltyPaid","penaltyDebt","penaltyCredit"]
  for item in ← j.getArr? do
    let mut line := item
    let events ← rows item "events"
    for (k,name) in postings do
      let mut total := 0
      for e in events do
        if (← str e "kind") == k then total := total + (← nat e "amount")
      line := line.setObjVal! name (toJson total)
    items := items.push line
    for (key,attr) in [("byFund","fund"),("byPerson","person"),("byPeriod","period")] do
      let v ← line.getObjVal? attr
      let label := v.getStr?.toOption.getD v.compress
      let group ← totals.getObjVal? key
      let mut row := (group.getObjVal? label).toOption.getD (obj [])
      for k in fields do
        row := row.setObjVal! k (toJson ((← opt row k (0:Int))+(← field line k : Int)))
      totals := totals.setObjVal! key (group.setObjVal! label row)
  return totals.setObjVal! "items" (toJson items)



private def obligation (month : Nat) (fund : String) (amount : Int) :=
  obj [("month",toJson month),("fund",toJson fund),("amount",toJson amount)]

-- Service SO follows the act. A return unwinds only the cash components of its original lot.
def fundLots (j : Json) : R Json := do
  let row ← j.getObjVal? "row"
  let ym ← nat j "month"
  let single := has row "single"
  let mut entries := #[]
  if single then
    let due ← nat (row.getObjValD "single") "due"
    if due > 0 then entries := entries.push (obligation ym "ep" due)
  else
    let so ← if has row "services" then nat (row.getObjValD "services") "totalSO" else nat row "so"
    let sn ← nat row "sn"
    if so > 0 then entries := entries.push (obligation ym "so" so)
    if sn > 0 then entries := entries.push (obligation ym "sn" sn)
  let mut amounts := obj []
  let mut fields := []
  for k in ["ipn","opv","vosms","oosms","opvr","oppv"] do
    let amount ← nat row k
    if amount == 0 || (single && k != "oppv") then continue
    amounts := amounts.setObjVal! k (toJson amount)
    if k != "opv" && k != "ipn" then fields := k::fields
  let mut remaining ← nat row "gross"
  let mut issued : Std.HashMap String (Nat × Nat × Json) := {}
  let mut seen : Std.HashSet String := {}
  for e in ← rows j "events" do
    let .ok gross := nat e "paidIncome" | throw "fundAllocationRequired"
    let id ← str e "id"
    ensure (!id.trim.isEmpty && !seen.contains id) "duplicateEvent"
    seen := seen.insert id
    let kind ← str e "kind"
    ensure (["payment","return"].contains kind) "eventKind"
    let back := kind == "return"
    ensure (back || gross ≤ remaining) "fundAllocationMismatch"
    remaining := if back then remaining+gross else remaining-gross
    let ref ← str e (if back then "reference" else "id")
    let day ← nat e "date"
    ensure (validDate day) "eventScope"
    let mut paidOn := day
    let mut unreturned := gross
    let mut lot := obj []
    if back then
      let some (sent,available,original) := issued[ref]? | throw "invalidReturn"
      ensure (sent ≤ day) "invalidReturn"
      ensure (gross ≤ available) "fundAllocationMismatch"
      unreturned := available - gross
      paidOn := sent
      lot := original
    let mut part := e.getObjValD "allocation"
    if !has e "allocation" && !back && remaining == 0 then
      part := obj (fields.map fun k => (k,amounts.getObjValD k))
    let .ok alloc := part.getObj? | throw "fundAllocationRequired"
    ensure (alloc.size == fields.length && fields.all (has part)) "fundAllocationRequired"
    if single then
      ensure ((← nat e "ipn") == 0 && (← nat e "opv") == 0) "duplicateSingleShares"
    else
      part := (part.setObjVal! "ipn" (← e.getObjVal? "ipn")).setObjVal! "opv" (← e.getObjVal? "opv")
    if !back then lot := part
    for k in (if single then fields else fields ++ ["ipn","opv"]) do
      let .ok n := nat part k | throw "fundAllocationMismatch"
      let prior ← opt amounts k (0:Nat)
      let room ← if back then opt lot k (0:Nat) else pure prior
      ensure (n ≤ room) "fundAllocationMismatch"
      if n == 0 then continue
      if back then lot := lot.setObjVal! k (toJson (room-n))
      amounts := amounts.setObjVal! k (toJson (if back then prior+n else prior-n))
      entries := entries.push (obligation (paidOn/100) k (if back then -(n:Int) else n))
    issued := issued.insert ref (paidOn,unreturned,lot)
    if remaining == 0 then ensure ((← amounts.getObj?).fold (fun ok _ v => ok && v == toJson 0) true) "fundAllocationMismatch"
  let pending := obj ((← amounts.getObj?).fold (fun acc k v => if v == toJson 0 then acc else (k,v)::acc) [])
  return obj [("entries",toJson entries),("pending",pending)]

def restatePayment (j : Json) : R Json := do
  let e ← j.getObjVal? "event"
  let a ← j.getObjVal? "before"
  let b ← j.getObjVal? "after"
  let kind ← opt e "incomeType" ""
  if (← opt j "separate" false) && has a "services" && has b "services" then
    let old := (← ceilings a "company").getObjValD kind
    let current := (← ceilings b "company").getObjValD kind
    if old.getObjValD "ipn" != current.getObjValD "ipn" &&
        components.all (fun k => e.getObjValD k == old.getObjValD k) &&
        ["paidIncome","opv"].all (fun k => old.getObjValD k == current.getObjValD k) then
      return obj [("event",e.setObjVal! "ipn" (current.getObjValD "ipn")),
        ("log",obj [("original",old.getObjValD "paidIncome"),("revised",current.getObjValD "paidIncome"),
          ("originalIPN",old.getObjValD "ipn"),("revisedIPN",current.getObjValD "ipn")])]
  else if (← opt j "only" false) && e.getObjValD "paidIncome" == a.getObjValD "gross" &&
      e.getObjValD "amount" == a.getObjValD "net" && e.getObjValD "ipn" == a.getObjValD "ipn" &&
      e.getObjValD "opv" == a.getObjValD "opv" && (← nat b "gross") ≤ (← nat a "gross") &&
      !(["single","services","collection"].any fun k => has a k || has b k) then
    let revised := e.mergeObj (obj [("paidIncome",b.getObjValD "gross"),("ipn",b.getObjValD "ipn"),
      ("opv",b.getObjValD "opv")])
    return obj [("event",revised),("log",obj [("original",a.getObjValD "gross"),("revised",b.getObjValD "gross")])]
  return obj [("event",e)]

end Payroll.Domain
