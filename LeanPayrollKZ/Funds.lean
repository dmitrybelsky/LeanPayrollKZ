import LeanPayrollKZ.Calendar
import LeanPayrollKZ.Time

namespace Payroll
open Lean

structure FundEntry where
  id : String
  kind : String
  date : Nat
  amount : Nat
  deriving FromJson, ToJson

structure FundItem where
  person : String
  period : Nat
  fund : String
  month : Nat
  amount : Nat
  events : List FundEntry
  deriving FromJson, ToJson

structure RateExtension where
  through : Nat
  document : String
  rates : List (Nat × Nat)
  deriving FromJson, ToJson

structure FundLedger where
  extension? : Option RateExtension
  monitoring? : Option String
  mode : String
  asOf : Nat
  items : List FundItem
  deriving FromJson, ToJson

structure PenaltySlice where
  first : Nat
  last : Nat
  days : Nat
  rateBP : Nat
  principal : Nat
  multiplierBP : Nat
  deriving ToJson

-- Effective dates published by the National Bank, not announcement dates.
def bankRates : List (Nat × Nat) :=
  [(20230101,1675),(20230828,1650),(20231009,1600),(20231127,1575),
   (20240122,1525),(20240226,1475),(20240603,1450),(20240715,1425),(20241202,1525),
   (20250311,1650),(20251013,1800),(20260101,1800),(20260608,1700),(20260727,1675),
   (20260907,1625),(20261027,1575)]

private def fundDeadline (ym : Nat) : Nat :=
  let next := if ym%100 == 12 then ym+89 else ym+1
  let date := next*100+25
  if next > 202712 then date else
  ((List.range 7).map (date+·) |>.find? (fun d => dayNorm d 5 40 > 0)).getD date

private def civilDates := allDates.toArray

-- (after, through]. Only rate changes and payments break an interval.
private def charge (rates : List (Nat × Nat)) (after through principal : Nat) (monitored : Bool)
    (acc : List PenaltySlice) : Except String (List PenaltySlice) := do
  if after ≥ through || principal == 0 then return acc
  if through > 20261226 && rates.length == bankRates.length then throw "rateHistoryRequired"
  let mut rows := acc
  let mut cursor := ordinal after + 1
  for ((d,r),i) in rates.zipIdx do
    if d > through then break
    let next := (rates[i+1]?).map (fun x => ordinal x.1) |>.getD civilDates.size
    let stop := min next (ordinal through + 1)
    if stop ≤ cursor then continue
    let mult := if monitored && d ≥ 20260101 then 6500 else 12500
    rows := ⟨civilDates[cursor]!,civilDates[stop-1]!,stop-cursor,r,principal,mult⟩ :: rows
    cursor := stop
  return rows

private def fundBalance (q : FundLedger) (item : FundItem) : Except String Json := do
  if !validDate (item.period*100+1) || !validDate (item.month*100+1) ||
      (item.fund == "opvr" && item.period < 202401) ||
      (["sn","ep"].contains item.fund && item.month != item.period) ||
      item.period > item.month || item.month > q.asOf/100 || item.person.trim.isEmpty ||
      !["opv","ipn","sn","so","oppv","opvr","vosms","oosms","ep"].contains item.fund then
    throw "invalidFundItem"
  let rates := bankRates ++ (q.extension?.map (·.rates)).getD []
  let monitored := q.monitoring?.isSome && ["ipn","sn"].contains item.fund
  let due := fundDeadline item.month
  let mut cursor := due
  let mut balance : Int := item.amount
  let mut penaltyPaid := 0
  let mut segments := []
  for e in item.events.mergeSort (fun a b => a.date ≤ b.date) do
    if e.id.trim.isEmpty || e.amount == 0 || !validDate e.date || e.date > q.asOf then
      throw "invalidFundEvent"
    segments ← charge rates cursor e.date balance.toNat monitored segments
    cursor := max cursor e.date
    match e.kind with
    | "pay" | "offsetIn" => balance := balance - e.amount
    | "refund" | "offsetOut" =>
      if e.amount > (-balance).toNat then throw "insufficientCredit"
      balance := balance + e.amount
    | "penaltyPay" => penaltyPaid := penaltyPaid + e.amount
    | "penaltyRefund" =>
      if e.amount > penaltyPaid then throw "insufficientPenaltyPayment"
      penaltyPaid := penaltyPaid - e.amount
    | _ => throw "invalidFundEvent"
  segments ← charge rates cursor q.asOf balance.toNat monitored segments
  let num := (segments.map fun s => s.principal*s.rateBP*s.days*s.multiplierBP).sum
  let fee := roundRatio num (365*10000*10000)
  let result := Json.mkObj [("person",toJson item.person),("period",toJson item.period),
    ("month",toJson item.month),("fund",toJson item.fund),("amount",toJson item.amount),
    ("events",toJson item.events),("deadline",toJson due),("debt",toJson balance.toNat),
    ("overpaid",toJson (-balance).toNat),("overdue",toJson (if due < q.asOf then balance.toNat else 0)),
    ("penaltyPaid",toJson penaltyPaid),("penaltyDebt",toJson (fee-penaltyPaid)),
    ("penaltyCredit",toJson (penaltyPaid-fee)),("penalty",toJson fee),("segments",toJson segments.reverse)]
  -- Retain the nominal 25th, but never certify a date outside the calendar.
  return if supportedYear (due/10000) then result
    else result.setObjVal! "deadlineReview" (toJson "calendarRequired")

def runFunds (q : FundLedger) : Except String Json := do
  if !validDate q.asOf || q.monitoring?.any (·.trim.isEmpty) then throw "invalidDate"
  if let some ext := q.extension? then
    if ext.document.trim.isEmpty || !validDate ext.through || ext.through < q.asOf ||
        ext.rates.head?.map Prod.fst != some 20261227 then throw "invalidRates"
    let mut last := 20261226
    for (d,bp) in ext.rates do
      if !validDate d || d ≤ last || d > ext.through || bp == 0 || bp > 10000 then throw "invalidRates"
      last := d
  let mut seen := Std.HashSet.emptyWithCapacity (α := String × Nat × Nat × String)
  let mut ids := Std.HashSet.emptyWithCapacity (α := String)
  let mut offsets := Std.HashMap.emptyWithCapacity (α := String) (β := String × Nat × Nat × String × String × Nat × Nat)
  for i in q.items do
    let key := (i.person,i.period,i.month,i.fund)
    if seen.contains key then throw "duplicateFundItem"
    seen := seen.insert key
    for e in i.events do
      if ids.contains e.id then throw "duplicateFundEntry"
      if let some (fund,date,amt,kind,owner,period,month) := offsets[e.id]? then
        if i.fund != fund || e.amount != amt || e.date != date || kind == e.kind ||
            !["offsetIn","offsetOut"].contains e.kind then throw "unpairedOffset"
        if (owner == i.person && period == i.period && month == i.month) ||
            (owner != i.person && !["ipn","sn"].contains fund) then throw "invalidOffset"
        offsets := offsets.erase e.id
      else if ["offsetIn","offsetOut"].contains e.kind then
        offsets := offsets.insert e.id (i.fund,e.date,e.amount,e.kind,i.person,i.period,i.month)
        continue
      ids := ids.insert e.id
  if !offsets.isEmpty then throw "unpairedOffset"
  let results ← q.items.mapM (fundBalance q)
  return Json.mkObj [("items",toJson results)]

end Payroll
