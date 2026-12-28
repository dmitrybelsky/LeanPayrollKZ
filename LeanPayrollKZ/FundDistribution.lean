import LeanPayrollKZ.Execution

namespace Payroll.Domain
open Lean

private abbrev FundKey := String × Nat × Nat × String

private def withCode {α : Type} (x : R α) (code : String) : R α :=
  match x with
  | .ok value => .ok value
  | .error _ => .error code

private def exactFields (j : Json) (fields : List String) (code : String) : R Unit := do
  match j with
  | .obj o => ensure (o.size == fields.length && fields.all (has j)) code
  | _ => throw code

private def fundKey (j fund : Json) : R FundKey := do
  exactFields j ["person", "period", "month"] "invalidFundKey"
  let person ← payText j "person"
  let period ← withCode (nat j "period") "invalidFundKey"
  let month ← withCode (nat j "month") "invalidFundKey"
  let fundName ← fund.getStr?
  return (person, period, month, fundName)

private def fundLine (j : Json) : R (FundKey × Nat) := do
  match j with
  | .obj o =>
      ensure (has j "amount" && has j "fund") "invalidFundOpening"
      let fund ← j.getObjVal? "fund"
      let ref ← fundKey (.obj ((o.erase compare "amount").erase compare "fund")) fund
      let amount ← withCode (nat j "amount") "invalidFundOpening"
      return (ref, amount)
  | _ => throw "invalidFundOpening"

private def post (entries : Std.HashMap FundKey (Array Json)) (ref : FundKey)
    (action code : String) (value date : Nat) : R (Std.HashMap FundKey (Array Json)) := do
  ensure (entries.contains ref) "unknownFundItem"
  let event := obj [("kind", .str action), ("amount", toJson value),
    ("id", .str code), ("date", toJson date)]
  return entries.insert ref ((entries.getD ref #[]).push event)

def distributeFunds (j : Json) : R Json := do
  let opening ← rows j "opening"
  let transfers ← rows j "transfers"
  let asOf ← nat j "asOf"
  let seen : List String ← field j "seen"
  let first ← nat j "first"
  let obligations ← rows j "obligations"
  let mut entries : Std.HashMap FundKey (Array Json) := {}
  let mut output : Array (FundKey × Json) := #[]
  for row in obligations do
    let (ref, _) ← fundLine row
    ensure (!entries.contains ref) "invalidFundOpening"
    entries := entries.insert ref #[]
    output := output.push (ref, row)
  for row in opening do
    let (ref, _) ← fundLine row
    ensure (!entries.contains ref && ref.2.1 < first) "invalidFundOpening"
    entries := entries.insert ref #[]
    output := output.push (ref, row)
  let mut ids := Std.HashSet.ofList seen
  for doc in transfers do
    match doc with | .obj _ => pure () | _ => throw "invalidFundDocument"
    let name ← payText doc "id"
    ensure (!ids.contains name) "duplicateFundDocument"
    ids := ids.insert name
    let date ← withCode (nat doc "date") "invalidDate"
    ensure (validDate date) "invalidDate"
    let kind ← withCode (str doc "kind") "invalidFundDocument"
    let amount ← withCode (nat doc "amount") "invalidFundDocument"
    ensure (date <= asOf && amount > 0) "invalidFundDocument"
    if kind == "offset" then
      exactFields doc ["id", "date", "kind", "amount", "fund", "source", "target"] "invalidOffset"
      let source ← doc.getObjVal? "source"
      let target ← doc.getObjVal? "target"
      ensure (source != target) "invalidOffset"
      let fund ← doc.getObjVal? "fund"
      entries ← post entries (← fundKey source fund) "offsetOut" ("offset/" ++ name) amount date
      entries ← post entries (← fundKey target fund) "offsetIn" ("offset/" ++ name) amount date
    else
      ensure (["pay", "refund", "penaltyPay", "penaltyRefund"].contains kind) "invalidFundDocument"
      exactFields doc ["id", "date", "kind", "amount", "fund", "parts"] "invalidFundDocument"
      let parts ← withCode (rows doc "parts") "invalidFundDocument"
      ensure (parts.length > 0) "invalidFundDocument"
      let fund ← doc.getObjVal? "fund"
      let mut total := 0
      let mut unique : Std.HashSet FundKey := {}
      let mut index := 0
      for part in parts do
        index := index + 1
        match part with | .obj _ => pure () | _ => throw "invalidFundPart"
        let value ← withCode (nat part "amount") "invalidFundPart"
        ensure (value > 0) "invalidFundPart"
        let .obj o := part | throw "invalidFundPart"
        let ref ← fundKey (.obj (o.erase compare "amount")) fund
        ensure (!unique.contains ref) "duplicateFundPart"
        unique := unique.insert ref
        entries ← post entries ref kind s!"{index}/{name}" value date
        total := total + value
      ensure (total == amount) "unbalancedFundDocument"
  for r in ← opt j "remits" ([] : List Json) do
    let m ← nat r "month"
    let refs := output.filter fun (key,_) => key.2.2 == (m,"ipn")
    let [(key,_)] := refs.toList | throw "remitAllocationRequired"
    entries ← post entries key "pay" ("remit/" ++ (← payText r "id")) (← nat r "amount") (← nat r "date")
  return .arr (output.map fun (ref,row) => row.setObjVal! "events" (.arr (entries.getD ref #[])))

end Payroll.Domain
