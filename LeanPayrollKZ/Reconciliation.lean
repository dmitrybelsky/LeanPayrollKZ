import LeanPayrollKZ.RuleInput

namespace Payroll.Domain
open Lean

private def recoveryKey (x : Json) : R (String × String × String) := do
  return (← str x "document",← str x "person",← str x "period")

def recoveryLimits (j : Json) : R Json := do
  let payments ← j.getObjVal? "payments"
  let mut limits : Std.HashMap (String × String × String) Nat := {}
  let mut sources : Std.HashMap ((String × String × String) × String × String) Nat := {}
  for r in ← rows j "replay" do
    limits := limits.insert (← recoveryKey r) (-(← field r "netBeforeOrders" : Int)).toNat
  for r in ← rows j "reductions" do
    sources := sources.insert (← recoveryKey r,← str r "contract",← str r "event") (← nat r "netLimit")
  for edit in ← rows j "corrections" do
    for c in ← opt edit "recover" ([] : List Json) do
      let paid ← nat c "paidNet"
      if paid == 0 then continue
      let p := payments.getObjValD (← str c "payment")
      let person ← str edit "person"
      ensure (p.getObjValD "amount" == toJson paid && p.getObjValD "person" == toJson person) "leavePaymentEvidence"
      let key := (← str edit "supersedes",person,← str p "period")
      let amount := paid - (← nat c "revisedNet")
      let some remaining := limits[key]? | throw "leaveTaxDeltaReview"
      ensure (amount ≤ remaining) "leaveTaxDeltaReview"
      let src := (key,← str c "contract",← str c "event")
      ensure (amount == 0 || sources.contains src) "leaveDebtSource"
      let allowance := sources.getD src 0
      ensure (amount ≤ allowance) "leaveNetSourceReview"
      limits := limits.insert key (remaining-amount)
      sources := sources.insert src (allowance-amount)
  return toJson true

private def groupDelta (x : Json) (group key : String) : R Int := do
  let readValue := fun (side : String) => opt ((x.getObjValD side).getObjValD group) key (0:Int)
  return (← readValue "after")-(← readValue "before")

def taxReplay (j : Json) : R Json := do
  let mut result := #[]
  for v in ← j.getArr? do
    let date ← nat v "date"
    let changes ← rows v "changes"
    let leave ← opt v "leaveChanges" ([] : List Json)
    let periods ← (changes ++ leave).mapM fun c => str c "period"
    let mm := toString (date/100%100)
    let recorded := toString (date/10000) ++ (if mm.length == 1 then "-0" else "-") ++ mm
    for p in periods.eraseDups.mergeSort (· ≤ ·) do
      let some y := (p.take 4).toNat? | throw "invalidPeriod"
      let change := (changes.find? fun c => c.getObjValD "period" == toJson p).getD Json.null
      let delta := change.getObjValD "delta"
      let mut row := [("document",v.getObjValD "id"),("person",v.getObjValD "person"),
        ("accrualYear",toJson y),("priorYearReview",toJson (decide (y < date/10000))),
        ("recorded",toJson recorded),("period",toJson p)]
      for k in ["gross","taxable","ipn","opv","vosms","opvr","oppv","so","sn","oosms","net"] do
        row := (k,toJson (← opt delta k (0:Int)))::row
      let net := (← opt delta "net" (0:Int))+(← groupDelta change "collection" "total")
      result := result.push (obj ([("serviceSO",toJson (← groupDelta change "services" "so")),
        ("single",toJson (← groupDelta change "single" "due")),("netBeforeOrders",toJson net)] ++ row))
  return toJson result

def leaveMovement (j : Json) : R Json := do
  let a ← j.getObjVal? "before"
  let b ← j.getObjVal? "after"
  let n ← opt a "released" ([] : List Json)
  let m ← opt b "released" ([] : List Json)
  let mut out := [("releasedDays",toJson ((m.length:Int)-n.length))]
  for k in ["leave","sickness","compensation"] do
    out := (k,toJson ((← opt b k (0:Int))-(← opt a k (0:Int))))::out
  return obj out

def leavePosting (j : Json) : R Json := do
  let mut months ← rows j "months"
  let changes ← rows j "changes"
  let contracts : List String ← field j "contracts"
  for change in changes do
    let ym ← nat change "month"
    let c ← str change "contract"
    let before ← nat change "before"
    let after ← nat change "after"
    let mut found := false
    let mut revised := []
    for m in months do
      if m.getObjValD "month" != toJson ym then
        revised := m::revised
        continue
      found := true
      ensure ((← str m "regime") != "contract" && !has m "segments") "leaveGrossRequired"
      let mut parts := []
      let mut matched := false
      if !has m "contracts" then
        let assignment ← opt m "assignment" (j.getObjValD "employee")
        ensure (contracts.contains (← str assignment "contract")) "leaveContractRequired"
      for part in ← opt m "contracts" [m] do
        if has m "contracts" && part.getObjValD "contract" != toJson c then
          parts := part::parts
          continue
        ensure (!matched) "leaveContractRequired"
        matched := true
        let .ok gross := nat part "gross" | throw "leaveGrossRequired"
        ensure (gross ≥ before) "leaveGrossRequired"
        parts := (part.setObjVal! "gross" (toJson (gross-before+after)))::parts
      ensure matched "leaveContractRequired"
      let row := if has m "contracts" then m.setObjVal! "contracts" (toJson parts.reverse) else parts.head!
      revised := row::revised
    ensure found "missingLeaveMonth"
    months := revised.reverse
  return toJson months

private def beforeOrders (r : Json) : R Int := do
  return (← field r "net" : Int) + (← opt (r.getObjValD "collection") "total" (0:Int))

-- Reprice only a reversal. Compensation and sickness can absorb it before tax.
def leaveNet (j : Json) : R Json := do
  let m ← j.getObjVal? "movement"
  let leave ← field m "leave" (α := Int)
  let sickness ← field m "sickness" (α := Int)
  let compensation ← field m "compensation" (α := Int)
  let amount := if leave < 0 then (-leave - sickness - compensation).toNat else 0
  if !has j "restored" then return obj [("restore",toJson amount)]
  let delta := (← beforeOrders (← j.getObjVal? "restored")) - (← beforeOrders (← j.getObjVal? "corrected"))
  return obj [("limit",toJson (min amount delta.toNat))]

end Payroll.Domain
