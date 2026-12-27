import LeanPayrollKZ.Benefits
import LeanPayrollKZ.LeaveBook
import LeanPayrollKZ.Taxes

namespace Payroll
open Lean

structure LeaveBasis where
  benefits : Benefits
  units : Nat
  days : Nat
  deriving FromJson, ToJson

structure LeavePosition where
  contract : String
  document : String
  book : LeaveBook
  rate? : Option Nat
  basis? : Option LeaveBasis
  exitDocument? : Option String
  professional? : Option Bool
  countedDays : Nat
  opening : Nat
  openingCharges : Nat
  used : Nat
  usedCharges : Nat
  bookBalance : Int
  deriving FromJson, ToJson

structure ExpectedPay where
  month : Nat
  otherGross : Nat
  status : String
  evidence? : Option String
  statusFrom? : Option Nat
  opvElection? : Option Bool
  deriving FromJson, ToJson

structure Inventory where
  mode : String
  person : String
  asOf : Nat
  policy : String
  birthYear : Nat
  forecast : ExpectedPay
  items : List LeavePosition
  deriving FromJson, ToJson

private def measureLeave (p : LeavePosition) : Except String (Nat × Json) := do
  let book ← runLeaveBook p.book
  let readNat := fun k => ((book.getObjValD k).getNat?).mapError (fun _ => "invalidLeaveBook")
  let days ← readNat "available"
  let den ← readNat "denominator"
  let remaining := (← readNat "earnedNumerator") - ((← readNat "used") + (← readNat "compensated"))*den
  let (n,d,average) ← match p.rate?,p.basis? with
    | some rate,none => pure (rate,1,Json.null)
    | none,some b => do
      let v := b.benefits
      let limit := if v.basis == "day" then 1 else 1440
      if b.days == 0 || b.units == 0 || b.units > b.days*limit || v.mode != "benefits" ||
          v.account.isSome || v.career?.any (·.contract != p.contract) ||
          (v.hired != p.book.start/100 && !(v.hired < 202301 && p.book.opening?.isSome &&
          p.book.start/10000 == 2023)) then throw "inventoryBasis"
      let [.average _ date] := v.events | throw "inventoryBasis"
      if date != p.book.asOf then throw "inventoryBasis"
      let [e] ← eventResults v | throw "inventoryBasis"
      let a := e.average
      pure (a.numerator*b.units,a.denominator*b.days,toJson a)
    | _,_ => throw "inventorySourceConflict"
  let settled := p.exitDocument?.isSome
  if p.exitDocument?.any (fun v => v.trim.isEmpty || v != v.trim) ||
      (settled && days > 0 && p.used == 0) then throw "exitInventoryReview"
  let value := if settled then 0 else roundRatio (remaining*n) (den*d)
  let applied := min p.opening p.used
  let fees := min p.openingCharges p.usedCharges
  let balance := (p.opening : Int) + p.openingCharges - applied - fees
  return (value, Json.mkObj [("contract",toJson p.contract),("document",toJson p.document),
    ("book",book),("average",average),("remainingNumerator",toJson remaining),
    ("settledDays",toJson (if settled then days else 0)),("available",toJson days),("value",toJson value),
    ("applied",toJson applied),("appliedCharges",toJson fees),
    ("uncovered",toJson (p.used-applied)),("uncoveredCharges",toJson (p.usedCharges-fees)),
    ("daysDifference",toJson ((days : Int)-p.countedDays)),
    ("opening",toJson (p.opening+p.openingCharges)),("bookBalance",toJson p.bookBalance),
    ("countedDays",toJson p.countedDays),("carried",toJson balance),
    ("balanceDifference",toJson (balance-p.bookBalance))])

-- Reuse the month engine for both sides of the estimate. No tax is posted here.
private def estimate (q : Inventory) (extra harmful : Nat) : Except String Json := do
  let f := q.forecast
  let .ok m := fromJson? (α := TaxMonth) (Json.mkObj [
    ("month",toJson f.month),("regime",.str "company"),("status",toJson f.status),
    ("basic",.bool false),("employmentChange",.bool false),("gross",toJson (f.otherGross+extra))])
    | throw "invalidForecast"
  let m := {m with hazardous? := some harmful, evidence? := f.evidence?, statusFrom? := f.statusFrom?, opvElection? := f.opvElection?}
  let answer ← assessTaxes ⟨"taxes",q.birthYear,⟨0,0,0,0⟩,none,none,none,none,[m]⟩
  let .arr #[row] := answer.getObjValD "months" | throw "invalidForecast"
  return row

def runInventory (q : Inventory) : Except String Json := do
  let bad := fun (v : String) => v.trim.isEmpty || v != v.trim
  if q.mode != "inventory" || bad q.person || bad q.policy || !validDate q.asOf ||
      q.items.isEmpty || q.items.any (fun p => p.book.asOf != q.asOf || bad p.contract ||
        bad p.document || p.rate? == some 0) then throw "invalidInventory"
  let month := q.forecast.month
  if !validDate (month*100+1) || month ≤ q.asOf/100 || month > q.asOf/100+100 then
    throw "forecastHorizon"
  if (q.items.map (·.contract)).eraseDups.length != q.items.length then throw "duplicatePosition"
  if q.items.any (·.book.reserve?.isSome) then throw "inventorySourceConflict"
  let plans := q.items.mergeSort (fun x y => x.contract ≤ y.contract)
  let items ← plans.mapM measureLeave
  let value := (items.map Prod.fst).sum
  let professional := plans.zipWith (fun p x => if p.professional?.getD false then x.1 else 0) items
  let before ← estimate q 0 0
  let after ← estimate q value professional.sum
  let mut charges := []
  let mut burden : Int := 0
  for key in ["so","sn","opvr","oppv","oosms"] do
    let field := fun (r : Json) => (if key == "oppv" then r else r.getObjValD "slip").getObjValD key
    let .ok old := (field before).getInt? | throw "invalidForecast"
    let .ok revised := (field after).getInt? | throw "invalidForecast"
    charges := (key,toJson (revised-old)) :: charges
    burden := burden + revised-old
  let .ok oppv := (after.getObjValD "oppv").getNat? | throw "invalidForecast"
  let common := burden - oppv
  let parts ← shareMoney common.natAbs (items.map Prod.fst)
  let dedicated ← shareMoney oppv professional
  let mut rows := #[]
  let mut change : Int := 0
  for p in plans, (amount,row) in items, part in parts, prof in dedicated do
    let fees := common.sign * (part : Int) + prof
    let delta := (amount : Int) - (Nat.sub p.opening p.used) + fees - (Nat.sub p.openingCharges p.usedCharges)
    change := change + delta
    rows := rows.push ((row.setObjVal! "burden" (toJson fees)).setObjVal! "change" (toJson delta))
  let review := after.getObjValD "warnings" != .arr #[] || items.any fun (_,x) => x.getObjValD "daysDifference" != toJson 0 ||
      x.getObjValD "balanceDifference" != toJson 0 ||
      (x.getObjValD "book").getObjValD "warnings" != .arr #[]
  return Json.mkObj [("person",toJson q.person),("asOf",toJson q.asOf),("policy",toJson q.policy),
    ("forecastWarnings",after.getObjValD "warnings"),("forecast",toJson q.forecast),("items",toJson rows),("change",toJson change),("netMovement",toJson ((value : Int)+burden-
      (plans.map (fun p => p.opening+p.openingCharges)).sum)),("charges",Json.mkObj charges),
    ("value",toJson value),("burden",toJson burden),("total",toJson (value+burden)),
    ("status",.str (if review then "review" else "ready"))]

end Payroll
