import LeanPayrollKZ.RuleInput
import LeanPayrollKZ.Allocation
namespace Payroll.Domain
open Lean

private def shares (amount : Int) (weights : List Nat) : R (List Int) := do
  let .ok xs := shareMoney amount.natAbs weights | throw "allocationBase"
  return xs.map fun (x : Nat) => if amount < 0 then -(x:Int) else x

def journalSplit (j : Json) : R Json := do
  return toJson (← shares (← field j "amount") (← field j "weights"))

def trial (j : Json) : R Json := do
  let opening : Int ← field j "opening"
  let mut accounts : Std.TreeMap String (Nat × Nat) := {}
  if opening != 0 then accounts := accounts.insert "3430" (0,0)
  for e in ← rows j "entries" do
    let d ← str e "debit"
    let c ← str e "credit"
    let n ← nat e "amount"
    let (a,b) := accounts.getD d (0,0)
    accounts := accounts.insert d (a+n,b)
    let (u,v) := accounts.getD c (0,0)
    accounts := accounts.insert c (u,v+n)
  let mut totals := []
  let mut sum : Int := 0
  for (k,d,c) in accounts.toList do
    let diff := (c:Int)-d
    sum := sum + diff
    let initial := if k == "3430" then opening else 0
    let extra := if initial == 0 then [] else [("openingCredit",toJson initial)]
    totals := (k,obj (extra ++ [("debit",toJson d),("credit",toJson c),
      ("creditMovement",toJson diff),("creditBalance",toJson (initial+diff))]))::totals
  ensure (sum == 0) "unbalanced"
  return obj totals

def journalReserve (j : Json) : R Json := do
  let r ← j.getObjVal? "row"
  let s ← j.getObjVal? "source"
  let mut weights : List Nat ← field j "weights"
  if has j "basis" then
    let basis : List Nat ← field j "basis"
    ensure (basis.length == weights.length && basis.sum == 10000) "invalidReserveDistribution"
    weights := basis
  if weights.length == 1 then weights := [1]
  let mut out := []
  for (name,actual,applied,value,opening) in [("reservePay","used","applied","value","opening"),
      ("reserveCharges","usedCharges","appliedCharges","burden","openingCharges")] do
    let facts : List Nat ← field j actual
    ensure (facts.sum == (← nat s actual)) "leaveAccrualMismatch"
    let taken : Int ← field r applied
    let diff := (← field r value : Int) - (← field s opening : Int) + taken
    out := (actual,toJson (← shares taken facts))::(name,toJson (← shares diff weights))::out
  return obj out

private def postLine (entries : Array Json) (dims : Json) (k d c : String) (n : Int) : Array Json :=
  if n == 0 then entries else
  let (debit,credit) := if n < 0 then (c,d) else (d,c)
  entries.push ((((dims.setObjVal! "kind" (toJson k)).setObjVal! "debit" (toJson debit)).setObjVal!
    "credit" (toJson credit)).setObjVal! "amount" (toJson n.natAbs))

private def charges := ["opvr","oppv","oosms","so","sn"]
private def held := ["opv","vosms","ipn","collected"]

def journalLines (j : Json) : R Json := do
  let accounts ← j.getObjVal? "accounts"
  let dims ← j.getObjVal? "dimensions"
  let basis ← j.getObjVal? "basis"
  let balances ← j.getObjVal? "amounts"
  let used ← j.getObjVal? "used"
  let targets ← rows j "targets"
  let weights ← targets.mapM fun x => nat x "bp"
  ensure (weights.sum == 10000 && !weights.contains 0) "invalidDistribution"
  let mut entries := #[]
  let mut totals := List.replicate weights.length (0:Int)
  let mut fields := []
  for k in "gross" :: charges do
    let value : Int ← field balances k
    let portion : Int ← field used k
    fields := (k,value-portion,portion)::fields
  let mut costs := fields.reverse
  for (k,n) in ← field j "adjustments" (α := List (String × Int)) do
    costs := costs ++ [(k,n,0)]
  for (k,value,portion) in costs do
    let adjustment := k == "reservePay" || k == "reserveCharges"
    let credit ← if adjustment then pure "3430" else str accounts k
    let kind := if k == "gross" then "leaveUse" else "chargeUse:" ++ k
    entries := postLine entries basis kind "3430" credit portion
    let parts ← shares value weights
    totals := List.zipWith (· + ·) totals parts
    for target in targets, part in parts do
      let dim := if adjustment then basis else dims
      entries := postLine entries (dim.setObjVal! "project" (target.getObjValD "project"))
        k (← str target "expense") credit part
  for k in held do
    entries := postLine entries dims k "3350" (← str accounts k) (← field balances k)
  return obj [("entries",toJson entries),("costs",toJson totals)]

def journalPayments (j : Json) : R Json := do
  let accounts ← j.getObjVal? "accounts"
  let people ← rows j "people"
  let mut due : Std.HashMap (String × String) Int := {}
  let mut entries := #[]
  let mut seen := []
  for r in people do
    let p ← str r "person"
    for k in ["salary","ipn","opv","vosms"] ++ charges do
      due := due.insert (p,k) (← field r (if k == "salary" then "net" else k))
  for e in ← rows j "payments" do
    let p ← str e "person"
    let k ← str e "kind"
    let doc ← str e "document"
    let c ← str e "account"
    let amount ← nat e "amount"
    ensure (amount > 0 && (c == "1030" || (c == "1010" && k == "salary"))) "invalidPayment"
    ensure (!seen.contains doc) "duplicatePayment"
    seen := doc::seen
    let some prior := due[(p,k)]? | throw "invalidPayment"
    ensure (prior ≥ amount) "paymentExceedsDue"
    due := due.insert (p,k) (prior-amount)
    let d ← if k == "salary" then pure "3350" else str accounts k
    let dims := obj [("person",toJson p),("date",e.getObjValD "date"),("document",toJson doc)]
    entries := postLine entries dims ("payment:" ++ k) d c amount
  let mut total : Int := 0
  for r in people do
    let value := due.getD (← str r "person","salary") 0
    ensure ((← field r "net" : Int)-value ≥ (← field r "paid" : Int)) "advanceEvidence"
    total := total + value
  return obj [("entries",toJson entries),("payable",toJson total)]



def journalBasis (j : Json) : R Json := do
  let ym ← nat j "month"
  ensure (validDate (ym*100+1))
  let chart := obj [("gross",toJson "3350"),("opv",toJson "3220"),("ipn",toJson "3120"),
    ("vosms",toJson "3230"),("so",toJson "3210"),("sn",toJson "3150"),("oppv",toJson "3220"),
    ("oosms",toJson "3230"),("opvr",toJson (if ym ≥ 202501 then "3250" else "3220")),
    ("collected",toJson "3380")]
  let costs := obj [("admin",toJson (if ym ≥ 202701 then "7030" else "7210")),
    ("sales",toJson (if ym ≥ 202701 then "7020" else "7110")),
    ("production",toJson "8110"),("auxiliary",toJson "8310"),("overhead",toJson "8410")]
  let mut balances : Std.TreeMap (String × String × String) Json := {}
  for x in ← rows j "people" do
    let person ← str x "person"
    let r := x.setObjVal! "collected" (toJson (← opt (x.getObjValD "collection") "total" (0:Int)))
    let mut total : Int := 0
    for k in held do total := total+(← field r k : Int)
    ensure (total == (← field r "withheld" : Int) &&
      total == (← field r "gross" : Int)-(← field r "net" : Int)) "withholdingMismatch"
    let parts ← opt r "allocations" [r]
    for k in ["gross"] ++ charges ++ held do
      let mut value : Int := 0
      for part in parts do
        let c ← str part "contract"
        let d ← str part "department"
        let key := (person,c,d)
        let row := balances.getD key (obj [("person",toJson person),("contract",toJson c),("department",toJson d)])
        let n ← opt part k (0:Int)
        value := value+n
        balances := balances.insert key (row.setObjVal! k (toJson ((← opt row k (0:Int))+n)))
      ensure (value == (← opt r k (0:Int))) "allocationMismatch"
  return obj [("chart",chart),("costs",costs),("balances",toJson (balances.toList.map Prod.snd))]

def journalCheck (j : Json) : R Json := do
  let opening : List Int ← field j "openings"
  let targets : List Int ← field j "targets"
  let subtotals : List Int ← field j "costs"
  let employer : List Int ← field j "expenses"
  ensure (subtotals.sum == employer.sum + targets.sum - opening.sum) "expenseMismatch"
  let totals ← trial (obj [("opening",toJson opening.sum),("entries",j.getObjValD "entries")])
  let pay ← opt (totals.getObjValD "3350") "creditBalance" (0:Int)
  let reserve ← opt (totals.getObjValD "3430") "creditBalance" (0:Int)
  ensure (pay == (← field j "payable" : Int)) "wageMismatch"
  ensure (reserve == targets.sum) "reserveMismatch"
  return totals

end Payroll.Domain
