import LeanPayrollKZ.Declaration
import LeanPayrollKZ.FilingWindow
import LeanPayrollKZ.Execution

namespace Payroll.Domain
open Lean

def gphStatus (j : Json) : R Json := do
  let mut payments := #[]
  let mut warnings := #[]
  for p in ← rows j "payments" do
    let date ← nat p "date"
    let period ← str p "accrual"
    ensure (validDate date) "invalidDate"
    if period.take 4 < toString (date/10000) then warnings := warnings.push "gphCarryReview"
    if 20260101 ≤ date && date < 20260107 then warnings := warnings.push "gphJanuaryGap"
    let meaning := if date < 20260101 then "legacy" else if date == 20260101 then "gap"
      else if date < 20260107 then "immigrant" else if date < 20270101 then "services" else "unconfirmed"
    if meaning == "unconfirmed" && !warnings.contains "gphDictionaryReview" then
      warnings := warnings.push "gphDictionaryReview"
    payments := payments.push (p.mergeObj (obj [("accrualCode",if period < "2026-01" then toJson "2" else Json.null),
      ("dictionaryAtPayment",toJson meaning)]))
  let mut result := obj [("payments",toJson payments),("warnings",toJson warnings)]
  if has j "choice" then
    let c := j.getObjValD "choice"
    let fields := ["organization","quarter","revisionUid","source","code","dictionaryDate","basis"]
    ensure ((← c.getObj?).size == fields.length && fields.all (has c) &&
      ["organization","quarter","revisionUid"].all (fun k => c.getObjValD k == j.getObjValD k)) "gphDecisionScope"
    let _ ← payText c "basis"
    let d ← nat c "dictionaryDate"
    let year ← nat j "year"
    ensure (validDate d && d/10000 == year) "gphDictionaryYear"
    ensure (d ≤ (← nat j "through") && year == 2026) "gphDecisionScope"
    let source ← str c "source"
    let code ← str c "code"
    ensure ((source == "dictionary" && d ≥ 20260107 && code == "12") ||
      (source == "rules" && code == "2")) "gphDecisionConflict"
    result := result.mergeObj (obj [("source",toJson source),("code",toJson code),
      ("dictionaryDate",toJson d),("rulesCode",toJson "2"),("revisionUid",c.getObjValD "revisionUid"),
      ("dictionaryCode",if d ≥ 20260107 then toJson "12" else Json.null)])
  return result


-- Resolve a return against the original obligation, even after a department transfer.
def branchMovements (j : Json) : R Json := do
  let org ← str j "org"
  let through ← nat j "through"
  let start ← str j "start"
  let months : List String ← field j "months"
  let scope ← j.getObjVal? "departments"
  let mapping ← j.getObjVal? "mapping"
  let mut unused := (← mapping.getObj?).size
  let mut balances : Std.HashMap (String × String) Json := {}
  for a in ← rows j "accounts" do
    let key := (← str a "person",← str a "period")
    ensure (!balances.contains key) "duplicateAccount"
    balances := balances.insert key a
  let mut posted : Std.HashMap String (String × String × String × Nat) := {}
  let events ← rows j "events"
  let timeline ← rows j "recognized"
  ensure (events.length == timeline.length) "recognitionLength"
  let mut out := #[]
  for (e,r) in events.zip timeline do
    let kind ← str e "kind"
    if !["return","payment"].contains kind then continue
    let name ← str e "person"
    let period ← str e "period"
    let id ← str e "id"
    let d ← nat e "date"
    let some a := balances[(name,period)]? | throw "paymentBranchRequired"
    let units := a.getObjValD "balances"
    let income ← opt e "incomeType" ""
    let services := a.getObjValD "services"
    let mut origin := d
    let mut unit := ""
    if kind == "return" then
      let some (person,p,u,date) := posted[← str e "reference"]? | throw "wrongPaymentBranch"
      ensure (person == name && p == period) "wrongPaymentBranch"
      origin := date
      unit := u
    else
      if has services income then unit ← str services income
      else if has mapping id then
        unit ← opt scope (← str mapping id) ""
        unused := unused - 1
      else
        let [u] := (← units.getObj?).fold (fun ks k _ => k::ks) [] | throw "paymentBranchRequired"
        unit := u
      ensure (!posted.contains id) "duplicatePayment"
      posted := posted.insert id (name,period,unit,d)
    ensure (has units unit) "wrongPaymentBranch"
    ensure (has e "ipn") "missingBranchAmounts"
    let mut due := units.getObjValD unit
    let sign : Int := if kind == "payment" then 1 else -1
    for (k,v) in (← due.getObj?).fold (fun xs k v => (k,v)::xs) [] do
      let left := (← v.getInt?) - sign * (← field e k : Int)
      ensure (left ≥ 0) "paymentExceedsBranch"
      due := due.setObjVal! k (toJson left)
    balances := balances.insert (name,period) (a.setObjVal! "balances" (units.setObjVal! unit due))
    let executed ← str r "executed"
    let tax := (str r "taxPeriod").toOption.getD ""
    let date := if (← opt e "treatment" "") == "original" then origin else d
    let ep ← opt a "single" false
    let taxable := !ep && date ≤ through && months.contains tax
    let source := if income != "" then income else (str a "origin").toOption.getD ""
    let category := if source == "contract" then "2" else "1"
    let flag := !ep && date ≤ through && start ≤ tax && tax ≤ monthKey (through/100)
    out := out.push (obj [("unit",toJson unit),("person",toJson name),("category",toJson category),
      ("branch",if flag then toJson (unit != org) else Json.null),
      ("slot",if taxable then toJson (months.idxOf tax) else Json.null),
      ("cashSlot",if d ≤ through && months.contains executed then toJson (months.idxOf executed) else Json.null),
      ("amount",toJson (sign * (← nat e "amount"))),("ipn",toJson (sign * (← nat e "ipn"))),
      ("opv",toJson (sign * (← opt e "opv" 0 : Nat)))])
  ensure (unused == 0) "unusedPaymentBranch"
  return toJson out


def singleControl (j : Json) : R Json := do
  let x ← j.getObjVal? "item"
  let r ← j.getObjVal? "ledger"
  let status ← str j "status"
  let primary := match status with
    | "retired" | "servicePension" => 1
    | "permanent12" | "temporary12" | "group3" => 2
    | "veteran" => 3
    | "decoratedMother" => 10
    | "student" => 11
    | _ => 0
  let .ok codes := field (α := List Nat) x "categories" | throw "singleCategories"
  ensure (codes.eraseDups == codes && codes.all fun n => n ≥ 1 && n ≤ 11) "singleCategories"
  ensure ((primary == 0 || codes.contains primary) &&
    (status != "ordinary" || !codes.any fun n => [1,2,3,10,11].contains n)) "singleCategoryConflict"
  let issue := fun (k : String) (n : Int) => obj [("row",j.getObjValD "row"),("field",toJson k),("delta",toJson n)]
  let mut errors := #[]
  for k in ["gross","ipn","opv","vosms","so","oosms","opvr"] do
    let .ok value := nat x k | throw "singleAmount"
    let delta := (value:Int) - (← field r k : Int)
    if delta != 0 then errors := errors.push (issue k delta)
  let .ok paid := nat x "transferred" | throw "singleAmount"
  let .ok refund := nat x "returned" | throw "singleAmount"
  let ep ← r.getObjVal? "single"
  let due ← nat ep "due"
  if paid != due && paid != due + (← nat ep "excess") then
    errors := errors.push (issue "transferred" ((paid:Int)-due))
  let pending := (paid:Int)-refund-due
  if pending != 0 then errors := errors.push (issue "unsettled" pending)
  let year ← nat j "year"
  let line := if (← field j "branch" : Bool) then "200.03.009" else if year ≥ 2026 then "200.00.015" else "200.00.014"
  return obj [("line",toJson line),("pending",toJson pending),("differences",toJson errors),
    ("review",toJson (status == "ageOnly" || codes.any (· != primary)))]


def contractScope (j : Json) : R Json := do
  let kind ← str j "kind"
  let signed ← nat j "signed"
  ensure (j.getObjValD "stableSN" == toJson true && (← str j "method") == "replace" &&
    (kind == "presidential" || (kind == "psa" && signed < 20090101))) "contractEligibility"
  let workers ← rows j "workers"
  ensure (!workers.isEmpty) "contractWorkers"
  let mut base := #[0,0,0]
  let mut special := #[0,0,0]
  let mut normal : Array Int := #[0,0,0]
  let mut people : Array (Std.HashSet String) := #[{},{},{}]
  let mut deltas := #[]
  for x in workers do
    let i ← nat x "slot"
    let through ← nat x "through"
    ensure (i < 3 && (← str x "regime") == "company" && (← str x "citizenship") == "KZ" &&
      !(← field x "services" : Bool) && !(← field x "sector" : Bool) &&
      validDate through && signed ≤ through) "contractWorkerEligibility"
    let .ok n := nat x "base" | throw "contractWorkerAmounts"
    let .ok tax := nat x "tax" | throw "contractWorkerAmounts"
    let gross ← nat x "gross"
    ensure (n > 0 && (n:Int) ≤ roundSigned gross 100) "contractWorkerAmounts"
    let due ← contractRate (obj [("base",toJson (n,1)),("rate",x.getObjValD "rate")])
    ensure (due == toJson tax) "contractRateMismatch"
    let sn : Int ← field x "sn"
    base := base.set! i (base[i]! + n)
    special := special.set! i (special[i]! + tax)
    normal := normal.set! i (normal[i]! + sn)
    people := people.set! i (people[i]!.insert (← str x "person"))
    deltas := deltas.push ((tax:Int)*100-sn)
  ensure (toJson base == j.getObjValD "base" && toJson special == j.getObjValD "special") "contractMonthlyMismatch"
  let year ← nat j "year"
  return obj [("article",toJson (if year ≥ 2026 then 755 else 722)),("base",toJson base),
    ("workers",toJson (people.map (·.size))),("ordinarySN",toJson (normal.map (roundSigned · 100))),
    ("contractSN",toJson special),("deltas",toJson deltas)]


-- Apply the accumulated delta before rounding. A quarterly line has a fourth total cell.
def substituteSN (j : Json) : R Json := do
  let mut line ← field j "line" (α := Array Int)
  ensure (line.size == 4 || line.size == 1) "invalidTaxLine"
  let mut seen : Std.HashSet Nat := {}
  for change in ← rows j "changes" do
    let i ← nat change "slot"
    ensure (i < min 3 line.size) "invalidTaxSlot"
    ensure (!seen.contains i) "duplicateTaxSlot"
    seen := seen.insert i
    let base : Int ← field change "base"
    let delta : Int ← field change "delta"
    ensure (line[i]? == some (roundSigned base 100)) "contractOriginalMismatch"
    line := line.set! i (roundSigned (base+delta) 100)
  if line.size == 4 then line := line.set! 3 (line[0]! + line[1]! + line[2]!)
  return toJson line

end Payroll.Domain
