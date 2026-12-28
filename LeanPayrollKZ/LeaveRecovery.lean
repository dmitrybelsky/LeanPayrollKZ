import LeanPayrollKZ.ConcurrentLeave
import LeanPayrollKZ.Taxes

namespace Payroll
open Lean

structure LeaveClaim where
  prior? : Option Json
  id : String
  contract : String
  event : String
  order : String
  expectedGross : Nat
  paidNet : Nat
  revisedNet : Nat
  returned : Nat
  withheld : Nat
  payment : String
  act : String
  notice : String
  date : Nat
  deriving FromJson, ToJson

structure LeaveRecovery where
  employer : String
  leave : Json
  claims : List LeaveClaim
  deriving FromJson, ToJson

private def LeaveClaim.balance (c : LeaveClaim) :=
  c.paidNet - c.revisedNet - c.returned - c.withheld

-- A single non-recursive closing snapshot binds the next run to the prior month.
private def LeaveClaim.closing (c : LeaveClaim) (employer : String) (through : Nat) : Json :=
  Json.mkObj [("through",toJson through), ("employer",toJson employer),
    ("snapshot", toJson {c with prior? := none}), ("outstanding",toJson c.balance)]

private def LeaveClaim.validate (c : LeaveClaim) (sources : List ReleasedPay) : Except String Unit := do
  let some p := sources.find? (fun x => x.contract == c.contract && x.event == c.event)
    | throw "leaveDebtSource"
  if p.compensated then throw "leaveCompensationProtected"
  if [c.id,c.act,c.payment,c.notice].any (fun x => x.trim.isEmpty || x.trim != x) ||
      !validDate c.date || c.date < p.date then throw "leaveDebtEvidence"
  if p.order != c.order || p.original - p.corrected != c.expectedGross then throw "staleLeaveDebt"
  if c.paidNet > p.original || c.revisedNet > p.corrected + p.sickness ||
      c.paidNet - c.revisedNet > c.expectedGross ||
      c.returned + c.withheld > c.paidNet - c.revisedNet then throw "invalidLeaveDebt"

-- Attach the confirmed principal once. The collection ledger supplies the
-- outstanding balance for subsequent months, including across 1 January.
private def withLeaveOrders (ledger : TaxLedger) (r : LeaveRecovery) : Except String TaxLedger := do
  if r.claims.isEmpty then throw "leaveDebtSource"
  let (result,sources) ← if r.leave.getObjValD "mode" == .str "singleLeave" then do
      let .ok q := fromJson? (α := SingleLeave) r.leave | throw "invalidLeaveDebt"
      if toJson q != r.leave || r.employer != q.job.employer then throw "leaveDebtSource"
      calculateSingleLeave q
    else do
      let .ok q := fromJson? (α := ConcurrentLeave) r.leave | throw "invalidLeaveDebt"
      if toJson q != r.leave || q.mode != "concurrentLeave" || r.employer != q.secondary.employer then
        throw "leaveDebtSource"
      calculateConcurrentLeave q
  if (result.getObjVal? "previews").isOk then throw "leaveDebtReview"
  if !distinctKeys (r.claims.map (·.id)) || !distinctKeys (r.claims.map (·.payment)) ||
      !distinctKeys (r.claims.map fun c => (c.contract,c.event)) then throw "duplicateLeaveDebt"
  let some initial := ledger.months.head? | throw "missingMonth"
  for c in r.claims do
    c.validate sources
    if c.date/100 < initial.month then
      let some prior := c.prior? | throw "leaveOpeningRequired"
      let previous := if initial.month%100 == 1 then initial.month-89 else initial.month-1
      if c.balance == 0 || prior != c.closing r.employer previous then throw "leaveOpeningConflict"
    else if c.withheld > 0 || c.prior?.isSome then throw "leaveOpeningConflict"
    if !ledger.months.any (·.month ≥ c.date/100) then throw "leaveDebtPeriod"
  let mut months := []
  for m in ledger.months do
    let basis := m.collection?.getD ⟨"leaveRecovery",[],none,none⟩
    if basis.orders.any (fun o => o.kind == "recalledLeave" || r.claims.any (·.id == o.id)) then
      throw "duplicateLeaveDebt"
    let mut orders := []
    for c in r.claims do
      if m.month < c.date/100 then continue
      let amount := if m.month == c.date/100 then c.balance else 0
      let opening := if m.month == initial.month && c.prior?.isSome then some c.balance else none
      orders := (⟨c.id,"recalledLeave",c.act,some c.date,none,opening,none,none,none,none,none,some amount⟩ : PayOrder) :: orders
    if !orders.isEmpty && m.regime == "contract" then throw "leaveEmploymentRequired"
    let next := {basis with orders := basis.orders ++ orders.reverse}
    months := (if orders.isEmpty then m else {m with collection? := some next}) :: months
  return {ledger with months := months.reverse}

def assessLeaveRecovery (ledger : TaxLedger) (paid : List Nat) (raw : Json) : Except String Json := do
  let .ok r := fromJson? (α := LeaveRecovery) raw | throw "invalidLeaveDebt"
  if toJson r != raw then throw "invalidLeaveDebt"
  let result ← assessTaxes (← withLeaveOrders ledger r) paid
  let .arr months := result.getObjValD "months" | throw "missingMonth"
  let some last := ledger.months.getLast? | throw "missingMonth"
  let mut debts := #[]
  for c in r.claims do
    let mut taken := 0
    for m in months do
      let items := (m.getObjValD "collection").getObjValD "orders"
      if let .arr orders := items then
        for o in orders do
          if o.getObjValD "id" == toJson c.id then
            let .ok n := (o.getObjValD "taken").getNat? | throw "invalidLeaveDebt"
            taken := taken + n
    if taken > c.balance then throw "invalidLeaveDebt"
    let updated := {c with withheld := c.withheld + taken}
    let next := if updated.balance == 0 then none else
      some {updated with prior? := some (updated.closing r.employer last.month)}
    debts := debts.push (Json.mkObj [("claim",toJson c),("principal",toJson c.balance),
      ("additionalDue",toJson (c.revisedNet - c.paidNet)),
      ("taken",toJson taken),("outstanding",toJson updated.balance),("nextClaim",toJson next)])
  return result.setObjVal! "leaveDebts" (toJson debts)

end Payroll
