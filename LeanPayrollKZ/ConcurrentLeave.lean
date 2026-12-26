import LeanPayrollKZ.Benefits
import LeanPayrollKZ.LeaveBook

namespace Payroll
open Lean

structure LeaveOrder where
  document : String
  start : Nat
  days : Nat
  deriving FromJson, ToJson

structure LeaveJob where
  employer : String
  contract : String
  benefits? : Option Benefits
  order? : Option LeaveOrder
  book? : Option LeaveBook
  deriving FromJson, ToJson

structure ConcurrentLeave where
  mode : String
  main : LeaveJob
  secondary : LeaveJob
  unpaidRequest? : Option String
  deriving FromJson, ToJson

private def leaveEvent (job : LeaveJob) : Except String (EventResult × Nat) := do
  let some b := job.benefits? | throw "invalidLeaveJob"
  if job.order?.isSome || b.mode != "benefits" ||
      b.account.isSome then throw "invalidLeaveJob"
  let [.leave _ _ days _] := b.events | throw "invalidLeaveJob"
  let [event] ← eventResults b | throw "invalidLeaveJob"
  return (event,days)

-- One employee, one pair of leave orders. The employer pools money only after
-- each contract has its own calendar, earnings history and cumulative rounding.
def runConcurrentLeave (q : ConcurrentLeave) : Except String Json := do
  let internal := q.main.employer == q.secondary.employer
  for j in [q.main,q.secondary] do
    if [j.contract,j.employer].any (fun k => k.trim.isEmpty || k.trim != k) then
      throw "invalidLeaveJob"
  if (internal && q.main.contract == q.secondary.contract) ||
      (q.secondary.benefits?.bind (·.loadBP?)).isNone then throw "invalidLeaveJob"
  let (b,sideDays) ← leaveEvent q.secondary
  let (start,days,primary) ← if internal then do
      let (a,n) ← leaveEvent q.main
      pure (a.start,n,[(q.main,a)])
    else do
      let some order := q.main.order? | throw "primaryOrderRequired"
      if q.main.benefits?.isSome || q.main.book?.isSome || order.document.trim.isEmpty then throw "primaryOrderRequired"
      pure (order.start,order.days,[])
  if start != b.start then throw "leaveDatesMismatch"
  let mainDates ← leaveSpan start days
  let gap := mainDates.drop sideDays
  if q.unpaidRequest?.any (fun x => x.trim.isEmpty || gap.isEmpty) then throw "invalidUnpaidRequest"
  let unpaid := if q.unpaidRequest?.isSome then gap else []
  let jobs := primary ++ [(q.secondary,b)]
  let mut detail := #[]
  let mut flags := []
  for (job,event) in jobs do
    let some terms := job.benefits? | throw "invalidLeaveJob"
    let secondary := job.contract == q.secondary.contract
    let mut row := Json.mkObj [
      ("contract",toJson job.contract),("employer",toJson job.employer),
      ("loadBP",toJson (terms.loadBP?.getD 10000)),("event",toJson event)]
    if let some book := job.book? then
      if book.start/100 != terms.hired && !(terms.hired < 202301 && book.start/10000 == 2023 &&
          book.opening?.isSome) then throw "invalidLeaveBook"
      let taken : Vacation := {id := event.id, start, days := if secondary then sideDays else days,
                               request? := none, recall? := none}
      let gaps := if !secondary then [] else unpaid.map fun d =>
        (⟨none,"unpaid",d,d,q.unpaidRequest?.getD ""⟩ : ServiceGap)
      let state ← runLeaveBook {book with vacations := taken :: book.vacations,
                                           absences := gaps ++ book.absences}
      let .ok notes := fromJson? (α := List String) (state.getObjValD "warnings")
        | throw "invalidLeaveBook"
      flags := notes ++ flags
      row := row.setObjVal! "book" state
    detail := detail.push row
  let months := (jobs.flatMap (fun j => j.2.lines.map (·.month))).eraseDups.mergeSort
  let rows := months.map fun ym =>
    let parts := jobs.flatMap fun (job,event) =>
      (event.lines.filter (·.month == ym)).map (fun l => (job.contract,l.amount))
    let contracts := parts.map fun (key,gross) =>
      Json.mkObj [("contract",toJson key),("gross",toJson gross)]
    Json.mkObj [("month",toJson ym),("employer",toJson q.secondary.employer),
      ("gross",toJson (parts.map Prod.snd).sum),("contracts",toJson contracts)]
  let warnings := (flags ++ jobs.flatMap (fun j => j.1.benefits?.toList.flatMap Benefits.reviewFlags)).eraseDups
  let warnings := if sideDays > days then "longerSecondaryReview" :: warnings else warnings
  let header := Json.mkObj [("internal",toJson internal),("mainLast",toJson mainDates.getLast?),
    ("differenceDays",toJson gap.length),("unpaidDates",toJson unpaid),("jobs",toJson detail),("warnings",toJson warnings)]
  if warnings.contains "historicalBenefitReview" || warnings.contains "longerSecondaryReview" then
    return (header.setObjVal! "months" (.arr #[])).setObjVal! "previews" (toJson rows)
  return header.setObjVal! "months" (toJson rows)

end Payroll
