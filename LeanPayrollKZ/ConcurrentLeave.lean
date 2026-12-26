import LeanPayrollKZ.Benefits
import LeanPayrollKZ.LeaveBook

namespace Payroll
open Lean

structure LeaveOrder where
  document : String
  start : Nat
  days : Nat
  deriving FromJson, ToJson

structure RecallSettlement where
  document : String
  expected : Nat
  credited : Nat
  deriving FromJson, ToJson

structure RecallOrder where
  settlement? : Option RecallSettlement
  date : Nat
  consent : String
  order : String
  necessity : String
  decision : String
  age : Nat
  pregnancyCertificate : Bool
  hazardous : Bool
  deriving FromJson, ToJson

structure MaternityOrder where
  start : Nat
  «end» : Nat
  document : String
  deriving FromJson, ToJson

structure TransferOrder where
  maternity? : Option MaternityOrder
  kind : String
  request : String
  date : Nat
  order : String
  dates? : Option (List Nat)
  deriving FromJson, ToJson

structure ReplacementOrder where
  order : String
  benefits : Benefits
  deriving FromJson, ToJson

structure LeaveJob where
  sickDays? : Option (List History)
  replacement? : Option ReplacementOrder
  transfer? : Option TransferOrder
  recall? : Option RecallOrder
  employer : String
  contract : String
  benefits? : Option Benefits
  order? : Option LeaveOrder
  book? : Option LeaveBook
  deriving FromJson, ToJson

structure LeaveEvidence where
  employer : String
  contract : String
  orders : List String
  planned : List Nat
  released : List Nat
  replacement : List Nat
  deriving FromJson, ToJson, BEq

structure LeaveAlignment where
  document : String
  jobs : List LeaveEvidence
  deriving FromJson, ToJson

structure ConcurrentLeave where
  alignment? : Option LeaveAlignment
  mode : String
  main : LeaveJob
  secondary : LeaveJob
  unpaidRequest? : Option String
  deriving FromJson, ToJson

private def leaveEvent (job : LeaveJob) : Except String (EventResult × Nat) := do
  let some b := job.benefits? | throw "invalidLeaveJob"
  if job.order?.isSome || b.mode != "benefits" ||
      b.account.isSome then throw "invalidLeaveJob"
  let leaves := b.events.filter fun e => match e with
    | .leave .. => true
    | _ => false
  let [.leave _ _ days _] := leaves | throw "invalidLeaveJob"
  if b.events.any (fun e => match e with
      | .leave .. | .sick .. => false
      | _ => true) then throw "invalidLeaveJob"
  if !distinctKeys (b.events.map Event.key) then throw "duplicateEvent"
  let [event] ← eventResults {b with events := leaves, sickReviews? := none}
    | throw "invalidLeaveJob"
  return (event,days)

private def illnesses (b : Benefits) := b.events.filter fun e => match e with
  | .sick .. => true
  | _ => false

private def sicknessPay (job : LeaveJob) (b : Benefits) (blocked : List Nat) : Except String (List EventResult) := do
  let illnesses := illnesses b
  if job.sickDays?.isSome && (illnesses.isEmpty || b.basis != "hour") then throw "invalidBasis"
  if illnesses.isEmpty then
    if b.sickReviews?.isSome then throw "invalidSickReview"
    return []
  -- Only days actually granted as leave remain excluded from sick pay.
  let exclusions := b.absences ++ blocked.filter (!b.absences.contains ·)
  let terms := {b with events := illnesses, absences := exclusions, historical? := none, leaveChange? := none}
  let some history := job.sickDays? | return ← eventResults terms
  -- Ordinary sick leave uses days even where the leave balance uses minutes.
  let money := fun (h : History) => (h.month,h.gross,h.excluded,h.salary)
  if history.map money != b.history.map money then throw "sickHistoryMismatch"
  eventResults {terms with basis := "day", history}

-- The notice for a January 2023 vacation may be dated in December 2022.
private def hasNotice (notice start : Nat) :=
  if notice < 20230101 then
    decide (notice ≤ 20221218 || ordinal start + (32 - notice%100) ≥ 14)
  else decide (ordinal start ≥ ordinal notice + 14)

private def transferDates (job : LeaveJob) (terms : Benefits) (original : EventResult)
    (span : List Nat) : Except String (List Nat) := do
  let some t := job.transfer? | return []
  if job.recall?.isSome || t.order.trim.isEmpty || t.request.trim.isEmpty ||
      !evidenceDate t.date || t.date > original.last ||
      (t.maternity?.isSome != (t.kind == "maternity")) then throw "invalidTransferRequest"
  if ["schedule","agreement"].contains t.kind then
    if t.date ≥ original.start || t.dates?.isSome ||
        (t.kind == "schedule" && !hasNotice t.date original.start) then throw "invalidTransferRequest"
    return span
  if t.date < original.start then throw "invalidTransferRequest"
  let mut covered := []
  if let some m := t.maternity? then
    if !validDate m.start || !validDate m.end || m.end < m.start || m.start > t.date ||
        m.document.trim.isEmpty || !(illnesses terms).isEmpty then throw "invalidTransferRequest"
    covered ← calendarSpan m.start (ordinal m.end - ordinal m.start + 1)
  else if t.kind != "sick" then throw "invalidTransferRequest"
  for e in illnesses terms do
    if let .sick _ first count .. := e then
      let ds ← calendarSpan first count
      if first ≤ t.date then covered := ds ++ covered
  let allowed := span.filter covered.contains
  let moved := t.dates?.getD allowed
  if moved.isEmpty || moved != allowed.filter moved.contains then throw "invalidTransferRequest"
  return moved

private def recallOf (job : LeaveJob) (event : EventResult) : Except String (Option LeaveRecall) := do
  let some r := job.recall? | return none
  if r.age < 18 || r.pregnancyCertificate || r.hazardous ||
      job.book?.any (fun b => (b.additions?.getD []).any (·.kind == "hazard")) ||
      [r.order,r.consent,r.necessity].any (·.trim.isEmpty) then throw "recallForbidden"
  if !validDate r.date || r.date ≤ event.start || r.date > event.last ||
      !["carry","pay"].contains r.decision ||
      (r.decision == "carry" && r.settlement?.isSome) then throw "invalidRecall"
  return some ⟨r.date,r.consent,r.decision,true⟩

private def keepDays (terms : Benefits) (e : EventResult) (dates : List Nat) :
    Except String EventResult := do
  let schedule := terms.historical?.bind (fun h => h.rosters.lookup e.id)
  let roster := (schedule.getD []).filter (fun x => dates.contains x.1)
  let byRoster := terms.historical?.any (·.method == "roster")
  let minutes := (roster.map Prod.snd).sum
  let actual := paidFor e.average minutes
  let annual := balancePay terms e.average e.start dates.length
  let comparison := e.comparison?.map fun c =>
    {c with minutes, roster := actual, balance := annual, difference := (actual : Int) - annual}
  let lines := leaveLines terms e.average e.start dates (if byRoster then roster else [])
  let rounded := e.roundedHoursGross?.map fun _ => balancePay terms e.average e.start dates.length true
  let last := dates.getLast?.getD 0
  let some q := terms.leaveChange? | return {e with
    lines, last, comparison? := comparison, roundedHoursGross? := rounded
    gross := (lines.map (·.amount)).sum}
  -- Retain an empty month so an amendment in a fully released month is applied.
  let months := e.lines.map fun l =>
    (lines.find? (·.month == l.month)).getD ⟨l.month,0,0,0⟩
  let r ← reviseLeave q e.average terms.basis e.start e.last terms.week terms.hours
    (terms.loadBP?.getD 10000) months roster byRoster (some dates)
  let adjusted := comparison.map fun c =>
    {c with roster := r.roster, balance := r.balance, difference := (r.roster : Int)-r.balance}
  return {e with
    lines := r.lines, last, comparison? := adjusted, revision? := some r.report
    roundedHoursGross? := rounded.map (fun _ => r.rounded)
    gross := (r.lines.map (·.amount)).sum}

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
      if q.main.benefits?.isSome || q.main.book?.isSome || q.main.recall?.isSome || q.main.transfer?.isSome || q.main.replacement?.isSome || q.main.sickDays?.isSome || order.document.trim.isEmpty then throw "primaryOrderRequired"
      pure (order.start,order.days,[])
  if start != b.start then throw "leaveDatesMismatch"
  let mainDates ← leaveSpan start days
  let gap := mainDates.drop sideDays
  if q.unpaidRequest?.any (fun x => x.trim.isEmpty || gap.isEmpty) then throw "invalidUnpaidRequest"
  let unpaid := if q.unpaidRequest?.isSome then gap else []
  let jobs := primary ++ [(q.secondary,b)]
  let mut detail := #[]
  let mut flags := []
  let mut payments := []
  let mut records : Array LeaveEvidence := #[]
  if let some order := q.main.order? then
    records := records.push ⟨q.main.employer,q.main.contract,[order.document],mainDates,[],[]⟩
  let mut settled : List String := []
  for (job,original) in jobs do
    let some terms := job.benefits? | throw "invalidLeaveJob"
    let secondary := job.contract == q.secondary.contract
    let daysHere := if secondary then sideDays else days
    let span ← leaveSpan start daysHere
    let recall ← recallOf job original
    let moved ← transferDates job terms original span
    let kept := span.filter fun d => !recall.any (·.date ≤ d) && !moved.contains d
    if recall.isSome && kept.isEmpty then throw "invalidRecall"
    let released := span.filter (!kept.contains ·)
    if !secondary && !unpaid.isEmpty &&
        (released.any gap.contains || (job.transfer?.bind (·.maternity?)).isSome) then
      throw "unpaidDatesReview"
    let event ← if !released.isEmpty then keepDays terms original kept else pure original
    let pay := recall.any (·.decision == "pay")
    let compensation := if pay then original.gross - event.gross else 0
    let settlement := job.recall?.bind (·.settlement?)
    if let some proof := settlement then
      if settled.contains proof.document.trim then flags := "duplicateSettlementReview" :: flags
      settled := proof.document.trim :: settled
      if proof.document.trim.isEmpty || proof.expected != compensation ||
          proof.credited > compensation then throw "invalidRecallSettlement"
    else if pay then flags := "compensationReview" :: flags
    let extra : List BenefitLine := if pay then
      [⟨(recall.map (·.date)).getD 0 / 100, span.length-kept.length, compensation, compensation⟩]
      else []
    let interval ← calendarSpan start (ordinal original.last - ordinal start + 1)
    let blocked := interval.filter fun d => !recall.any (·.date ≤ d) && !moved.contains d
    let sick ← sicknessPay job terms (blocked ++ if secondary then unpaid else [])
    if recall.any (fun r => sick.any (fun e => e.start ≤ r.date && r.date ≤ e.last)) then
      throw "recallDuringSickness"
    if sick.any (fun e => e.start > (if secondary && !unpaid.isEmpty then
        unpaid.getLast?.getD original.last else original.last) || e.last < start) then
      throw "unrelatedSickness"
    let mut newDates := []
    let mut newEvents := []
    let mut vacations := []
    if let some r := job.replacement? then
      let n := r.benefits
      let [.leave id first count _] := n.events | throw "invalidReplacement"
      if pay || r.order.trim.isEmpty || n.hired != terms.hired || n.mode != "benefits" ||
          n.account.isSome || (secondary && n.loadBP?.isNone) || count > released.length ||
          count == 0 || terms.events.any (·.key == id) then
        throw "invalidReplacement"
      newDates ← leaveSpan first count
      let last := newDates.getLast?.getD first
      let before := job.transfer?.any (fun t => ["agreement","schedule"].contains t.kind &&
        t.date < first && first != original.start)
      if (first ≤ original.last && !before) ||
          (job.transfer?.bind (·.maternity?)).any (fun x => x.start ≤ last && x.end ≥ first) ||
          sick.any (fun x => x.start ≤ last && x.last ≥ first) ||
          (secondary && unpaid.any (fun d => first ≤ d && d ≤ last)) ||
          terms.absences.any (fun d => first ≤ d && d ≤ last) then throw "invalidReplacement"
      newEvents ← eventResults n
      flags := n.reviewFlags ++ flags
      vacations := [({id, start := first, days := count, recall? := none, request? := none} : Vacation)]
    let refs := [job.recall?.map (·.order),job.transfer?.map (·.order),job.replacement?.map (·.order)]
    records := records.push ⟨job.employer,job.contract,original.id :: refs.filterMap id,span,released,newDates⟩
    let lines := event.lines ++ extra ++ sick.flatMap (·.lines) ++ newEvents.flatMap (·.lines)
    let zero := (original.lines.filter fun l => !lines.any (·.month == l.month)).map fun l =>
      (⟨l.month,0,0,0⟩ : BenefitLine)
    payments := (job.contract,lines ++ zero) :: payments
    let mut row := Json.mkObj [
      ("contract",toJson job.contract),("employer",toJson job.employer),
      ("loadBP",toJson (terms.loadBP?.getD 10000)),("event",toJson event)]
    if let some replacement := newEvents.head? then
      row := row.setObjVal! "replacement" (toJson replacement)
    if !sick.isEmpty then row := row.setObjVal! "sickness" (toJson sick)
    if !released.isEmpty then
      row := row.setObjVal! "adjustment" (Json.mkObj [("original",toJson original.gross),
        ("dates",toJson kept),("released",toJson released),("transfer",toJson job.transfer?),("recall",toJson job.recall?),
        ("deferred",toJson (if pay then 0 else released.length-newDates.length)),
        ("rebooked",toJson newDates.length),("newOrder",toJson (job.replacement?.map (·.order))),
        ("compensation",toJson compensation),
        ("toSettle",toJson (settlement.map (fun x => compensation-x.credited))),
        ("delta",toJson ((event.gross : Int)-original.gross))])
    if let some book := job.book? then
      if book.start/100 != terms.hired && !(terms.hired < 202301 && book.start/10000 == 2023 &&
          book.opening?.isSome) then throw "invalidLeaveBook"
      let taken : Vacation := {id := event.id, start, days := if secondary then sideDays else days,
                               request? := none, recall? := recall}
      let gaps := if !secondary then [] else unpaid.map fun d =>
        (⟨none,"unpaid",d,d,q.unpaidRequest?.getD ""⟩ : ServiceGap)
      let state ← runLeaveBook {book with vacations := taken :: vacations ++ book.vacations,
                                           absences := gaps ++ book.absences} [(event.id,moved)] [(event.id,newDates.length)]
      let .ok notes := fromJson? (α := List String) (state.getObjValD "warnings")
        | throw "invalidLeaveBook"
      flags := notes ++ flags
      row := row.setObjVal! "book" state
    detail := detail.push row
  let [main,side] := records.toList | throw "invalidLeaveJob"
  let mismatch := main.released != side.released || main.replacement != side.replacement
  if let some approval := q.alignment? then
    if approval.document.trim.isEmpty || approval.jobs != records.toList || !mismatch then
      throw "invalidAlignment"
  else if mismatch then flags := "alignmentReview" :: flags
  payments := payments.reverse
  let months := (payments.flatMap (fun j => j.2.map (·.month))).eraseDups.mergeSort
  let rows := months.map fun ym =>
    let parts := payments.filterMap fun (key,lines) =>
      let items := lines.filter (·.month == ym)
      if items.isEmpty then none else some (key,(items.map (·.amount)).sum)
    let contracts := parts.map fun (key,gross) =>
      Json.mkObj [("contract",toJson key),("gross",toJson gross)]
    Json.mkObj [("month",toJson ym),("employer",toJson q.secondary.employer),
      ("gross",toJson (parts.map Prod.snd).sum),("contracts",toJson contracts)]
  let warnings := (flags ++ jobs.flatMap (fun j => j.1.benefits?.toList.flatMap Benefits.reviewFlags)).eraseDups
  let warnings := if sideDays > days then "longerSecondaryReview" :: warnings else warnings
  let header := Json.mkObj [("internal",toJson internal),("mainLast",toJson mainDates.getLast?),
    ("differenceDays",toJson gap.length),("unpaidDates",toJson unpaid),("jobs",toJson detail),("warnings",toJson warnings)]
  let header := if mismatch then header.setObjVal! "alignmentBasis" (toJson records) else header
  if leavePending warnings || ["alignmentReview","compensationReview","duplicateSettlementReview"].any warnings.contains then
    return (header.setObjVal! "months" (.arr #[])).setObjVal! "previews" (toJson rows)
  return header.setObjVal! "months" (toJson rows)

end Payroll
