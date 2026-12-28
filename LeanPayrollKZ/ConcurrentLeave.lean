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

structure LeaveStep where
  parent : String
  order : String
  benefits : Benefits
  sickDays? : Option (List History)
  transfer? : Option TransferOrder
  recall? : Option RecallOrder
  deriving FromJson, ToJson

structure LeaveJob where
  chain? : Option (List LeaveStep)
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

structure LeaveLink where
  parent : String
  event : String
  planned : List Nat
  released : List Nat
  deriving FromJson, ToJson, BEq

structure LeaveEvidence where
  links? : Option (List LeaveLink)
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
  if b.eventPolicies?.isSome then throw "invalidEventPolicy"
  if b.career?.any (·.contract != job.contract) then throw "careerContract"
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

private def certificates (b : Benefits) :=
  b.events.filterMap fun e => match e with
    | .sick _ _ _ cert .. => some cert.trim
    | _ => none

private def sicknessPay (job : LeaveJob) (b : Benefits) (blocked : List Nat)
    (earlier : List EventResult) : Except String (List EventResult) := do
  let illnesses := illnesses b
  if job.sickDays?.isSome && (illnesses.isEmpty || b.basis != "hour") then throw "invalidBasis"
  if illnesses.isEmpty then
    if b.sickReviews?.isSome then throw "invalidSickReview"
    return []
  -- Only days actually granted as leave remain excluded from sick pay.
  let exclusions := b.absences ++ blocked.filter (!b.absences.contains ·)
  let terms := {b with events := illnesses, absences := exclusions, historical? := none, leaveChange? := none}
  let some history := job.sickDays? | return ← eventResults terms earlier b.leaveChange?
  -- Ordinary sick leave uses days even where the leave balance uses minutes.
  let money := fun (h : History) => (h.month,h.gross,h.excluded,h.salary,h.safetyIssues?)
  if history.map money != b.history.map money then throw "sickHistoryMismatch"
  eventResults {terms with basis := "day", history} earlier b.leaveChange?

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
    hourBasis? := benefitHours terms e.average e.start dates.length dates comparison,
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

private structure LeavePart where
  job : LeaveJob
  original : EventResult
  span : List Nat
  recall : Option LeaveRecall
  moved : List Nat
  kept : List Nat
  released : List Nat
  event : EventResult
  pay : Bool
  compensation : Nat
  sick : List EventResult
  lines : List BenefitLine

private def pricePart (job : LeaveJob) (original : EventResult) (days : Nat)
    (unpaid : List Nat) (earlier : List EventResult := []) : Except String LeavePart := do
  let some terms := job.benefits? | throw "invalidLeaveJob"
  let start := original.start
  let span ← leaveSpan start days
  let recall ← recallOf job original
  let moved ← transferDates job terms original span
  let kept := span.filter fun d => !recall.any (·.date ≤ d) && !moved.contains d
  if recall.isSome && kept.isEmpty then throw "invalidRecall"
  let released := span.filter (!kept.contains ·)
  let event ← if !released.isEmpty then keepDays terms original kept else pure original
  let pay := recall.any (·.decision == "pay")
  let compensation := if pay then original.gross - event.gross else 0
  let settlement := job.recall?.bind (·.settlement?)
  if let some proof := settlement then
    if proof.document.trim.isEmpty || proof.expected != compensation ||
        proof.credited > compensation then throw "invalidRecallSettlement"
  let extra : List BenefitLine := if pay then
    [⟨(recall.map (·.date)).getD 0 / 100, span.length-kept.length, compensation, compensation⟩]
    else []
  let interval ← calendarSpan start (ordinal original.last - ordinal start + 1)
  let blocked := interval.filter fun d => !recall.any (·.date ≤ d) && !moved.contains d
  let sick ← sicknessPay job terms (blocked ++ unpaid) earlier
  if recall.any (fun r => sick.any (fun e => e.start ≤ r.date && r.date ≤ e.last)) then
    throw "recallDuringSickness"
  if sick.any (fun e => e.start > (if !unpaid.isEmpty then
      unpaid.getLast?.getD original.last else original.last) || e.last < start) then
    throw "unrelatedSickness"
  let lines := event.lines ++ extra ++ sick.flatMap (·.lines)
  let zero := (original.lines.filter fun l => !lines.any (·.month == l.month)).map fun l =>
    (⟨l.month,0,0,0⟩ : BenefitLine)
  return ⟨job,original,span,recall,moved,kept,released,event,pay,compensation,sick,lines ++ zero⟩

private def LeavePart.available (p : LeavePart) := if p.pay then 0 else p.released.length

-- Separate the calendar entitlement from money. A transferred day may
-- replace vacation pay by exactly the same amount of sickness pay.
private def LeavePart.movements (p : LeavePart) : List Json :=
  let months : List Nat := ((p.lines.map BenefitLine.month) ++ p.span.map (·/100)).eraseDups.mergeSort
  months.map fun month =>
    let sum := fun (lines : List BenefitLine) =>
      ((lines.filter (fun (l : BenefitLine) => l.month == month)).map BenefitLine.amount).sum
    let vacation := sum p.event.lines
    let sickness := sum (p.sick.flatMap EventResult.lines)
    Json.mkObj [("month",toJson month), ("event",toJson p.event.id),
      ("dates",toJson (p.kept.filter (·/100 == month))),
      ("released",toJson (p.released.filter (·/100 == month))),
      ("leave",toJson vacation), ("sickness",toJson sickness),
      ("compensation",toJson (sum p.lines - vacation - sickness))]

private def orderBalance (granted : Nat) (parts : List LeavePart) (applied : List (String × Nat)) :
    Except String Json := do
  let used := (parts.map (·.kept.length)).sum
  let compensated := ((parts.filter (·.pay)).map (·.released.length)).sum
  let deferred := (parts.map fun p => p.available - (applied.lookup p.event.id).getD 0).sum
  if used + compensated + deferred != granted then throw "invalidLeaveChain"
  return Json.mkObj [("granted",toJson granted), ("used",toJson used),
    ("compensated",toJson compensated), ("deferred",toJson deferred),
    ("parts",toJson (parts.flatMap LeavePart.movements))]

private def LeavePart.report (p : LeavePart) (applied : Nat) : Json := Id.run do
  let mut row := Json.mkObj [("event",toJson p.event)]
  if !p.sick.isEmpty then row := row.setObjVal! "sickness" (toJson p.sick)
  if !p.released.isEmpty then
    let settlement := p.job.recall?.bind (·.settlement?)
    row := row.setObjVal! "adjustment" (Json.mkObj [("original",toJson p.original.gross),
      ("dates",toJson p.kept),("released",toJson p.released),("transfer",toJson p.job.transfer?),
      ("recall",toJson p.job.recall?),("deferred",toJson (p.available-applied)),
      ("rebooked",toJson applied),("newOrder",toJson (p.job.replacement?.map (·.order))),
      ("compensation",toJson p.compensation),
      ("toSettle",toJson (settlement.map (fun x => p.compensation-x.credited))),
      ("delta",toJson ((p.event.gross : Int)-p.original.gross))])
  return row

private def LeaveJob.steps (j : LeaveJob) (root : String) : Except String (List LeaveStep) := do
  if let some steps := j.chain? then
    if steps.isEmpty || j.replacement?.isSome then throw "invalidLeaveChain"
    return steps
  let some r := j.replacement? | return []
  let [.leave ..] := r.benefits.events | throw "invalidReplacement"
  return [⟨root,r.order,r.benefits,none,none,none⟩]

-- One employee, one or two contracts. The employer pools money only after
-- each contract has its own calendar, earnings history and cumulative rounding.
structure ReleasedPay where
  contract : String
  event : String
  order : String
  date : Nat
  original : Nat
  corrected : Nat
  sickness : Nat
  compensated : Bool

private def priceJobs (worker : LeaveJob) (b : EventResult) (sideDays start days : Nat)
    (primary : List (LeaveJob × EventResult)) (main? : Option LeaveJob)
    (internal : Bool) (unpaidRequest? : Option String) (alignment? : Option LeaveAlignment) :
    Except String (Json × List ReleasedPay) := do
  let mainDates ← leaveSpan start days
  let gap := mainDates.drop sideDays
  if unpaidRequest?.any (fun x => x.trim.isEmpty || gap.isEmpty) then throw "invalidUnpaidRequest"
  let unpaid := if unpaidRequest?.isSome then gap else []
  let jobs := primary ++ [(worker,b)]
  let mut detail := #[]
  let mut flags := []
  let mut payments := []
  let mut records : Array LeaveEvidence := #[]
  if let some main := main? then
    if let some order := main.order? then
      records := records.push ⟨none,main.employer,main.contract,[order.document],mainDates,[],[]⟩
  let mut settled : List String := []
  let mut sources : List ReleasedPay := []
  for (job,original) in jobs do
    let some terms := job.benefits? | throw "invalidLeaveJob"
    let secondary := job.contract == worker.contract
    let daysHere := if secondary then sideDays else days
    let root ← pricePart job original daysHere (if secondary then unpaid else [])
    if !secondary && !unpaid.isEmpty &&
        (root.released.any gap.contains || (job.transfer?.bind (·.maternity?)).isSome) then
      throw "unpaidDatesReview"
    let steps ← job.steps original.id
    let mut parts := [root]
    let mut seenCertificates := certificates terms
    let mut applied : List (String × Nat) := []
    let mut refs := [original.id] ++ [job.recall?.map (·.order),job.transfer?.map (·.order)].filterMap id
    let mut newDates := []
    for step in steps do
      let some parent := parts.find? (·.event.id == step.parent) | throw "invalidLeaveChain"
      let refsHere := [step.order] ++ [step.recall?.map (·.order),step.transfer?.map (·.order)].filterMap id
      if job.chain?.isSome && !distinctKeys ((refs ++ refsHere).map String.trim) then
        throw "duplicateChainOrder"
      if !step.benefits.used.isEmpty && step.benefits.used != terms.used then throw "chainSickHistory"
      let n := {step.benefits with used := terms.used}
      seenCertificates := certificates n ++ seenCertificates
      if !distinctKeys seenCertificates then throw "duplicateAbsence"
      let child := {job with benefits? := some n, recall? := step.recall?, transfer? := step.transfer?, sickDays? := step.sickDays?, chain? := none, replacement? := none}
      if step.order.trim.isEmpty || n.hired != terms.hired || n.mode != "benefits" ||
          n.account.isSome || (main?.isSome && secondary && n.loadBP?.isNone) then throw "invalidReplacement"
      let (next,count) ← leaveEvent child
      let booked := (applied.lookup step.parent).getD 0 + count
      if booked > parent.available || parts.any (·.event.id == next.id) then throw "invalidReplacement"
      let first := next.start
      let last := next.last
      let before := parent.job.transfer?.any (fun t => ["agreement","schedule"].contains t.kind &&
        t.date < first && first != parent.original.start)
      if (first ≤ parent.original.last && !before) ||
          parts.any (fun x => x.kept.any (fun d => first ≤ d && d ≤ last) ||
            (x.job.transfer?.bind (·.maternity?)).any (fun m => m.start ≤ last && m.end ≥ first) ||
            x.sick.any (fun m => m.start ≤ last && m.last ≥ first)) ||
          (secondary && unpaid.any (fun d => first ≤ d && d ≤ last)) ||
          terms.absences.any (fun d => first ≤ d && d ≤ last) then throw "invalidReplacement"
      let history := parts.flatMap (·.sick)
      -- A sick day and a minute from a shift roster cannot share a monthly counter.
      for old in parts do
        let some prior := old.job.benefits? | throw "invalidLeaveJob"
        if (prior.basis == "summed") != (n.basis == "summed") then
          for e in illnesses n do
            if let .sick _ first count .. := e then
              let ds ← calendarSpan first count
              if old.sick.any (fun a => a.lines.any (fun l => ds.any (·/100 == l.month))) then
                throw "chainSickBasisReview"
      let part ← pricePart child next count [] history
      for illness in part.sick do
        if history.any (fun e => e.last ≥ illness.start || e.id == illness.id) ||
            parts.any (fun p => p.kept.any (fun d => illness.start ≤ d && d ≤ illness.last)) then
          throw "chainSickHistory"
      applied := (step.parent,booked) :: applied
      parts := parts ++ [part]
      refs := refs ++ refsHere
      newDates := newDates ++ part.span
      flags := n.reviewFlags ++ flags
    for part in parts do
      if !part.released.isEmpty then
        let order := (part.job.recall?.map (fun r => (r.order,r.date))).orElse fun _ =>
          part.job.transfer?.map (fun t => (t.order,t.date))
        let some (ref,date) := order | throw "invalidLeaveChain"
        sources := ⟨job.contract,part.event.id,ref,date,part.original.gross,part.event.gross,
                    (part.sick.map (·.gross)).sum,part.pay⟩ :: sources
      if let some proof := part.job.recall?.bind (·.settlement?) then
        if settled.contains proof.document.trim then flags := "duplicateSettlementReview" :: flags
        settled := proof.document.trim :: settled
      else if part.pay then flags := "compensationReview" :: flags
    let links := job.chain?.map fun chain =>
      (chain.zip parts.tail).map fun (step,p) => (⟨step.parent,p.event.id,p.span,p.released⟩ : LeaveLink)
    records := records.push ⟨links,job.employer,job.contract,refs,root.span,parts.flatMap (·.released),newDates⟩
    payments := (job.contract,parts.flatMap (·.lines)) :: payments
    let render := fun (p : LeavePart) => p.report ((applied.lookup p.event.id).getD 0)
    let mut row := ((render root).setObjVal! "contract" (toJson job.contract)).setObjVal! "employer" (toJson job.employer)
    row := row.setObjVal! "orderBalance" (← orderBalance daysHere parts applied)
    row := row.setObjVal! "loadBP" (toJson (terms.loadBP?.getD 10000))
    if job.chain?.isSome then
      row := row.setObjVal! "chain" (toJson ((steps.zip parts.tail).map fun (step,p) =>
        ((render p).setObjVal! "parent" (toJson step.parent)).setObjVal! "order" (toJson step.order)))
    else if let some replacement := parts[1]? then
      row := row.setObjVal! "replacement" (toJson replacement.event)
    if let some book := job.book? then
      if book.start/100 != terms.hired && !(terms.hired < 202301 && book.start/10000 == 2023 &&
          book.opening?.isSome) then throw "invalidLeaveBook"
      let vacations := parts.map fun p =>
        (⟨none,p.recall,p.event.id,p.original.start,p.span.length⟩ : Vacation)
      let gaps := if !secondary then [] else unpaid.map fun d =>
        (⟨none,"unpaid",d,d,unpaidRequest?.getD ""⟩ : ServiceGap)
      let state ← runLeaveBook {book with vacations := vacations ++ book.vacations,
                                           absences := gaps ++ book.absences}
        (parts.map (fun p => (p.event.id,p.moved))) applied
      let .ok notes := fromJson? (α := List String) (state.getObjValD "warnings")
        | throw "invalidLeaveBook"
      flags := notes ++ flags
      row := row.setObjVal! "book" state
    detail := detail.push row
  let mismatch ← match records.toList with
    | [main,side] => pure (main.released != side.released || main.replacement != side.replacement)
    | [_] => pure false
    | _ => throw "invalidLeaveJob"
  if let some approval := alignment? then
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
    Json.mkObj [("month",toJson ym),("employer",toJson worker.employer),
      ("gross",toJson (parts.map Prod.snd).sum),("contracts",toJson contracts)]
  let warnings := (flags ++ jobs.flatMap (fun j => j.1.benefits?.toList.flatMap Benefits.reviewFlags)).eraseDups
  let warnings := if sideDays > days then "longerSecondaryReview" :: warnings else warnings
  let header := Json.mkObj [("internal",toJson internal),("mainLast",toJson mainDates.getLast?),
    ("differenceDays",toJson gap.length),("unpaidDates",toJson unpaid),("jobs",toJson detail),("warnings",toJson warnings)]
  let header := if mismatch then header.setObjVal! "alignmentBasis" (toJson records) else header
  if leavePending warnings || ["alignmentReview","compensationReview","duplicateSettlementReview"].any warnings.contains then
    return ((header.setObjVal! "months" (.arr #[])).setObjVal! "previews" (toJson rows), [])
  return (header.setObjVal! "months" (toJson rows), sources)

def calculateConcurrentLeave (q : ConcurrentLeave) : Except String (Json × List ReleasedPay) := do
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
      if q.main.benefits?.isSome || q.main.book?.isSome || q.main.recall?.isSome || q.main.transfer?.isSome || q.main.replacement?.isSome || q.main.sickDays?.isSome || q.main.chain?.isSome || order.document.trim.isEmpty then throw "primaryOrderRequired"
      pure (order.start,order.days,[])
  if start != b.start then throw "leaveDatesMismatch"
  priceJobs q.secondary b sideDays start days primary (some q.main) internal q.unpaidRequest? q.alignment?

structure SingleLeave where
  mode : String
  job : LeaveJob
  deriving FromJson, ToJson

def calculateSingleLeave (q : SingleLeave) : Except String (Json × List ReleasedPay) := do
  if q.mode != "singleLeave" || [q.job.contract,q.job.employer].any (fun k => k.trim.isEmpty || k.trim != k) then
    throw "invalidLeaveJob"
  let (b,n) ← leaveEvent q.job
  priceJobs q.job b n b.start n [] none false none none

def runConcurrentLeave (q : ConcurrentLeave) : Except String Json :=
  Prod.fst <$> calculateConcurrentLeave q

end Payroll
