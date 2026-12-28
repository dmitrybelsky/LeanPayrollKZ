import LeanPayrollKZ.Career
import LeanPayrollKZ.LeaveChanges
import LeanPayrollKZ.Average
import LeanPayrollKZ.BenefitInput

namespace Payroll
open Lean

structure EventPolicy where
  id : String
  start : Nat
  method : String
  document : String
  roster : List (Nat × Nat)
  amount : Nat
  deriving FromJson, ToJson

-- Legacy batch policy. New per-event decisions are mutually exclusive with it.
structure HistoricalPolicy where
  method : String
  document : String
  rosters : List (String × List (Nat × Nat))
  deriving FromJson, ToJson

structure Comparison where
  method : String
  document : String
  minutes : Nat
  roster : Nat
  balance : Nat
  difference : Int
  deriving ToJson

def Event.comparable (e : Event) : Bool :=
  e.date < 20240101 && match e with
    | .leave .. => true
    | .termination _ _ unused _ => unused > 0
    | _ => false

-- Explicit classification by the employer for a specific statutory payment.
-- Never infer tax treatment from the fact of termination alone.
structure SeveranceReview where
  id : String
  date : Nat
  reason : String
  source : String
  taxTreatment : String
  amount : Nat
  document : String
  deriving FromJson, ToJson

structure SickReview where
  roster? : Option (List (Nat × Nat)) := none
  id : String
  certificate : String
  start : Nat
  last : Nat
  minutes : Nat
  amount : Nat
  document : String
  deriving FromJson, ToJson

structure Benefits where
  mode : String
  week : Nat
  hours : Nat
  basis : String
  confirmed : Bool
  hired : Nat
  salary : Nat
  indexSalary : Nat
  history : List History
  bonuses : List Bonus
  events : List Event
  absences : List Nat
  used : List (Nat × Nat)
  account : Option Account
  career? : Option Career := none
  leaveChange? : Option LeaveChange := none
  loadBP? : Option Nat := none
  splitAtTermination? : Option Bool := none
  historical? : Option HistoricalPolicy := none
  eventPolicies? : Option (List EventPolicy) := none
  severanceReview? : Option SeveranceReview := none
  sickReviews? : Option (List SickReview) := none
  usedMinutes? : Option (List (Nat × Nat)) := none
  deriving FromJson, ToJson

def Benefits.policyFor (b : Benefits) (id : String) : Option HistoricalPolicy := do
  if let some p := b.historical? then return p
  let p ← (b.eventPolicies?.getD []).find? (·.id == id)
  return ⟨p.method,p.document,[(id,p.roster)]⟩

structure EventResult where
  id : String
  kind : String
  start : Nat
  last : Nat
  due : Option Nat
  average : Average
  lines : List BenefitLine
  gross : Nat
  career? : Option Json := none
  revision? : Option Json := none
  roundedHoursGross? : Option Nat := none
  unusedPay : Nat := 0
  severance : Nat := 0
  excludedDates : List Nat := []
  pendingDates? : Option (List Nat) := none
  comparison? : Option Comparison := none
  hourBasis? : Option Json := none
  taxDocument? : Option String := none
  sickDocument? : Option String := none
  sickIndex? : Option (List Json) := none
  sickBasis? : Option (List Json) := none
  deriving ToJson

def distinctKeys {α : Type} [BEq α] (xs : List α) : Bool := xs.eraseDups.length == xs.length

def Benefits.stopDate (b : Benefits) : Option Nat :=
  b.events.findSome? fun e => match e with
    | .termination _ d .. => some d
    | _ => none

def Benefits.validate (b : Benefits) : Except String (List Nat) := do
  if b.career?.isSome && (b.history.any (·.month ≥ 202301) || !b.bonuses.isEmpty || b.indexSalary != 0) then
    throw "careerSourceConflict"
  if b.loadBP?.any (fun n => n == 0 || n > 10000) then throw "invalidLoad"
  if !b.confirmed then throw "unconfirmed"
  if !validSchedule b.week b.hours || !["day","hour","summed"].contains b.basis then
    throw "invalidSchedule"
  if b.events.isEmpty || b.events.any (fun e => e.key.trim.isEmpty || !validDate e.date ||
      e.date / 100 < b.hired) then throw "invalidEvent"
  if !distinctKeys (b.events.map Event.key) then throw "duplicateEvent"
  if b.events.map Event.date != (b.events.map Event.date).mergeSort then throw "eventOrder"
  if !distinctKeys (b.used.map Prod.fst) || b.used.any (fun (ym,amount) =>
      !validDate (ym*100+1) || amount > sickCap ym (rulesFor ym true).mrp) then throw "invalidUsed"
  let hoursUsed := b.usedMinutes?.getD []
  if !distinctKeys (hoursUsed.map Prod.fst) || hoursUsed.any (fun (ym,n) =>
      b.basis != "summed" || ym < 202401 || !validDate (ym*100+1) ||
      n == 0 || n > monthNorm ym b.week b.hours) then throw "invalidUsedMinutes"
  if !distinctKeys b.absences || b.absences.any (!validDate ·) then throw "invalidAbsence"
  if let some decisions := b.eventPolicies? then
    if b.historical?.isSome || b.basis != "summed" || decisions.isEmpty ||
        !distinctKeys (decisions.map (·.id)) then throw "invalidEventPolicy"
    for d in decisions do
      if d.document.trim.isEmpty || d.document != d.document.trim ||
          !["roster","balance","week"].contains d.method ||
          (d.method == "week" && b.leaveChange?.any (·.event == d.id)) ||
          !b.events.any (fun e => e.key == d.id && e.comparable && e.date == d.start) then
        throw "invalidEventPolicy"
  if let some policy := b.historical? then
    let ids := (b.events.filter Event.comparable).map Event.key
    if b.basis != "summed" || ids.isEmpty || !["roster","balance"].contains policy.method ||
        policy.document.trim.isEmpty || policy.document.trim != policy.document ||
        (policy.rosters.map Prod.fst).mergeSort != ids.mergeSort then throw "invalidHistoricalPolicy"
  if let some reviews := b.sickReviews? then
    if b.basis != "summed" || reviews.isEmpty || !distinctKeys (reviews.map (·.id)) ||
        b.splitAtTermination? == some true then throw "invalidSickReview"
    for review in reviews do
      if review.document.trim.isEmpty || review.document.trim != review.document ||
          !b.events.any (fun e => match e with
            | .sick id start _ cert injury .. => !injury && start < 20240101 &&
                review.id == id && review.start == start && review.certificate == cert
            | _ => false) then throw "invalidSickReview"
  if let some review := b.severanceReview? then
    if review.document.trim.isEmpty || review.document.trim != review.document ||
        review.taxTreatment != "ordinaryPayroll" || review.source != "employer" ||
        review.amount == 0 || !b.events.any (fun e => match e with
          | .termination id date _ reason => id == review.id && date == review.date &&
              reason == review.reason
          | _ => false) then throw "specialTaxReview"
  if let some q := b.leaveChange? then
    if !b.events.any (fun e => match e with
        | .leave id .. => id == q.event
        | _ => false) then throw "invalidLeaveChange"
    -- Later events need their own salary, load and history after the amendment.
    if b.events.getLast?.map Event.key != some q.event then throw "leaveChangeScope"
    if roundRatio (q.fullSalary * b.loadBP?.getD 10000) 10000 != b.salary ||
        (b.indexSalary != 0 && b.indexSalary != b.salary) then throw "leaveSalaryMismatch"
  let mut vacation := []
  let mut sick := []
  let mut certificates := []
  let mut ends := none
  for e in b.events do
    if ends.isSome then throw "postTerminationReview"
    match e with
    | .leave _ start count granted =>
      if granted != 0 && (!validDate granted || granted > start) then throw "invalidGrant"
      let ds ← leaveSpan start count
      let span ← calendarSpan start (ordinal (ds.getLast?.getD start) - ordinal start + 1)
      if span.any (fun d => vacation.contains d || b.absences.contains d) then throw "duplicateAbsence"
      if b.leaveChange?.any (·.event == e.key) && span.any sick.contains then
        throw "leaveChangeScope"
      vacation := vacation ++ span
    | .sick _ start count cert injury act missed =>
      if b.basis == "hour" then throw "invalidBasis"
      if cert.trim.isEmpty then throw "missingCertificate"
      if injury && act.trim.isEmpty then throw "missingInjuryAct"
      if !injury && !act.trim.isEmpty then throw "invalidEvent"
      let ds ← calendarSpan start count
      if ds.any sick.contains || certificates.contains cert then throw "duplicateAbsence"
      if !distinctKeys (missed.map Prod.fst) ||
         missed.any (fun (d,n) => !ds.contains d || n > 1440) ||
         (b.basis == "day" && !missed.isEmpty) ||
         (b.basis == "summed" && missed.length != ds.length) then throw "invalidRoster"
      sick := sick ++ ds
      certificates := cert :: certificates
    | .termination _ date _ reason =>
      if ["reduction", "productionDrop", "seasonalReduction"].contains reason &&
          (sick.contains date || vacation.contains date) then throw "protectedTermination"
      if vacation.any (· > date) then throw "postTerminationReview"
      if sick.any (· > date) && (b.splitAtTermination? != some true || b.account.isSome) then
        throw "postTerminationReview"
      ends := some date
    | .average .. => pure ()
  if b.splitAtTermination? == some true then
    let some stop := ends | throw "invalidSplit"
    if !sick.any (· > stop) then throw "invalidSplit"
  return b.absences ++ vacation

def paidFor (a : Average) (units : Nat) : Nat :=
  (averagePay a.numerator a.denominator units).getD 0

-- Rule 7-1 uses the balance in force at event start. The 1/12 factors cancel.
def balancePay (b : Benefits) (a : Average) (start count : Nat) (rounded := false) : Nat :=
  let (minutes,days) := annualLeaveBalance start b.week b.hours
  -- Apply contractual load once to the balance. Roster minutes already reflect it.
  let load := b.loadBP?.getD 10000
  if rounded then
    let hours100 := roundRatio (minutes * 100) (60 * days)
    roundRatio (a.numerator * hours100 * 60 * count * load) (a.denominator * 100 * 10000)
  else roundRatio (a.numerator * minutes * count * load) (a.denominator * days * 10000)

private def weightedMinutes (b : Benefits) (ds : List Nat) :=
  (ds.map (fun d => dayNorm d b.week b.hours)).sum * b.loadBP?.getD 10000

def eventPay (b : Benefits) (a : Average) (start : Nat) (ds : List Nat) : Nat :=
  if b.basis == "day" then paidFor a (ds.filter fun d => dayNorm d b.week b.hours > 0).length
  else if b.basis == "hour" then
    roundRatio (a.numerator * weightedMinutes b ds) (a.denominator * 10000)
  else balancePay b a start ds.length

-- Keep the annual ratio exact through pricing. Only the displayed minutes are rounded.
def benefitHours (b : Benefits) (a : Average) (start count : Nat) (ds : List Nat)
    (comparison : Option Comparison) : Option Json := Id.run do
  if b.basis != "summed" || count == 0 then return none
  let (minutes,days) := annualLeaveBalance start b.week b.hours
  let load := b.loadBP?.getD 10000
  let selected := (comparison.map (·.method)).getD "balance"
  let edition := if start < 20240101 then "908-2023" else if start < 20240412 then "504" else "78"
  let info := Json.mkObj [("edition",toJson edition), ("selected",toJson selected), ("week",toJson b.week),
    ("annualMinutes",toJson minutes), ("annualDays",toJson days), ("days",toJson count),
    ("loadBP",toJson load), ("balanceMinutes",toJson (roundRatio (minutes*count*load) (days*10000))),
    ("balanceAmount",toJson (balancePay b a start count))]
  let info := if ds.isEmpty then info else
    (info.setObjVal! "weekMinutes" (toJson (roundRatio (weightedMinutes b ds) 10000))).setObjVal!
      "weekAmount" (toJson (eventPay {b with basis := "hour"} a start ds))
  let some c := comparison | return some info
  return some (info.setObjVal! "rosterMinutes" (toJson c.minutes))

def compareHistorical (b : Benefits) (a : Average) (e : Event) (ds : List Nat) :
    Except String (Option Comparison × List (Nat × Nat)) := do
  let some policy := b.policyFor e.key | return (none, [])
  if !e.comparable then return (none, [])
  let some roster := policy.rosters.lookup e.key | throw "invalidHistoricalPolicy"
  if roster.map Prod.fst != ds || roster.any (fun x => x.2 > 1440) then throw "invalidRoster"
  let minutes := (roster.map Prod.snd).sum
  let amount := paidFor a minutes
  let annual := balancePay b a e.date ds.length
  if policy.method == "roster" && amount == 0 then throw "zeroRosterReview"
  let report : Comparison := ⟨policy.method, policy.document, minutes, amount, annual,
                              (amount : Int) - annual⟩
  return (some report, if policy.method == "roster" then roster else [])

def leaveLines (b : Benefits) (a : Average) (start : Nat) (ds : List Nat)
    (roster : List (Nat × Nat)) (byWeek := false) : List BenefitLine := Id.run do
  let mut prev := 0
  let mut lines := []
  for ym in (ds.map (· / 100)).eraseDups do
    let through := ds.filter (fun d => d/100 ≤ ym)
    let total := if byWeek then eventPay {b with basis := "hour"} a start through
      else if roster.isEmpty then eventPay b a start through
      else paidFor a ((roster.take through.length).map Prod.snd).sum
    let units := if b.basis == "hour" then
        roundRatio (weightedMinutes b through) 10000 -
          roundRatio (weightedMinutes b (ds.filter (fun d => d/100 < ym))) 10000
      else (ds.filter fun d => d/100 == ym &&
      (b.basis == "summed" || dayNorm d b.week b.hours > 0)).length
    let line : BenefitLine := ⟨ym, units, total-prev, total-prev⟩
    lines := line :: lines
    prev := total
  return lines.reverse

private def sickUnits (b : Benefits) (dates : List Nat) (missed : List (Nat × Nat)) :=
  dates.map fun d => (d, if b.basis == "day" then
    if dayNorm d b.week b.hours > 0 then 1 else 0
    else (missed.lookup d).getD 0)

private def usedIn (xs : List (Nat × Nat)) (ym : Nat) : Nat :=
  ((xs.filter (fun x => x.1 == ym)).map Prod.snd).sum

def sickLines (b : Benefits) (a : Average) (ds : List Nat) (injury : Bool)
    (missed used priorMinutes : List (Nat × Nat)) (change : Option LeaveChange) :
    List BenefitLine × List Json := Id.run do
  let mut lines := []
  let mut trace := []
  for ym in (ds.map (· / 100)).eraseDups do
    let days := sickUnits b (ds.filter (fun d => d/100 == ym)) missed
    let counted := usedIn priorMinutes ym
    let full := (days.map Prod.snd).sum
    let units := if b.basis == "day" || ym < 202401 then full
      else min (monthNorm ym b.week b.hours - counted) full
    let (requested,details) := match change with
      | some q => q.indexedPay a days units
      | none => (paidFor a units, [])
    trace := trace ++ details
    let prior := usedIn used ym
    let amount := sickLimit (rulesFor ym true).mrp prior requested injury ym
    let line : BenefitLine := ⟨ym, units, requested, amount⟩
    lines := line :: lines
  return (lines.reverse,trace)

-- The alternate week is informational. Only missed shifts consume the sick-pay ceiling.
private def sickHours (b : Benefits) (a : Average) (ds : List Nat) (injury : Bool)
    (missed used priorMinutes : List (Nat × Nat)) (lines : List BenefitLine) (change : Option LeaveChange) : List Json :=
  lines.map fun line =>
    let ym := line.month
    let days := ds.filter (fun d => d/100 == ym)
    let roster := ((missed.filter (fun x => days.contains x.1)).map Prod.snd).sum
    let prior := usedIn used ym
    let mrp := (rulesFor ym true).mrp
    let (week,full,weighted) := match change with
      | none => (eventPay {b with basis := "hour"} a (ym*100+1) days,paidFor a roster,weightedMinutes b days)
      | some q =>
        let plan := days.map fun d =>
          let initial := b.loadBP?.getD 10000
          let load := if q.decision?.any (·.method == "effective") then
              (q.changes.filter (·.date ≤ d)).foldl (fun bp x => x.loadBP?.getD bp) initial
            else initial
          (d, dayNorm d b.week b.hours * load)
        let weighted := (plan.map Prod.snd).sum
        ((q.indexedPay a plan weighted 10000).1,
         (q.indexedPay a (sickUnits b days missed) roster).1, weighted)
    -- Compare an event-window cap against the monthly cap with the same prior payments.
    let alternate := sickLimit mrp prior (min week full) injury ym
    let counted := usedIn priorMinutes ym
    Json.mkObj [("month",toJson ym), ("rosterMinutes",toJson roster),
      ("priorMinutes",toJson (if ym < 202401 then 0 else counted)),
      ("normMinutes",toJson (monthNorm ym b.week b.hours)),
      ("weekMinutes",toJson (roundRatio weighted 10000)),
      ("minutes",toJson line.units), ("prior",toJson prior),
      ("limit",if injury then Json.null else toJson (sickCap ym mrp)),
      ("weekAmount",toJson (sickLimit mrp prior week injury ym)), ("amount",toJson line.amount),
      ("eventCapAmount",toJson alternate), ("windowDelta",toJson ((line.amount : Int)-alternate))]

private def checkCareerLeave (b : Benefits) (id : String) (start last : Nat) : Except String Unit := do
  let some c := b.career? | return
  let some t := (c.changes.filter (·.date ≤ start)).getLast? | throw "careerTerms"
  let mut prev := t
  let mut expected := []
  for x in c.changes do
    if x.date ≤ start || x.date > last then continue
    if x.week != prev.week || x.hours != prev.hours then throw "careerScheduleReview"
    let rate := if x.salary == prev.salary then none else some x.salary
    let load := if x.loadBP == prev.loadBP then none else some x.loadBP
    let reason := if x.reason == "cut" then "decrease" else x.reason
    if rate.isSome || load.isSome then
      expected := (⟨x.date,x.document,load,rate,rate.map (fun _ => reason)⟩ : LeaveAmendment) :: expected
    prev := x
  let change := b.leaveChange?.filter (·.event == id)
  if change.any (·.fullSalary != t.salary) ||
      toJson ((change.map (·.changes)).getD []) != toJson expected.reverse then
    throw "careerLeaveAmendment"

def eventResults (b : Benefits) (earlier : List EventResult := [])
    (sickChange : Option LeaveChange := none) : Except String (List EventResult) := do
  let skip ← b.validate
  let prior := (earlier.filter (·.kind == "sick")).flatMap (·.lines)
  let mut used := b.used ++ prior.map (fun l => (l.month,l.amount))
  let imported := b.usedMinutes?.getD []
  let earlierSick := earlier.filter fun e => e.kind == "sick" || e.kind == "injury"
  let mut priorMinutes := imported ++ (earlierSick.flatMap (·.lines)).map (fun l => (l.month,l.units))
  let mut results := []
  for e in b.events do
    let (a,career?) ← match b.career? with
      | some q => do
        let (avg,trace) ← careerAverage q e.date b.week b.hours b.basis b.hired b.salary (b.loadBP?.getD 10000) b.history
        pure (avg, some trace)
      | none => do
        let avg ← averageFor e.date b.week b.hours b.basis b.hired b.salary b.indexSalary
          b.history b.bonuses (b.loadBP?.getD 10000)
        pure (avg, none)
    let base : EventResult :=
      { id := e.key, kind := "average", start := e.date, last := e.date,
        due := none, career?, average := a, lines := [], gross := 0 }
    match e with
    | .average .. => results := base :: results
    | .leave _ start days granted =>
      let dates ← leaveSpan start days
      checkCareerLeave b e.key start (dates.getLast?.getD start)
      let due ← workFrom (if granted == 0 then start else granted) b.week b.hours 3 (granted == 0)
      let (comparison, roster) ← compareHistorical b a e dates
      let mut comparison? := comparison
      let byWeek := comparison.any (·.method == "week")
      let lines := leaveLines b a start dates roster byWeek
      let mut revision? := none
      let mut updated := lines
      let mut roundedHoursGross? := if b.loadBP?.isSome && b.basis == "summed" && roster.isEmpty && !byWeek
        then some (balancePay b a start days true) else none
      if let some q := b.leaveChange?.filter (·.event == e.key) then
        let schedule := (b.policyFor e.key).bind (fun h => h.rosters.lookup e.key)
        let r ← reviseLeave q a b.basis start (dates.getLast?.getD start)
          b.week b.hours (b.loadBP?.getD 10000) lines (schedule.getD []) (!roster.isEmpty)
        updated := r.lines
        revision? := some r.report
        if roundedHoursGross?.isSome then roundedHoursGross? := some r.rounded
        comparison? := comparison.map (fun c => {c with
          roster := r.roster, balance := r.balance, difference := (r.roster : Int) - r.balance})
      let lines := updated
      let hourBasis? := if revision?.isSome then none else benefitHours b a start days dates comparison?
      results := {base with revision?, hourBasis?, roundedHoursGross?, kind := "leave", due := some due, last := dates.getLast?.getD start,
                            gross := (lines.map (·.amount)).sum, lines, comparison?} :: results
    | .sick _ start days _ injury _ missed =>
      let dates ← calendarSpan start days
      let last := b.stopDate.getD 20271231
      let span := dates.filter (· ≤ last)
      let pending := dates.filter (· > last)
      let eligible := span.filter (!skip.contains ·)
      let change := sickChange.filter fun q => q.changes.any fun x =>
        x.reason? == some "raise" && eligible.any (· ≥ x.date)
      -- A raise already inside the certificate's historical window cannot be
      -- applied to the full average again from a month-only earnings record.
      if change.any (fun q => q.changes.any fun x => x.reason? == some "raise" &&
          (x.date/100 < start/100 || (b.career?.isSome && x.date ≤ start))) then
        throw "sickSalaryHistoryReview"
      -- A cash balance cannot reconstruct spent hours when the average or cap has changed.
      if b.basis == "summed" && eligible.any (fun d => d ≥ 20240101 &&
          (b.used.lookup (d/100)).getD 0 > 0 && (imported.lookup (d/100)).isNone) then
        throw "invalidUsedMinutes"
      let (lines,trace) := sickLines b a eligible injury missed used priorMinutes change
      let sickIndex? := if trace.isEmpty then none else some trace
      let sickBasis? := if b.basis == "summed" then
        some (sickHours b a eligible injury missed used priorMinutes lines sickChange) else none
      let reviewed := (b.sickReviews?.getD []).find? (fun x => x.id == e.key)
      if let some review := reviewed then
        -- Equal totals do not identify the split across monthly caps.
        if (review.start / 100 != review.last / 100 && review.roster?.isNone) ||
            review.roster?.any (· != missed) || review.last != span.getLast?.getD start ||
            review.minutes != (lines.map (·.units)).sum ||
            review.amount != (lines.map (·.amount)).sum then throw "invalidSickReview"
      priorMinutes := priorMinutes ++ lines.map (fun l => (l.month, l.units))
      if !injury then used := used ++ lines.map (fun l => (l.month, l.amount))
      results := {base with sickBasis?, sickIndex?, kind := if injury then "injury" else "sick",
                            last := span.getLast?.getD start, lines, gross := (lines.map (·.amount)).sum,
                            excludedDates := span.filter skip.contains,
                            sickDocument? := reviewed.map (·.document),
                            pendingDates? := if pending.isEmpty then none else some pending} :: results
    | .termination _ date unused reason =>
      let due ← workFrom date b.week b.hours 3
      let mut unusedPay := 0
      let mut valuationDates := []
      let mut comparison? : Option Comparison := none
      if b.basis == "summed" then
        unusedPay := balancePay b a date unused
        if (b.policyFor e.key).isSome && e.comparable then
          let first ← workFrom date b.week b.hours 1
          let ds ← leaveSpan first unused
          valuationDates := ds
          let (report, _) ← compareHistorical b a e ds
          comparison? := report
          if let some v := report then
            if v.method == "roster" then unusedPay := v.roster
            if v.method == "week" then unusedPay := eventPay {b with basis := "hour"} a date ds
      else if unused > 0 then
        let first ← workFrom date b.week b.hours 1
        let ds ← leaveSpan first unused
        unusedPay := eventPay b a date ds
      let window ← separationDays date reason
      let severance := eventPay b a date window
      if let some review := b.severanceReview? then
        if review.amount != severance then throw "specialTaxReview"
      let gross := unusedPay + severance
      let hourBasis? := benefitHours b a date unused valuationDates comparison?
      results := {base with hourBasis?, kind := "termination", due := some due, unusedPay, severance, gross, comparison?,
                            taxDocument? := b.severanceReview?.map (·.document),
                            lines := [⟨date/100, unused, gross, gross⟩]} :: results
  for p in b.eventPolicies?.getD [] do
    let some result := results.find? (·.id == p.id) | throw "invalidEventPolicy"
    let value := if result.kind == "leave" then result.gross else result.unusedPay
    if value != p.amount || (p.method == "week" && value == 0) then throw "invalidEventPolicy"
  return results.reverse

def ymNumber (ym : Nat) := ym/100 * 12 + ym%100

def settlements (b : Benefits) (events : List EventResult) : Except String (List PayResult) := do
  let some account := b.account | return []
  if events.any (fun e => (e.severance > 0 && e.taxDocument?.isNone) || e.kind == "injury") then
    throw "specialTaxReview"
  let months := account.months.map (·.month)
  let lines := events.flatMap (·.lines)
  if months.isEmpty || lines.any (fun l => !months.contains l.month) then throw "monthMismatch"
  let mut last := 0
  let mut opening := account.opening
  let mut seen := []
  let mut result := []
  for item in account.months do
    let ym := item.month
    if !validDate (ym*100+1) || ym < b.hired ||
       (last != 0 && ymNumber ym != ymNumber last + 1) ||
       events.any (fun e => e.kind == "termination" && e.start / 100 < ym) then throw "monthMismatch"
    if item.deduction != "yes" && item.deduction != "no" then throw "missingApplication"
    if last != 0 && ym%100 == 1 then opening := ⟨0,0,0,0⟩
    last := ym
    let r := rulesFor ym true
    if account.birthYear < r.year - 59 || account.birthYear > r.year - 19 then throw "unsupportedProfile"
    let changed := ym == b.hired || events.any (fun e => e.kind == "termination" && e.start/100 == ym)
    let benefits := ((lines.filter (fun l => l.month == ym)).map (·.amount)).sum
    -- Hours are supplied by payroll upstream. Do not invent paid work from an absence.
    let slip ← settle r opening (periodLabel ym) account.birthYear 0 0
      (item.wages + benefits) (item.deduction == "yes") changed
    if item.advances.any (fun x => seen.contains x.1) then throw "conflictingAdvance"
    let paid ← advanceTotals item.advances
    seen := seen ++ item.advances.map Prod.fst
    let balance := balanceDue slip.net.toNat paid
    let pay : PayResult := ⟨slip, benefits, paid, balance.toNat, (-balance).toNat⟩
    result := pay :: result
    opening := carryOpening r slip.closing
  return result.reverse

-- The specific summed-time formulas and termination rule were inserted
-- by Order 504. Earlier roster-based estimates require confirmation.
def Benefits.reviewFlags (b : Benefits) : List String :=
  let pending := if b.splitAtTermination? == some true then ["postTerminationReview"] else []
  let pending := if b.leaveChange?.any (fun q => q.rebaseReview && q.decision?.isNone) then
      "leaveSalaryReview" :: pending else pending
  let pending := if b.leaveChange?.any (fun q => q.varies && q.decision?.isNone) then
      "leaveLoadReview" :: pending else pending
  if b.events.any (fun e => e.date < 20240101 && match e with
      | .average .. => false
      | .sick .. => b.basis == "summed" && !(b.sickReviews?.getD []).any (·.id == e.key)
      | .termination _ _ unused reason => (unused > 0 && (b.policyFor e.key).isNone) ||
          (!["resignation","expiry"].contains reason && b.severanceReview?.isNone)
      | .leave .. => b.basis == "summed" && (b.policyFor e.key).isNone)
  then "historicalBenefitReview" :: pending else pending

def leavePending (warnings : List String) : Bool :=
  ["leaveSalaryReview","leaveLoadReview","historicalBenefitReview","longerSecondaryReview"].any warnings.contains

def withPayments (result : Json) (warnings : List String) (rows : Json) : Json :=
  if leavePending warnings || warnings.contains "earlyTerminationReview" then
    (result.setObjVal! "settlements" (.arr #[])).setObjVal! "previews" rows
  else result.setObjVal! "settlements" rows

def runBenefits (b : Benefits) : Except String Json := do
  let events ← eventResults b
  let payments ← settlements b events
  let rows := payments.map fun payment =>
    let slip := (toJson payment.slip).setObjVal! "worked_minutes" .null
    (toJson payment).setObjVal! "slip" (slip.setObjVal! "scheduled_minutes" .null)
  let result := withPayments (Json.mkObj [("events", toJson events)]) b.reviewFlags (toJson rows)
  return if b.reviewFlags.isEmpty then result else result.setObjVal! "warnings" (toJson b.reviewFlags)

end Payroll
