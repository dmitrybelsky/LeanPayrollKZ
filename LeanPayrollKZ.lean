import LeanPayrollKZ.Inventory
import LeanPayrollKZ.LeaveRecovery
import LeanPayrollKZ.ConcurrentLeave
import LeanPayrollKZ.Funds
import LeanPayrollKZ.Family
import LeanPayrollKZ.LeaveBook
import LeanPayrollKZ.Balances
import LeanPayrollKZ.Taxes
import LeanPayrollKZ.Benefits
import LeanPayrollKZ.Shifts
import LeanPayrollKZ.Settlement

namespace Payroll
open Lean

structure TripBasis extends PriorAccrual where
  workedDays : Nat
  minutes : Nat
  included : Nat
  average : Average
  deriving ToJson

structure TripPay where
  supplement : Nat
  before? : Option TripBasis := none
  hireDate : Nat
  order : String
  basis : String
  first : Nat
  last : Nat
  byDate : List (Nat × Nat)
  calendarDays : Nat
  paidDays : Nat
  minutes : Nat
  fullDays : Nat
  fullMinutes : Nat
  dayRate : Nat
  hourRate : Nat
  basePay : Nat
  deriving ToJson

structure MonthResult extends Totals where
  trip? : Option TripPay := none
  month : Nat
  norm : Nat
  fullNorm : Nat
  opening : Opening
  weightedHalfMinutes : Nat
  overtimePremium : Nat
  slip : Slip
  deriving ToJson

-- All three readings use the same facts and the same unsplit norm.
structure Transition where
  before : Nat
  after : Nat
  old : Nat
  byDate : Nat
  atClose : Nat
  oldPremium : Nat
  byDatePremium : Nat
  atClosePremium : Nat
  premiumDifference : Nat
  approval : Option String
  method : String
  excluded : Nat
  basis? : Option String
  snapshot : Json
  pre : Totals
  post : Totals
  deriving ToJson

theorem transition_order (actual norm pre post : Nat) :
    overtimeMinutes actual norm (pre+post) ≤ overtimeMinutes actual norm post ∧
    overtimeMinutes actual norm post ≤ overtimeMinutes actual norm 0 := by
  unfold overtimeMinutes
  omega

structure AccountingWindow extends Totals where
  first : Nat
  through : Nat
  planned? : Option Nat := none
  relief : Nat
  norm : Nat
  excluded : Nat
  overtime : Option Nat
  premium : Nat
  priorOvertime : Nat
  deriving ToJson

structure PeriodResult extends Totals where
  windows? : Option (List AccountingWindow) := none
  boundaryShifts? : Option (List BoundaryShift) := none
  exitAudit? : Option Json := none
  norm : Nat
  closed : Bool
  overtime : Option Nat
  warnings : List String
  approval? : Option String
  transition? : Option Transition
  months : List MonthResult
  pieces : List Piece
  rotation? : Option Json := none
  deriving ToJson

-- Half-minute weights: ordinary 2, night or special 3, both 6.
def weight (t : Totals) := 2*t.actual + t.night + t.special + 2*t.overlap

theorem weight_decomposition (a n s x : Nat) (h1 : x ≤ n) (h2 : x ≤ s)
    (h3 : n+s ≤ a+x) :
    weight ⟨a,n,0,s,x⟩ = 2*(a+x-n-s) + 3*(n-x) + 3*(s-x) + 6*x := by
  simp only [weight]
  omega

private def reliefIn (days : List Nat) (terms : MonthTerms) : Nat :=
  match terms.reliefDays? with
    | none => terms.relief
    | some rows => ((rows.filter (fun x => days.contains x.1)).map Prod.snd).sum

def balance (p : Period) (dates : List Nat) (terms : MonthTerms) : Except String Nat := do
  let days := dates.filter (fun d => d/100 == terms.month)
  let norm : Nat := match p.individualNorm? with
    | none => (days.map (fun d => dayNorm d p.week p.hours)).sum
    | some plan => ((plan.days.filter (fun x => days.contains x.1)).map Prod.snd).sum
  let relief := reliefIn days terms
  if relief > norm then throw "invalidRelief"
  return norm - relief

-- Ordinary days on a confirmed order have a duration but no invented clock punches.
private def FirstTrip.covers (trip : FirstTrip) (d : Nat) : Bool :=
  trip.start ≤ d && d ≤ trip.last

private def credited (p : Period) (days : List Nat) (pieces : List Piece) : Totals :=
  let t := totals pieces
  match p.firstTrip? with
  | some trip =>
    if trip.basis != "day" then t else
    let minutes := ((days.filter trip.covers).map fun d => dayNorm d p.week p.hours).sum
    {t with actual := t.actual + minutes}
  | none => t

private def tripPay (p : Period) (terms : MonthTerms) (dates : List Nat) (pieces : List Piece)
    (windows : List AccountingWindow) : Except String (Option TripPay) := do
  let some trip := p.firstTrip? | return none
  let ds := dates.filter fun d => d / 100 == terms.month && trip.covers d
  let some first := ds.head? | return none
  let daily ← salaryResult terms.month p.week p.hours terms.salary 10000 "day"
  let hourly ← salaryResult terms.month p.week p.hours terms.salary 10000 "hour"
  let work := ds.map fun d => if trip.basis == "day" then dayNorm d p.week p.hours
    else (totals (pieces.filter (·.date == d))).actual
  let paidDays := (work.filter (· > 0)).length
  let supplement := ((trip.supplements?.getD []).lookup terms.month).getD 0
  if supplement > 0 && (paidDays == 0 || terms.adjustment != 0) then throw "tripBasisMismatch"
  let before? ← match trip.before? with
    | some prior => do
      if terms.month != trip.start/100 then pure none else
        let pre := pieces.filter (·.date < trip.start)
        let days := dates.filter (· < trip.start)
        let facts := days.map fun d => (d, (totals (pre.filter (·.date == d))).actual)
        if p.schedule == "standard" && facts.any (fun (d,n) =>
            n == 0 && ((p.individualNorm?.bind (·.days.lookup d)).getD (dayNorm d p.week p.hours)) > 0) then
          throw "tripBasisMismatch"
        if prior.byDate != facts || prior.document.trim.isEmpty ||
            prior.document.trim != prior.document then throw "tripBasisMismatch"
        let workedDays := (facts.filter (·.2 > 0)).length
        let minutes := (totals pre).actual
        -- Overtime earned on a later close cannot be backdated into this snapshot.
        let extra := ((windows.filter (·.through < trip.start)).filterMap (·.overtime)).sum
        let base := if trip.basis == "day" then paidFor daily workedDays else
          roundRatio (terms.salary * (weight (totals pre) + extra)) (2 * monthNorm terms.month p.week p.hours)
        let included := base + prior.regularExtra
        if prior.gross?.any (· != included + prior.excluded) || terms.adjustment != 0 ||
            (minutes == 0 && (prior.gross? != some 0 || included + prior.excluded != 0)) then
          throw "tripBasisMismatch"
        let average := if minutes == 0 then (if trip.basis == "day" then daily else hourly)
          else averageRatio trip.basis "beforeTrip" included (if trip.basis == "day" then workedDays else minutes)
        pure (some ({ toPriorAccrual := prior, workedDays, minutes, included, average } : TripBasis))
    | none => pure none
  return some {
    supplement, before?, hireDate := trip.hireDate, order := trip.order, basis := trip.basis, first, last := ds.getLast?.getD first,
    byDate := ds.zip work, calendarDays := ds.length, paidDays, minutes := work.sum,
    fullDays := monthWorkDays terms.month p.week p.hours,
    fullMinutes := monthNorm terms.month p.week p.hours,
    dayRate := daily.rate, hourRate := hourly.rate,
    basePay := if trip.basis == "day" then paidFor daily paidDays else paidFor hourly work.sum}

def payMonth (p : Period) (terms : MonthTerms) (prev : Opening) (t : Totals)
    (norm overtime : Nat) (trip? : Option TripPay) (pieces : List Piece) : Except String MonthResult := do
  let r := rulesFor terms.month true
  if terms.version != r.version then throw "wrongVersion"
  if p.profile != "ordinary-resident" || p.birthYear < r.year - 59 ||
     p.birthYear > r.year - 19 then throw "unsupportedProfile"
  if terms.deduction != "yes" && terms.deduction != "no" then throw "missingApplication"
  if terms.salary < r.mzp then throw "belowMinimum"
  -- The denominator is the full month, even when an accounting period ends early.
  let full := monthNorm terms.month p.week p.hours
  if full == 0 then throw "invalidCalendar"
  let weighted := weight t
  let (before, earned) ← if p.firstTrip?.any (·.basis == "day") then do
      let dates := (pieces.map (·.date)).eraseDups
      if overtime > 0 || t.night > 0 || t.special > 0 || dates.any (fun d =>
          (totals (pieces.filter (·.date == d))).actual != dayNorm d p.week p.hours) then
        throw "tripHourlyRequired"
      let count := dates.length + (trip?.map (·.paidDays)).getD 0
      let amount := roundRatio (terms.salary * count) (monthWorkDays terms.month p.week p.hours)
      pure (amount, amount)
    else pure (roundRatio (terms.salary * weighted) (2 * full),
               roundRatio (terms.salary * (weighted + overtime)) (2 * full))
  let additions := (trip?.bind (·.before?)).map fun x => x.regularExtra + x.excluded
  let extras := additions.getD 0 + (trip?.map (·.supplement)).getD 0
  let gross := (earned : Int) + terms.adjustment + extras
  if gross < 0 then throw "negativeGross"
  let slip ← settle r prev (periodLabel terms.month) p.birthYear norm t.actual gross.toNat
    (terms.deduction == "yes") (p.termination / 100 == terms.month || p.firstTrip?.any (fun x => x.hireDate/100 == terms.month))
  return { toTotals := t, trip?, month := terms.month, norm, fullNorm := full, opening := prev,
           weightedHalfMinutes := weighted, overtimePremium := earned - before, slip }

-- A payroll month can contain several closes. Each close gets a difference
-- of rounded cumulative amounts so the premiums add to the monthly result.
private def premiumFor (p : Period) (pieces : List Piece) (ym prior minutes : Nat) :
    Except String Nat := do
  let some m := p.months.find? (·.month == ym) | throw "monthMismatch"
  let units := weight (totals (pieces.filter (fun x => x.date / 100 == ym))) + prior
  let denominator := 2 * monthNorm ym p.week p.hours
  let gross := fun n => roundRatio (m.salary * (units + n)) denominator
  return gross minutes - gross 0

def transitionFor (p : Period) (first last : Nat) (t : Totals) (norm : Nat) (after : Totals)
    (pieces : List Piece) (prior : Nat) : Except String Transition := do
  let post := after.special
  let old := overtimeMinutes t.actual norm 0
  let byDate := overtimeMinutes t.actual norm post
  let atClose := overtimeMinutes t.actual norm t.special
  let premium := premiumFor p pieces (last/100) prior
  let byDatePremium ← premium byDate
  let atClosePremium ← premium atClose
  let method := (p.overtimeApproval?.bind (·.method?)).getD "byDate"
  let basis := p.overtimeApproval?.bind (·.basis?)
  let snapshot := toJson {p with overtimeApproval? := none}
  let excluded ← match method with
    | "old" => pure 0
    | "byDate" => pure post
    | "atClose" => pure t.special
    | _ => throw "invalidTransitionApproval"
  let pre := totals (pieces.filter (fun x => first ≤ x.date && x.date < 20260608))
  return ⟨t.special - post, post, old, byDate, atClose, ← premium old, byDatePremium,
          atClosePremium, byDatePremium - atClosePremium, p.overtimeApproval?.map (·.document),
          method, excluded, basis, snapshot,
          {pre with actual := t.actual - after.actual}, after⟩

private def postedMinutes (postings : List (Nat × Nat)) (month : Nat) :=
  ((postings.filter (·.1 == month)).map Prod.snd).sum

private def checkFirstTrip (p : Period) (dates : List Nat) (pieces : List Piece) :
    Except String Unit := do
  if let some trip := p.firstTrip? then
    if trip.hireDate != p.first || trip.start < trip.hireDate || trip.start/100 != trip.hireDate/100 ||
        !validDate trip.start || trip.start > trip.last || !dates.contains trip.last ||
        trip.before?.isSome != (trip.start > trip.hireDate) ||
        trip.order.trim.isEmpty || trip.order.trim != trip.order || !["day","hour"].contains trip.basis then
      throw "invalidFirstTrip"
    let supplements := trip.supplements?.getD []
    if (supplements.map Prod.fst).eraseDups.length != supplements.length ||
        supplements.any (fun (ym,n) => ym < trip.start/100 || ym > trip.last/100 || n == 0 ||
          !p.months.any (·.month == ym)) then throw "tripBasisMismatch"
    for m in p.months do
      if m.month ≤ trip.last/100 && m.relief > 0 &&
          (m.reliefDays?.isNone || (m.reliefDays?.getD []).any (·.1 ≤ trip.last)) then
        throw "tripTimeConflict"
    if trip.basis == "day" then
      if p.schedule != "standard" || p.individualNorm?.isSome || p.rotation?.isSome ||
          trip.plan?.isSome || pieces.any (fun x => trip.covers x.date) then throw "tripTimeConflict"
    else
      let ds := dates.filter trip.covers
      let planned ← match p.rotation?, trip.plan? with
        | some r, none => do
          let (plan, _) ← splitShifts {p with shifts := r.plan, termination := 0}
          pure (ds.map fun d => (d, (totals (plan.filter (·.date == d))).actual))
        | none, some plan => do
          if p.schedule != "roster" then throw "tripTimeConflict"
          pure plan
        | none, none => do
          if p.schedule == "roster" then throw "tripPlanRequired"
          pure (ds.map fun d => (d, ((p.individualNorm?.bind (·.days.lookup d)).getD
            (dayNorm d p.week p.hours))))
        | _, _ => throw "tripTimeConflict"
      if planned.map Prod.fst != ds || planned.any (fun (d,n) =>
          (totals (pieces.filter (·.date == d))).actual != n) then throw "tripRosterMismatch"

-- A night shift can exceed the limit even if neither civil day does.
-- Conversely, separate shifts can exceed a single day's limit together.
private def exceedsSlidingHours (p : Period) (pieces : List Piece) : Bool := Id.run do
  for s in p.shifts do
    let rest := (s.breaks.map (fun b => b.2 - b.1)).sum
    if s.stop - s.start - rest + s.rollbackMinutes?.getD 0 > 660 then return true
  let mut day := 0
  let mut worked := 0
  for x in pieces do
    if x.date != day then
      day := x.date
      worked := 0
    worked := worked + (x.stop - x.start)
    if worked > 660 then return true
  return false

private def calculateWithCuts (p : Period) (cuts : List (Nat × Nat)) : Except String PeriodResult := do
  let dates ← p.dates
  let (pieces, shortRest) ← splitShifts p
  let norms ← p.months.mapM (balance p dates)
  checkFirstTrip p dates pieces
  let t := credited p dates pieces
  let closed := p.close || p.termination != 0
  let approval? := p.overtimeApproval?.map (·.document)
  let mut accepted := false
  let mut transition? : Option Transition := none
  let mut warnings := if shortRest then ["shortRest"] else []
  if p.slidingDocument?.isSome && exceedsSlidingHours p pieces then
    warnings := "slidingHoursReview" :: warnings
  let (rotation?, rotationFlags, plan) ← match p.rotation? with
    | none => pure (none,[],[])
    | some r => do
      let (summary,flags,plan) ← checkRotation p r pieces cuts
      pure (some summary,flags,plan)
  let mut windows : List AccountingWindow := []
  let mut postings : List (Nat × Nat) := []
  let mut historicalExcess : List (Nat × Nat) := []
  let mut remaining := dates
  let mut annual := p.priorOvertime
  let mut lastYear := 0
  let mut early := false
  for last in p.periodEnds?.getD [] ++ [p.untilDate] do
    let some first := remaining.head? | throw "invalidPeriodEnds"
    let days := remaining.takeWhile (· ≤ last)
    remaining := remaining.drop days.length
    let final := last == p.untilDate
    let complete := !final || closed
    let ym := last/100
    if lastYear != 0 && lastYear != ym/100 then annual := 0
    lastYear := ym/100
    let terms := p.months.filter (fun m => first/100 ≤ m.month && m.month ≤ ym)
    let sectionNorms ← terms.mapM (balance p days)
    let norm := sectionNorms.sum
    let relief := (terms.map (reliefIn days)).sum
    let planned? := p.rotation?.map fun _ =>
      (totals (plan.filter (fun x => first ≤ x.date && x.date ≤ last))).actual
    if let some r := p.rotation? then
      let missed := plan.filter (fun x => first ≤ x.date && x.date ≤ last && r.absent cuts x)
      if (totals missed).actual != relief then throw "rotationReliefMismatch"
      if planned?.getD 0 > norm + relief && (!final || p.termination == 0) then
        warnings := "rotationPlanExcess" :: warnings
    let worked := pieces.filter (fun x => first ≤ x.date && x.date ≤ last)
    -- Before July 2023 the monthly screen must not net a deficit after
    -- a close against overtime already determined in this month.
    for (m,n) in terms.zip sectionNorms do
      if m.month < 202307 then
        let minutes := (credited p (days.filter (· / 100 == m.month))
          (worked.filter (fun x => x.date/100 == m.month))).actual
        historicalExcess := (m.month, minutes - n) :: historicalExcess
    let part := credited p days worked
    let after := credited p (days.filter (· ≥ 20260608)) (worked.filter (fun x => x.date ≥ 20260608))
    let post := after.special
    let crosses := complete && first < 20260608 && last ≥ 20260608
    let scenario ← if crosses then do
        pure (some (← transitionFor p first last part norm after pieces (postedMinutes postings ym)))
      else pure none
    if crosses then transition? := scenario
    let excluded := (scenario.map (·.excluded)).getD post
    let repeated := ((p.shifts.filter (fun s => complete && first ≤ s.date && s.date ≤ last)).map
      (fun s => s.rollbackMinutes?.getD 0)).sum
    let extra := if complete then max repeated (overtimeMinutes part.actual norm excluded) else 0
    if extra + annual > 7200 then throw "annualOvertimeLimit"
    let mut premium := 0
    for (month,n) in [(202402,repeated),(ym,extra-repeated)] do
      if n == 0 then continue
      premium := premium + (← premiumFor p pieces month (postedMinutes postings month) n)
      postings := (month,n) :: postings
    let disputed := scenario.any (fun a => a.old != a.atClose)
    early := final && p.termination != 0 && p.termination < p.last && p.termination < 20230701
    if disputed || early then
      if let some a := p.overtimeApproval? then
        if a.method?.isSome || a.basis?.isSome || a.snapshot?.isSome then
          let some choice := scenario | throw "invalidTransitionApproval"
          if a.method?.isNone || (a.basis?.getD "").trim.isEmpty || a.snapshot? != some choice.snapshot then
            throw "invalidTransitionApproval"
        let expected : OvertimeApproval := ⟨a.document.trim, first, last, part.actual,
          norm, part.special-post, post, extra, premium, a.method?, a.basis?, a.snapshot?⟩
        if a.document.isEmpty || a != expected then throw "invalidTransitionApproval"
        accepted := true
      else
        warnings := (if early then "earlyTerminationReview" else "overtimeTransitionReview") :: warnings
    if extra > 120 then warnings := "dailyOvertimeReview" :: warnings
    if extra > 0 && terms.length > 1 then warnings := "closingRateReview" :: warnings
    windows := {toTotals := part, first, through := last, planned?, relief, norm, excluded, premium,
                priorOvertime := annual, overtime := if complete then some extra else none} :: windows
    annual := annual + extra
  if approval?.isSome && !accepted then throw "invalidTransitionApproval"
  let extra := (postings.map Prod.snd).sum
  let some current := windows.head? | throw "invalidPeriodEnds"
  warnings := (rotationFlags ++ warnings).eraseDups
  let mut prev := p.opening
  let mut months := []
  for (terms, norm) in p.months.zip norms do
    if terms.month % 100 == 1 && terms.month != p.first / 100 then
      prev := ⟨0, 0, 0, 0⟩
    let monthly := pieces.filter (fun x => x.date/100 == terms.month)
    let part := credited p (dates.filter (· / 100 == terms.month)) monthly
    if postedMinutes historicalExcess terms.month > 720 && !warnings.contains "monthlyOvertimeReview" then
      warnings := "monthlyOvertimeReview" :: warnings
    let premiumMinutes := postedMinutes postings terms.month
    let trip? ← tripPay p terms dates monthly windows
    if (trip?.bind (·.before?)).any (·.gross?.isNone) then
      warnings := "tripAccrualReview" :: warnings
    let m ← payMonth p terms prev part norm premiumMinutes trip? monthly
    -- Carry unused allowance only under the old Code.
    prev := carryOpening (rulesFor terms.month true) m.slip.closing
    months := m :: months
  let exitAudit? := if p.termination == 0 then none else
    let relief := current.relief
    let calendar := (dates.filter (· ≥ current.first)).map fun d => dayNorm d p.week p.hours
    some (Json.mkObj [("first",toJson current.first), ("through",toJson p.untilDate),
      ("plannedEnd",toJson p.last), ("early",toJson early),
      ("requiresApproval",toJson (early && approval?.isNone)),
      ("calendar",toJson calendar.sum),
      ("individual",toJson (current.norm+relief)), ("relief",toJson relief),
      ("document",toJson (p.individualNorm?.map (·.document))),
      ("outsideNorm",toJson (p.individualNorm?.map (fun n =>
        ((n.days.filter (fun x => x.1 > p.untilDate)).map Prod.snd).sum))),
      ("norm",toJson current.norm), ("actual",toJson current.actual),
      ("excluded",toJson current.excluded), ("overtime",toJson current.overtime),
      ("premium",toJson current.premium)])
  let exitAudit? := exitAudit?.map fun audit =>
    match rotation? with
    | none => audit
    | some r => (audit.setObjVal! "planned" (toJson current.planned?)).setObjVal!
        "outsidePlan" (r.getObjValD "outsidePlan")
  return { toTotals := t, norm := norms.sum, rotation?, closed, exitAudit?,
           boundaryShifts? := boundaryShifts p pieces,
           windows? := p.periodEnds?.map (fun _ => windows.reverse),
           overtime := if closed then some extra else none,
           warnings, approval?, transition?, months := months.reverse, pieces }

end Payroll

namespace Payroll
open Lean

def calculatePeriod (p : Period) : Except String PeriodResult := calculateWithCuts p []

structure NightVisit where
  kind? : Option String := none
  id : String
  certificate : String
  shiftDate : Nat
  date : Nat
  minute : Nat
  deriving FromJson, ToJson

structure AfterNight where
  visits : List NightVisit
  plan? : Option (List Shift) := none
  deriving FromJson, ToJson

structure NightCheck extends NightVisit where
  finish : Nat
  expected : Nat
  rule : Nat
  start : Nat
  worked : Nat
  missed : Nat
  uncovered : Nat
  afterRelease : Nat
  deriving ToJson

-- Extra work elsewhere cannot compensate for an uncovered part of a shift.
private def notWorked (plan actual : List Piece) : Nat :=
  (plan.map fun x =>
    let covered := (actual.filter (·.date == x.date)).map fun y =>
      min x.stop y.stop - max x.start y.start
    x.stop - x.start - covered.sum).sum

-- Rule 17 concerns the release date, not the date the document was issued.
-- The actual shift must be complete. The medical certificate stays unchanged.
private def nightChecks (p : Period) (b : Benefits) (pieces : List Piece)
    (input : Option AfterNight) : Except String (List NightCheck) := do
  let some info := input | return []
  if info.visits.isEmpty || !distinctKeys (info.visits.map (·.id)) then
    throw "invalidNightVisit"
  let plan ← match p.rotation?, info.plan? with
    | some r, none => pure r.plan
    | none, some shifts => pure shifts
    | _, _ => throw "invalidNightPlan"
  let (roster, _) ← splitShifts {p with shifts := plan, termination := 0}
  let mut rows := []
  for v in info.visits do
    let some (.sick _ start count cert _ _ missed) := b.events.find? (·.key == v.id)
      | throw "invalidNightVisit"
    let some s := p.shifts.find? (fun x => x.date == v.shiftDate && x.stop > 1440)
      | throw "invalidNightVisit"
    let finish := s.stop - 1440
    if v.certificate != cert || allDates[ordinal s.date + 1]? != some v.date ||
        v.minute ≤ finish || v.minute ≥ 1440 ||
        (p.shifts ++ plan).any (fun x => x.date == v.date && x.start ≤ v.minute) then
      throw "invalidNightVisit"
    let (rule,expected) ← match v.kind?.getD "outpatient" with
      | "outpatient" => do
        let some next := allDates[ordinal v.date + 1]? | throw "invalidNightVisit"
        pure (17,next)
      | "hospital" => pure (18,v.date)
      | _ => throw "invalidNightVisit"
    if start != expected && start != v.date then throw "nightCertificateReview"
    if !plan.any (fun x => toJson x == toJson s) then throw "invalidNightPlan"
    let tail := totals (pieces.filter (fun x => x.date == v.date && x.stop ≤ finish))
    for (date, minutes) in missed do
      let completed := if date == v.date then tail.actual else 0
      if (totals (roster.filter (·.date == date))).actual != minutes + completed then
        throw "nightRosterMismatch"
    let evening := roster.filter fun x => x.date == v.date && x.start ≥ finish && x.date < start
    let uncovered := notWorked evening pieces
    let ds ← calendarSpan start count
    let last := ds.getLast?.getD start
    let mut afterRelease := 0
    if let some night := plan.find? (fun x => x.date == last && x.stop > 1440) then
      let some next := allDates[ordinal last + 1]? | throw "invalidNightPlan"
      if next ≤ p.untilDate then
        let morning := roster.filter fun x => x.date == next && x.stop ≤ night.stop - 1440
        afterRelease := notWorked morning pieces
    rows := {toNightVisit := v, finish, expected, rule, start, uncovered, afterRelease, worked := tail.actual,
             missed := (missed.map Prod.snd).sum} :: rows
  return rows.reverse

structure Close where
  afterNight? : Option AfterNight := none
  mode : String
  period : Period
  benefits : Benefits
  advances : List (Nat × List (String × Nat))
  deriving FromJson, ToJson

structure TimeSummary where
  closed : Bool
  overtime : Option Nat
  warnings : List String
  approval? : Option String
  transition? : Option Transition
  months : List Json
  windows? : Option (List AccountingWindow)
  boundaryShifts? : Option (List BoundaryShift)
  deriving ToJson

-- Preserve the time evidence through the final tax calculation, without
-- presenting intermediate gross or ordinary-profile taxes a second time.
def monthEvidence (p : Period) (time : PeriodResult) (m : MonthResult) : Json :=
  let journey := p.rotation?.map fun r =>
    ((r.travel.filter (fun j => j.date/100 == m.month)).map (fun j => j.stop-j.start)).sum
  let evidence := Json.mkObj [("month",toJson m.month), ("scheduled_minutes",toJson m.norm),
    ("worked_minutes",toJson m.actual), ("special",toJson m.special),
    ("night",toJson m.night), ("holiday",toJson m.holiday), ("overlap",toJson m.overlap),
    ("overtimePremium",toJson m.overtimePremium), ("travel",toJson journey),
    ("overtime",toJson (if m.month == p.untilDate/100 then time.overtime else none)),
    ("warnings",toJson time.warnings)]
  let evidence := match m.trip? with
    | some trip => evidence.setObjVal! "trip" (toJson trip)
    | none => evidence
  let ends := (time.windows?.getD []).filter (fun w => w.through / 100 == m.month)
  let closed := ends.filterMap (·.overtime)
  let evidence := if time.windows?.isNone then evidence else
    (evidence.setObjVal! "windows" (toJson ends)).setObjVal! "overtime"
      (if closed.isEmpty then Json.null else toJson closed.sum)
  let transitionMonth := ((p.periodEnds?.getD [] ++ [p.untilDate]).find? (· ≥ 20260608)).getD 0 / 100
  match time.transition? with
  | some t => if m.month == transitionMonth then
      evidence.setObjVal! "transitionDecision" (Json.mkObj [
        ("method",toJson t.method), ("basis",toJson t.basis?),
        ("document",toJson t.approval), ("excluded",toJson t.excluded)])
    else evidence
  | none => evidence

-- Only gross components from the time engine are added to the final assessment.
-- Intermediate tax estimates must not be exposed as another payable settlement.
def closeBenefits (c : Close) : Except String Json := do
  let p := c.period
  let b := c.benefits
  let basis := if p.firstTrip?.any (·.basis == "day") then "day" else "summed"
  if p.mode != "period" || b.mode != "benefits" || b.basis != basis ||
      b.week != p.week || b.hours != p.hours || b.account.isSome then throw "profileMismatch"
  if let some trip := p.firstTrip? then
    let sameMonth := b.events.any (fun e => e.date/100 == b.hired)
    if b.hired != trip.hireDate/100 || b.history.any (fun h => h.month < b.hired ||
        (sameMonth && h.month == b.hired)) ||
        b.bonuses.any (fun x => x.first < b.hired || (sameMonth && x.first == b.hired)) ||
        b.career?.isSome ||
        p.months.head?.map (·.salary) != some b.salary ||
        b.indexSalary != 0 || b.loadBP?.getD 10000 != 10000 then
      throw "tripHireConflict"
    if b.absences.any (· ≤ trip.last) || b.events.any (fun e => e.date ≤ trip.last &&
        match e with
        | .sick .. | .leave .. => true
        | _ => false) then throw "tripTimeConflict"
  let stops := b.events.filterMap fun e => match e with
    | .termination _ date .. => some date
    | _ => none
  if stops != (if p.termination == 0 then [] else [p.termination]) then throw "terminationMismatch"
  let checks ← if c.afterNight?.isNone then pure [] else do
    let _ ← p.dates
    let (pieces, _) ← splitShifts p
    nightChecks p b pieces c.afterNight?
  let cuts := (checks.filter (fun v => v.start == v.date)).map fun v => (v.date,v.finish)
  let time ← calculateWithCuts p cuts
  -- A later event in the hiring month can already have a real earnings base.
  -- The monthly history cannot distinguish earnings before and after its date.
  let cutoff := time.months.head?.bind fun m => m.trip?.bind (·.before?)
  let departure := p.firstTrip?.map (·.start)
  if p.firstTrip?.isSome then
    let tripDays := time.months.flatMap fun m => (m.trip?.map (·.byDate)).getD []
    for e in b.events do
      if cutoff.isSome && departure == some e.date then
        if let .average .. := e then continue
      if e.date / 100 == b.hired && (time.pieces.any (·.date < e.date) ||
          tripDays.any (fun (d,n) => d < e.date && n > 0)) then throw "tripAverageReview"
  let events ← eventResults b
  let events := events.map fun e => match cutoff with
    | some pre => if e.kind == "average" && departure == some e.start then
        {e with average := pre.average} else e
    | none => e
  if let some rotation := p.rotation? then
    let (plan, _) ← splitShifts {p with shifts := rotation.plan, termination := 0}
    for event in b.events do
      let days ← match event with
        | .sick _ _ _ _ _ _ missed => pure missed
        | .leave id start count _ => do
          let span ← leaveSpan start count
          let roster := (b.policyFor id).bind (fun policy => policy.rosters.lookup id)
          pure (roster.getD (span.map fun d => (d,(totals (plan.filter (·.date == d))).actual)))
        | _ => pure []
      for (d,n) in days do
        let done := (checks.find? (fun v => v.id == event.key && v.date == d)).map (·.worked)
        if d ≤ p.untilDate && ((totals (plan.filter (·.date == d))).actual != n + done.getD 0 ||
            (n > 0 && !rotation.absences.contains d)) then throw "rotationEventMismatch"
  if b.splitAtTermination? == some true then throw "postTerminationReview"
  if !time.closed then throw "openPeriod"
  if time.warnings.contains "overtimeTransitionReview" then throw "overtimeTransitionReview"
  for e in events do
    if e.start < p.first || e.last > p.untilDate then throw "eventOutsidePeriod"
    if e.kind == "leave" || e.kind == "sick" || e.kind == "injury" then
      let check := checks.find? (·.id == e.id)
      if time.pieces.any (fun x => e.start ≤ x.date && x.date ≤ e.last &&
          !check.any (fun v => x.date == v.date && x.stop ≤ v.finish)) then
        throw "workedDuringAbsence"
  if time.pieces.any (fun x => b.absences.contains x.date) then throw "workedDuringAbsence"
  if !distinctKeys (c.advances.map Prod.fst) ||
      c.advances.any (fun x => !(p.months.map (·.month)).contains x.1) then
    throw "invalidAdvance"
  let inputs := (time.months.zip p.months).map fun (m,t) =>
    let payments := (c.advances.lookup m.month).getD []
    (⟨m.month, m.slip.gross, t.deduction, payments⟩ : PayInput)
  let account : Account := ⟨p.birthYear,p.opening,inputs⟩
  let pay ← settlements {b with account := some account} events
  let final := (pay.zip time.months).map fun (item,m) =>
    {item with slip := {item.slip with scheduled_minutes := m.norm, worked_minutes := m.actual}}
  let times := time.months.map fun m =>
    ((monthEvidence p time m).setObjVal! "gross" (toJson m.slip.gross)).setObjVal! "minutes" (toJson m.actual)
  let flags := if checks.any (fun v => v.start != v.expected) then ["nightCertificateReview"] else []
  let flags := if checks.any (·.rule == 18) then "nightHospitalReview" :: flags else flags
  let flags := if checks.any (·.uncovered > 0) then "nightGapReview" :: flags else flags
  let flags := if checks.any (·.afterRelease > 0) then "nightReturnReview" :: flags else flags
  let summary : TimeSummary := ⟨time.closed, time.overtime, flags ++ time.warnings ++ b.reviewFlags, time.approval?, time.transition?, times,
    time.windows?, time.boundaryShifts?⟩
  let detail := match time.exitAudit? with
    | none => toJson summary
    | some audit => (toJson summary).setObjVal! "exitAudit" audit
  let detail := if checks.isEmpty then detail else detail.setObjVal! "afterNight" (toJson checks)
  let result := Json.mkObj [("time",detail), ("events",toJson events)]
  if !flags.isEmpty || time.warnings.contains "tripAccrualReview" ||
      time.warnings.contains "slidingHoursReview" || (p.rotation?.isSome && time.warnings.any (fun w => w.startsWith "rotation" ||
      ["planRestReview","shortRest","weeklyRestReview","seaConsentReview","emergencyReview",
        "replacementRestReview"].contains w)) then
    return (result.setObjVal! "settlements" (.arr #[])).setObjVal! "previews" (toJson final)
  return withPayments result summary.warnings (toJson final)

end Payroll

namespace Payroll
open Lean

-- Only a closed, re-evaluated source can supply gross. In particular previews
-- are never accepted and intermediate ordinary-profile tax figures are discarded.
private def sourcePay (source : Json) (birth : Nat) (preview : Bool) :
    Except String (List (Json × Bool)) := do
  let (source, book) ← prepareExit source
  let mode := source.getObjValD "mode"
  let mut hired := 0
  let mut termination := 0
  let mut entries := []
  if mode == .str "period" then
    let .ok p := fromJson? (α := Period) source | throw "invalidSource"
    if toJson p != source || p.birthYear != birth then throw "invalidSource"
    let r ← calculatePeriod p
    if !r.closed || (!preview && !r.warnings.isEmpty) then throw "sourceReview"
    hired := (p.firstTrip?.map (fun t => t.hireDate/100)).getD 0
    termination := p.termination / 100
    entries := r.months.map fun m => (toJson m).setObjVal! "time" (monthEvidence p r m)
  else
    let (result, b) ← if mode == .str "close" then do
        let .ok c := fromJson? (α := Close) source | throw "invalidSource"
        if toJson c != source || c.period.birthYear != birth then throw "invalidSource"
        let r ← closeBenefits c
        if !preview && (r.getObjValD "time").getObjValD "warnings" != .arr #[] then throw "sourceReview"
        pure (r,c.benefits)
      else do
        let .ok b := fromJson? (α := Benefits) source | throw "invalidSource"
        if mode != .str "benefits" || toJson b != source || b.account.map (·.birthYear) != some birth then
          throw "invalidSource"
        pure (← runBenefits b,b)
    if !b.reviewFlags.isEmpty then throw "sourceReview"
    hired := b.hired
    for event in b.events do
      if let .termination _ date .. := event then termination := date / 100
    let .arr rows := result.getObjValD "settlements" | throw "invalidSource"
    entries := rows.toList
    if let .arr times := (result.getObjValD "time").getObjValD "months" then
      if times.size != rows.size then throw "monthMismatch"
      entries := (entries.zip times.toList).map fun (x,t) => x.setObjVal! "time" t
  return entries.map fun x =>
    let label := (x.getObjValD "slip").getObjValD "period"
    let x := if label == .str (periodLabel termination) then
      (book.map (x.setObjVal! "leaveBook" ·)).getD x else x
    (x, label == .str (periodLabel hired) || label == .str (periodLabel termination))

private def runTaxesBase (input : Json) (preview := false) : Except String Json := do
  let mut normalized := input
  let mut paid := []
  let mut evidence := #[]
  if let .ok source := input.getObjVal? "source" then
    let .ok birth := (input.getObjValD "birthYear").getNat? | throw "invalidInput"
    let .arr rows := input.getObjValD "months" | throw "invalidInput"
    let wages ← sourcePay source birth (preview && !(input.getObjVal? "leaveRecovery").isOk)
    if wages.length != rows.size then throw "monthMismatch"
    let mut funded := #[]
    for (x,(entry,changed)) in rows.toList.zip wages do
      let .ok ym := (x.getObjValD "month").getNat? | throw "invalidInput"
      let slip := entry.getObjValD "slip"
      if slip.getObjValD "period" != .str (periodLabel ym) then throw "monthMismatch"
      if (x.getObjVal? "gross").isOk || x.getObjValD "regime" == .str "contract" ||
          x.getObjValD "employmentChange" != .bool changed then throw "sourceConflict"
      funded := funded.push (x.setObjVal! "gross" (slip.getObjValD "gross"))
      evidence := evidence.push (entry.getObjValD "time", entry.getObjValD "leaveBook")
      paid := ((entry.getObjValD "paid").getNat?.toOption.getD 0) :: paid
    normalized := input.setObjVal! "months" (.arr funded)
  else normalized ← supplyContracts input
  let .obj fields := normalized | throw "invalidInput"
  let recovery := (normalized.getObjVal? "leaveRecovery").toOption
  let clean := Json.obj (fields.erase compare "leaveRecovery")
  let .ok q := fromJson? (α := TaxLedger) clean | throw "invalidInput"
  if toJson q != clean then throw "invalidInput"
  let result ← match recovery with
    | none => assessTaxes q paid.reverse
    | some raw => assessLeaveRecovery q paid.reverse raw
  if evidence.isEmpty then return result
  let .arr rows := result.getObjValD "months" | throw "invalidSource"
  let mut enriched := #[]
  for original in rows, (t,book) in evidence do
    let mut row := original
    if book != .null then
      let .arr flags := row.getObjValD "warnings" | throw "invalidSource"
      let .arr more := book.getObjValD "warnings" | throw "invalidSource"
      row := (row.setObjVal! "leaveBook" book).setObjVal! "warnings" (.arr (flags ++ more))
    if t == .null then
      enriched := enriched.push row
    else
      if row.getObjValD "month" != t.getObjValD "month" then throw "monthMismatch"
      let .arr flags := row.getObjValD "warnings" | throw "invalidSource"
      let .arr more := t.getObjValD "warnings" | throw "invalidSource"
      enriched := enriched.push <| (row.setObjVal! "time" t).setObjVal! "warnings" (.arr (flags ++ more))
  return result.setObjVal! "months" (.arr enriched)

-- Price each employment contract first, then use one tax ledger per person.
def runTaxes (input : Json) (preview := false) : Except String Json := do
  let .ok raw := input.getObjVal? "careers" | return ← runTaxesBase input preview
  let .ok careers := fromJson? (α := List Career) raw | throw "invalidCareer"
  if toJson careers != raw || careers.isEmpty || !distinctKeys (careers.map (·.contract)) then
    throw "invalidCareer"
  let .obj fields := input | throw "invalidInput"
  let .arr months := input.getObjValD "months" | throw "invalidInput"
  if (input.getObjVal? "source").isOk then throw "careerSourceConflict"
  if !distinctKeys ((careers.flatMap (·.awards)).map (·.id)) then throw "duplicateCareerAward"
  let plans := (← careers.mapM careerMonths).flatten
  let starts := careers.filterMap (·.changes.head?)
  let hireMonth := if starts.any (·.reason == "opening") then 0 else
    starts.foldl (fun ym t => min ym (t.date/100)) 999912
  let mut enriched := #[]
  let mut staff := #[]
  for m in months do
    if ["gross","contracts","segments","earnings"].any (fun k => (m.getObjVal? k).isOk) then
      throw "careerSourceConflict"
    let .ok ym := (m.getObjValD "month").getNat? | throw "invalidMonth"
    let rows := plans.filter (·.month == ym)
    if rows.isEmpty || careers.any (·.through < ym) then throw "missingCareerMonth"
    if (m.getObjValD "employmentChange") != toJson (ym == hireMonth) then
      throw "careerEmploymentChange"
    staff := staff.push (toJson rows)
    let awards := rows.flatMap (·.awards)
    let base := (rows.map (·.basicPay)).sum
    let once := ((awards.filter (·.kind == "once")).map (·.amount)).sum
    if (m.getObjVal? "payMix").isOk then throw "careerSourceConflict"
    let mix : PayMix := ⟨base,once,String.intercalate ", " (awards.map (·.document))⟩
    let priced := if awards.isEmpty || (rows.map (·.gross)).sum == once then m
                  else m.setObjVal! "payMix" (toJson mix)
    enriched := enriched.push (priced.setObjVal! "contracts" (toJson (rows.flatMap (·.contracts))))
  let q := Json.obj (fields.erase compare "careers")
  let result ← runTaxesBase (q.setObjVal! "months" (.arr enriched)) preview
  let .arr rows := result.getObjValD "months" | throw "invalidInput"
  let pairs := rows.toList.zip staff.toList
  return result.setObjVal! "months" (toJson (pairs.map fun (row,ts) => row.setObjVal! "staff" ts))

end Payroll

namespace Payroll
open Lean

/-- Independent control of ordinary time-based work. Money in tiyn, time in minutes.
    Each premium is checked against total pay for its own category. -/
structure ControlNorms where
  mode : String
  month : Nat
  week : Nat
  hours : Nat
  regular : Nat
  norm : Nat
  rate : Nat
  overtime : Nat
  night : Nat
  special : Nat
  exit : Nat
  deriving FromJson, ToJson

def controlNorms (q : ControlNorms) : Except String Json := do
  if !validDate (q.month * 100 + 1) || !validSchedule q.week q.hours ||
      q.norm == 0 || q.regular > q.norm || (q.rate == 0 && q.overtime + q.night + q.special > 0) ||
      (q.exit != 0 && (!validDate q.exit || q.exit / 100 != q.month)) then
    throw "invalidControlNorms"
  let rules := rulesFor q.month true
  let premium := fun n => roundRatio (3 * q.rate * n) 120
  let due ← if q.exit == 0 then pure 0 else workFrom q.exit q.week q.hours 3
  return Json.mkObj [("version", toJson rules.version), ("due", toJson due),
    ("minimum", toJson (roundRatio (rules.mzp * q.regular) q.norm)),
    ("overtimePay", toJson (premium q.overtime)), ("nightPay", toJson (premium q.night)),
    ("specialPay", toJson (premium q.special))]

/-- Resident dividends after documented statutory exclusions, separate from wages.
    This is an annual liability comparison, not an instruction to withhold. -/
structure PayBasis where
  mode : String
  month : Nat
  priorTaxable : Nat
  taxableDividend : Nat
  deriving FromJson, ToJson

def dividendNumerator (legacy : Bool) (mrp taxable : Nat) : Nat :=
  if legacy then 10 * taxable
  else 5 * taxable + 10 * (taxable - 230000 * mrp)

theorem dividend_brackets (mrp taxable : Nat) :
    dividendNumerator false mrp taxable =
      5 * min taxable (230000 * mrp) + 15 * (taxable - 230000 * mrp) := by
  unfold dividendNumerator
  simp only [Bool.false_eq_true, ↓reduceIte]
  omega

def payBasis (q : PayBasis) : Except String Json := do
  if !validDate (q.month * 100 + 1) then throw "invalidPayBasis"
  let rules := rulesFor q.month true
  let liability := fun n => roundRatio (dividendNumerator rules.legacy rules.mrp n) 100
  let delta := liability (q.priorTaxable + q.taxableDividend) - liability q.priorTaxable
  return Json.mkObj [("version", toJson rules.version), ("mrp", toJson rules.mrp),
    ("annualIPNDelta", toJson delta)]

end Payroll
