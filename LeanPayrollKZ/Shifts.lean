import LeanPayrollKZ.Calendar
import LeanPayrollKZ.Time
import LeanPayrollKZ.Input

namespace Payroll
open Lean

structure Shift where
  date : Nat
  start : Nat
  stop : Nat
  breaks : List (Nat × Nat)
  rollbackMinutes? : Option Nat := none
  deriving FromJson, ToJson

structure MonthTerms where
  month : Nat
  version : String
  salary : Nat
  deduction : String
  adjustment : Int
  relief : Nat
  reliefDays? : Option (List (Nat × Nat)) := none
  deriving FromJson, ToJson

structure OvertimeApproval where
  document : String
  first : Nat
  through : Nat
  actual : Nat
  norm : Nat
  before : Nat
  after : Nat
  overtime : Nat
  premium : Nat
  method? : Option String := none
  basis? : Option String := none
  snapshot? : Option Json := none
  deriving FromJson, ToJson, BEq

structure RotationBlock where
  first : Nat
  last : Nat
  kind : String
  consent? : Option String := none
  agreement? : Option String := none
  act? : Option String := none
  deriving FromJson, ToJson

structure Journey where
  date : Nat
  start : Nat
  stop : Nat
  deriving FromJson, ToJson

structure Rotation where
  document : String
  basis : String
  eligible : Bool
  blocks : List RotationBlock
  travel : List Journey
  plan : List Shift
  absences : List Nat
  deriving FromJson, ToJson

-- Contractual working time, before absences. It is independent of attended shifts.
structure IndividualNorm where
  document : String
  days : List (Nat × Nat)
  deriving FromJson, ToJson

structure PriorAccrual where
  document : String
  gross? : Option Nat := none
  regularExtra : Nat
  excluded : Nat
  byDate : List (Nat × Nat)
  deriving FromJson, ToJson

structure FirstTrip where
  supplements? : Option (List (Nat × Nat)) := none
  before? : Option PriorAccrual := none
  plan? : Option (List (Nat × Nat)) := none
  hireDate : Nat
  start : Nat
  last : Nat
  order : String
  basis : String
  deriving FromJson, ToJson

structure Period where
  slidingDocument? : Option String := none
  firstTrip? : Option FirstTrip := none
  periodEnds? : Option (List Nat) := none
  individualNorm? : Option IndividualNorm := none
  mode : String
  first : Nat
  last : Nat
  termination : Nat
  week : Nat
  hours : Nat
  schedule : String
  offDays : List Nat
  confirmed : Bool
  close : Bool
  priorOvertime : Nat
  birthYear : Nat
  profile : String
  opening : Opening
  disputes : List String
  months : List MonthTerms
  shifts : List Shift
  rotation? : Option Rotation := none
  overtimeApproval? : Option OvertimeApproval := none
  deriving FromJson, ToJson

structure Piece where
  date : Nat
  start : Nat
  stop : Nat
  night : Nat
  holiday : Bool
  off : Bool
  deriving ToJson

def Period.untilDate (p : Period) := if p.termination == 0 then p.last else p.termination

-- Exclusive boundary of three calendar months, clamped at the end of a short month.
private def quarterBoundary (first : Nat) : Nat :=
  let m := first / 100 % 100 - 1 + 3
  let y := first / 10000 + m / 12
  ordinal (y*10000+101) + ((monthLengths y).take (m % 12)).sum +
    min (first%100 - 1) ((monthLengths y)[m%12]?.getD 0)

def Period.dates (p : Period) : Except String (List Nat) := do
  if !p.disputes.isEmpty then throw "reviewRequired"
  if !p.confirmed then throw "unconfirmed"
  if !validDate p.first || !validDate p.last || p.first > p.last ||
      (p.periodEnds?.isNone && p.last ≥ p.first + 10000) ||
      (p.termination != 0 && (!validDate p.termination || p.termination < p.first ||
        p.termination > p.last)) then throw "invalidPeriod"
  if let some ends := p.periodEnds? then
    if ends.isEmpty || ends.any (· ≥ p.untilDate) then throw "invalidPeriodEnds"
    let mut first := p.first
    for d in ends ++ [p.last] do
      if !validDate d || d < first || d ≥ first + 10000 then throw "invalidPeriodEnds"
      first := allDates[ordinal d + 1]?.getD 0
  if let some doc := p.slidingDocument? then
    if p.first < 20230701 || p.schedule != "roster" || doc.trim.isEmpty ||
        p.rotation?.isSome then throw "slidingScope"
    let mut first := p.first
    for last in p.periodEnds?.getD [] ++ [p.last] do
      if ordinal last ≥ quarterBoundary first then throw "slidingPeriod"
      first := allDates[ordinal last + 1]?.getD 0
  if !validSchedule p.week p.hours ||
      !(p.schedule == "standard" || p.schedule == "roster") ||
      (p.schedule == "standard" && !p.offDays.isEmpty) ||
      p.offDays.eraseDups != p.offDays ||
      p.offDays.any (fun d => !validDate d || d < p.first || d > p.untilDate) then
    throw "invalidSchedule"
  let dates := allDates.filter fun d => p.first ≤ d && d ≤ p.untilDate
  if (dates.map (· / 100)).eraseDups != p.months.map (·.month) then throw "monthMismatch"
  for m in p.months do
    if let some allocation := m.reliefDays? then
      let keys := allocation.map Prod.fst
      if allocation.isEmpty || keys.eraseDups != keys || (allocation.map Prod.snd).sum != m.relief ||
          allocation.any (fun (d,n) => n == 0 || d/100 != m.month || !dates.contains d) then
        throw "invalidRelief"
    else if m.relief > 0 && (p.periodEnds?.getD []).any (fun d =>
        d/100 == m.month && (allDates[ordinal d+1]?.getD 0)/100 == m.month) then
      throw "reliefAllocationRequired"
  if let some plan := p.individualNorm? then
    let supplied := plan.days.map Prod.fst
    let full := allDates.filter fun d => p.first ≤ d && d ≤ p.last
    if plan.document.trim.isEmpty || plan.document.trim != plan.document ||
        (supplied != dates && supplied != full) ||
        plan.days.any (fun x => x.2 > dayNorm x.1 p.week p.hours) then throw "invalidIndividualNorm"
  return dates

def splitShifts (p : Period) : Except String (List Piece × Bool) := do
  let mut pieces := []
  let mut previous := none
  let mut shortRest := false
  for s in p.shifts do
    if !validDate s.date || s.date < p.first || s.date > p.untilDate ||
        (s.date == p.untilDate && s.stop > 1440) then throw "invalidShift"
    let midnight := ordinal s.date * 1440
    if let some finish := previous then
      if midnight + s.start < finish then throw "overlap"
      if midnight + s.start < finish + 720 then shortRest := true
    previous := some (midnight + s.stop)
    let intervals ← paidSpans s.start s.stop s.breaks
    -- The repeated local hour is recorded separately, net of breaks.
    let crosses := s.date == 20240229 && s.stop ≥ 1440
    if crosses && s.rollbackMinutes?.isNone then throw "clockChangeRequired"
    let repeated := s.rollbackMinutes?.getD 0
    if repeated > 60 || (!crosses && s.rollbackMinutes?.isSome) then throw "invalidRollback"
    let mut inserted := false
    for (a,b) in intervals do
      for (offset,x,y) in splitSpan a b do
        let some d := allDates[ordinal s.date + offset]? | throw "invalidShift"
        let off := mandatoryOff d ||
          (if p.schedule == "standard" then dayNorm d p.week p.hours == 0 && !holiday d
           else p.offDays.contains d)
        if offset == 1 && repeated > 0 && !inserted then
          pieces := ⟨s.date, 1440, 1440+repeated, repeated, false,
                     p.offDays.contains s.date⟩ :: pieces
          inserted := true
        let item : Piece := ⟨d, x, y, nightMinutes x y, holiday d, off⟩
        pieces := item :: pieces
    if repeated > 0 && !inserted then
      pieces := ⟨s.date, 1440, 1440+repeated, repeated, false,
                 p.offDays.contains s.date⟩ :: pieces
  return (pieces.reverse, shortRest)

structure Totals where
  actual : Nat := 0
  night : Nat := 0
  holiday : Nat := 0
  special : Nat := 0
  overlap : Nat := 0
  deriving ToJson

def totals (pieces : List Piece) : Totals :=
  pieces.foldl (fun t x =>
    let duration := x.stop - x.start
    let special := x.holiday || x.off
    { actual := t.actual + duration
      night := t.night + x.night
      holiday := t.holiday + (if x.holiday then duration else 0)
      special := t.special + (if special then duration else 0)
      overlap := t.overlap + (if special then x.night else 0) }) {}

structure BoundaryShift where
  date : Nat
  next : Nat
  start : Nat
  stop : Nat
  periodEnd : Bool
  amendment : Bool
  leftBreak : Nat
  rightBreak : Nat
  repeated : Nat
  left : Totals
  right : Totals
  deriving ToJson

-- The input has already been checked for overlaps. Attribute only pieces
-- within this physical shift, including a possible repeated local hour.
def boundaryShifts (p : Period) (pieces : List Piece) : Option (List BoundaryShift) := Id.run do
  let mut rows := []
  for s in p.shifts do
    if s.stop ≤ 1440 then continue
    let next := allDates[ordinal s.date + 1]?.getD 0
    let periodEnd := (p.periodEnds?.getD []).contains s.date
    let amendment := next == 20260608
    if !periodEnd && !amendment && next/100 == s.date/100 then continue
    let left := totals (pieces.filter (fun x => x.date == s.date && x.start ≥ s.start))
    let right := totals (pieces.filter (fun x => x.date == next && x.stop ≤ s.stop-1440))
    let repeated := s.rollbackMinutes?.getD 0
    rows := (⟨s.date, next, s.start, s.stop-1440, periodEnd, amendment,
              1440+repeated-s.start-left.actual, s.stop-1440-right.actual,
              repeated, left, right⟩ : BoundaryShift) :: rows
  return if rows.isEmpty then none else some rows.reverse

private def hasRotationDocument (s : Option String) : Bool := !(s.getD "").trim.isEmpty

-- The accounting window and the time physically on site are distinct.
private def blockChecks (p : Period) (r : Rotation) : Except String (List String) := do
  if p.schedule != "roster" || r.document.trim.isEmpty || r.blocks.isEmpty ||
     !["project","quarter"].contains r.basis then throw "invalidRotation"
  -- Count three calendar months from the start, with inclusive end.
  if r.basis == "quarter" then
    let mut first := p.first
    for last in p.periodEnds?.getD [] ++ [p.last] do
      if ordinal last + 1 < quarterBoundary first then throw "shortRotationPeriod"
      first := allDates[ordinal last + 1]?.getD 0
  let mut flags := if r.eligible then [] else ["rotationEligibilityReview"]
  let mut last := none
  for b in r.blocks do
    if !validDate b.first || !validDate b.last || b.first > b.last ||
        b.last < p.first || b.first > p.last || last.any (fun x => ordinal b.first ≤ x+1) then
      throw "invalidRotationBlock"
    last := some (ordinal b.last)
    let n := ordinal b.last + 1 - ordinal b.first
    if b.kind == "sea" then
      if n > 120 || (n > 15 && !hasRotationDocument b.consent?) then flags := "seaConsentReview" :: flags
    else if b.kind == "emergency" then
      if !hasRotationDocument b.act? then throw "missingEmergencyAct"
      flags := "emergencyReview" :: flags
    else
      if b.kind == "replacement" then
        if !hasRotationDocument b.agreement? then throw "missingReplacementAgreement"
        flags := "replacementRestReview" :: flags
      else if b.kind != "ordinary" then throw "invalidRotationBlock"
      if n > 30 || (n > 15 && !(hasRotationDocument b.agreement? && hasRotationDocument b.consent?)) then
        flags := "rotationExtensionReview" :: flags
  return flags.eraseDups

private def needsMeal (s : Shift) : Bool :=
  let paid := s.stop - s.start - (s.breaks.map (fun (a,b) => b-a)).sum + s.rollbackMinutes?.getD 0
  let required := if paid > 480 then 60 else 30
  !s.breaks.any (fun (a,b) => s.start < a && b < s.stop && b-a ≥ required)

-- A screening signal only. A touched calendar date need not mean a
-- whole day of work, especially with overnight shifts.
private def sevenWorkedDates (pieces : List Piece) : Bool := Id.run do
  let mut previous := none
  let mut length := 0
  for x in pieces do
    let day := ordinal x.date
    if previous != some day then
      length := if previous.any (fun d => d+1 == day) then length+1 else 1
      if length ≥ 7 then return true
      previous := some day
  return false

-- A partial absence can only follow a verified completed shift. Its end
-- is also a boundary in the original plan, so a piece cannot straddle it.
def Rotation.absent (r : Rotation) (cuts : List (Nat × Nat)) (x : Piece) : Bool :=
  r.absences.contains x.date && x.stop > (cuts.lookup x.date).getD 0

def checkRotation (p : Period) (r : Rotation) (pieces : List Piece) (cuts : List (Nat × Nat)) :
    Except String (Json × List String × List Piece) := do
  let mut flags ← blockChecks p r
  if r.plan.isEmpty then throw "missingRotationPlan"
  -- Validate the original rota, then cut by civil day, including an overnight shift.
  let (whole, _) ← splitShifts {p with shifts := r.plan, termination := 0}
  let plan := whole.filter (·.date ≤ p.untilDate)
  let active := r.plan.filter (·.date ≤ p.untilDate)
  let (_, short) ← splitShifts {p with shifts := active, termination := 0}
  let all := p.shifts ++ active
  for s in p.shifts ++ r.plan do
    let endDay := ordinal s.date + (s.stop-1)/1440
    if !r.blocks.any (fun b => b.first ≤ s.date && endDay ≤ ordinal b.last) then
      throw "outsideRotation"
  if sevenWorkedDates plan || sevenWorkedDates pieces then flags := "weeklyRestReview" :: flags
  if short then flags := "planRestReview" :: flags
  if all.any needsMeal then flags := "rotationMealReview" :: flags
  let mut previous := 0
  for j in r.travel do
    if !validDate j.date || j.date < p.first || j.date > p.untilDate ||
        j.start ≥ j.stop || j.stop > 1440 then throw "invalidTravel"
    let a := ordinal j.date * 1440 + j.start
    let b := ordinal j.date * 1440 + j.stop
    if a < previous || all.any (fun s =>
        let base := ordinal s.date * 1440
        base+s.start < b && a < base+s.stop) then throw "travelOverlap"
    previous := b
  if r.absences.eraseDups != r.absences ||
      r.absences.any (fun d => !validDate d || d < p.first || d > p.untilDate) ||
      pieces.any (r.absent cuts) then throw "invalidRotationAbsence"
  let missed := plan.filter (r.absent cuts)
  for m in p.months do
    if (totals (missed.filter (fun x => x.date/100 == m.month))).actual != m.relief then
      throw "rotationReliefMismatch"
    if let some days := m.reliefDays? then
      for (d,n) in days do
        if (totals (missed.filter (·.date == d))).actual != n then throw "rotationReliefMismatch"
  let coordinates := fun (x : Piece) => (x.date,x.start,x.stop)
  let expected := plan.filter (fun x => !r.absent cuts x)
  if expected.map coordinates != pieces.map coordinates then
    flags := "rotationDeviation" :: flags
  let planned := (totals plan).actual
  let relief := (totals missed).actual
  if plan.any (fun x => p.offDays.contains x.date) then flags := "rotationOffPlan" :: flags
  let body := Json.mkObj [("document",toJson r.document), ("planned",toJson planned),
      ("missed",toJson relief), ("travel",toJson (r.travel.map (fun j => j.stop - j.start)).sum)]
  let body := if p.termination == 0 then body else
    body.setObjVal! "outsidePlan" (toJson ((totals whole).actual-planned))
  return (body,flags,plan)

end Payroll
