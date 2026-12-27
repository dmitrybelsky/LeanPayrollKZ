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

structure Period where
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

def Period.dates (p : Period) : Except String (List Nat) := do
  if !p.disputes.isEmpty then throw "reviewRequired"
  if !p.confirmed then throw "unconfirmed"
  if !validDate p.first || !validDate p.last || p.first > p.last ||
      p.last ≥ p.first + 10000 ||
      (p.termination != 0 && (!validDate p.termination || p.termination < p.first ||
        p.termination > p.last)) then throw "invalidPeriod"
  if !validSchedule p.week p.hours ||
      !(p.schedule == "standard" || p.schedule == "roster") ||
      (p.schedule == "standard" && !p.offDays.isEmpty) ||
      p.offDays.eraseDups != p.offDays ||
      p.offDays.any (fun d => !validDate d || d < p.first || d > p.untilDate) then
    throw "invalidSchedule"
  let dates := allDates.filter fun d => p.first ≤ d && d ≤ p.untilDate
  if (dates.map (· / 100)).eraseDups != p.months.map (·.month) then throw "monthMismatch"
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

private def hasRotationDocument (s : Option String) : Bool := !(s.getD "").trim.isEmpty

-- The accounting window and the time physically on site are distinct.
private def blockChecks (p : Period) (r : Rotation) : Except String (List String) := do
  if p.schedule != "roster" || r.document.trim.isEmpty || r.blocks.isEmpty ||
     !["project","quarter"].contains r.basis then throw "invalidRotation"
  -- Count three calendar months from the start, with inclusive end.
  let m := p.first / 100 % 100 - 1 + 3
  let y := p.first / 10000 + m / 12
  let days := ((monthLengths y).take (m % 12)).sum
  let boundary := ordinal (y*10000+101) + days +
    min (p.first%100 - 1) ((monthLengths y)[m%12]?.getD 0)
  if r.basis == "quarter" && ordinal p.last + 1 < boundary then throw "shortRotationPeriod"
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

def checkRotation (p : Period) (r : Rotation) (pieces : List Piece) (norm : Nat) :
    Except String (Json × List String) := do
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
      pieces.any (fun x => r.absences.contains x.date) then throw "invalidRotationAbsence"
  let missed := plan.filter fun x => r.absences.contains x.date
  for m in p.months do
    if (totals (missed.filter (fun x => x.date/100 == m.month))).actual != m.relief then
      throw "rotationReliefMismatch"
  let coordinates := fun (x : Piece) => (x.date,x.start,x.stop)
  let expected := plan.filter (fun x => !r.absences.contains x.date)
  if expected.map coordinates != pieces.map coordinates then
    flags := "rotationDeviation" :: flags
  let planned := (totals plan).actual
  let relief := (totals missed).actual
  if planned > norm + relief && p.termination == 0 then flags := "rotationPlanExcess" :: flags
  if plan.any (fun x => p.offDays.contains x.date) then flags := "rotationOffPlan" :: flags
  let body := Json.mkObj [("document",toJson r.document), ("planned",toJson planned),
      ("missed",toJson relief), ("travel",toJson (r.travel.map (fun j => j.stop - j.start)).sum)]
  let body := if p.termination == 0 then body else
    body.setObjVal! "outsidePlan" (toJson ((totals whole).actual-planned))
  return (body,flags)

end Payroll
