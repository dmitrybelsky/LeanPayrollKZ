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
  deriving FromJson, ToJson, BEq

structure Period where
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

end Payroll
