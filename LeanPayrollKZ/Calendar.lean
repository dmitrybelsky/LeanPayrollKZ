import Lean.Data.Json

namespace Payroll
open Lean

-- Both supported civil years have 365 days. January 1 = Thu and Fri.
def monthLengths : List Nat := [31,28,31,30,31,30,31,31,30,31,30,31]

def validDate (d : Nat) : Bool :=
  let m := d / 100 % 100
  let n := d % 100
  (d / 10000 == 2026 || d / 10000 == 2027) && m ≥ 1 && m ≤ 12 &&
    n ≥ 1 && n ≤ monthLengths[m-1]?.getD 0

def ordinal (d : Nat) : Nat :=
  (d / 10000 - 2026) * 365 + (monthLengths.take (d / 100 % 100 - 1)).sum + d % 100 - 1

def yearDates (y : Nat) : List Nat :=
  (List.range 12).flatMap fun i =>
    (List.range (monthLengths[i]?.getD 0)).map fun j => y*10000 + (i+1)*100 + j+1

def allDates := yearDates 2026 ++ yearDates 2027

def holiday (d : Nat) : Bool :=
  [101,102,308,321,322,323,501,507,509,706,1025,1216].contains (d % 10000) ||
  d == 20270315

def mandatoryOff (d : Nat) : Bool :=
  d % 10000 == 107 || d == 20260527 || d == 20270516

def transferred (d week : Nat) : Bool :=
  [20260309,20260324,20261026,20270324,20270510].contains d ||
    (week == 5 && [20260325,20260511,20270104,20270503,20270705,20271217].contains d)

def validSchedule (week hours : Nat) : Bool :=
  (week == 5 || week == 6) && (hours == 36 || hours == 40)

def dayNorm (date week hours : Nat) : Nat :=
  let wd := (ordinal date + 3) % 7
  let movedWork := week == 5 && (date == 20270703 || date == 20271211)
  if !validDate date || !validSchedule week hours || holiday date || mandatoryOff date ||
      transferred date week || (wd ≥ week && !movedWork) then 0
  else if week == 5 then hours * 12
  else if hours == 36 then 360
  else if wd == 5 then 300 else 420

def monthNorm (ym week hours : Nat) : Nat :=
  ((List.range 31).map fun i => dayNorm (ym*100+i+1) week hours).sum

structure CalendarQuery where
  mode : String
  year : Nat
  week : Nat
  hours : Nat
  deriving FromJson, ToJson

structure CalendarDay where
  date : Nat
  minutes : Nat
  holiday : Bool
  mandatoryOff : Bool
  deriving ToJson

def calendarJson (q : CalendarQuery) : Except String Json := do
  if !validSchedule q.week q.hours || !(q.year == 2026 || q.year == 2027) then
    throw "invalidCalendar"
  let rows : List CalendarDay := (yearDates q.year).map fun d =>
    ⟨d, dayNorm d q.week q.hours, holiday d, mandatoryOff d⟩
  let months := (List.range 12).map fun i => monthNorm (q.year*100+i+1) q.week q.hours
  return Json.mkObj [("days",toJson rows), ("monthlyMinutes",toJson months),
    ("workingDays",toJson (rows.filter (·.minutes > 0)).length), ("minutes",toJson months.sum)]

end Payroll
