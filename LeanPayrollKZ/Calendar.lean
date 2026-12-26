import Lean.Data.Json

namespace Payroll
open Lean

def supportedYear (y : Nat) : Bool := 2023 ≤ y && y ≤ 2027

-- 2024 is the sole leap year of this versioned range.
def monthLengths (y : Nat) : List Nat :=
  [31, if y%4 == 0 then 29 else 28,31,30,31,30,31,31,30,31,30,31]

-- An earlier birth or contribution can affect a claim in January 2023.
def evidenceDate (d : Nat) : Bool :=
  let m := d / 100 % 100
  let n := d % 100
  2020 ≤ d/10000 && d/10000 ≤ 2027 && m ≥ 1 && m ≤ 12 &&
    n ≥ 1 && n ≤ (monthLengths (d / 10000))[m-1]?.getD 0

def validDate (d : Nat) : Bool :=
  supportedYear (d/10000) && evidenceDate d

-- Anniversaries may fall after the last supported payroll month.
def anniversary (d months : Nat) : Nat :=
  let n := d/10000*12 + d/100%100 - 1 + months
  let y := n / 12
  let m := n % 12 + 1
  let days := ((monthLengths y)[m-1]?).getD 0
  y * 10000 + m * 100 + min days (d%100)

-- Index into allDates, starting on Sunday, 1 January 2023.
def ordinal (d : Nat) : Nat :=
  let y := d / 10000
  (y - 2023) * 365 + (if y > 2024 then 1 else 0) +
    ((monthLengths y).take (d / 100 % 100 - 1)).sum + d % 100 - 1

def yearDates (y : Nat) : List Nat :=
  (List.range 12).flatMap fun i =>
    (List.range ((monthLengths y)[i]?.getD 0)).map fun j => y*10000 + (i+1)*100 + j+1

def allDates := [2023, 2024, 2025, 2026, 2027].flatMap yearDates

def holiday (d : Nat) : Bool :=
  [101,102,308,321,322,323,501,507,509,706,1025,1216].contains (d % 10000) ||
  (d < 20260101 && d % 10000 == 830) || d == 20270315

def mandatoryOff (d : Nat) : Bool :=
  d % 10000 == 107 || [20230628,20240616,20250606,20260527,20270516].contains d

def transferred (d week : Nat) : Bool :=
  [20230103,20230508,20250103,20250324,20250707,
   20260309,20260324,20261026,20270324,20270510].contains d ||
    (week == 5 && [20230707,20231218,20240325,20240508,20240708,
      20250310,20250325,20250901,20251027,20260325,20260511,20270104,20270503,20270705,20271217].contains d)

def validSchedule (week hours : Nat) : Bool :=
  (week == 5 || week == 6) && (hours == 36 || hours == 40)

def dayNorm (date week hours : Nat) : Nat :=
  let wd := (ordinal date + 6) % 7
  let movedWork := date == 20250105 ||
    (week == 5 && [20230701,20240504,20270703,20271211].contains date)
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
  if !validSchedule q.week q.hours || !supportedYear q.year then
    throw "invalidCalendar"
  let rows : List CalendarDay := (yearDates q.year).map fun d =>
    ⟨d, dayNorm d q.week q.hours, holiday d, mandatoryOff d⟩
  let months := (List.range 12).map fun i => monthNorm (q.year*100+i+1) q.week q.hours
  return Json.mkObj [("days",toJson rows), ("monthlyMinutes",toJson months),
    ("workingDays",toJson (rows.filter (·.minutes > 0)).length), ("minutes",toJson months.sum)]

end Payroll
