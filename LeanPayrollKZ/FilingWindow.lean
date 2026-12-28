import LeanPayrollKZ.RuleInput

namespace Payroll.Domain
open Lean

def monthKey (ym : Nat) : String :=
  toString (ym/100) ++ (if ym%100 < 10 then "-0" else "-") ++ toString (ym%100)

def detailStarts (year : Nat) (annual : Bool) (first : String) : Json := Id.run do
  let start := if annual then toString year ++ "-01" else first
  let mut dates := obj [("200.02",toJson first)]
  if annual || year < 2025 then
    dates := (dates.setObjVal! "200.05" (toJson start)).setObjVal! "200.06" (toJson start)
  if year == 2025 then dates := dates.setObjVal! "200.06" (toJson first)
  return dates

def filingWindow (j : Json) : R Json := do
  let year ← nat j "year"
  let q ← nat j "quarter"
  ensure (supportedYear year && 1 ≤ q && q ≤ 4) "invalidQuarter"
  let last := year*100 + q*3
  let first := monthKey (last-2)
  let months := [first,monthKey (last-1),monthKey last]
  let d ← opt j "liquidation" (last*100 + ((monthLengths year)[q*3-1]?).getD 0)
  ensure (validDate d && months.contains (monthKey (d/100)) && d ≤ (← nat j "asOf")) "incompleteQuarter"
  let annual := year ≥ 2025 && (q == 4 || has j "liquidation")
  let jan := toString year ++ "-01"
  return obj [("year",toJson year),("quarter",toJson q),("months",toJson months),
    ("last",toJson d),("annual",toJson annual),("details",detailStarts year annual first),
    ("start",toJson (if annual then jan else first)),("unitStart",toJson (if year ≥ 2025 then jan else first)),
    ("singleStart",toJson (if year ≥ 2026 then jan else first)),("singleLine",toJson (if year ≥ 2026 then 15 else 14))]

end Payroll.Domain
