import LeanPayrollKZ.RuleInput
import LeanPayrollKZ.Declaration
namespace Payroll.Domain
open Lean

-- A discrepancy in the sum of individually rounded branches must not be silently
-- redistributed. Compare the raw consolidated amount to the filed figure first.
def unitTotals (j : Json) : R Json := do
  let year ← nat j "year"
  let ep := if year ≥ 2026 then "200.00.015" else "200.00.014"
  let expected ← j.getObjVal? "expected"
  let units ← rows j "units"
  let mut result := #[]
  for unit in units do
    let totals ← formTotals (obj [("year",toJson year),("monthly",unit),
      ("before",Json.arr #[]),("outstanding",Json.arr #[])])
    let mut lines := obj []
    for (code,value) in (← (totals.getObjValD "lines").getObj?).fold (fun acc k v => (k,v)::acc) [] do
      if code.startsWith "200.00." then lines := lines.setObjVal! code value
    result := result.push (obj [("lines",lines),("exact",totals.getObjValD "exact"),
      ("audit",totals.getObjValD "audit")])
  let mut gaps := #[]
  let codes := (← expected.getObj?).fold (fun acc k _ => k::acc) []
  for code in codes.reverse do
    let values : List Int ← field expected code
    ensure (values.length == 3) "routingMismatch"
    for v in values, i in [:3], slot in ["I","II","III"] do
      let mut total : Int := 0
      let mut rounded : Int := 0
      for unit in units do
        let raw : List Int ← opt unit code [0,0,0]
        let some n := raw[i]? | throw "routingMismatch"
        total := total + n
        rounded := rounded + roundSigned n 100
      if code == ep then ensure (total == v) "routingMismatch"
      else
        let consolidated := roundSigned total 100
        ensure (consolidated*100 == v) "routingMismatch"
        if rounded != consolidated then
          gaps := gaps.push (obj [("line",toJson code),("slot",toJson slot),("consolidated",toJson consolidated),
            ("byUnit",toJson rounded)])
  return obj [("units",toJson result),("gaps",toJson gaps)]

end Payroll.Domain
