import LeanPayrollKZ.RuleInput

namespace Payroll.Domain
open Lean

-- The slip contains the employer share only when a separate service part exists.
def checkedSocialTotal (row : Json) : R Nat := do
  let wage ← nat row "so"
  if !has row "services" then return wage
  let service := row.getObjValD "services"
  let total := wage + (← nat service "so")
  ensure (service.getObjValD "totalSO" == toJson total) "serviceSOMismatch"
  return total

end Payroll.Domain
