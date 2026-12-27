import LeanPayrollKZ.RuleInput
import LeanPayrollKZ
namespace Payroll.Domain
open Lean

-- Exact, nonnegative fractions. Reduce after every operation to bound intermediate sizes.
private structure Price where
  n : Nat
  d : Nat
private def reducePrice (n d : Nat) : Price :=
  let g := n.gcd d
  ⟨n/g,d/g⟩
private def plusPrice (a b : Price) := reducePrice (a.n*b.d+b.n*a.d) (a.d*b.d)
private def paidPrice (a : Price) : Int := roundRatio a.n a.d

private def tariff (r x : Json) (m : Nat) : R Price := do
  ensure ((["hour","monthly","daily","piece"].filter (has r)).length == 1 && m > 0)
  if has r "monthly" then
    let bp ← opt r "loadBP" 10000
    let norm ← nat r "norm"
    ensure (bp > 0 && bp ≤ 10000 && norm > 0)
    return reducePrice ((← nat r "monthly")*bp*m) (10000*norm)
  if has r "daily" then
    let d ← nat r "standard"
    ensure (d > 0)
    return reducePrice ((← nat r "daily")*m) d
  if has r "piece" then
    let item ← x.getObjVal? "item"
    let date ← nat x "date"
    let units ← if has item "byDate" then nat (item.getObjValD "byDate") (toString date)
      else do
        ensure ((← nat item "end") ≤ 1440 && (← nat item "date") == date)
        nat item "units"
    return ⟨(← nat r "piece")*units,1⟩
  return reducePrice ((← nat r "hour")*m) 60

def price (j : Json) : R Json := do
  let mut base : Price := ⟨0,1⟩
  let mut total := base
  let mut lines := #[]
  for x in ← j.getArr? do
    let r ← x.getObjVal? "rate"
    let m ← nat x "minutes"
    let night ← nat x "night"
    let special ← nat x "special"
    ensure (night ≤ m && (special == 0 || special == m))
    let amount ← tariff r x m
    let extra := weight ⟨m, night, 0, special, if special > 0 then night else 0⟩ - 2*m
    let premium ← if has r "premiumHour" then
        pure (reducePrice ((← nat r "premiumHour")*extra) 120)
      else pure (reducePrice (amount.n*extra) (amount.d*m*2))
    let prev := paidPrice base
    let prevTotal := paidPrice total
    base := plusPrice base amount
    total := plusPrice (plusPrice total amount) premium
    let delta := paidPrice base - prev
    lines := lines.push (obj [("base",toJson delta),("premium",toJson (paidPrice total - prevTotal - delta)),
      ("review",toJson (extra > 0 && has r "piece" && !has r "premiumHour"))])
  return toJson lines

end Payroll.Domain
