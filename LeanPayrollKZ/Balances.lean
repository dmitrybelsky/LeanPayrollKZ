import Lean.Data.Json

namespace Payroll
open Lean

structure CashItem where
  net : Int
  paid : Nat
  returned : Nat
  deriving FromJson, ToJson

structure CashBatch where
  mode : String
  items : List CashItem
  deriving FromJson, ToJson

structure BalancePair where
  due : Nat
  overpaid : Nat
  deriving ToJson

def cashBalance (i : CashItem) : BalancePair :=
  let d := i.net - i.paid + i.returned
  ⟨d.toNat, (-d).toNat⟩

theorem cash_conservation (i : CashItem) :
    ((cashBalance i).due : Int) - (cashBalance i).overpaid + i.paid - i.returned = i.net := by
  unfold cashBalance
  dsimp
  omega

theorem cash_sides (i : CashItem) :
    (cashBalance i).due = 0 ∨ (cashBalance i).overpaid = 0 := by
  unfold cashBalance
  dsimp
  omega

def balances (q : CashBatch) : Json :=
  let rows := q.items.map cashBalance
  Json.mkObj [("items",toJson rows), ("due",toJson (rows.map (·.due)).sum),
    ("overpaid",toJson (rows.map (·.overpaid)).sum)]

end Payroll
