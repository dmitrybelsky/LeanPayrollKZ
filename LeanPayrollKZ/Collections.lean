import LeanPayrollKZ.Extensions

namespace Payroll
open Lean

structure PayOrder where
  id : String
  kind : String
  document : String
  date? : Option Nat
  consent? : Option String
  opening? : Option Nat
  transferred? : Option Nat
  transferRef? : Option String
  priorUnremitted? : Option Nat
  bp? : Option Nat
  children? : Option Nat
  amount? : Option Nat
  deriving FromJson, ToJson

structure Collection where
  evidence : String
  orders : List PayOrder
  excluded? : Option Nat
  dismissal? : Option Bool
  deriving FromJson, ToJson

structure OrderResult where
  id : String
  kind : String
  document : String
  priority : Nat
  current : Nat
  opening : Nat := 0
  taken : Nat := 0
  remaining : Nat := 0
  priorUnremitted : Nat := 0
  transferRef? : Option String := none
  transferred : Nat := 0
  unremitted : Nat := 0
  deriving ToJson

def livingMinimum (year : Nat) : Nat :=
  match year with
  | 2023 => 4056700
  | 2024 => 4340700
  | 2025 => 4622800
  | 2026 => 5085100
  | 2027 => 5517300
  | _ => 0

private def prepareOrder (o : PayOrder) (cash month : Nat) : Except String OrderResult := do
  if o.id.trim.isEmpty || o.document.trim.isEmpty then throw "missingEvidence"
  if let some date := o.date? then
    if !validDate date || date/100 > month || (o.kind == "assetRecovery" && date < 20230724) then
      throw "invalidOrderDate"
  else if o.kind == "assetRecovery" then throw "invalidOrderDate"
  let priority ← match o.kind with
    | "alimony" | "injury" | "survivor" | "labor" => pure 1
    | "author" | "property" => pure 2
    | "secured" => pure 3
    | "budget" | "entityDamage" | "assetRecovery" => pure 4
    | "other" => pure 5
    | "tripDebt" | "training" | "unearnedAdvance" | "recalledLeave" => pure 6
    | "loan" | "damage" => pure 7
    | "union" => pure 8
    | _ => throw "invalidOrder"
  if priority ≥ 7 && (o.consent?.getD "").trim.isEmpty then throw "missingConsent"
  if priority < 7 && o.consent?.isSome then throw "invalidOrder"
  let current ← match o.amount?, o.children?, o.bp? with
    | none, none, some bp => do
      if bp == 0 || bp > 10000 then throw "invalidOrder"
      pure (roundRatio (cash*bp) 10000)
    | some n, none, none => pure n
    | none, some k, none => do
      if o.kind != "alimony" || k == 0 then throw "invalidOrder"
      pure (roundRatio cash (if k == 1 then 4 else if k == 2 then 3 else 2))
    | _, _, _ => throw "invalidOrder"
  if decide (o.transferred?.getD 0 > 0) != o.transferRef?.isSome ||
      o.transferRef?.any (·.trim.isEmpty) then throw "invalidTransfer"
  return {id := o.id, kind := o.kind, document := o.document, priority, current,
          transferRef? := o.transferRef?, transferred := o.transferred?.getD 0}

private def due (o : OrderResult) := o.opening + o.current

-- Largest remainders only break rounding ties within one statutory rank.
private def prorateOrders (group : List OrderResult) (cap : Nat) : List OrderResult :=
  let sum := (group.map due).sum
  let pool := min sum cap
  let share := fun o => pool * due o / sum
  let remainder := fun o => pool * due o % sum
  let left := pool - (group.map share).sum
  let ranked := group.mergeSort fun a b =>
    if remainder a == remainder b then a.id ≤ b.id else remainder a > remainder b
  (ranked.zipIdx.map fun (o,i) =>
    let taken := share o + if i < left then 1 else 0
    {o with taken, remaining := due o - taken}).mergeSort (fun a b => a.id ≤ b.id)

def collectPay (c : Collection) (month net advance : Nat) (prior : List OrderResult)
    (initial : Bool) : Except String (Nat × Json × List OrderResult × List String × List (String × Nat)) := do
  if c.evidence.trim.isEmpty || c.orders.isEmpty then throw "missingEvidence"
  let excluded := c.excluded?.getD 0
  if excluded > net then throw "invalidProtectedAmount"
  let cash := net - excluded
  let pm := livingMinimum (month/100)
  if pm == 0 then throw "unsupportedPeriod"
  let ids := c.orders.map (·.id)
  if ids.eraseDups.length != ids.length then throw "duplicateOrder"
  if prior.any (fun o => !ids.contains o.id) then throw "unresolvedOrder"
  let mut orders := []
  for input in c.orders do
    let o ← prepareOrder input cash month
    let old := prior.find? (·.id == o.id)
    if (!initial && (input.opening?.isSome || input.priorUnremitted?.isSome)) ||
        old.any (fun p => p.document != o.document || p.kind != o.kind) then throw "orderHistoryReview"
    let opening := (old.map (·.remaining)).getD (input.opening?.getD 0)
    let priorUnremitted := (old.map (·.unremitted)).getD (input.priorUnremitted?.getD 0)
    orders := {o with opening, priorUnremitted} :: orders
  let mut total := 0
  let mut rows := []
  let mut flags := []
  let dismissal := c.dismissal?.getD false
  if dismissal then flags := "dismissalReview" :: flags
  for rank in [1,2,3,4,5,6,7,8] do
    let group := orders.filter (fun (o : OrderResult) => o.priority == rank && due o > 0)
    if group.isEmpty then continue
    let special := fun (o : OrderResult) => ["alimony","injury","survivor"].contains o.kind
    let cap := cash / 2 - total
    let limited := min cap (cash - pm - total)
    if group.any special && !(group.all special) && min cap (group.map due).sum > limited then
      throw "mixedMinimumReview"
    -- Internal debts follow enforcement. Never spend a floor protected by an active writ.
    let hasOrdinary := orders.any (fun o => o.priority ≤ 5 && !special o && due o > 0)
    let budget := if group.all special || (rank > 5 && !hasOrdinary) then cap else limited
    -- An advance reduces cash left for internal recovery, never a senior writ.
    let available := if rank ≥ 6 && orders.any (fun o => o.kind == "recalledLeave" && due o > 0)
      then min budget (cash - advance - total) else budget
    let paid := prorateOrders group available
    total := total + (paid.map (·.taken)).sum
    rows := paid.reverse ++ rows
  if total > cash - advance then throw "advanceCollectionReview"
  let mut out := []
  for o in rows ++ orders.filter (fun x => due x == 0) do
    if o.transferred > o.taken + o.priorUnremitted ||
        (o.priority ≥ 6 && o.priority != 8 && o.transferred + o.priorUnremitted > 0) then
      throw "invalidTransfer"
    let unremitted := if o.priority ≤ 5 || o.priority == 8 then o.taken + o.priorUnremitted - o.transferred else 0
    out := {o with unremitted} :: out
  let debt := out.filter (fun (x : OrderResult) => x.remaining + x.unremitted > 0)
  if out.any (·.unremitted > 0) then flags := "pendingTransfer" :: flags
  if out.any (·.transferred > 0) then flags := "transferEvidenceReview" :: flags
  if out.any (·.remaining > 0) then flags := "collectionShortfall" :: flags
  if out.any (fun o => o.kind == "alimony" && o.unremitted > 0) then
    flags := "alimonyTransfer3Days" :: flags
  if dismissal && orders.any (·.kind == "alimony") then flags := "alimonyNotice3Days" :: flags
  if orders.any (·.priority > 5) then flags := "internalOrderReview" :: flags
  return (total, Json.mkObj [("orders",toJson out), ("total",toJson total),
    ("minimum",toJson pm), ("cash",toJson cash), ("excluded",toJson excluded),
    ("dismissal",toJson dismissal)], debt, flags, out.map (fun o => (o.id, o.taken)))

end Payroll
