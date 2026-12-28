import LeanPayrollKZ.Settlement

namespace Payroll
open Lean

structure ContractShare where
  contract : String
  department? : Option String
  start? : Option Nat
  stop? : Option Nat
  hazardous? : Option Nat
  gross : Nat
  deriving FromJson, ToJson

-- Largest remainders, with ties resolved in canonical contract order.
private def proposedShares (total : Nat) (weights : List Nat) : Except String (List Nat) := do
  let denom := weights.sum
  if denom == 0 && total != 0 then throw "zeroAllocationBase"
  let floors := weights.map (fun w => total*w / denom)
  let ranked := weights.zipIdx.mergeSort fun a b =>
    let x := total*a.1 % denom
    let y := total*b.1 % denom
    if x == y then a.2 ≤ b.2 else x > y
  let extra := (ranked.take (total-floors.sum)).map Prod.snd
  return floors.zipIdx.map fun (f,i) => f + if extra.contains i then 1 else 0

-- Keep the postcondition at the boundary shared by every payroll allocation.
def shareMoney (total : Nat) (weights : List Nat) : Except String (List Nat) :=
  match proposedShares total weights with
  | .error e => .error e
  | .ok parts =>
    if parts.sum = total ∧ parts.length = weights.length then .ok parts
    else .error "allocationMismatch"

theorem shareMoney_conserves (total : Nat) (weights parts : List Nat)
    (h : shareMoney total weights = .ok parts) :
    parts.sum = total ∧ parts.length = weights.length := by
  unfold shareMoney at h
  split at h
  · contradiction
  · split at h
    · cases h
      assumption
    · contradiction

def allocatePay (parts : List ContractShare) (s : Slip) (ym hazardous oppv advance : Nat)
    (orders : List (String × Nat)) : Except String Json := do
  if parts.isEmpty then throw "contractScope"
  let xs := parts.mergeSort fun a b => if a.contract == b.contract then
    a.start?.getD 0 ≤ b.start?.getD 0 else a.contract ≤ b.contract
  let mut prior := ("",0)
  let first := ym*100+1
  let last := ym*100+((monthLengths (ym/100))[ym%100-1]?).getD 0
  for x in xs do
    let a := x.start?.getD first
    let b := x.stop?.getD last
    if x.contract.trim.isEmpty || x.department?.any (·.trim.isEmpty) ||
        x.hazardous?.getD 0 > x.gross || x.start?.isSome != x.stop?.isSome ||
        a < first || b > last || a > b then throw "invalidContract"
    if prior.1 == x.contract && a ≤ prior.2 then throw "contractOverlap"
    prior := (x.contract,b)
  let hazards := xs.map (fun x => x.hazardous?.getD 0)
  if hazards.sum != hazardous then throw "hazardAllocationMismatch"
  let professional ← shareMoney oppv hazards
  let gross := xs.map (·.gross)
  if gross.sum != s.gross then throw "grossAllocationMismatch"
  let opv ← shareMoney s.opv gross
  let vosms ← shareMoney s.vosms gross
  let after := gross.zipWith Nat.sub opv
  let base := after.zipWith Nat.sub vosms
  let basic ← shareMoney s.basic_deduction base
  let taxable ← shareMoney s.taxable (base.zipWith Nat.sub basic)
  let ipn ← shareMoney s.ipn.natAbs taxable
  let opvr ← shareMoney s.opvr gross
  let oosms ← shareMoney s.oosms gross
  let so ← shareMoney s.so after
  let sn ← shareMoney s.sn base
  let taxes := ipn.map fun (t : Nat) => s.ipn.sign * (t : Int)
  let cash := base.zipWith (fun (n : Nat) t => (n : Int) - t) taxes
  let mut remaining := cash.map Int.toNat
  let mut documents := List.replicate xs.length (Json.mkObj [])
  for (key,amount) in orders do
    let distribution ← shareMoney amount remaining
    documents := documents.zipWith (fun doc n => doc.setObjVal! key (toJson n)) distribution
    remaining := remaining.zipWith Nat.sub distribution
  let paid ← shareMoney advance remaining
  let mut out := #[]
  let mut netSum : Int := 0
  for (x,i) in xs.zipIdx do
    let tax := taxes[i]!
    let collected := cash[i]!.toNat - remaining[i]!
    let held := (opv[i]! : Int) + vosms[i]! + tax + collected
    let net := (x.gross : Int) - held
    if net < 0 then throw "allocationRoundingReview"
    netSum := netSum + net
    let cost := professional[i]! + opvr[i]! + oosms[i]! + so[i]! + sn[i]!
    out := out.push (Json.mkObj [("contract",toJson x.contract),("department",toJson (x.department?.getD "")),
      ("start",toJson (x.start?.getD first)),("stop",toJson (x.stop?.getD last)),
      ("orders",documents[i]!),("collected",toJson collected),("gross",toJson x.gross),("opv",toJson opv[i]!),("vosms",toJson vosms[i]!),
      ("basic_deduction",toJson basic[i]!),("taxable",toJson taxable[i]!),("ipn",toJson tax),
      ("opvr",toJson opvr[i]!),("oosms",toJson oosms[i]!),("oppv",toJson professional[i]!),("so",toJson so[i]!),
      ("sn",toJson sn[i]!),("employer",toJson cost),("gross_plus_employer",toJson (x.gross+cost)),
      ("withheld",toJson held),("net",toJson net),("balance",toJson (net-paid[i]!)),("paid",toJson paid[i]!)])
  if netSum + (orders.map Prod.snd).sum != s.net then throw "allocationMismatch"
  return .arr out

def supplyContracts (input : Json) : Except String Json := do
  let .arr months := input.getObjValD "months" | throw "invalidInput"
  let mut out := #[]
  for m in months do
    if let .ok parts := m.getObjVal? "contracts" then
      let .ok xs := fromJson? (α := List ContractShare) parts | throw "invalidContract"
      if (m.getObjVal? "gross").isOk || xs.isEmpty then throw "contractScope"
      out := out.push (m.setObjVal! "gross" (toJson (xs.map (·.gross)).sum))
    else out := out.push m
  return input.setObjVal! "months" (.arr out)

end Payroll
