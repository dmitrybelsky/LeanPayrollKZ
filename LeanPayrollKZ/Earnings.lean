import LeanPayrollKZ.Extensions

namespace Payroll
open Lean

structure PayMix where
  base : Nat
  oneTime : Nat
  evidence : String
  deriving FromJson, ToJson

structure Earning where
  id : String
  kind : String
  document : String
  amount? : Option Nat := none
  bp? : Option Nat := none
  base? : Option Nat := none
  rate? : Option Nat := none
  units? : Option Nat := none
  zone? : Option String := none
  date? : Option Nat := none
  included? : Option Bool := none
  norm? : Option Nat := none
  start? : Option Nat := none
  stop? : Option Nat := none
  deriving FromJson, ToJson, BEq

structure EarningResult where
  id : String
  kind : String
  document : String
  amount : Nat
  exempt : Nat
  deriving ToJson

structure AidUsed where
  birthAid : Nat := 0
  medicalAid : Nat := 0
  funeral : Nat := 0
  deriving FromJson, ToJson, BEq

structure Earnings where
  lines : List EarningResult := []
  taxable : Nat := 0
  exempt : Nat := 0
  noncash : Nat := 0
  healthOnly : Nat := 0
  snOnly : Nat := 0
  medicalRelief : Nat := 0
  aidUsed : AidUsed := {}
  deriving ToJson

private def agreedPay (x : Earning) : Except String Nat := do
  match x.amount?, x.base?, x.bp? with
  | some n, none, none => return n
  | none, some b, some bp => return roundRatio (b*bp) 10000
  | _, _, _ => throw "invalidEarning"

def downtime (x : Earning) := ["neutral","employer","worker"].contains x.kind

private def idleAmount (x plain : Earning) (mzp : Nat) : Except String Nat := do
  let some start := x.start? | throw "invalidDowntime"
  let some stop := x.stop? | throw "invalidDowntime"
  let some norm := x.norm? | throw "invalidDowntime"
  if stop ≤ start || stop > 1440 || norm == 0 ||
      x != {plain with
        date? := x.date?, norm? := x.norm?, start? := x.start?, stop? := x.stop?,
        base? := x.base?, amount? := x.amount?} then throw "invalidDowntime"
  if (x.kind == "employer") != x.base?.isSome then throw "invalidDowntime"
  let floor := match x.kind with
    | "neutral" => (mzp * (stop-start) + norm - 1) / norm
    | "employer" => roundRatio (x.base?.getD 0) 2
    | _ => 0
  let pay := x.amount?.getD floor
  if pay < floor || (x.kind == "worker" && pay != 0) then throw "invalidDowntime"
  return pay

private def environmentalPay (x plain : Earning) (mrp : Nat) : Except String Nat := do
  let some zone := x.zone? | throw "zoneReview"
  if x.kind == "aral" then
    let some base := x.base? | throw "zoneReview"
    if x != {plain with base? := x.base?, zone? := x.zone?} then throw "zoneReview"
    let some pct := [("disaster",50),("crisis",30),("precrisis",20)].lookup zone | throw "zoneReview"
    return roundRatio (base*pct) 100
  if x != {plain with zone? := x.zone?} then throw "zoneReview"
  let some pct := [("extreme",200),("maximum",175),("elevated",150),
    ("minimum",125),("preferential",100)].lookup zone | throw "zoneReview"
  return roundRatio (mrp*pct) 100

def aidKind (x : Earning) := ["birthAid","funeral","medicalAid"].contains x.kind

def priceEarnings (ym : Nat) (prior : AidUsed) (medicalUsed : Nat)
    (entries : List Earning) : Except String Earnings := do
  let mut lines := []
  let mut taxable := 0
  let mut exempt := 0
  let mut healthOnly := 0
  let mut noncash := 0
  let mut snOnly := 0
  let mut aid := prior
  let r := rulesFor ym true
  let limit := r.mrp * 94
  if [aid.birthAid, aid.medicalAid, aid.funeral].any (· > limit) ||
      (!r.legacy && aid.birthAid + aid.medicalAid > 0) then throw "invalidAidOpening"
  let shared := if r.year < 2025 then medicalUsed - prior.medicalAid else 0
  if r.year < 2025 && prior.medicalAid > medicalUsed then throw "invalidAidOpening"
  let ids := entries.map (·.id)
  if ids.eraseDups.length != ids.length then throw "duplicateEarning"
  let idle := entries.filter downtime
  if let some first := idle.head? then
    if idle.any (·.norm? != first.norm?) ||
        (idle.map fun e => e.stop?.getD 0 - e.start?.getD 0).sum > first.norm?.getD 0 then
      throw "invalidDowntime"
  for x in entries do
    if x.id.trim.isEmpty || x.document.trim.isEmpty then throw "missingEvidence"
    let plain : Earning := {id := x.id, kind := x.kind, document := x.document}
    let date := x.date?.getD 0
    if (downtime x || x.kind == "substitute") && (date/100 != ym || !validDate date) then
      throw "invalidEarningDate"
    let amount ← match x.kind with
      | "neutral" | "worker" | "employer" => do
        if idle.any (fun y => y.id != x.id && y.date? == x.date? &&
            y.start?.getD 0 < x.stop?.getD 0 && x.start?.getD 0 < y.stop?.getD 0) then
          throw "downtimeOverlap"
        idleAmount x plain (rulesFor ym true).mzp
      | "substitute" => do
        let some included := x.included? | throw "invalidEarning"
        if x != {plain with
            base? := x.base?, bp? := x.bp?, amount? := x.amount?,
            date? := x.date?, included? := x.included?} then throw "invalidEarning"
        let agreed ← agreedPay x
        if included && date < 20260608 then pure 0
        else if agreed == 0 then throw "invalidEarning" else pure agreed
      | "aral" | "semey" => environmentalPay x plain r.mrp
      | "salary" | "night" | "holiday" | "overtime" | "vacation" | "unusedLeave" | "sick"
      | "average" | "rotationTravel" | "severance" | "hubCitizen" | "inKind" | "employerPaid" | "birthAid" | "medicalAid" | "funeral" => do
        if x != {plain with amount? := x.amount?} then throw "invalidEarning"
        pure (x.amount?.getD 0)
      | "piece" => do
        let some units := x.units? | throw "invalidEarning"
        let some rate := x.rate? | throw "invalidEarning"
        if x != {plain with units? := some units, rate? := some rate, bp? := x.bp?} then
          throw "invalidEarning"
        pure (roundRatio (units*rate*(10000 + x.bp?.getD 0)) 10000)
      | "kpi" | "bonus" | "region" | "class" | "seniority" | "hazard" | "aid"
      | "expand" | "combine" => do
        if x != {plain with base? := x.base?, bp? := x.bp?, amount? := x.amount?} then
          throw "invalidEarning"
        agreedPay x
      | _ => throw "invalidEarning"
    if amount == 0 && !["worker","substitute"].contains x.kind then throw "invalidEarning"
    if x.kind == "inKind" || x.kind == "employerPaid" then noncash := noncash + amount
    let mut relief := if x.kind == "hubCitizen" then amount else 0
    if x.kind == "aral" || x.kind == "semey" then
      if healthOnly != 0 then throw "zoneReview"
      healthOnly := amount
      relief := amount
    if aidKind x && (r.legacy || x.kind == "funeral") then
      let old := if x.kind == "funeral" then aid.funeral else
        if x.kind == "birthAid" then aid.birthAid else aid.medicalAid
      relief := min amount (limit - old - (if x.kind == "medicalAid" then shared else 0))
      if x.kind == "funeral" then
        aid := {aid with funeral := old + relief}
        if !r.legacy then snOnly := snOnly + relief
      else if x.kind == "birthAid" then aid := {aid with birthAid := old + relief}
      else aid := {aid with medicalAid := old + relief}
    lines := (⟨x.id,x.kind,x.document,amount,relief⟩ : EarningResult) :: lines
    taxable := taxable + (amount - relief)
    exempt := exempt + relief
  let medicalRelief := if r.year < 2025 then aid.medicalAid - prior.medicalAid else 0
  return {lines := lines.reverse, taxable, exempt, noncash, healthOnly, snOnly, medicalRelief, aidUsed := aid}

end Payroll
