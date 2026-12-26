import LeanPayrollKZ.Earnings

namespace Payroll
open Lean

-- Income included before caps, minimum bases, employee reliefs and rounding.
structure Objects where
  ipn : Nat
  opv : Nat
  opvr : Nat
  oppv : Nat
  vosms : Nat
  oosms : Nat
  so : Nat
  sn : Nat
  deriving ToJson, BEq

structure Classified where
  id : String
  kind : String
  amount : Nat
  bases : Objects
  rule : String
  deriving ToJson

def sumObjects (rows : List Classified) : Objects :=
  rows.foldl (fun s x =>
    let b := x.bases
    ⟨s.ipn+b.ipn,s.opv+b.opv,s.opvr+b.opvr,s.oppv+b.oppv,
      s.vosms+b.vosms,s.oosms+b.oosms,s.so+b.so,s.sn+b.sn⟩) ⟨0,0,0,0,0,0,0,0⟩

def pensionOnSupplement (d : Nat) := d < 20240928 || d ≥ 20260101

def classify (ym : Nat) (id kind : String) (amount excluded : Nat)
    (professional := 0) (date := 0) : Classified := Id.run do
  if kind == "hubCitizen" then
    return ⟨id,kind,amount,⟨0,amount,if ym < 202401 then 0 else amount,0,0,0,amount,amount⟩,"hubKZ"⟩
  let wage := amount - excluded
  let zone := kind == "semey" || kind == "aral"
  let family := kind == "maternity"
  let health := if zone then amount else wage
  let sn := if kind == "funeral" && ym ≥ 202601 then amount else wage
  let employer := if family && pensionOnSupplement date then amount else wage
  let rule := if zone then "environment" else if family then "maternity12"
    else if kind == "funeral" && ym ≥ 202601 then "funeralSN"
    else if excluded > 0 then "relief" else "ordinary"
  return ⟨id,kind,amount,⟨wage, if family then amount else wage,
    if ym < 202401 then 0 else employer,professional,health,health,wage,sn⟩,rule⟩

def serviceObjects (ym : Nat) (id : String) (fee : Nat) : Classified :=
  ⟨id,"services",fee,⟨fee,fee,0,0,fee,0,if ym < 202501 then 0 else fee,0⟩,"gph"⟩

def coveredLine (c : Coverage) (birth : Nat) (x : Classified) : Classified :=
  let b := x.bases
  {x with bases := {b with
    opv := if c.pension then b.opv else 0
    opvr := if c.employerPension && birth ≥ 1975 then b.opvr else 0
    oppv := if c.professional then b.oppv else 0
    vosms := if c.health then b.vosms else 0
    oosms := if c.health then b.oosms else 0
    so := if c.social then b.so else 0}}

def matrixResult (ym : Nat) (rows : List Classified) : Except String Json := do
  if (rows.map (·.id)).eraseDups.length != rows.length then throw "duplicateMatrixLine"
  let edition := if ym < 202307 then "2023-H1" else if ym < 202401 then "2023-H2"
    else toString (ym/100)
  return Json.mkObj [("edition",toJson edition), ("lines",toJson rows),
    ("totals",toJson (sumObjects rows)), ("gross",toJson (rows.map (·.amount)).sum)]

end Payroll
