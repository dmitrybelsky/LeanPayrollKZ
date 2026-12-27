import LeanPayrollKZ.Time
import LeanPayrollKZ.Calendar
import LeanPayrollKZ.Input

namespace Payroll.Domain
open Lean
abbrev R := Except String
abbrev obj := Json.mkObj
def field {α : Type} [FromJson α] (j : Json) (k : String) : R α := do
  fromJson? (← j.getObjVal? k)
def has (j : Json) (k : String) : Bool := (j.getObjVal? k).isOk
def opt {α : Type} [FromJson α] (j : Json) (k : String) (v : α) : R α :=
  if has j k then field j k else .ok v
def nat (j : Json) (k : String) : R Nat := field j k
def str (j : Json) (k : String) : R String := field j k
def rows (j : Json) (k : String) : R (List Json) := field j k
def ensure (p : Bool) (code := "invalidInput") : R Unit := do
  if !p then throw code
def civilNext (d : Nat) : Nat :=
  if d % 100 < ((monthLengths (d / 10000))[d / 100 % 100 - 1]?).getD 0 then d+1
  else anniversary (d/100*100+1) 1
end Payroll.Domain
