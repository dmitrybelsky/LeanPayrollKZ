import LeanPayrollKZ
open Lean Payroll

def failure (reason : String) := Json.mkObj [("error", .str reason)]

def review (ids : List String) :=
  Json.mkObj [("error", .str "reviewRequired"), ("disputes", toJson ids)]

def run (input : String) : Json := Id.run do
  let .ok json := Json.parse input | return failure "invalidInput"
  let .ok req := fromJson? (α := Request) json | return failure "invalidInput"
  -- Reject extra fields (e.g. payments not yet supported) even inside a day.
  if !req.disputes.isEmpty then return review req.disputes
  if req.opening.isNone then return failure "missingOpening"
  if toJson req != json then return failure "invalidInput"
  match calculate req with
  | .error "K12" => return review ["K12"]
  | .error e => return failure e
  | .ok slip => return toJson slip

def main : IO Unit := do
  let stdin ← IO.getStdin
  let mut input := ""
  repeat
    let line ← stdin.getLine
    if line.isEmpty then break
    input := input ++ line
  IO.println (run input).compress
