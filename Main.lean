import LeanPayrollKZ.BenefitRevisions
import LeanPayrollKZ.Profiles
import LeanPayrollKZ.Replay
import LeanPayrollKZ
import LeanPayrollKZ.Rules
open Lean Payroll

def failure (reason : String) := Json.mkObj [("error", .str reason)]

def review (ids : List String) :=
  Json.mkObj [("error", .str "reviewRequired"), ("disputes", toJson ids)]

def runSingle (json : Json) : Json := Id.run do
  if let .ok mode := json.getObjVal? "mode" then
    if mode == .str "payBasis" then
      let .ok q := fromJson? (α := PayBasis) json | return failure "invalidPayBasis"
      if toJson q != json then return failure "invalidPayBasis"
      match payBasis q with
      | .ok value => return value
      | .error e => return failure e
    if mode == .str "controlNorms" then
      let .ok q := fromJson? (α := ControlNorms) json | return failure "invalidControlNorms"
      if toJson q != json then return failure "invalidControlNorms"
      match controlNorms q with
      | .ok value => return value
      | .error e => return failure e
    if mode == .str "inventory" then
      let .ok q := fromJson? (α := Inventory) json | return failure "invalidInventory"
      if toJson q != json then return failure "invalidInventory"
      match runInventory q with
      | .ok result => return result
      | .error e => return failure e
    if mode == .str "career" then
      let .ok q := fromJson? (α := Career) json | return failure "invalidInput"
      if toJson q != json then return failure "invalidInput"
      match runCareer q with
      | .ok result => return result
      | .error e => return failure e
    if mode == .str "singleLeave" then
      let .ok q := fromJson? (α := SingleLeave) json | return failure "invalidInput"
      if toJson q != json then return failure "invalidInput"
      match calculateSingleLeave q with
      | .ok (result,_) => return result
      | .error e => return failure e
    if mode == .str "concurrentLeave" then
      let .ok q := fromJson? (α := ConcurrentLeave) json | return failure "invalidInput"
      if toJson q != json then return failure "invalidInput"
      match runConcurrentLeave q with
      | .ok result => return result
      | .error e => return failure e
    if mode == .str "funds" then
      let .ok q := fromJson? (α := FundLedger) json | return failure "invalidInput"
      if toJson q != json then return failure "invalidInput"
      match runFunds q with
      | .ok result => return result
      | .error e => return failure e
    if mode == .str "family" then
      let .ok q := fromJson? (α := FamilyClaim) json | return failure "invalidInput"
      if toJson q != json then return failure "invalidInput"
      match runFamily q with
      | .ok result => return result
      | .error e => return failure e
    if mode == .str "leaveBook" then
      let .ok b := fromJson? (α := LeaveBook) json | return failure "invalidInput"
      if toJson b != json then return failure "invalidInput"
      match runLeaveBook b with
      | .ok result => return result
      | .error e => return failure e
    if mode == .str "balances" then
      let .ok q := fromJson? (α := CashBatch) json | return failure "invalidInput"
      if toJson q != json || q.items.any (fun i => i.returned > i.paid) then
        return failure "invalidCash"
      return balances q
    if mode == .str "batch" then
      let .arr ledgers := json.getObjValD "ledgers" | return failure "invalidInput"
      if ledgers.isEmpty || json != Json.mkObj [("mode", mode), ("ledgers", .arr ledgers)] then
        return failure "invalidBatch"
      let results := ledgers.map fun ledger =>
        match runTaxes ledger true with
        | .ok value => value
        | .error e => failure e
      return Json.mkObj [("results", .arr results)]
    if mode == .str "deductions" then
      let .ok q := fromJson? (α := DeductionHistory) json | return failure "invalidInput"
      if toJson q != json then return failure "invalidInput"
      match compareDeductions q with
      | .ok value => return value
      | .error e => return failure e
    if mode == .str "taxes" then
      match runTaxes json with
      | .ok value => return value
      | .error "K12" => return review ["K12"]
      | .error e => return failure e
    if mode == .str "advance" then
      let .ok plan := fromJson? (α := AdvancePlan) json | return failure "invalidInput"
      if toJson plan != json then return failure "invalidInput"
      match proposeAdvance plan with
      | .ok result => return result
      | .error e => return failure e
    if mode == .str "close" then
      let normalized := prepareExit json
      if let .error msg := normalized then return failure msg
      let .ok (json, book) := normalized | return failure "invalidLeaveBook"
      let .ok c := fromJson? (α := Close) json | return failure "invalidInput"
      if toJson c != json then return failure "invalidInput"
      match closeBenefits c with
      | .ok result => return (book.map (result.setObjVal! "leaveBook" ·)).getD result
      | .error "reviewRequired" => return review c.period.disputes
      | .error "K12" => return review ["K12"]
      | .error e => return failure e
    if mode == .str "benefits" then
      let normalized := prepareExit json
      if let .error msg := normalized then return failure msg
      let .ok (json, book) := normalized | return failure "invalidLeaveBook"
      let .ok req := fromJson? (α := Benefits) json | return failure "invalidInput"
      if toJson req != json then return failure "invalidInput"
      match runBenefits req with
      | .ok result => return (book.map (result.setObjVal! "leaveBook" ·)).getD result
      | .error "K12" => return review ["K12"]
      | .error e => return failure e
    if mode == .str "calendar" then
      let .ok q := fromJson? (α := CalendarQuery) json | return failure "invalidInput"
      if toJson q != json then return failure "invalidInput"
      match calendarJson q with
      | .ok value => return value
      | .error e => return failure e
    if mode != .str "period" then return failure "invalidInput"
    let .ok p := fromJson? (α := Period) json | return failure "invalidInput"
    if toJson p != json then return failure "invalidInput"
    match calculatePeriod p with
    | .ok value => return toJson value
    | .error "reviewRequired" => return review p.disputes
    | .error "K12" => return review ["K12"]
    | .error e => return failure e
  let .ok req := fromJson? (α := Request) json | return failure "invalidInput"
  -- Reject extra fields (e.g. payments not yet supported) even inside a day.
  if req.opening.isNone then return failure "missingOpening"
  if toJson req != json then return failure "invalidInput"
  match calculate req with
  | .error "reviewRequired" => return review req.disputes
  | .error "K12" => return review ["K12"]
  | .error e => return failure e
  | .ok slip => return toJson slip

def run (input : String) : Json := Id.run do
  let .ok json := Json.parse input | return failure "invalidInput"
  if let .ok mode := json.getObjVal? "mode" then
    if mode == .str "rules" then
      let .ok q := fromJson? (α := Rules.Request) json | return failure "invalidRule"
      if toJson q != json then return failure "invalidRule"
      match Rules.evaluate runSingle q.op q.data with
      | .ok value => return Json.mkObj [("result", value)]
      | .error e => return failure e
  if json.getObjValD "mode" == toJson "taxProfiles" then
    match Domain.taxProfiles runSingle json with
    | .ok result => return result
    | .error e => return failure e
  if json.getObjValD "mode" == toJson "benefitRevisions" then
    match Domain.benefitRevisions runSingle json with
    | .ok result => return result
    | .error e => return failure e
  if json.getObjValD "mode" == toJson "familyReview" then
    match Domain.familyReview json with
    | .ok result => return result
    | .error e => return failure e
  if json.getObjValD "mode" == toJson "replay" then
    match Domain.replayLedger runSingle json with
    | .ok result => return result
    | .error e => return failure e
  return runSingle json

def main (args : List String) : IO Unit := do
  let stdin ← IO.getStdin
  if args == ["--lines"] then
    let stdout ← IO.getStdout
    repeat
      let line ← stdin.getLine
      if line.isEmpty then break
      stdout.putStrLn (run line).compress
      stdout.flush
    return
  let mut input := ""
  repeat
    let line ← stdin.getLine
    if line.isEmpty then break
    input := input ++ line
  IO.println (run input).compress
