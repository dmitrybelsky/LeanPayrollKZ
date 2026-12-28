import LeanPayrollKZ.PayrollEvidence

namespace Payroll.Domain.Existing
open Lean

private abbrev MovementKey := String × String × Nat
private abbrev MonthKey := String × String × Nat
private structure RegisterBook where
  timed : Bool := false
  entries : Std.TreeMap MonthKey (List Json) := {}
  identifiers : Std.TreeSet MovementKey := {}
  departments : Std.TreeMap (String × String) String := {}

private def movementId (r : Json) : R MovementKey := do
  return (← payText r "source",← payText r "document",← nat r "line")

private def readBook (scope data : Json) : R RegisterBook := do
  let policy ← scope.getObjVal? "averageRegisters"
  ensure (["base","release","organization","snapshot","revision"].all
    (fun k => scope.getObjValD k == data.getObjValD k)) "registerScope"
  let kinds := ["accrual","time","tariff","bonus"]
  let sources ← kinds.mapM (payText policy)
  let moves ← rows data "movements"
  ensure (sources.eraseDups == sources && moves.length == (← nat policy "count") && !moves.isEmpty)
    "registerInventory"
  let timed ← opt policy "intraday" false
  let mut book : RegisterBook := {timed}
  let mut stamps : Std.TreeSet (String × String × Nat × Nat) := {}
  for a in ← rows scope "assignments" do
    let key := (← payText a "person",← payText a "contract")
    book := {book with departments := book.departments.insert key (← payText a "department")}
  for r in moves do
    let id ← movementId r
    let ym ← nat r "month"
    let d ← nat r "postedOn"
    let key := (← payText r "person",← payText r "contract",ym)
    let time ← revisionTime r d timed
    if timed then
      let stamp := (key.1,key.2.1,time)
      ensure (!stamps.contains stamp) "ambiguousMovementTime"
      stamps := stamps.insert stamp
    ensure (id.2.2 > 0 && !book.identifiers.contains id) "duplicateMovement"
    ensure (evidenceDate (ym*100+1) && evidenceDate d && d ≤ (← nat scope "asOf") && d/100 ≥ ym)
      "movementDate"
    let some (kind,_) := (kinds.zip sources).find? (fun x => x.2 == id.1) | throw "registerSource"
    let fields := match kind with
      | "accrual" => ["gross","excluded"]
      | "time" => ["unit","worked","norm"]
      | "tariff" => ["salary"]
      | _ => ["bonus"]
    ensure ((← r.getObj?).size == (if timed then 9 else 7) + fields.length && fields.all (has r)) "movementFields"
    book := {book with
      identifiers := book.identifiers.insert id
      entries := book.entries.insert key (r :: book.entries.getD key [])}
  return book

private structure Check where
  used : Std.TreeSet MovementKey := {}
  deferred : Std.TreeSet MovementKey := {}
  issues : Array Json := #[]
  months : Nat := 0
  versions : Array Json := #[]

-- A movement can supply several later versions. It is counted only once in
-- each reconstruction, and may never travel back across a revision cutoff.
private def rebuild (book : RegisterBook) (state : Check) (meta b : Json)
    (cutoff : Nat) : R (Json × Check) := do
  ensure (!has b "career") "registerCareerRequired"
  let person ← str meta "person"
  let contract ← str meta "contract"
  let unit := if (← str b "basis") == "day" then "day" else "minute"
  let mut next := state
  let mut history := #[]
  let mut bonuses := #[]
  for h in ← rows b "history" do
    let ym ← nat h "month"
    let mut sums := obj []
    let mut refs := #[]
    let limit ← revisionTime meta cutoff book.timed
    for r in book.entries.getD (person,contract,ym) [] do
      let time ← revisionTime r (← nat r "postedOn") book.timed
      let id ← movementId r
      if compare time limit == .gt then
        if book.timed && !next.used.contains id then
          next := {next with deferred := next.deferred.insert id}
        continue
      next := {next with used := next.used.insert id, deferred := next.deferred.erase id}
      refs := refs.push (obj ((["source","document","line","postedOn"] ++ (if book.timed then ["minute","sequence"] else [])).map fun k => (k,r.getObjValD k)))
      if has r "unit" then ensure ((← str r "unit") == unit) "historyUnit"
      if has r "bonus" then
        let bonus := r.getObjValD "bonus"
        ensure ((← nat bonus "first") == ym) "bonusPeriod"
        bonuses := bonuses.push bonus
      for fieldName in ["gross","excluded","worked","norm","salary"] do
        if has r fieldName then
          let n ← field r fieldName (α := Int)
          sums := sums.setObjVal! fieldName (toJson ((← opt sums fieldName (0 : Int)) + n))
    let mut restored := h
    for name in ["gross","excluded","worked","norm","salary"] do
      ensure (has sums name) ("missingRegister " ++ name ++ " " ++ toString ym)
      let x ← nat h name
      let y ← field sums name (α := Int)
      if y != x then
        let issue := meta.mergeObj (obj [("period",toJson (periodLabel ym)),
          ("field",toJson ("history." ++ name)),("lean",toJson x),("zup",toJson y),
          ("delta",toJson (y-x)),("unit",toJson (if ["worked","norm"].contains name then unit else "money")),
          ("movements",toJson refs)])
        next := {next with issues := next.issues.push issue}
      restored := restored.setObjVal! name (toJson y)
    history := history.push restored
    next := {next with months := next.months + 1}
  let original ← indexLines (← rows b "bonuses") ["id"]
  let exported ← indexLines bonuses.toList ["id"]
  ensure (original.toList == exported.toList) "registerBonusMismatch"
  return (b.setObjVal! "history" (toJson history),next)

private def checkJob (book : RegisterBook) (state : Check) (meta job : Json)
    (cutoff : Nat) : R (Json × Check) := do
  let contract ← payText job "contract"
  let some department := book.departments[(← str meta "person",contract)]? | throw "registerAssignment"
  let base := meta.mergeObj (obj [("department",toJson department),("contract",toJson contract)])
  ensure (job.getObjValD "employer" == meta.getObjValD "organization") "registerEmployer"
  let mut next := state
  let mut result := job
  let mut chain := #[]
  let nodes := [job] ++ (← opt job "chain" ([] : List Json)) ++
    (if has job "replacement" then [job.getObjValD "replacement"] else [])
  for (node,i) in nodes.zipIdx do
    let mut part := node
    if has node "benefits" then
      let tag := base.setObjVal! "step" (toJson i)
      let (restored,updated) ← rebuild book next tag (node.getObjValD "benefits") cutoff
      part := part.setObjVal! "benefits" restored
      next := updated
      if has node "sickDays" then
        let days := obj [("basis",toJson "day"),("history",node.getObjValD "sickDays"),("bonuses",toJson ([] : List Json))]
        let (sick,checked) ← rebuild book next tag days cutoff
        part := part.setObjVal! "sickDays" (sick.getObjValD "history")
        next := checked
    if i == 0 then result := part
    else if has node "parent" then chain := chain.push part
    else result := result.setObjVal! "replacement" part
  if has job "chain" then result := result.setObjVal! "chain" (toJson chain)
  return (result,next)

def verifyAverages (calculate : Json → Json) (j scope result : Json) : R Json := do
  if !has scope "averageRegisters" && !has j "registers" then return result
  ensure (has j "registers" && has scope "averageRegisters" && has scope "unified") "missingRegisters"
  let book ← readBook scope (j.getObjValD "registers")
  let mut state : Check := {}
  for q in ← rows (j.getObjValD "flows") "leaves" do
    let person ← payText q "person"
    let order ← payText q "order"
    discard (indexLines (← rows q "versions") ["id"])
    let mut lastDay := 0
    for v in ← rows q "versions" do
      let day ← nat v "date"
      ensure (book.timed || lastDay != day) "intradayRequired"
      lastDay := day
      let meta := obj [("person",toJson person),("organization",scope.getObjValD "organization"),
        ("order",toJson order),("version",v.getObjValD "id"),("cutoff",toJson day)]
      discard (revisionTime v day book.timed)
      let meta := if book.timed then meta.mergeObj (obj [("minute",v.getObjValD "minute"),
        ("sequence",v.getObjValD "sequence")]) else meta
      let mut req ← v.getObjVal? "request"
      let before := state.issues.size
      for key in ["job","main","secondary"] do
        if has req key then
          let (restored,updated) ← checkJob book state meta (req.getObjValD key) day
          req := req.setObjVal! key restored
          state := updated
      let replay := calculate req
      if has replay "error" then
        ensure (state.issues.size > before) "historyReplay"
        state := {state with versions := state.versions.push (meta.setObjVal! "error" (replay.getObjValD "error"))}
      else
        for job in ← rows replay "jobs" do
          let event := job.getObjValD "event"
          let info := meta.mergeObj (obj [("contract",job.getObjValD "contract"),
            ("average",event.getObjValD "average"),("gross",event.getObjValD "gross")])
          state := {state with versions := state.versions.push info}
  ensure (state.months > 0 && state.used.size + state.deferred.size == book.identifiers.size) "unusedMovement"
  let report := obj [("movements",toJson state.used.size),("months",toJson state.months),
    ("versions",toJson state.versions),("verified",toJson state.issues.isEmpty)]
  let report := if book.timed then report.setObjVal! "deferred" (toJson state.deferred.size) else report
  let checked := result.setObjVal! "averageCheck" report
  if state.issues.isEmpty then return checked
  let diffs := (← rows result "differences") ++ state.issues.toList
  return (checked.setObjVal! "differences" (toJson diffs)).setObjVal! "status" (toJson "different")

def preserveRegisters (prior current : Json) : R Unit := do
  if !has prior "registers" then return
  ensure (has current "registers") "changedMovement"
  let mut live : Std.TreeMap MovementKey Json := {}
  for r in ← rows (current.getObjValD "registers") "movements" do
    live := live.insert (← movementId r) r
  for r in ← rows (prior.getObjValD "registers") "movements" do
    ensure (live[← movementId r]? == some r) "changedMovement"

end Payroll.Domain.Existing
