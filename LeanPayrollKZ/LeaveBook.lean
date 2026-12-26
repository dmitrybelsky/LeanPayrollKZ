import LeanPayrollKZ.BenefitCore

namespace Payroll
open Lean

structure ServiceGap where
  birth? : Option Nat
  kind : String
  start : Nat
  «end» : Nat
  document : String
  deriving FromJson, ToJson

structure LeaveRecall where
  date : Nat
  consent : String
  decision : String
  eligible : Bool
  deriving FromJson, ToJson

structure Vacation where
  request? : Option String
  recall? : Option LeaveRecall
  id : String
  start : Nat
  days : Nat
  deriving FromJson, ToJson

structure LeaveAddition where
  kind : String
  days : Nat
  document : String
  deriving FromJson, ToJson

structure ReserveTerms where
  rate : Nat
  burdenBP : Nat
  opening : Nat
  evidence : String
  deriving FromJson, ToJson

structure LeaveZone where
  code : String
  document : String
  deriving FromJson, ToJson

structure LeaveBook where
  zone? : Option LeaveZone
  opening? : Option Nat
  reserve? : Option ReserveTerms
  additions? : Option (List LeaveAddition)
  mode : String
  start : Nat
  asOf : Nat
  annual : Nat
  rounding : String
  evidence : String
  absences : List ServiceGap
  vacations : List Vacation
  deriving FromJson, ToJson

structure ServiceYear where
  start : Nat
  through : Nat
  credited : Nat
  norm : Nat
  entitlement : Nat
  deriving ToJson

-- A 29 February start includes 28 February of the following year.
private def serviceNorm (start : Nat) : Nat :=
  let y := start/10000
  if (y%4 == 0 && start%10000 ≤ 229) || ((y+1)%4 == 0 && start%10000 > 229)
  then 366 else 365

def runLeaveBook (b : LeaveBook) (released : List (String × List Nat) := [])
    (rebooked : List (String × Nat) := []) : Except String Json := do
  if b.mode != "leaveBook" || !validDate b.start || !validDate b.asOf || b.start > b.asOf ||
      b.annual < 24 || b.evidence.trim.isEmpty || !["nearest","down","up"].contains b.rounding then
    throw "invalidLeaveBook"
  let additions := b.additions?.getD []
  if (additions.map (·.kind)).eraseDups.length != additions.length then throw "invalidAdditionalLeave"
  for x in additions do
    if x.document.trim.isEmpty || x.days == 0 || !["hazard","disability12","contract","statutory"].contains x.kind ||
        (["hazard","disability12"].contains x.kind && x.days < 6) then throw "invalidAdditionalLeave"
  let mut annual := b.annual + (additions.map (·.days)).sum
  if let some z := b.zone? then
    let some extra := [("extreme",14),("maximum",12),("elevated",10),("minimum",7),
      ("preferential",5),("disaster",12),("crisis",9),("precrisis",7)].lookup z.code
      | throw "invalidLeaveZone"
    if z.document.trim.isEmpty then throw "invalidLeaveZone"
    annual := annual + extra
  let dates := allDates.filter fun d => b.start ≤ d && d ≤ b.asOf
  for gap in b.absences do
    if let some birth := gap.birth? then
      if gap.kind != "care" || !evidenceDate birth || birth > gap.start ||
          gap.end ≥ anniversary birth 36 then throw "carePeriodReview"
    if !validDate gap.start || !validDate gap.end || gap.start > gap.end ||
        gap.start < b.start || gap.end > b.asOf || gap.document.trim.isEmpty ||
        !["sick","maternity","reinstated","paid","unpaid","care"].contains gap.kind then
      throw "invalidAbsence"
  let mut start := b.start
  let mut credited := 0
  let mut excluded := 0
  let mut years := []
  for d in dates do
    let gaps := b.absences.filter (fun g => g.start ≤ d && d ≤ g.end)
    if gaps.length > 1 then throw "absenceOverlap"
    if gaps.any (fun g => g.kind == "care" || g.kind == "unpaid") then excluded := excluded+1
    else credited := credited+1
    let norm := serviceNorm start
    if credited == norm || d == b.asOf then
      years := (⟨start,d,credited,norm,annual⟩ : ServiceYear) :: years
      credited := 0
      start := (allDates[ordinal d + 1]?).getD 0
  let opening := b.opening?.getD 0
  let mut taken := 0
  let mut compensated := 0
  let mut deferred := 0
  let mut seen := []
  let mut vacationRows := []
  let mut flags : List String := []
  if b.absences.any (fun g => g.kind == "care" && g.birth?.isNone) then flags := "careBirthReview" :: flags
  let mut longBlocks : List (Nat × Nat) := []
  if (b.vacations.map (·.id)).eraseDups.length != b.vacations.length then throw "duplicateVacation"
  for v in b.vacations.mergeSort (fun x y => x.start ≤ y.start) do
    let some span := leaveDates v.start v.days | throw "invalidVacation"
    let some last := span.getLast? | throw "invalidVacation"
    if v.id.trim.isEmpty || v.start < b.start || last > b.asOf then throw "invalidVacation"
    -- Dates derived from a validated order in concurrentLeave, never caller overrides.
    let movedDates := (released.lookup v.id).getD []
    let mut active := span.filter (!movedDates.contains ·)
    let mut paid := 0
    if let some recall := v.recall? then
      if !recall.eligible || additions.any (·.kind == "hazard") ||
          recall.consent.trim.isEmpty then throw "recallForbidden"
      if !validDate recall.date || recall.date ≤ v.start || recall.date > last ||
          !["carry","pay"].contains recall.decision then throw "invalidRecall"
      active := span.filter (· < recall.date)
      if recall.decision == "pay" then paid := span.length - active.length
    let mut actual := []
    for d in active do
      if seen.contains d then throw "vacationOverlap"
      if let some gap := b.absences.find? (fun g => g.start ≤ d && d ≤ g.end) then
        if !["sick","maternity"].contains gap.kind then throw "vacationOverlap"
        if (v.request?.getD "").trim.isEmpty then throw "transferRequestRequired"
      else actual := d :: actual
    if v.request?.isSome && actual.length == active.length then throw "invalidTransferRequest"
    seen := actual ++ seen
    let applied := (rebooked.lookup v.id).getD 0
    if applied > span.length - actual.length - paid then throw "invalidReplacement"
    let moved := span.length - actual.length - paid - applied
    deferred := deferred + moved
    compensated := compensated + paid
    taken := taken + actual.length + paid
    if taken > opening + (years.filter (fun y => y.start ≤ v.start)).length * annual then
      throw "futureServiceYear"
    if actual.length == span.length && span.length ≥ 14 then
      longBlocks := (taken-span.length,taken) :: longBlocks
    vacationRows := Json.mkObj [("id",toJson v.id),("through",toJson last),("used",toJson actual.length),
      ("deferred",toJson moved),("compensated",toJson paid),("dates",toJson actual.reverse)] :: vacationRows
  let some current := years.head? | throw "invalidLeaveBook"
  let previous := opening + (years.length - 1) * annual
  let den := current.norm
  let num := previous*den + current.credited*annual
  let earned := match b.rounding with
    | "up" => (num + den - 1) / den
    | "down" => num / den
    | _ => roundRatio num den
  let available := earned - taken
  let advanced := taken - earned
  if taken*den > num then flags := "leaveInAdvance" :: flags
  let mut consumed := taken - opening
  let mut rows := []
  for (y,index) in years.reverse.zipIdx do
    let used := min consumed annual
    consumed := consumed - used
    let remaining := (if y.start == current.start then earned - previous else annual) - used
    let lo := opening + index*annual
    let hasLong := longBlocks.any fun (a,b) => min b (lo+annual) ≥ max a lo + 14
    if used > 0 && !hasLong then flags := "splitLeaveReview" :: flags
    if remaining > 0 && anniversary y.through 12 ≤ b.asOf then
      flags := "twoYearReview" :: flags
    rows := ((toJson y).setObjVal! "used" (toJson used)).setObjVal! "remaining" (toJson remaining) :: rows
  let mut result := Json.mkObj [("years",toJson rows.reverse),("excluded",toJson excluded),
    ("available",toJson available),("earned",toJson earned),("used",toJson (taken-compensated)),
    ("deferred",toJson deferred),("compensated",toJson compensated),
    ("carry",toJson (previous-taken)),("advanced",toJson advanced),("warnings",toJson flags.eraseDups),
    ("vacations",toJson vacationRows.reverse),("earnedNumerator",toJson num),("denominator",toJson den)]
  if let some r := b.reserve? then
    if r.evidence.trim.isEmpty || r.rate == 0 then throw "invalidReserve"
    let value := roundRatio ((num - taken*den)*r.rate) den
    let burden := roundRatio (value*r.burdenBP) 10000
    result := result.setObjVal! "reserve" (Json.mkObj [("value",toJson value),("roundedValue",toJson (available*r.rate)),("burden",toJson burden),
      ("total",toJson (value+burden)),("change",toJson ((value : Int)+burden-r.opening))])
  return result

-- Resolve the same termination event before either a direct or a nested
-- assessment. The caller cannot override a computed leave balance.
def prepareExit (raw : Json) : Except String (Json × Option Json) := do
  let close := raw.getObjValD "mode" == .str "close"
  let src := if close then raw.getObjValD "benefits" else raw
  let .ok input := src.getObjVal? "leaveBook" | return (raw,none)
  let .ok book := fromJson? (α := LeaveBook) input | throw "invalidLeaveBook"
  let .ok hired := (src.getObjValD "hired").getNat? | throw "invalidLeaveBook"
  if input != toJson book || (hired != book.start/100 &&
      !(hired < 202301 && book.start/10000 == 2023 && book.opening?.isSome)) then
    throw "invalidLeaveBook"
  let .obj obj := src | throw "invalidInput"
  let .arr events := src.getObjValD "events" | throw "invalidEvent"
  let result ← runLeaveBook book
  let mut found := false
  let mut out := #[]
  for e in events do
    if let .ok t := e.getObjVal? "termination" then
      if (t.getObjVal? "unused").isOk then throw "duplicateUnusedDays"
      if found || t.getObjValD "date" != toJson book.asOf then throw "terminationMismatch"
      found := true
      out := out.push (e.setObjVal! "termination" (t.setObjVal! "unused" (result.getObjValD "available")))
    else
      if let .ok v := e.getObjVal? "leave" then
        if !book.vacations.any (fun x => toJson x.id == v.getObjValD "id" &&
            toJson x.start == v.getObjValD "start" && toJson x.days == v.getObjValD "days" &&
            x.recall?.isNone && x.request?.isNone) then throw "leaveEventMismatch"
      out := out.push e
  if !found then throw "terminationMismatch"
  let b := (Json.obj (obj.erase compare "leaveBook")).setObjVal! "events" (.arr out)
  return ((if close then raw.setObjVal! "benefits" b else b),some result)

end Payroll
