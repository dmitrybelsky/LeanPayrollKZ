import LeanPayrollKZ.ShiftCharges

namespace Payroll.Domain
open Lean

private abbrev WorkDay := String × String × Nat
private abbrev WorkSpan := Nat × Nat × String

-- Split only paid minutes. Adjacent pieces of the same shift have one normal form.
private def splitRoster (items : List Json) (absence := false) :
    R (Std.TreeMap WorkDay (List WorkSpan)) := do
  let mut grouped : Std.TreeMap WorkDay (List WorkSpan) := {}
  for item in items do
    let person ← payText item "person"
    let contract ← payText item "contract"
    let shift ← if absence then pure "" else payText item "shift"
    let day ← nat item "date"
    ensure (validDate day) "shiftDate"
    let stop ← nat item "stop"
    let reported ← if has item "rollbackMinutes" then some <$> nat item "rollbackMinutes" else pure none
    let repeated ← paidRollback day stop reported
    if repeated > 0 then
      let key := (person,contract,day)
      grouped := grouped.insert key ((1440,1440+repeated,shift)::grouped.getD key [])
    for (a,b) in ← paidSpans (← nat item "start") stop (← opt item "breaks" []) do
      for (offset,lo,hi) in splitSpan a b do
        let d := if offset == 0 then day else civilNext day
        ensure (validDate d) "missingNextEdition"
        let key := (person,contract,d)
        grouped := grouped.insert key ((lo,hi,shift)::grouped.getD key [])
  for (key,spans) in grouped do
    let mut acc : List WorkSpan := []
    for (a,b,id) in spans.mergeSort (fun x y => x.1 ≤ y.1) do
      if let (x,y,prev)::rest := acc then
        ensure (a ≥ y) "duplicateMinutes"
        if a == y && id == prev then
          acc := (x,b,id)::rest
          continue
      acc := (a,b,id)::acc
    grouped := grouped.insert key acc.reverse
  return grouped

-- Downstream benefit controls need the dates of actual paid minutes,
-- including the next day of a night shift, after removing breaks.
def workedDates (items : List Json) : R (List (String × String × Nat)) := do
  return (← splitRoster items).keys

private def shiftIntervals (j : Json) : R Json := do
  let plan ← splitRoster (← rows j "approved")
  let fact ← splitRoster (← rows j "t13")
  let mut issues := #[]
  let mut active := #[]
  for a in ← rows j "absences" do
    let status ← opt a "status" "approved"
    if status == "cancelled" then continue
    if status != "approved" then issues := issues.push (flagRow "V047" "unapprovedAbsence")
    if has a "version" && a.getObjValD "version" != (j.getObjValD "versions").getObjValD "sickness" then
      issues := issues.push (flagRow "C029" "absenceVersion")
    active := active.push a
  let absences ← splitRoster active.toList true
  let contracts ← indexLines (← opt j "contracts" ([] : List Json)) ["person","contract"]
  let cuts ← field j "periodEnds" (α := List Nat)
  ensure (!plan.isEmpty && !cuts.isEmpty && cuts.all validDate &&
    cuts == (cuts.eraseDups.mergeSort (· ≤ ·))) "periodScope"
  let pinned := j.getObjValD "approvedPeriodEnds" == toJson cuts
  if !has j "approvedPeriodEnds" then
    issues := issues.push (flagRow "PCC02" "periodApprovalRequired")
  else if !pinned then
    issues := issues.push (flagRow "PCC02" "periodChanged")
  let mut pieces := #[]
  let mut worked : Std.HashMap (String × Nat) (List (Nat × Nat × String × String)) := {}
  if (← payText j "version") != (← payText j "approvedVersion") then
    issues := issues.push (flagRow "PCC02" "staleRoster")
  for k in Std.TreeSet.ofList (plan.keys ++ fact.keys) do
    let (person,contract,d) := k
    let some stop := cuts.find? (d ≤ ·) | throw "uncoveredDay"
    let who := [("person",toJson person),("contract",toJson contract),("date",toJson d)]
    if has j "contracts" && fact.contains k then
      let some term := contracts[[person,contract]]? | throw "unknownContract"
      if !(← paymentActive term d) then issues := issues.push (flagRow "V006" "outsideContract" who)
    if plan[k]? != fact[k]? then issues := issues.push (flagRow "KZ23" "differentMinutes" who)
    for (a,b,id) in fact.getD k [] do
      let key := ("shift",toJson id)::who
      -- Two independently booked attendances. Combination pay is not a second attendance.
      let prior := worked.getD (person,d) []
      for (x,y,other,otherId) in prior do
        let start := max a x
        let stopAt := min b y
        if other != contract && start < stopAt then
          let peer := ("otherContract",toJson other)::("otherShift",toJson otherId)::key
          let ordinary := min stopAt 1440 - start
          let left := b - 1440
          let right := y - 1440
          if left > 0 && right > 0 && max left right < 60 then
            -- Net durations do not locate breaks inside the repeated hour.
            issues := issues.push (flagRow "KZ23" "rollbackOverlapReview" (peer ++
              [("minMinutes",toJson (ordinary + (left+right-60))),
               ("maxMinutes",toJson (ordinary + min left right))]))
          else
            issues := issues.push (flagRow "KZ23" "contractOverlap" (peer ++
              [("start",toJson start),("stop",toJson stopAt),("minutes",toJson (stopAt-start))]))
      worked := worked.insert (person,d) ((a,b,contract,id)::prior)
      if (absences.getD k []).any (fun (x,y,_) => x < b && a < y) then
        issues := issues.push (flagRow "V048" "absenceOverlap" key)
      let night := nightMinutes a b + (b - max a 1440)
      pieces := pieces.push (obj (key ++ [("periodEnd",toJson stop),("start",toJson a),
        ("stop",toJson b),("minutes",toJson (b-a)),("night",toJson night),
        ("rollbackMinutes",toJson (b - max a 1440)),
        ("holidayMinutes",toJson (if holiday d then b-a else 0)),
        ("holidayNight",toJson (if holiday d then night else 0))]))
  return (resultOf issues).mergeObj (obj [("pieces",toJson pieces),
    ("minutesMatched",toJson (plan.toList == fact.toList)),("periodsPinned",toJson pinned)])

-- Assignment dates are inclusive. A night shift may use different orders
-- on the two sides of midnight, even within one accounting period.
private def bindPieces (j : Json) (pieces : List Json) : R (Array Json × Array Json) := do
  let mut contracts : Std.HashMap (String × String) (List Json) := {}
  for t in ← rows j "terms" do
    let k := (← payText t "person", ← payText t "contract")
    ensure ((← Staff.dateField t "date") ≤ (← Staff.dateField t "through")) "termDates"
    for f in ["id","department","grade","group","position","cost"] do discard (payText t f)
    contracts := contracts.insert k (t :: contracts.getD k [])
  let mut departments : Std.HashMap (WorkDay × String) (List String) := {}
  for line in (← rows j "t13") ++ (← rows j "actual") ++
      (← rows j "approved") ++ (← rows j "rotation") do
    let dept ← payText line "department"
    let id ← payText line "shift"
    for k in (← splitRoster [line]).keys do
      departments := departments.insert (k,id) (dept :: departments.getD (k,id) [])
  let mut faults := #[]
  let mut bound := #[]
  for r in pieces do
    let person ← payText r "person"
    let contract ← payText r "contract"
    let d ← nat r "date"
    let id ← payText r "shift"
    let refs := [("person",toJson person),("contract",toJson contract),("date",toJson d),("shift",toJson id)]
    let hits := (contracts.getD (person,contract) []).filter fun t =>
      (nat t "date").toOption.getD 0 ≤ d && d ≤ (nat t "through").toOption.getD 0
    if hits.length != 1 then
      faults := faults.push (flagRow "V006" (if hits.isEmpty then "outsideContract" else "ambiguousTerms") refs)
      bound := bound.push r
      continue
    let term := hits.headD Json.null
    let dept ← payText term "department"
    if (departments.getD ((person,contract,d),id) []).any (· != dept) then
      faults := faults.push (flagRow "V046" "assignmentMismatch" refs)
    bound := bound.push (r.mergeObj (obj [("order",term.getObjValD "id"),
      ("department",toJson dept),("grade",term.getObjValD "grade"),("group",term.getObjValD "group"),
      ("afterJuneChange",toJson (decide (d ≥ 20260608)))]))
  return (bound,faults)

def shiftCharges (j : Json) : R Json := do
  let report ← shiftIntervals j
  let (pieces,faults) ← bindPieces j (← rows report "pieces")
  ensure (faults.isEmpty && (← field report "matched" : Bool)) "invalidTime"
  chargePieces j pieces

private def parallelMatch (issue permit : Json) : Bool :=
  let same := fun a b => issue.getObjValD a == permit.getObjValD b
  issue.getObjValD "code" == toJson "contractOverlap" &&
    ["person","date","start","stop"].all (fun k => same k k) &&
    (["contract","otherContract","shift","otherShift"].all (fun k => same k k) ||
      (same "contract" "otherContract" && same "otherContract" "contract" &&
       same "shift" "otherShift" && same "otherShift" "shift"))

private def concurrentIssues (j : Json) (pieces findings : Array Json) : R (Array Json × Nat) := do
  let permits ← rows j "parallel"
  let mut used : Std.HashSet String := {}
  let mut issues := #[]
  for fault in findings do
    let hits := permits.filter (parallelMatch fault)
    if hits.length == 1 then
      let ref ← payText (hits.headD Json.null) "document"
      ensure (!used.contains ref) "duplicatePermit"
      used := used.insert ref
    else issues := issues.push fault
  if used.size != permits.length then issues := issues.push (flagRow "KZ23" "unmatchedPermit")
  let mut minutes := 0
  let mut claimed : Std.HashMap (List String × Nat) (List (Nat × Nat)) := {}
  for c in ← rows j "combinations" do
    discard (payText c "document")
    discard (payText c "code")
    let key ← ["person","contract","shift"].mapM (payText c)
    let day ← nat c "date"
    let a ← nat c "start"
    let b ← nat c "stop"
    let k := (key,day)
    let prior := claimed.getD k []
    let covered := pieces.any (fun p =>
      ["person","contract","date","shift"].all (fun f => p.getObjValD f == c.getObjValD f) &&
      (nat p "start").toOption.getD 1440 ≤ a && b ≤ (nat p "stop").toOption.getD 0)
    if !covered || a ≥ b || b-a != (← nat c "minutes") then
      issues := issues.push (flagRow "V005" "combinationOutside")
    else if prior.any (fun (x,y) => x < b && a < y) then
      issues := issues.push (flagRow "V050" "duplicateCombination")
    else
      minutes := minutes + (b-a)
      claimed := claimed.insert k ((a,b)::prior)
  return (issues,minutes)

private def factDays (m : Std.TreeMap WorkDay (List WorkSpan)) : List Nat :=
  m.keys.map fun (_,_,d) => d

-- QR reuse is checked across profiles and devices in the whole submission.
private def deviceMatch (j c : Json) : R Unit := do
  let mut used : Std.HashSet String := {}
  let mut observed := #[]
  for clock in ← rows c "clocks" do
    let output ← clockMarks clock
    ensure (← rows output "issues").isEmpty
    let marks ← rows clock "marks"
    let actual ← rows output "actual"
    ensure (marks.length == actual.length)
    for m in marks, r in actual do
      let qr ← payText m "qr"
      ensure (!used.contains qr)
      used := used.insert qr
      observed := observed.push (r.mergeObj (obj [("person",clock.getObjValD "person"),
        ("contract",clock.getObjValD "contract"),("shift",m.getObjValD "id"),("stop",r.getObjValD "end")]))
  ensure ((← splitRoster observed.toList).toList == (← splitRoster (← rows j "actual")).toList)

private def importIssues (j : Json) : R (Array Json) := do
  let mut issues := #[]
  let c := j.getObjValD "confirmation"
  let channel ← payText c "channel"
  if !["manual","device","cats"].contains channel ||
      (channel == "device" && !(deviceMatch j c).isOk) ||
      (channel != "device" && has c "clocks") then
    issues := issues.push (flagRow "F158" "attendanceSource")
  let day ← nat c "approvedOn"
  let deadline ← nat c "deadline"
  let author ← payText c "owner"
  let reviewer ← payText c "approvedBy"
  let cuts ← field j "periodEnds" (α := List Nat)
  let change := j.getObjValD "correction"
  if !civilStamp day || !civilStamp deadline || day > deadline || cuts.any (· > day) ||
      author == reviewer || !(← rows c "openRequests").isEmpty ||
      (has j "correction" && (change.getObjValD "author" != toJson author ||
        change.getObjValD "approvedBy" != toJson reviewer || change.getObjValD "date" != toJson day)) then
    issues := issues.push (flagRow "F160" "timeApproval")
  let attempts ← rows c "attempts"
  let mut used : Std.HashSet String := {}
  for a in attempts do
    let receipt ← payText a "receipt"
    if used.contains receipt then issues := issues.push (flagRow "C006" "duplicateReceipt")
    used := used.insert receipt
  let some final := attempts.getLast? | return issues.push (flagRow "C006" "transferPending")
  if (← payText final "status") != "complete" then
    issues := issues.push (flagRow "C006" "transferPending")
  if !(← field final "errors" (α := List String)).isEmpty then
    issues := issues.push (flagRow "C007" "evaluationError" [("errors",final.getObjValD "errors")])
  if ["actual","absences","version"].any (fun k => final.getObjValD k != j.getObjValD k) then
    issues := issues.push (flagRow "V048" "sourceMismatch")
  return issues

-- A closed calculation pins the original inputs, including non-working time
-- and policy versions, independently of the computed totals.
private def scheduleMatches (j : Json) : R Unit := do
  let fields := ["person","contract","first","periodEnd","norm"]
  let norms ← rows j "approvedNorms"
  let windows ← rows j "windows"
  let project := fun (w : Json) => obj (fields.map fun k => (k,w.getObjValD k))
  ensure (!norms.isEmpty && ((norms.map project).map Json.compress).mergeSort ==
    ((windows.map project).map Json.compress).mergeSort) "normMismatch"

def shiftAudit (j : Json) : R Json := do
  let result ← shiftIntervals j
  if !["calculation","versions","terms","rotation","actual","combinations","parallel"].any (has j) then
    return result
  let (pieces,faults) ← bindPieces j (← rows result "pieces")
  let (findings,minutes) ← concurrentIssues j pieces (← rows result "issues").toArray
  let mut issues := findings ++ faults
  let versions := j.getObjValD "versions"
  for k in ["breaks","premiums","sickness","terms"] do discard (payText versions k)
  let mut idsSeen : Std.HashSet String := {}
  for a in ← rows j "actual" do
    if has a "sourceEventId" then
      let id ← payText a "sourceEventId"
      if idsSeen.contains id then issues := issues.push (flagRow "C007" "duplicateAttendance")
      idsSeen := idsSeen.insert id
  let actual ← splitRoster (← rows j "actual")
  let rotation ← splitRoster (← rows j "rotation")
  let t13 ← splitRoster (← rows j "t13")
  let approved ← splitRoster (← rows j "approved")
  if actual.toList != t13.toList then issues := issues.push (flagRow "ZU14" "attendanceMismatch")
  if rotation.toList != approved.toList then issues := issues.push (flagRow "KZ23" "rotationMismatch")
  let run := j.getObjValD "calculation"
  let ids ← field run "ids" (α := List String)
  ensure (!ids.isEmpty && ids == ids.eraseDups && ids.all (fun id => !id.trim.isEmpty)) "calculationIds"
  let input := run.getObjValD "inputs"
  if !input.getObj?.isOk || has input "calculation" ||
      input.setObjVal! "calculation" Json.null !=
        (Json.obj ((← j.getObj?).erase compare "archive")).setObjVal! "calculation" Json.null then
    issues := issues.push (flagRow "PCC02" "staleCalculation")
  let charges := if has j "windows" then (chargePieces j pieces).toOption.getD Json.null else Json.null
  if has j "windows" && (charges == Json.null || charges != run.getObjValD "lines" || ids.length != 2) then
    issues := issues.push (flagRow "KZ13" "accrualMismatch")
  if has j "windows" then
    if !(scheduleMatches j).isOk then issues := issues.push (flagRow "F087" "normMismatch")
    issues := issues ++ ((importIssues j).toOption.getD #[flagRow "F160" "missingConfirmation"])
  let mut replaced := []
  if has j "correction" then
    let change := j.getObjValD "correction"
    let old := change.getObjValD "previous"
    let oldIds ← field old "ids" (α := List String)
    let before := old.getObjValD "inputs"
    let d ← nat change "date"
    let author ← payText change "author"
    let reviewer ← payText change "approvedBy"
    discard (payText change "document")
    let version ← payText change "version"
    let prior ← splitRoster (← rows before "t13")
    let oldDays := factDays prior
    let jobs := fun (keys : List WorkDay) =>
      (Std.TreeSet.ofList (keys.map fun (person,contract,_) => (person,contract))).toList
    let archive := j.getObjValD "archive"
    let used ← opt archive "used" ([] : List String)
    let active := archive.getObjValD "active"
    let samePeriod := before.getObjValD "periodEnds" == j.getObjValD "periodEnds" &&
      before.getObjValD "organization" == j.getObjValD "organization"
    if !samePeriod || jobs prior.keys != jobs t13.keys || author == reviewer || !civilStamp d || oldDays.isEmpty || oldDays.any (· > d) ||
        (factDays t13).any (· > d) || version != (← payText j "version") ||
        version == (← payText before "version") || oldIds.isEmpty ||
        oldIds.any (fun id => id.trim.isEmpty || ids.contains id) ||
        oldIds.eraseDups != oldIds || oldIds.length != ids.length then
      issues := issues.push (flagRow "F159" "unapprovedCorrection")
    else if charges == Json.null || !(shiftCharges before).toOption.any (· == old.getObjValD "lines") ||
        active != old || used.eraseDups != used || !oldIds.all used.contains ||
        ids.any used.contains then
      issues := issues.push (flagRow "F159" "unknownCalculation")
    else replaced := oldIds
  let mut months : Std.TreeSet Nat := {}
  for day in factDays t13 ++ factDays actual ++ factDays approved ++ factDays rotation do
    months := months.insert (day / 100)
  if input.getObj?.isOk then
    for day in factDays (← splitRoster (← rows input "t13")) do
      months := months.insert (day / 100)
  if has j "correction" then
    let prior := ((j.getObjValD "correction").getObjValD "previous").getObjValD "inputs"
    for day in factDays (← splitRoster (← rows prior "t13")) do
      months := months.insert (day / 100)
  return result.mergeObj (resultOf issues) |>.mergeObj (obj [
    ("charges",charges),("affectedMonths",toJson months.toList),("combinationMinutes",toJson minutes),
    ("pieces",toJson pieces),("calculationCurrent",toJson issues.isEmpty),
    ("revoked",toJson (if issues.isEmpty then replaced else if has j "correction" || has j "windows" then [] else ids))])

-- The host supplies the locked journal (or an independently pinned export).
-- Replay the whole chain, including old accruals, before authorizing a write.
def shiftJournal (j : Json) : R Json := do
  let history ← rows j "history"
  let current ← j.getObjVal? "request"
  let mut active := Json.null
  let mut used : List String := []
  let mut versions : List String := []
  let mut documents : List String := []
  let mut day := 0
  for data in history ++ [current], i in [:history.length+1] do
    ensure (!has data "archive" && has data "windows") "externalArchiveOnly"
    if i == history.length && data == history.getLast?.getD Json.null then
      return obj [("matched",toJson true),("replayed",toJson true),("revoked",toJson ([] : List String))]
    let version ← payText data "version"
    ensure (!versions.contains version && (has data "correction" == (i != 0))) "revisionConflict"
    if i != 0 then
      let c := data.getObjValD "correction"
      let doc ← payText c "document"
      ensure (!documents.contains doc && day ≤ (← nat c "date")) "correctionOrder"
      documents := doc :: documents
      day ← nat c "date"
    let proof := obj [("active",active),("used",toJson used)]
    let result ← shiftAudit (data.setObjVal! "archive" proof)
    if i == history.length then return result
    ensure (result.getObjValD "matched" == toJson true) "invalidPriorRun"
    active := data.getObjValD "calculation"
    used := (← field active "ids" (α := List String)) ++ used
    versions := version :: versions
  throw "missingRun"

end Payroll.Domain
