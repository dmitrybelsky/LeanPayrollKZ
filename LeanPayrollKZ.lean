import LeanPayrollKZ.Inventory
import LeanPayrollKZ.LeaveRecovery
import LeanPayrollKZ.ConcurrentLeave
import LeanPayrollKZ.Funds
import LeanPayrollKZ.Family
import LeanPayrollKZ.LeaveBook
import LeanPayrollKZ.Balances
import LeanPayrollKZ.Taxes
import LeanPayrollKZ.Benefits
import LeanPayrollKZ.Shifts
import LeanPayrollKZ.Settlement

namespace Payroll
open Lean

structure MonthResult extends Totals where
  month : Nat
  norm : Nat
  fullNorm : Nat
  opening : Opening
  weightedHalfMinutes : Nat
  overtimePremium : Nat
  slip : Slip
  deriving ToJson

-- All three readings use the same facts and the same unsplit norm.
structure Transition where
  before : Nat
  after : Nat
  old : Nat
  byDate : Nat
  atClose : Nat
  oldPremium : Nat
  byDatePremium : Nat
  atClosePremium : Nat
  premiumDifference : Nat
  approval : Option String
  method : String
  excluded : Nat
  basis? : Option String
  snapshot : Json
  pre : Totals
  post : Totals
  deriving ToJson

theorem transition_order (actual norm pre post : Nat) :
    overtimeMinutes actual norm (pre+post) ≤ overtimeMinutes actual norm post ∧
    overtimeMinutes actual norm post ≤ overtimeMinutes actual norm 0 := by
  unfold overtimeMinutes
  omega

structure PeriodResult extends Totals where
  exitAudit? : Option Json := none
  norm : Nat
  closed : Bool
  overtime : Option Nat
  warnings : List String
  approval? : Option String
  transition? : Option Transition
  months : List MonthResult
  pieces : List Piece
  rotation? : Option Json := none
  deriving ToJson

-- Half-minute weights: ordinary 2, night or special 3, both 6.
def weight (t : Totals) := 2*t.actual + t.night + t.special + 2*t.overlap

theorem weight_decomposition (a n s x : Nat) (h1 : x ≤ n) (h2 : x ≤ s)
    (h3 : n+s ≤ a+x) :
    weight ⟨a,n,0,s,x⟩ = 2*(a+x-n-s) + 3*(n-x) + 3*(s-x) + 6*x := by
  simp only [weight]
  omega

def balance (p : Period) (dates : List Nat) (terms : MonthTerms) : Except String Nat := do
  let days := dates.filter (fun d => d/100 == terms.month)
  let norm := match p.individualNorm? with
    | none => (days.map (fun d => dayNorm d p.week p.hours)).sum
    | some plan => ((plan.days.filter (fun x => x.1 ≤ p.untilDate && x.1/100 == terms.month)).map Prod.snd).sum
  if terms.relief > norm then throw "invalidRelief"
  return norm - terms.relief

def payMonth (p : Period) (terms : MonthTerms) (prev : Opening) (t : Totals)
    (norm overtime : Nat) : Except String MonthResult := do
  let r := rulesFor terms.month true
  if terms.version != r.version then throw "wrongVersion"
  if p.profile != "ordinary-resident" || p.birthYear < r.year - 59 ||
     p.birthYear > r.year - 19 then throw "unsupportedProfile"
  if terms.deduction != "yes" && terms.deduction != "no" then throw "missingApplication"
  if terms.salary < r.mzp then throw "belowMinimum"
  -- The denominator is the full month, even when an accounting period ends early.
  let full := monthNorm terms.month p.week p.hours
  if full == 0 then throw "invalidCalendar"
  let weighted := weight t
  let before := roundRatio (terms.salary * weighted) (2 * full)
  let earned := roundRatio (terms.salary * (weighted + overtime)) (2 * full)
  let gross := (earned : Int) + terms.adjustment
  if gross < 0 then throw "negativeGross"
  let slip ← settle r prev (periodLabel terms.month) p.birthYear norm t.actual gross.toNat
    (terms.deduction == "yes") (p.termination / 100 == terms.month)
  return { toTotals := t, month := terms.month, norm, fullNorm := full, opening := prev,
           weightedHalfMinutes := weighted, overtimePremium := earned - before, slip }

def transitionFor (p : Period) (closed : Bool) (t : Totals) (norm : Nat) (after : Totals)
    (pieces : List Piece) : Except String (Option Transition) := do
  if !closed || p.first ≥ 20260608 || p.untilDate < 20260608 then
    return none
  let post := after.special
  let old := overtimeMinutes t.actual norm 0
  let byDate := overtimeMinutes t.actual norm post
  let atClose := overtimeMinutes t.actual norm t.special
  let some m := p.months.getLast? | throw "monthMismatch"
  let units := weight (totals (pieces.filter (fun x => x.date / 100 == m.month)))
  let denominator := 2 * monthNorm m.month p.week p.hours
  let gross := fun minutes => roundRatio (m.salary * (units + minutes)) denominator
  let premium := fun minutes => gross minutes - gross 0
  let method := (p.overtimeApproval?.bind (·.method?)).getD "byDate"
  let basis := p.overtimeApproval?.bind (·.basis?)
  let snapshot := toJson {p with overtimeApproval? := none}
  let excluded ← match method with
    | "old" => pure 0
    | "byDate" => pure post
    | "atClose" => pure t.special
    | _ => throw "invalidTransitionApproval"
  return some ⟨t.special - post, post, old, byDate, atClose, premium old, premium byDate,
               premium atClose, premium byDate - premium atClose, p.overtimeApproval?.map (·.document),
               method, excluded, basis, snapshot, totals (pieces.filter (·.date < 20260608)), after⟩

def calculatePeriod (p : Period) : Except String PeriodResult := do
  let dates ← p.dates
  let (pieces, shortRest) ← splitShifts p
  let norms ← p.months.mapM (balance p dates)
  let t := totals pieces
  let closed := p.close || p.termination != 0
  -- Article 75(10) applies from 8 June 2026. A period spanning the
  -- amendment still has a single balance. Classify each piece by work date.
  let after := totals (pieces.filter (fun x => x.date ≥ 20260608))
  let post := after.special
  let transition? ← transitionFor p closed t norms.sum after pieces
  let excluded := (transition?.map (·.excluded)).getD post
  if let some a := p.overtimeApproval? then
    -- Legacy approvals bind only totals and can only select the work-date default.
    if a.method?.isSome || a.basis?.isSome || a.snapshot?.isSome then
      let some scenario := transition? | throw "invalidTransitionApproval"
      if a.method?.isNone || (a.basis?.getD "").trim.isEmpty || a.snapshot? != some scenario.snapshot then
        throw "invalidTransitionApproval"
  let repeated := (p.shifts.map (fun s => s.rollbackMinutes?.getD 0)).sum
  let extra := if closed then max repeated (overtimeMinutes t.actual norms.sum excluded) else 0
  if extra + p.priorOvertime > 7200 then throw "annualOvertimeLimit"
  let mut warnings := []
  let disputed := transition?.any (fun scenario => scenario.old != scenario.atClose)
  let early := p.termination != 0 && p.termination < p.last && p.termination < 20230701
  let approval? := p.overtimeApproval?.map (·.document)
  if approval?.isNone then
    if disputed then warnings := "overtimeTransitionReview" :: warnings
    if early then warnings := "earlyTerminationReview" :: warnings
  if shortRest then warnings := "shortRest" :: warnings
  if extra > 120 then warnings := "dailyOvertimeReview" :: warnings
  if extra > 0 && p.months.length > 1 then warnings := "closingRateReview" :: warnings
  let mut prev := p.opening
  let mut months := []
  for (terms, norm) in p.months.zip norms do
    if terms.month % 100 == 1 && terms.month != p.first / 100 then
      prev := ⟨0, 0, 0, 0⟩
    let part := totals (pieces.filter (fun x => x.date/100 == terms.month))
    if terms.month < 202307 && part.actual > norm + 720 && !warnings.contains "monthlyOvertimeReview" then
      warnings := "monthlyOvertimeReview" :: warnings
    let premiumMinutes := (if closed && terms.month == 202402 then repeated else 0) +
      (if terms.month == p.untilDate / 100 then extra - repeated else 0)
    let m ← payMonth p terms prev part norm premiumMinutes
    -- Carry unused allowance only under the old Code.
    prev := carryOpening (rulesFor terms.month true) m.slip.closing
    months := m :: months
  if let some saved := p.overtimeApproval? then
    let premium := (months.map (·.overtimePremium)).sum
    let expected : OvertimeApproval := ⟨saved.document.trim, p.first, p.untilDate, t.actual,
        norms.sum, t.special - post, post, extra, premium, saved.method?, saved.basis?, saved.snapshot?⟩
    if !(early || disputed) || saved.document.isEmpty || saved != expected then
      throw "invalidTransitionApproval"
  let mut rotation? := none
  if let some r := p.rotation? then
    let (summary,flags) ← checkRotation p r pieces norms.sum
    rotation? := some summary
    warnings := flags ++ warnings
  let exitAudit? := if p.termination == 0 then none else
    let relief := (p.months.map (·.relief)).sum
    some (Json.mkObj [("first",toJson p.first), ("through",toJson p.untilDate),
      ("plannedEnd",toJson p.last), ("early",toJson early),
      ("requiresApproval",toJson (early && approval?.isNone)),
      ("calendar",toJson (dates.map (fun d => dayNorm d p.week p.hours)).sum),
      ("individual",toJson (norms.sum+relief)), ("relief",toJson relief),
      ("document",toJson (p.individualNorm?.map (·.document))),
      ("outsideNorm",toJson (p.individualNorm?.map (fun n =>
        ((n.days.filter (fun x => x.1 > p.untilDate)).map Prod.snd).sum))),
      ("norm",toJson norms.sum), ("actual",toJson t.actual),
      ("excluded",toJson excluded), ("overtime",toJson extra),
      ("premium",toJson (months.map (·.overtimePremium)).sum)])
  let exitAudit? := exitAudit?.map fun audit =>
    match rotation? with
    | none => audit
    | some r => (audit.setObjVal! "planned" (r.getObjValD "planned")).setObjVal!
        "outsidePlan" (r.getObjValD "outsidePlan")
  return { toTotals := t, norm := norms.sum, rotation?, closed, exitAudit?,
           overtime := if closed then some extra else none,
           warnings, approval?, transition?, months := months.reverse, pieces }

end Payroll

namespace Payroll
open Lean

structure Close where
  mode : String
  period : Period
  benefits : Benefits
  advances : List (Nat × List (String × Nat))
  deriving FromJson, ToJson

structure TimeSummary where
  closed : Bool
  overtime : Option Nat
  warnings : List String
  approval? : Option String
  transition? : Option Transition
  months : List Json
  deriving ToJson

-- Preserve the time evidence through the final tax calculation, without
-- presenting intermediate gross or ordinary-profile taxes a second time.
def monthEvidence (p : Period) (time : PeriodResult) (m : MonthResult) : Json :=
  let journey := p.rotation?.map fun r =>
    ((r.travel.filter (fun j => j.date/100 == m.month)).map (fun j => j.stop-j.start)).sum
  let evidence := Json.mkObj [("month",toJson m.month), ("scheduled_minutes",toJson m.norm),
    ("worked_minutes",toJson m.actual), ("special",toJson m.special),
    ("night",toJson m.night), ("holiday",toJson m.holiday), ("overlap",toJson m.overlap),
    ("overtimePremium",toJson m.overtimePremium), ("travel",toJson journey),
    ("overtime",toJson (if m.month == p.untilDate/100 then time.overtime else none)),
    ("warnings",toJson time.warnings)]
  match time.transition? with
  | some t => if m.month == p.untilDate / 100 then
      evidence.setObjVal! "transitionDecision" (Json.mkObj [
        ("method",toJson t.method), ("basis",toJson t.basis?),
        ("document",toJson t.approval), ("excluded",toJson t.excluded)])
    else evidence
  | none => evidence

-- Only gross components from the time engine are added to the final assessment.
-- Intermediate tax estimates must not be exposed as another payable settlement.
def closeBenefits (c : Close) : Except String Json := do
  let p := c.period
  let b := c.benefits
  if p.mode != "period" || b.mode != "benefits" || b.basis != "summed" ||
      b.week != p.week || b.hours != p.hours || b.account.isSome then throw "profileMismatch"
  let stops := b.events.filterMap fun e => match e with
    | .termination _ date .. => some date
    | _ => none
  if stops != (if p.termination == 0 then [] else [p.termination]) then throw "terminationMismatch"
  let time ← calculatePeriod p
  let events ← eventResults b
  if let some rotation := p.rotation? then
    let (plan, _) ← splitShifts {p with shifts := rotation.plan, termination := 0}
    for event in b.events do
      let days ← match event with
        | .sick _ _ _ _ _ _ missed => pure missed
        | .leave id start count _ => do
          let span ← leaveSpan start count
          let roster := (b.policyFor id).bind (fun policy => policy.rosters.lookup id)
          pure (roster.getD (span.map fun d => (d,(totals (plan.filter (·.date == d))).actual)))
        | _ => pure []
      for (d,n) in days do
        if d ≤ p.untilDate && ((totals (plan.filter (·.date == d))).actual != n ||
            (n > 0 && !rotation.absences.contains d)) then throw "rotationEventMismatch"
  if b.splitAtTermination? == some true then throw "postTerminationReview"
  if !time.closed then throw "openPeriod"
  if time.warnings.contains "overtimeTransitionReview" then throw "overtimeTransitionReview"
  for e in events do
    if e.start < p.first || e.last > p.untilDate then throw "eventOutsidePeriod"
    if e.kind == "leave" || e.kind == "sick" || e.kind == "injury" then
      if time.pieces.any (fun x => e.start ≤ x.date && x.date ≤ e.last) then
        throw "workedDuringAbsence"
  if time.pieces.any (fun x => b.absences.contains x.date) then throw "workedDuringAbsence"
  if !distinctKeys (c.advances.map Prod.fst) ||
      c.advances.any (fun x => !(p.months.map (·.month)).contains x.1) then
    throw "invalidAdvance"
  let inputs := (time.months.zip p.months).map fun (m,t) =>
    let payments := (c.advances.lookup m.month).getD []
    (⟨m.month, m.slip.gross, t.deduction, payments⟩ : PayInput)
  let account : Account := ⟨p.birthYear,p.opening,inputs⟩
  let pay ← settlements {b with account := some account} events
  let final := (pay.zip time.months).map fun (item,m) =>
    {item with slip := {item.slip with scheduled_minutes := m.norm, worked_minutes := m.actual}}
  let times := time.months.map fun m =>
    ((monthEvidence p time m).setObjVal! "gross" (toJson m.slip.gross)).setObjVal! "minutes" (toJson m.actual)
  let summary : TimeSummary := ⟨time.closed, time.overtime, time.warnings ++ b.reviewFlags, time.approval?, time.transition?, times⟩
  let detail := match time.exitAudit? with
    | none => toJson summary
    | some audit => (toJson summary).setObjVal! "exitAudit" audit
  let result := Json.mkObj [("time",detail), ("events",toJson events)]
  if p.rotation?.isSome && time.warnings.any (fun w => w.startsWith "rotation" ||
      ["planRestReview","shortRest","weeklyRestReview","seaConsentReview","emergencyReview",
        "replacementRestReview"].contains w) then
    return (result.setObjVal! "settlements" (.arr #[])).setObjVal! "previews" (toJson final)
  return withPayments result summary.warnings (toJson final)

end Payroll

namespace Payroll
open Lean

-- Only a closed, re-evaluated source can supply gross. In particular previews
-- are never accepted and intermediate ordinary-profile tax figures are discarded.
private def sourcePay (source : Json) (birth : Nat) (preview : Bool) :
    Except String (List (Json × Bool)) := do
  let (source, book) ← prepareExit source
  let mode := source.getObjValD "mode"
  let mut hired := 0
  let mut termination := 0
  let mut entries := []
  if mode == .str "period" then
    let .ok p := fromJson? (α := Period) source | throw "invalidSource"
    if toJson p != source || p.birthYear != birth then throw "invalidSource"
    let r ← calculatePeriod p
    if !r.closed || (!preview && !r.warnings.isEmpty) then throw "sourceReview"
    termination := p.termination / 100
    entries := r.months.map fun m => (toJson m).setObjVal! "time" (monthEvidence p r m)
  else
    let (result, b) ← if mode == .str "close" then do
        let .ok c := fromJson? (α := Close) source | throw "invalidSource"
        if toJson c != source || c.period.birthYear != birth then throw "invalidSource"
        let r ← closeBenefits c
        if !preview && (r.getObjValD "time").getObjValD "warnings" != .arr #[] then throw "sourceReview"
        pure (r,c.benefits)
      else do
        let .ok b := fromJson? (α := Benefits) source | throw "invalidSource"
        if mode != .str "benefits" || toJson b != source || b.account.map (·.birthYear) != some birth then
          throw "invalidSource"
        pure (← runBenefits b,b)
    if !b.reviewFlags.isEmpty then throw "sourceReview"
    hired := b.hired
    for event in b.events do
      if let .termination _ date .. := event then termination := date / 100
    let .arr rows := result.getObjValD "settlements" | throw "invalidSource"
    entries := rows.toList
    if let .arr times := (result.getObjValD "time").getObjValD "months" then
      if times.size != rows.size then throw "monthMismatch"
      entries := (entries.zip times.toList).map fun (x,t) => x.setObjVal! "time" t
  return entries.map fun x =>
    let label := (x.getObjValD "slip").getObjValD "period"
    let x := if label == .str (periodLabel termination) then
      (book.map (x.setObjVal! "leaveBook" ·)).getD x else x
    (x, label == .str (periodLabel hired) || label == .str (periodLabel termination))

private def runTaxesBase (input : Json) (preview := false) : Except String Json := do
  let mut normalized := input
  let mut paid := []
  let mut evidence := #[]
  if let .ok source := input.getObjVal? "source" then
    let .ok birth := (input.getObjValD "birthYear").getNat? | throw "invalidInput"
    let .arr rows := input.getObjValD "months" | throw "invalidInput"
    let wages ← sourcePay source birth (preview && !(input.getObjVal? "leaveRecovery").isOk)
    if wages.length != rows.size then throw "monthMismatch"
    let mut funded := #[]
    for (x,(entry,changed)) in rows.toList.zip wages do
      let .ok ym := (x.getObjValD "month").getNat? | throw "invalidInput"
      let slip := entry.getObjValD "slip"
      if slip.getObjValD "period" != .str (periodLabel ym) then throw "monthMismatch"
      if (x.getObjVal? "gross").isOk || x.getObjValD "regime" == .str "contract" ||
          x.getObjValD "employmentChange" != .bool changed then throw "sourceConflict"
      funded := funded.push (x.setObjVal! "gross" (slip.getObjValD "gross"))
      evidence := evidence.push (entry.getObjValD "time", entry.getObjValD "leaveBook")
      paid := ((entry.getObjValD "paid").getNat?.toOption.getD 0) :: paid
    normalized := input.setObjVal! "months" (.arr funded)
  else normalized ← supplyContracts input
  let .obj fields := normalized | throw "invalidInput"
  let recovery := (normalized.getObjVal? "leaveRecovery").toOption
  let clean := Json.obj (fields.erase compare "leaveRecovery")
  let .ok q := fromJson? (α := TaxLedger) clean | throw "invalidInput"
  if toJson q != clean then throw "invalidInput"
  let result ← match recovery with
    | none => assessTaxes q paid.reverse
    | some raw => assessLeaveRecovery q paid.reverse raw
  if evidence.isEmpty then return result
  let .arr rows := result.getObjValD "months" | throw "invalidSource"
  let mut enriched := #[]
  for original in rows, (t,book) in evidence do
    let mut row := original
    if book != .null then
      let .arr flags := row.getObjValD "warnings" | throw "invalidSource"
      let .arr more := book.getObjValD "warnings" | throw "invalidSource"
      row := (row.setObjVal! "leaveBook" book).setObjVal! "warnings" (.arr (flags ++ more))
    if t == .null then
      enriched := enriched.push row
    else
      if row.getObjValD "month" != t.getObjValD "month" then throw "monthMismatch"
      let .arr flags := row.getObjValD "warnings" | throw "invalidSource"
      let .arr more := t.getObjValD "warnings" | throw "invalidSource"
      enriched := enriched.push <| (row.setObjVal! "time" t).setObjVal! "warnings" (.arr (flags ++ more))
  return result.setObjVal! "months" (.arr enriched)

-- Price each employment contract first, then use one tax ledger per person.
def runTaxes (input : Json) (preview := false) : Except String Json := do
  let .ok raw := input.getObjVal? "careers" | return ← runTaxesBase input preview
  let .ok careers := fromJson? (α := List Career) raw | throw "invalidCareer"
  if toJson careers != raw || careers.isEmpty || !distinctKeys (careers.map (·.contract)) then
    throw "invalidCareer"
  let .obj fields := input | throw "invalidInput"
  let .arr months := input.getObjValD "months" | throw "invalidInput"
  if (input.getObjVal? "source").isOk then throw "careerSourceConflict"
  if !distinctKeys ((careers.flatMap (·.awards)).map (·.id)) then throw "duplicateCareerAward"
  let plans := (← careers.mapM careerMonths).flatten
  let starts := careers.filterMap (·.changes.head?)
  let hireMonth := if starts.any (·.reason == "opening") then 0 else
    starts.foldl (fun ym t => min ym (t.date/100)) 999912
  let mut enriched := #[]
  let mut staff := #[]
  for m in months do
    if ["gross","contracts","segments","earnings"].any (fun k => (m.getObjVal? k).isOk) then
      throw "careerSourceConflict"
    let .ok ym := (m.getObjValD "month").getNat? | throw "invalidMonth"
    let rows := plans.filter (·.month == ym)
    if rows.isEmpty || careers.any (·.through < ym) then throw "missingCareerMonth"
    if (m.getObjValD "employmentChange") != toJson (ym == hireMonth) then
      throw "careerEmploymentChange"
    staff := staff.push (toJson rows)
    let awards := rows.flatMap (·.awards)
    let base := (rows.map (·.basicPay)).sum
    let once := ((awards.filter (·.kind == "once")).map (·.amount)).sum
    if (m.getObjVal? "payMix").isOk then throw "careerSourceConflict"
    let mix : PayMix := ⟨base,once,String.intercalate ", " (awards.map (·.document))⟩
    let priced := if awards.isEmpty || (rows.map (·.gross)).sum == once then m
                  else m.setObjVal! "payMix" (toJson mix)
    enriched := enriched.push (priced.setObjVal! "contracts" (toJson (rows.flatMap (·.contracts))))
  let q := Json.obj (fields.erase compare "careers")
  let result ← runTaxesBase (q.setObjVal! "months" (.arr enriched)) preview
  let .arr rows := result.getObjValD "months" | throw "invalidInput"
  let pairs := rows.toList.zip staff.toList
  return result.setObjVal! "months" (toJson (pairs.map fun (row,ts) => row.setObjVal! "staff" ts))

end Payroll
