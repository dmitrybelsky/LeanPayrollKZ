import LeanPayrollKZ.AnnualResidence
import LeanPayrollKZ.AdvanceTax
import LeanPayrollKZ.CashProfiles
import LeanPayrollKZ.WritBank
import LeanPayrollKZ.AverageRegisters
import LeanPayrollKZ.UnifiedFlows
import LeanPayrollKZ.StatementLedger
import LeanPayrollKZ.Comparison
import LeanPayrollKZ.ControlReview

namespace Payroll.Domain.Existing
open Lean

private def money := ["gross","opv","vosms","ipn","net","opvr","oppv","oosms","so","sn",
  "gross_plus_employer","basic_deduction","taxable","withheld","employer","paid","balance"]
private def metrics := money ++ ["scheduled_minutes","worked_minutes"]

private def index (j : Json) (name org : String) : R (Std.TreeMap Key Json) := do
  let mut result := {}
  for r in ← rows j name do
    let k := (← job r,← payText r "period")
    ensure ((← payText r "organization") == org && !result.contains k) ("duplicateOrForeign " ++ name)
    result := result.insert k r
  return result

private def stamp (ym : Nat) := ym/100*12 + ym%100 - 1

private def checkHistory (a : Json) (first : Nat) : R Unit := do
  let h ← rows a "history"
  ensure (h.length == 12) "historyLength"
  for item in h, i in [:12] do
    let ym ← nat item "month"
    ensure (ym%100 > 0 && ym%100 ≤ 12 && stamp ym + 12 == stamp first + i) "historyGap"
    discard (nat item "gross")

def closeBalance (opening net paid : Int) := opening + net - paid

theorem balance_preserved (opening net paid : Int) :
    closeBalance opening net paid + paid = opening + net := by
  unfold closeBalance
  omega

def revisionDelta (old current : Int) := current - old

theorem revision_chain (first second last : Int) :
    first + revisionDelta first second + revisionDelta second last = last := by
  unfold revisionDelta
  omega

theorem revision_replay (x : Int) : revisionDelta x x = 0 := by
  unfold revisionDelta
  omega

private def decisions (scope : Json) (asOf : Nat) : R (Std.TreeMap Key (List Json)) := do
  let mut index : Std.TreeMap Key (List Json) := {}
  let mut seen : Std.HashSet String := {}
  for d in ← opt scope "p1" ([] : List Json) do
    let id ← payText d "id"
    let ym ← nat d "month"
    let on ← nat d "date"
    let k := (← job d,periodLabel ym)
    discard (payText d "reason")
    ensure (!seen.contains id && (← nat d "revision") == (← nat scope "revision") &&
      (← payText d "owner") != (← payText d "controller") && civilStamp on && on ≤ asOf &&
      on/100 ≥ ym && (← nat d "minute") < 1440) "staleDecision"
    seen := seen.insert id
    index := index.insert k (d :: index.getD k [])
  return index

private def paidByKey (events scope : Json) (asOf : Nat) : R (Std.TreeMap Key Int × Std.TreeMap Key Nat) := do
  let approvals ← decisions scope asOf
  let mut ops : Std.HashSet String := {}
  let mut booked : Std.HashMap String (Key × Nat × Nat) := {}
  let mut paid : Std.TreeMap Key Int := {}
  let mut returns : Std.TreeMap Key Nat := {}
  for e in ← rows events "payments" do
    let id ← payText e "id"
    let op ← payText e "operation"
    ensure (!ops.contains op && !booked.contains id) "duplicateOperation"
    ops := ops.insert op
    let ym ← nat e "month"
    let k := (← job e,periodLabel ym)
    let on ← nat e "date"
    let amount ← nat e "amount"
    let kind ← payText e "kind"
    ensure (civilStamp on && on ≤ asOf && on/100 ≥ ym && amount > 0 &&
      (← nat e "minute") < 1440) "paymentScope"
    let time := on*1440 + (← nat e "minute")
    let mut change : Int := amount
    if kind == "return" then
      let ref ← payText e "original"
      let some (prior,date,left) := booked[ref]? | throw "missingPayment"
      let release ← opt (e.getObjValD "cashFx") "originalAmount" amount
      ensure (prior == k && date ≤ time && release ≤ left) "invalidReturn"
      booked := booked.insert ref (prior,date,left-release)
      returns := returns.insert k (returns.getD k 0 + amount)
      change := -change
    else
      ensure (["credit","cash"].contains kind) "paymentKind"
      for d in approvals.getD k [] do beforeExecution d e
    booked := booked.insert id (k,time,if kind == "return" then 0 else amount)
    paid := paid.insert k (paid.getD k 0 + change)
  ensure (approvals.keys.all paid.contains) "unlinkedDecision"
  return (paid,returns)

private def amended (events scope : Json) (asOf : Nat) : R (Std.TreeMap Key Int) := do
  let extra := if has scope "unified" && has events "ipnAdjustments" then 1 else 0
  ensure ((← events.getObj?).size == 2+extra+(if has scope "unified" && has events "fxAdvances" then 1 else 0) && has events "payments" && has events "adjustments") "eventFields"
  let codes ← opt scope "codes" ([] : List Json)
  let mut known : Std.HashSet String := {}
  let mut changes : Std.TreeMap Key Int := {}
  let mut versions : Std.HashMap (Key × String) (Nat × Int × Nat) := {}
  for e in ← rows events "adjustments" do
    let id ← payText e "id"
    let ym ← nat e "origin"
    let k := (← job e,periodLabel ym)
    let code ← payText e "line"
    let key := (k,code)
    let mut count := 0
    for c in codes do
      if (← payText c "line") != code then continue
      let first ← nat c "first"
      let last ← nat c "last"
      ensure (validDate (first*100+1) && validDate (last*100+1) && first ≤ last) "chargeEdition"
      if first ≤ ym && ym ≤ last then
        ensure ((← field c "approved" : Bool) && (← payText c "treatment") == "salary" &&
          (payText c "basis").isOk) "chargeEdition"
        count := count + 1
    ensure (count == 1) "chargeEdition"
    let (revision,old,last) := versions.getD key (0,0,0)
    let date ← nat e "date"
    let current : Int ← field e "value"
    discard (payText e "basis")
    ensure (!known.contains id && (← nat e "revision") == revision+1 &&
      civilStamp date && date/100 ≥ ym && date ≥ last && date ≤ asOf) "adjustmentSequence"
    versions := versions.insert key (revision+1,current,date)
    known := known.insert id
    changes := changes.insert k (changes.getD k 0 + revisionDelta old current)
  return changes

private structure Sheet where
  shares : Std.TreeMap (String × Nat) (List Json) := {}
  traces : Std.TreeMap Key Json := {}
  balances : Std.TreeMap Job Int := {}

private def prepare (flows : Flows) (j scope : Json) (org : String) (months : List Nat) (asOf : Nat) : R Sheet := do
  let mut plan ← index j "schedule" org
  let mut tab ← index j "t13" org
  let mut changes ← amended (j.getObjValD "events") scope asOf
  let mut state : Sheet := {}
  let mut refs : Std.HashSet String := {}
  let mut covered : Std.HashSet Nat := {}
  for a in ← rows scope "assignments" do
    let key ← job a
    let department ← payText a "department"
    let source ← payText a "source"
    discard (payText a "position")
    let order ← payText a "order"
    let first ← nat a "first"
    let last ← nat a "last"
    ensure (months.contains first && months.contains last && first ≤ last &&
      !state.balances.contains key && !refs.contains source) "assignmentScope"
    checkHistory a first
    refs := refs.insert source
    state := {state with balances := state.balances.insert key (← field a "opening")}
    for ym in months do
      if ym < first || ym > last then continue
      let k := (key,periodLabel ym)
      let err := " " ++ source ++ " " ++ periodLabel ym
      let some s := plan[k]? | throw ("missingSchedule" ++ err)
      let some t := tab[k]? | throw ("missingT13" ++ err)
      let salary ← nat s "salary"
      let norm ← nat s "norm"
      let worked ← nat t "worked"
      let shift := flows.shifts[k]?
      if let some sh := shift then
        for term in sh.terms do
          if (← nat term "date") / 100 ≤ ym && ym ≤ (← nat term "through") / 100 then
            ensure (term.getObjValD "salary" == toJson salary &&
              term.getObjValD "position" == a.getObjValD "position") ("shiftTerms" ++ err)
        ensure (flows.norms[k]? == some norm) ("shiftNorm" ++ err)
        ensure (sh.document == (← payText t "document") && sh.minutes == worked &&
          sh.department == department && sh.order == order) ("shiftT13" ++ err)
      ensure ((← payText s "order") == order && (← payText t "department") == department &&
        (← payText s "department") == department && norm > 0 && (worked ≤ norm || shift.isSome) &&
        norm ≤ 44640) ("scheduleScope" ++ err)
      let delta := changes.getD k 0
      let base := match shift with
        | some sh => sh.pay + sh.premium
        | none => roundRatio (salary*worked) norm
      let gross : Int := (base : Int) + delta + flows.benefits.getD k 0
      ensure (gross ≥ 0) ("negativeGross" ++ err)
      let part := obj [("contract",toJson key.2),("department",toJson department),("gross",toJson gross)]
      let trace := obj [("source",toJson source),("order",toJson order),("document",toJson (← payText t "document")),
        ("salary",toJson salary),("adjustment",toJson delta),("scheduled_minutes",toJson norm),("worked_minutes",toJson worked)]
      let mut trace := trace
      if has scope "unified" then
        let components := flows.postings.getD k #[]
        trace := trace.setObjVal! "components" (toJson components)
        if let some details := flows.leaveBalances[k]? then
          trace := trace.setObjVal! "leaveBalances" (toJson details)
        for kind in ["leave","sickness","compensation"] do
          let values := components.toList.filter (fun c => c.getObjValD "kind" == toJson kind)
          let sum := (← values.mapM (fun c => field c "value" (α := Int))).sum
          trace := trace.setObjVal! kind (toJson sum)
        if let some sh := shift then
          trace := trace.mergeObj (obj [("shift",toJson sh.pay),("overtime",toJson sh.premium),
            ("night_minutes",toJson sh.night),("special_minutes",toJson sh.special),
            ("overlap_minutes",toJson sh.overlap),("overtime_minutes",toJson sh.overtime),("pieces",toJson sh.pieces)])
      let id := (key.1,ym)
      state := ⟨state.shares.insert id (part :: state.shares.getD id []), state.traces.insert k trace, state.balances⟩
      covered := covered.insert ym
      plan := plan.erase k
      tab := tab.erase k
      changes := changes.erase k
  ensure (flows.benefits.keys.all state.traces.contains && flows.shifts.keys.all state.traces.contains) "orphanFlow"
  let employees := state.balances
  for ((person,ym),month) in flows.services do
    for (contract,acts) in ← byContract (← rows month "acts") do
      let key := (person,contract)
      let k := (key,periodLabel ym)
      let svc := acts.headD Json.null
      let doc ← payText svc "document"
      ensure (acts.all (fun a => a.getObjValD "department" == svc.getObjValD "department")) "serviceDepartment"
      ensure (months.contains ym && !employees.contains key) "serviceContract"
      let openings := acts.filter (has · "opening")
      if state.balances.contains key then
        ensure openings.isEmpty "duplicateOpening"
      else
        ensure (openings.length == 1) "serviceOpening"
        state := {state with balances := state.balances.insert key (← field (openings.headD Json.null) "opening")}
      let trace := obj [("source",toJson doc),("document",toJson doc),("kind",toJson "service"),
        ("components",toJson (flows.postings.getD k #[])),("scheduled_minutes",toJson 0),("worked_minutes",toJson 0)]
      let id := (person,ym)
      state := {state with traces := state.traces.insert k trace, shares := state.shares.insert id (state.shares.getD id [])}
      covered := covered.insert ym
  ensure (covered.size == months.length && plan.isEmpty && tab.isEmpty && changes.isEmpty) "uncoveredPeriodOrExtraRow"
  return state

-- Payment-month totals include only the opted-in treaty acts. A correction
-- belongs to its decision period, even when it changes a much older act.
private def cashMonths (reports : Array Json) : R Json := do
  let mut months : Std.TreeMap Nat Json := {}
  for ledger in reports do
    for e in ← rows ledger "entries" do
      let ym := (← nat e "date")/100
      let mut line := months.getD ym (obj [("month",toJson ym)])
      for k in ["gross","taxable","ipn","amount","other"] do
        let label := if k == "amount" then "paid" else k
        let old ← opt line label (0 : Int)
        line := line.setObjVal! label (toJson (old+(← field e k (α := Int))))
      if has e "fx" then
        let delta ← field (e.getObjValD "fx") "difference" (α := Int)
        line := line.setObjVal! "fxDifference" (toJson ((← opt line "fxDifference" (0 : Int))+delta))
      let proof := (e.getObjValD "fx").getObjValD "advance"
      if has proof "advanceRef" then
        line := line.setObjVal! "advanceApplied" (toJson ((← opt line "advanceApplied" (0 : Nat))+(← nat proof "amount")))
        line := line.setObjVal! "prepaidIpn" (toJson ((← opt line "prepaidIpn" (0 : Nat))+(← nat proof "prepaidIpn")))
      if has line "advanceApplied" then
        line := line.setObjVal! "directPaid" (toJson ((← field line "paid" (α := Int))-(← nat line "advanceApplied")))
      months := months.insert ym line
  return toJson months.values

private def replay (calculate : Json → Json) (j : Json) : R Json := do
  let first ← nat j "first"
  let last ← nat j "last"
  ensure (first ≥ 2023 && first ≤ last && last ≤ 2027) "invalidYears"
  let stop ← opt j "lastMonth" 12
  ensure (1 ≤ stop && stop ≤ 12) "lastMonth"
  let months := (List.range ((last-first)*12+stop)).map fun i => (first+i/12)*100+i%12+1
  let scope ← j.getObjVal? "scope"
  let org ← payText scope "organization"
  for k in ["base","release","snapshot"] do discard (payText scope k)
  let asOf ← nat scope "asOf"
  ensure (civilStamp asOf && asOf ≥ (last*100+stop)*100 + ((monthLengths last)[stop-1]?).getD 0 && (← nat scope "revision") > 0) "snapshotDate"
  let mut rules : Std.TreeMap Nat Json := {}
  for r in ← rows scope "editions" do
    let year ← nat r "year"
    discard (payText r "basis")
    ensure (first ≤ year && year ≤ last && !rules.contains year && (← field r "approved" : Bool)) "editionScope"
    rules := rules.insert year r
  let j ← prepareCashProfiles j scope asOf
  let flows ← readFlows calculate j scope org asOf
  let sheet ← prepare flows j scope org months asOf
  let mut shares := sheet.shares
  let mut balances := sheet.balances
  let (receipts,returns) ← paidByKey (j.getObjValD "events") scope asOf
  let mut actPayments : Std.TreeMap Key (List Json) := {}
  for e in ← rows (j.getObjValD "events") "payments" do
    let k := (← job e,periodLabel (← nat e "month"))
    if (sheet.traces.getD k Json.null).getObjValD "kind" == toJson "service" then
      actPayments := actPayments.insert k (e :: actPayments.getD k [])
    else ensure (!has e "act") "unknownPaymentAct"
  let mut paid := receipts
  let mut actual := #[]
  let mut warnings := flows.warnings
  let mut cashReports := #[]
  let mut cashDifferences := #[]
  let mut bankOrders := #[]
  let mut sources : Std.TreeMap String OriginalLedger := {}
  let mut people : Std.HashSet String := {}
  let mut totals := obj []
  for profile in ← rows j "profiles" do
    let person ← payText profile "person"
    ensure (!people.contains person) "duplicatePerson"
    people := people.insert person
    let ledger ← profile.getObjVal? "ledger"
    ensure ((← str ledger "mode") == "taxes" && !has ledger "source") "profileMode"
    let mut inputs := #[]
    for m in ← rows ledger "months" do
      let ym ← nat m "month"
      let key := (person,ym)
      let some parts := shares[key]? | throw "missingAssignment"
      let parts ← hazardShares m parts
      let input ← if let some service := flows.services[key]? then serviceInput m service parts else do
        ensure ((← str m "regime") == "company" && !["gross","contracts","services","serviceAct","assignment","targetNet"].any (has m))
          "unsupportedProfile"
        pure (m.setObjVal! "contracts" (toJson parts))
      inputs := inputs.push (input.setObjVal! "matrix" (toJson true))
      shares := shares.erase key
    -- These two keys describe allocations in the file adapter. Keep the
    -- strict tax ledger schema and its independent input validation intact.
    let taxInputs ← inputs.mapM fun m => do
      let mut row := Json.obj ((← m.getObj?).erase compare "hazardBases")
      if let .ok c := m.getObjVal? "collection" then
        row := row.setObjVal! "collection" (Json.obj ((← c.getObj?).erase compare "protected"))
      return row
    let result := calculate (ledger.setObjVal! "months" (toJson taxInputs))
    if has result "error" then throw ("taxes " ++ (← str result "error"))
    let assessed ← rows result "months"
    sources := sources.insert person ⟨ledger.setObjVal! "months" (toJson taxInputs),assessed⟩
    ensure (assessed.length == inputs.size) "taxPeriods"
    for item in assessed, input in inputs do
      let ym ← nat item "month"
      let slip ← item.getObjVal? "slip"
      let version ← payText slip "version"
      let edition := rules.getD (ym/100) Json.null
      ensure (edition.getObjValD "version" == toJson version && (← str slip "period") == periodLabel ym) "editionMismatch"
      for warning in ← rows item "warnings" do
        warnings := warnings.push (obj [("period",toJson (periodLabel ym)),("person",toJson person),("warning",warning)])
      if has item "collection" then
        for o in ← rows (item.getObjValD "collection") "orders" do
          if (← nat o "transferred") > 0 then
            bankOrders := bankOrders.push (o.mergeObj (obj [("person",toJson person),("month",toJson ym)]))
      let allocations ← if let some svc := flows.services[(person,ym)]? then
          serviceRows item svc input (← hazardShares input (sheet.shares.getD (person,ym) []))
        else do
          let ordinary ← rows item "allocations"
          if !has (input.getObjValD "collection") "protected" then pure ordinary
          else
            let before ← ordinary.mapM fun part => do
              let n ← nat part "collected"
              return part.mergeObj (obj [("net",toJson ((← nat part "net")+n)),("collected",toJson 0),
                ("withheld",toJson ((← nat part "withheld")-n))])
            distributeWrits item input before
      for part in allocations do
        let key := (person,← payText part "contract")
        let k := (key,periodLabel ym)
        let some trace := sheet.traces[k]? | throw "unknownAllocation"
        let opening := balances.getD key 0
        let payment := paid.getD k 0
        let acts ← opt part "acts" ([] : List Json)
        let fx := (← acts.mapM (fun a => opt (a.getObjValD "cashTax") "fxDifference" (0 : Int))).sum
        let part := if acts.any (fun a => has (a.getObjValD "cashTax") "fxDifference")
          then part.setObjVal! "fxDifference" (toJson fx) else part
        if has part "fxDifference" then
          totals := totals.setObjVal! "fxDifference" (toJson ((← opt totals "fxDifference" (0 : Int))+fx))
        let balance := closeBalance (opening+fx) (← field part "net") payment
        balances := balances.insert key balance
        paid := paid.erase k
        let line := part.mergeObj trace |>.mergeObj (obj [("person",toJson person),("organization",toJson org),
          ("period",toJson (periodLabel ym)),("version",toJson version),("basis",edition.getObjValD "basis"),
          ("matrix",item.getObjValD "matrix"),("opening",toJson opening),("returned",toJson (returns.getD k 0)),("paid",toJson payment),("balance",toJson balance)])
        let line ← if has scope "unified" then writComponents line item else pure line
        let mut line := line
        if has line "acts" then
          let (settled,pending) ← actCash line (actPayments.getD k []).reverse
          line := settled
          for act in ← rows line "acts" do
            if let .ok ledger := act.getObjVal? "cashTax" then
              let info := obj [("person",toJson person),("period",toJson k.2),("contract",toJson key.2),
                ("act",act.getObjValD "document")]
              cashReports := cashReports.push (info.mergeObj ledger)
              let other := (← nat act "withheld")-(← nat act "ipn")
              let applied ← nat ledger "other"
              if applied > other || ((← nat ledger "remainingGross") == 0 && applied != other) then
                cashDifferences := cashDifferences.push (info.mergeObj (obj [
                  ("field",toJson "other"),("operation",act.getObjValD "document"),("date",act.getObjValD "signedOn"),
                  ("lean",toJson other),("zup",toJson applied),("delta",toJson ((applied : Int)-other))]))
              for diff in ← rows ledger "differences" do
                cashDifferences := cashDifferences.push (info.mergeObj diff)
              for (amount,code) in [("overpayment","overpaidAfterTax"),("refundDue","taxRefundDue"),
                  ("unresolvedReturns","returnedPaymentReview")] do
                if (← nat ledger amount) > 0 then
                  warnings := warnings.push (info.setObjVal! "warning" (toJson code))
              if ← field ledger "deadlineMissed" (α := Bool) then
                warnings := warnings.push (info.setObjVal! "warning" (toJson "certificateDeadlineReview"))
              if (← nat ledger "pendingRelief") > 0 then
                warnings := warnings.push (info.setObjVal! "warning" (toJson "lateCertificateReview"))
          if pending then
            warnings := warnings.push (obj [("person",toJson person),("contract",toJson key.2),
              ("period",toJson k.2),("warning",toJson "unallocatedActPayment")])
        for fieldName in money do
          if fieldName == "balance" then continue
          let n : Int ← field line fieldName
          totals := totals.setObjVal! fieldName (toJson ((← opt totals fieldName (0:Int))+n))
        actual := actual.push line
  ensure (shares.isEmpty && sheet.traces.size == actual.size && paid.isEmpty) "unallocatedRows"
  let opening := sheet.balances.values.sum
  ensure (closeBalance (opening+(← opt totals "fxDifference" (0 : Int))) (← field totals "net") (← field totals "paid") == balances.values.sum)
    "settlementConservation"
  if has scope "unified" then totals := totals.setObjVal! "opening" (toJson opening)
  totals := totals.setObjVal! "closing" (toJson balances.values.sum)
  let result ← zupMatch (obj [("actual",toJson actual),("external",j.getObjValD "external"),
    ("fields",j.getObjValD "fields"),("labels",toJson metrics),("core",toJson metrics),("trip",Json.arr #[])])
  let actDetail ← opt (scope.getObjValD "unified") "actDetail" false
  let result ← if has j "components" then componentCheck actDetail result actual (← rows j "components") else pure result
  let advances ← rows j "advanceLedger"
  let mut income := #[]
  let assessments ← reviseAdvances (scope.getObjValD "unified") advances cashReports asOf
  for a in advances do
    if has a "recognition" then
      let entry := a.getObjValD "recognition"
      let ym := (← nat entry "date") / 100
      if months.contains ym then income := income.push entry
      if has a "assessment" then
        ensure (months.contains ym) "advanceTaxPeriod"
      let late ← rows entry "subsequent"
      let code := if late.isEmpty then "advanceIncomeTaxReview" else "advanceAfterIncomeReview"
      warnings := warnings.push (obj [("person",a.getObjValD "person"),("advance",a.getObjValD "id"),
        ("warning",toJson code)])
    else if has a "expiryReview" || (← nat a "remaining") > 0 || (← nat a "unallocatedIpn") > 0 then
      let deadline ← nat a "deadline"
      let code := if deadline != 0 && asOf ≥ deadline then "advanceDeadlineReview" else "advanceBalanceReview"
      warnings := warnings.push (obj [("person",a.getObjValD "person"),("advance",a.getObjValD "id"),
        ("warning",toJson code)])
  let result := if advances.isEmpty then result else result.setObjVal! "fxAdvances" (toJson advances)
  let result := if income.isEmpty then result else result.setObjVal! "advanceIncome" (toJson income)
  let result ← if assessments.isEmpty then pure result else do
    let partialQuarter := assessments.any fun t =>
      let ym := ((nat t "date").toOption.getD 0)/100
      !months.contains (ym + (3-ym%3)%3)
    let incomplete := partialQuarter || income.size != assessments.size || advances.any (has · "expiryReview")
    let forms ← advanceDeclaration org assessments incomplete
    pure (result.mergeObj (obj [("advanceTax",toJson assessments),("advance200",forms)]))
  let byMonth ← cashMonths cashReports
  let result := if cashReports.isEmpty then result else result.mergeObj (obj [
    ("treatyCash",toJson cashReports),("cashDifferences",toJson cashDifferences),
    ("treatyCashMonths",byMonth)])
  let result := if cashDifferences.isEmpty then result else result.setObjVal! "status" (toJson "different")
  let (result,annualWarnings) ← reconcileYears calculate sources j scope result actual warnings first last stop asOf
  let result ← verifyAverages calculate j scope result
  let (result,remainingWarnings) ← checkBank j scope bankOrders result annualWarnings
  let verdict ← str result "status"
  let status := if verdict == "matched" && !remainingWarnings.isEmpty then "review" else verdict
  let meta := obj (["base","release","snapshot","organization","asOf","revision"].map fun k => (k,scope.getObjValD k))
  let summary := result.mergeObj (obj [("scope",meta),("months",toJson months.length),("people",toJson people.size),
    ("totals",totals),("warnings",toJson remainingWarnings),("status",toJson status),
    ("endToEnd",toJson false),("productionApproved",toJson false)])
  return summary.setObjVal! "rows" (toJson actual)

private def deltaReport (prior current old now : Json) : R (Array Json) := do
  let a := prior.getObjValD "scope"
  let b := current.getObjValD "scope"
  let org ← payText a "organization"
  ensure (["base","organization"].all (fun k => a.getObjValD k == b.getObjValD k) &&
    (← nat b "revision") == (← nat a "revision")+1 && (← nat a "asOf") ≤ (← nat b "asOf") &&
    (← str a "snapshot") != (← str b "snapshot")) "priorScope"
  for k in ["payments","adjustments"] do
    let before ← rows (prior.getObjValD "events") k
    let after ← rows (current.getObjValD "events") k
    ensure (after.take before.length == before) "paymentHistory"
  let before ← opt (prior.getObjValD "events") "ipnAdjustments" ([] : List Json)
  let after ← opt (current.getObjValD "events") "ipnAdjustments" ([] : List Json)
  ensure (after.take before.length == before) "adjustmentHistory"
  let oldAdvances ← opt (prior.getObjValD "events") "fxAdvances" ([] : List Json)
  let newAdvances ← opt (current.getObjValD "events") "fxAdvances" ([] : List Json)
  ensure (newAdvances.take oldAdvances.length == oldAdvances) "advanceHistory"
  checkFlowHistory prior current
  preserveRegisters prior current
  preserveBank prior current
  preserveCashProfiles a b
  let mut previous ← index old "rows" org
  let mut changes := #[]
  for r in ← rows now "rows" do
    let key := (← job r,← payText r "period")
    let some prev := previous[key]? | throw "changedPopulation"
    previous := previous.erase key
    ensure (["source","department"].all (fun k => prev.getObjValD k == r.getObjValD k)) "changedAssignment"
    ensure (["order","document","basis"].all (fun k => prev.getObjValD k == r.getObjValD k)) "changedEvidence"
    for k in metrics do
      let v ← field r k (α := Int)
      let oldValue ← field prev k (α := Int)
      if oldValue != v then
        changes := changes.push (obj [("person",toJson key.1.1),("contract",toJson key.1.2),
          ("period",toJson key.2),("field",toJson k),("old",toJson oldValue),("current",toJson v),
          ("delta",toJson (revisionDelta oldValue v))])
  ensure previous.isEmpty "changedPopulation"
  return changes

-- The quarter adapter has already read and fingerprinted its own files.
-- Compare the independently calculated payroll and actual cash by person.
private def quarters (j result : Json) : R Json := do
  let scope ← j.getObjVal? "scope"
  let mut seen : Std.HashSet String := {}
  let mut reports := #[]
  let mut status ← str result "status"
  let actual ← rows result "rows"
  for packet in ← rows j "quarters" do
    let q ← packet.getObjVal? "scope"
    let tag ← payText q "quarter"
    let day ← nat q "asOf"
    let last := day/100
    ensure (civilStamp day && day ≤ (← nat scope "asOf") && last%100%3 == 0 &&
      tag == toString (last/100) ++ "-Q" ++ toString (last%100/3) && !seen.contains tag &&
      ["organization","base","snapshot","release"].all (fun k => q.getObjValD k == scope.getObjValD k)) "quarterScope"
    seen := seen.insert tag
    let mut failures := #[]
    for ym in [last-2,last-1,last] do
      let month := actual.filter (fun r => r.getObjValD "period" == toJson (periodLabel ym))
      ensure (!month.isEmpty) "quarterPeriod"
      let link ← filingBridge (obj [("organization",scope.getObjValD "organization"),("month",toJson ym),
        ("payroll",toJson month),("balances",toJson month),("contracts",packet.getObjValD "contracts"),
        ("accounts",packet.getObjValD "accounts")])
      if link.getObjValD "matched" != toJson true then
        failures := failures.push (obj [("period",toJson (periodLabel ym)),("issues",link.getObjValD "issues")])
    let matchStatus ← str packet "status"
    if !failures.isEmpty || matchStatus == "different" then status := "different"
    else if status == "matched" then status := "review"
    let info := obj (["manifestSHA256","status","coverage","warnings","quarter"].map fun k => (k,packet.getObjValD k))
    reports := reports.push (info.setObjVal! "differences" (toJson failures))
  return (result.setObjVal! "quarters" (toJson reports)).setObjVal! "status" (toJson status)

def audit (calculate : Json → Json) (j : Json) : R Json := do
  let mut result ← replay calculate j
  if has j "filingRequest" then
    let plan ← organizationPlan result (j.getObjValD "filingRequest") (j.getObjValD "events")
    result := result.setObjVal! "advancePlan" plan
  if has j "prior" then
    let prior := j.getObjValD "prior"
    let old ← replay calculate prior
    result := result.setObjVal! "changes" (toJson (← deltaReport prior j old result))
    result := result.setObjVal! "priorStatus" (old.getObjValD "status")
  if has j "quarters" then result ← quarters j result
  if ← opt j "details" false then return result
  return Json.obj ((← result.getObj?).erase compare "rows")

end Payroll.Domain.Existing
