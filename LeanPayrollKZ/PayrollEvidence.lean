import LeanPayrollKZ.EvidenceRules
import LeanPayrollKZ.Authority
import LeanPayrollKZ.ShiftControls
import LeanPayrollKZ.BenefitRevisions

namespace Payroll.Domain
open Lean

-- Match by agent and person. A transfer changes the posting assignment,
-- never the tax input. Keep the original assignment in the approved copy.
private def taxLedger (calculate : Json → Json) (ledger : Json) : Json := Id.run do
  let .ok months := rows ledger "months" | return Json.null
  let clean := months.map fun m => match m with
    | .obj fields => (Json.obj (fields.erase compare "assignment")).setObjVal! "matrix" (toJson true)
    | _ => m
  return calculate (ledger.setObjVal! "months" (toJson clean))

private def checkMonthProofs (m r entry fact : Json) : R Unit := do
  let ym ← nat m "month"
  let result := r.setObjVal! "controlSource" m
  ensure ((← checkProof entry fact result ym).isEmpty)
  let proofs ← opt entry "proofs" ([] : List Json)
  let mut seen := []
  for p in proofs do
    let doc ← reference p "document"
    let payment ← reference p "payment"
    let kind ← str p "kind"
    let date ← nat p "date"
    ensure (["ipn","opv","opvr","so","sn","vosms","oosms","oppv"].contains payment &&
      ["basic","hazard","relief","residence"].contains kind && !seen.contains (doc,payment,date))
    seen := (doc,payment,date) :: seen
    if kind == "basic" then ensure (provided m "basic" && payment == "ipn")
    if kind == "hazard" then ensure (payment == "oppv" && provided r "oppv")
  let full := ym*100 + ((monthLengths (ym/100))[ym%100-1]?).getD 0
  let covered := fun (kind : String) (doc : Json) (start last : Nat) =>
    proofs.any fun p => p.getObjValD "kind" == toJson kind &&
      p.getObjValD "document" == doc && p.getObjValD "date" == toJson start &&
      ((nat p "end").toOption.getD 0) ≥ last
  if provided m "segments" then
    for segment in ← rows m "segments" do
      if segment.getObjValD "status" != toJson "ordinary" then
        ensure (covered "relief" (segment.getObjValD "evidence")
          (← nat segment "start") (← nat segment "stop"))
  else if m.getObjValD "status" != toJson "ordinary" then
    ensure (covered "relief" (m.getObjValD "evidence") (ym*100+1) full)
  if provided m "crossBorder" then
    let foreign := m.getObjValD "crossBorder"
    ensure (covered "residence" (foreign.getObjValD "taxProof") (ym*100+1) full &&
      covered "relief" (foreign.getObjValD "socialProof") (ym*100+1) full)

private def currentProfile (p control result : Json)
    (facts : List Json) (ym day : Nat) : R Unit := do
  let q := p.getObjValD "ledger"
  let months ← rows q "months"
  let bases ← rows control "bases"
  let actual ← rows (result.getObjValD "calculation") "months"
  ensure (bases.length == actual.length)
  let evidence ← opt control "evidence" ([] : List Json)
  let mut consumed := 0
  for lines in bases, r in actual, m in months do
    ensure (lines == (r.getObjValD "matrix").getObjValD "lines")
    let here := fun (x : Json) => x.getObjValD "month" == m.getObjValD "month"
    let entries := evidence.filter here
    let observed := facts.filter here
    ensure (entries.length ≤ 1 && entries.length == observed.length)
    consumed := consumed + entries.length
    checkMonthProofs m r (entries.headD Json.null) (observed.headD Json.null)
    if has m "matrix" then discard (field m "matrix" (α := Bool))
  ensure (consumed == evidence.length && consumed == facts.length)
  ensure (months.getLast?.map (·.getObjValD "month") == some (toJson ym))
  if (← nat (months.headD Json.null) "month") % 100 == 1 then
    let o := q.getObjValD "opening"
    for k in ["tax","taxable","basic","unused"] do ensure ((← nat o k) == 0)
    if has q "credits" then
      for k in ["preliminary","personal","medical","dependent","carry"] do
        ensure ((← opt (q.getObjValD "credits") k 0) == 0)
  for key in ["decisions","receipts"] do
    for doc in (← opt p key ([] : List Json)) do ensure ((← nat doc "date") ≤ day)

def taxAcceptance (calculate : Json → Json) (j : Json) : R Json := do
  let register := j.getObjValD "register"
  let agent ← reference register "organization"
  let ym ← nat j "month"
  let day ← nat j "asOf"
  ensure (validDate (ym*100+1) && civilStamp day && day/100 > ym) "taxCutoff"
  let mut people : Std.HashMap String Json := {}
  for e in ← rows register "employees" do
    let person ← reference e "person"
    ensure (!people.contains person) "duplicatePerson"
    people := people.insert person (← e.getObjVal? "ledger")
  let mut facts : Std.HashMap String (List Json) := {}
  for f in ← opt j "taxProofs" ([] : List Json) do
    let person ← reference f "person"
    ensure (people.contains person) "taxCoverage"
    facts := facts.insert person (f :: facts.getD person [])
  let mut profiles := #[]
  let controls ← rows j "taxProfiles"
  for c in controls do
    let person ← reference c "person"
    let some ledger := people[person]? | throw "taxCoverage"
    ensure (!has c "ledger" && (← reference c "agent") == agent) "taxAgent"
    people := people.erase person
    let .obj fields := c | throw "invalidProfile"
    let profile := Json.obj ((fields.erase compare "bases").erase compare "evidence")
    profiles := profiles.push (profile.setObjVal! "ledger" ledger)
  ensure (people.isEmpty) "taxCoverage"
  let result ← taxProfiles (taxLedger calculate)
    (obj [("mode",toJson "taxProfiles"),("profiles",toJson profiles)])
  let mut blocked := #[]
  for p in profiles, control in controls, r in ← rows result "results" do
    let observed := facts.getD (← str p "person") []
    if (← field r "blocked" : Bool) || !(currentProfile p control r observed ym day).isOk then
      blocked := blocked.push (p.getObjValD "id")
  return obj [("blocked",toJson blocked)]

private abbrev Postings := Std.TreeMap (List String) Int

private def addPosting (book : Postings) (key : List String) (amount : Int) : R Postings := do
  ensure (!book.contains key) "duplicateBenefitPosting"
  return book.insert key amount

private def leaveKinds := ["leave","sickness","compensation"]

private def postedBenefits (inv : Json) : R Postings := do
  let mut posted : Postings := {}
  for line in ← rows inv "registers" do
    let kind ← reference line "kind"
    if kind == "event" then
      posted ← addPosting posted (← ["person","contract","event"].mapM (reference line))
        (← field line "value")
      continue
    if !leaveKinds.contains kind then continue
    let key ← ["person","contract","order","version"].mapM (reference line)
    posted ← addPosting posted (key ++ [toString (← nat line "origin"),kind]) (← field line "value")
  return posted

-- A revision can change the split between illness and leave without
-- changing gross. Retain the originating month and each signed component.
private def checkOrder (calculate : Json → Json) (entry : Json) (ym day : Nat)
    (employer : String) (book : Postings) : R (Json × Postings × Int) := do
  let q := entry.getObjValD "request"
  ensure ((← str q "mode") == "benefitRevisions")
  let result ← benefitRevisions calculate q
  let person ← reference q "person"
  let order ← reference q "order"
  let expected := entry.getObjValD "expected"
  exactKeys expected ["changes","balances"]
  ensure (["changes","balances"].all (fun k => expected.getObjValD k == result.getObjValD k))
    "benefitRevisionMismatch"
  let mut postings := book
  let mut warnings : List String := []
  let mut latest := 0
  for change in ← rows result "changes" do
    latest ← nat change "date"
    ensure (latest ≤ day) "futureRevision"
    warnings := (warnings ++ (← field change "warnings" : List String)).eraseDups
    for item in ← rows change "items" do
      let origin ← nat item "month"
      if (← str item "employer") != employer || origin != ym then continue
      for kind in leaveKinds do
        let value : Int ← field item kind
        if value == 0 then continue
        postings ← addPosting postings [person,← reference item "contract",order,
          ← reference change "id",toString origin,kind] value
  if !warnings.isEmpty then
    let review := entry.getObjValD "review"
    let date ← nat review "date"
    discard (reference review "document")
    ensure (validDate date && latest ≤ date && date ≤ day &&
      review.getObjValD "warnings" == toJson warnings) "benefitReview"
  let mut balance := 0
  let mut found := false
  for b in ← rows result "balances" do
    if (← str b "employer") != employer then continue
    let due : Int ← field b "balance"
    ensure (due ≥ 0) "overpaymentReview"
    if (← nat b "month") == ym then
      balance := balance + due
      found := true
  ensure found "benefitPeriod"
  return (result,postings,balance)

private abbrev Days := Std.TreeSet (String × String × Nat)
private abbrev Payments := Std.HashMap String Json

private def paymentIndex (controls : Json) (day : Nat) : R Payments := do
  let mut refs : Std.HashSet String := {}
  let mut payments : Payments := {}
  for p in ← rows controls "payments" do
    let id ← reference p "id"
    let bank ← reference p "reference"
    let date ← nat p "date"
    ensure (validDate date && date ≤ day) "paymentDate"
    ensure (!refs.contains bank && !payments.contains id) "paymentReuse"
    refs := refs.insert bank
    let .obj fields := p | throw "paymentMismatch"
    payments := payments.insert id (.obj (fields.erase compare "reference"))
  return payments

private def absent (days : Days) (person contract : String) (date : Nat) : R Days := do
  let key := (person,contract,date)
  ensure (!days.contains key) "workedDuringAbsence"
  return days.insert key

private def leaveDays (result : Json) (employer : String) (days : Days) : R Days := do
  let mut used := days
  let person ← reference result "person"
  for job in ← rows (result.getObjValD "current") "jobs" do
    if (← reference job "employer") != employer then continue
    let contract ← reference job "contract"
    for part in ← rows (job.getObjValD "orderBalance") "parts" do
      for d in (← field part "dates" : List Nat) do
        used ← absent used person contract d
    for part in job :: ((← opt job "chain" ([] : List Json)) ++ [job.getObjValD "replacement"]) do
      for sick in (← opt part "sickness" ([] : List Json)) do
        let start ← nat sick "start"
        let finish ← nat sick "last"
        for d in allDates do
          if start ≤ d && d ≤ finish then used ← absent used person contract d
  return used

private def checkAdvances (source : Json) (person contract employer : String)
    (payments : Payments) : R Payments := do
  let mut left := payments
  let periods ← if has source "account" then do
      let months ← rows (source.getObjValD "account") "months"
      months.mapM fun m => do
        return (← nat m "month",← field m "advances" (α := List (String × Nat)))
    else field source "advances"
  for (month,items) in periods do
    for (id,amount) in items.eraseDups do
      let some p := left[id]? | throw "paymentMismatch"
      let date ← nat p "date"
      ensure (p == obj [("person",toJson person),("contract",toJson contract),
        ("employer",toJson employer),("id",toJson id),("date",toJson date),
        ("month",toJson month),("amount",toJson amount)]) "paymentMismatch"
      left := left.erase id
  return left

-- Replay the actual upstream request of the tax ledger. This includes
-- the first trip cut-off, excluded earnings, bonuses and final settlement.
private def sourceEvidenceFor (calculate : Json → Json) (source expected : Json)
    (person contract : String) (ym : Nat) (book : Postings) (days : Days) :
    R (Postings × Days) := do
  let r := calculate source
  ensure (!has r "error" && !has r "previews" && r == expected &&
    (← opt r "warnings" ([] : List String)).isEmpty &&
    (← opt (r.getObjValD "time") "warnings" ([] : List String)).isEmpty) "benefitSource"
  let period := source.getObjValD "mode" == toJson "period"
  let time := if period then r else r.getObjValD "time"
  let mut used := days
  if has time "months" then
    for m in ← rows time "months" do
      if has m "trip" then
        for (date,n) in (← field (m.getObjValD "trip") "byDate" : List (Nat × Nat)) do
          if n > 0 then used ← absent used person contract date
  if period then
    let some last := (← rows r "months").getLast? | throw "benefitPeriod"
    ensure ((← nat last "month") == ym && (← field r "closed" : Bool)) "benefitPeriod"
    return (book,used)
  let some last := (← rows r "settlements").getLast? | throw "benefitPeriod"
  ensure ((last.getObjValD "slip").getObjValD "period" == toJson (periodLabel ym) &&
    (← nat last "overpaid") == 0) "benefitPeriod"
  let mut postings := book
  for e in ← rows r "events" do
    let id ← reference e "id"
    for line in ← rows e "lines" do
      let amount ← nat line "amount"
      if (← nat line "month") == ym && amount != 0 then
        postings ← addPosting postings [person,contract,id] amount
    if ["leave","sick","injury"].contains (← str e "kind") then
      let start ← nat e "start"
      let finish ← nat e "last"
      for date in allDates do
        if start ≤ date && date ≤ finish then
          used ← absent used person contract date
  return (postings,used)

private def checkFamilies (controls : Json) (people : List String) (day : Nat) : R Nat := do
  let mut keys := []
  for item in ← rows controls "families" do
    let q := item.getObjValD "request"
    let person ← reference item "person"
    let key := (person,← nat q "birth",← nat q "child")
    ensure (people.contains person && !keys.contains key &&
      (← str q "mode") == "familyReview") "familyCoverage"
    keys := key :: keys
    let r ← familyReview q
    ensure (r == item.getObjValD "expected" && r.getObjValD "blocked" == toJson false)
      "familyReview"
    for g in ← rows r "grants" do ensure ((← nat g "date") ≤ day) "familyCutoff"
    for c in ← rows q "care" do
      ensure ((← nat c "paidOn") ≤ day &&
        (← opt (c.getObjValD "revision") "date" 0) ≤ day) "familyCutoff"
  return keys.length

def benefitAcceptance (calculate : Json → Json) (j : Json) : R Json := do
  let inv := j.getObjValD "inventory"
  let controls := inv.getObjValD "benefits"
  let ym ← nat inv "month"
  let day ← nat j "asOf"
  ensure (validDate (ym*100+1) && civilStamp day && day/100 > ym) "benefitCutoff"
  let register := j.getObjValD "register"
  let employer ← reference register "organization"
  let mut book : Postings := {}
  let mut balance : Int := 0
  let mut days := Std.TreeSet.ofList (← workedDates (← rows inv "t13"))
  let mut payments ← paymentIndex controls day
  let employees ← rows register "employees"
  let mut orders : Std.HashSet (String × String) := {}
  for item in ← rows controls "orders" do
    let (result,next,due) ← checkOrder calculate item ym day employer book
    let person ← reference result "person"
    let key := (person,← reference result "order")
    ensure (!orders.contains key && employees.any (fun e => e.getObjValD "person" == toJson person))
      "benefitOwner"
    orders := orders.insert key
    days ← leaveDays result employer days
    for pay in ← rows result "payments" do
      let id ← reference pay "id"
      ensure ((← str pay "employer") == employer &&
        payments[id]? == some (pay.setObjVal! "person" (toJson person))) "paymentMismatch"
      payments := payments.erase id
    book := next
    balance := balance + due
  exactKeys controls ["orders","payments","sources","families"]
  let sources ← rows controls "sources"
  let mut count := 0
  let people ← employees.mapM (reference · "person")
  ensure (!people.isEmpty && people.eraseDups == people) "benefitCoverage"
  for e in employees do
    let person ← reference e "person"
    let contract ← reference e "contract"
    let ledger := e.getObjValD "ledger"
    if has ledger "leaveRecovery" then
      let recovery := ledger.getObjValD "leaveRecovery"
      let mut found := false
      for item in ← rows controls "orders" do
        let q := item.getObjValD "request"
        if q.getObjValD "person" != toJson person then continue
        let last := (← rows q "versions").getLast?.getD Json.null
        if last.getObjValD "request" == recovery.getObjValD "leave" then found := true
      ensure found "recoveryRevision"
    let source := ledger.getObjValD "source"
    let mode := source.getObjValD "mode"
    if ![toJson "close",toJson "benefits"].contains mode &&
        !(mode == toJson "period" && has source "firstTrip") then continue
    let [control] := sources.filter (fun (x : Json) => x.getObjValD "person" == toJson person)
      | throw "benefitCoverage"
    let (next,used) ← sourceEvidenceFor calculate source (control.getObjValD "expected")
      person contract ym book days
    days := used
    book := next
    if mode != toJson "period" then
      payments ← checkAdvances source person contract employer payments
    count := count+1
  ensure (count == sources.length) "benefitCoverage"
  let families ← checkFamilies controls people day
  ensure payments.isEmpty "unmatchedBenefitPayment"
  ensure ((← postedBenefits inv).toList == book.toList) "benefitPosting"
  return obj [("sources",toJson count),("families",toJson families),("postings",toJson book.size),("balance",toJson balance)]

end Payroll.Domain
