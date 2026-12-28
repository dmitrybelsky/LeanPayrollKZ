import LeanPayrollKZ.ExchangeRows
import LeanPayrollKZ.PayPlan

import LeanPayrollKZ.Execution

namespace Payroll.Domain
open Lean

-- No date or gender inference from the digits of an identifier.
private def validIin (s : String) : Bool := Id.run do
  if s.length != 12 || !s.toList.all Char.isDigit || s == "000000000000" then return false
  let ds := s.toList.map (fun c => c.toNat - '0'.toNat)
  let check := fun shift => ((ds.take 11).zipIdx.map fun (n,i) =>
    n * ((i + shift) % 11 + 1)).sum % 11
  let first := check 0
  return (if first == 10 then check 2 else first) == ds.getD 11 10

private def nonblank (v : Json) (k : String) : Bool :=
  (payText v k).isOk

def hrIntegrity (j : Json) : R Json := do
  let active ← rows j "active"
  let archive ← rows j "archive"
  let date ← nat j "asOf"
  ensure (validDate date)
  let countries ← opt j "countries" ([] : List String)
  let mut holders : Std.HashMap String (List String) := {}
  let mut numbers : Std.HashMap String String := {}
  let mut people : Std.HashMap String (List Json) := {}
  let mut issues := #[]
  for r in active do
    let id ← payText r "person"
    people := people.insert id (r :: people.getD id [])
  let former := Std.HashSet.ofList (archive.map fun r => r.getObjValD "person" |>.getStr?.toOption.getD "")
  let mut archivedNumbers : Std.HashMap String (List String) := {}
  let persons ← rows j "people"
  for v in persons do
    let id ← payText v "id"
    if former.contains id && nonblank v "number" then
      let num ← payText v "number"
      archivedNumbers := archivedNumbers.insert num (id :: archivedNumbers.getD num [])
  for v in persons do
    let id ← payText v "id"
    let contracts := people.getD id []
    if contracts.isEmpty then continue
    let add := fun k code => flagRow k code [("person",toJson id),("contract",Json.null)]
    if contracts.length > 1 then
      let mut mains := 0
      for c in contracts do
        if ← opt c "main" false then mains := mains+1
      if mains != 1 then issues := issues.push (add "ZU01" "mainEmployment")
    if has v "number" then
      let number ← payText v "number"
      if let some _ := numbers[number]? then
        issues := issues.push (add "ZU12" "duplicatePersonnelNumber")
      else if (archivedNumbers.getD number []).any (fun old => old != id && !people.contains old) then
        issues := issues.push (add "ZU12" "archivedPersonnelNumber")
      numbers := numbers.insert number id
    if has v "iin" then
      let iin := (str v "iin").toOption.getD ""
      if !validIin iin then issues := issues.push (add "ZU04" "invalidIin")
      else holders := holders.insert iin (id :: holders.getD iin [])
    if has v "citizenship" then
      let c := (str v "citizenship").toOption.getD ""
      if c.length != 2 || !c.toList.all Char.isUpper || (!countries.isEmpty && !countries.contains c) then
        issues := issues.push (add "ZU06" "invalidCitizenship")
    if has v "identity" then
      if !nonblank v "identity" || ((← Staff.optDate v "identityUntil" date) < date) then
        issues := issues.push (add "ZU07" "invalidIdentity")
  for (_,ids) in holders do
    if ids.length > 1 then
      for id in ids do
        issues := issues.push (flagRow "ZU04" "duplicateIin"
          [("person",toJson id),("contract",Json.null)])
  let orders ← rows j "orders"
  -- The personnel adapter passes the dated journal in effective order, including future orders.
  let mut liable : Std.HashSet (String × String) := {}
  for o in orders do
    if (← nat o "date") > date then continue
    let key := (← payText o "person", ← payText o "contract")
    let kind ← str o "kind"
    let was := liable.contains key
    let now ← opt o "material" (kind == "transfer" && was)
    if kind == "transfer" && was && !now && !nonblank o "handover" then
      issues := issues.push (flagRow "ZU23" "handoverRequired"
        [("person",toJson key.1),("contract",toJson key.2),("document",o.getObjValD "id")])
    liable := if now && kind != "exit" then liable.insert key else liable.erase key
  for a in archive do
    let exit := a.getObjValD "exitOrder"
    let some e := orders.find? (fun o => o.getObjValD "id" == exit) | throw "exitOrder"
    if ((← opt a "material" false) || (← opt e "material" false)) && !nonblank e "handover" then
      issues := issues.push (flagRow "ZU23" "handoverRequired"
        [("person",a.getObjValD "person"),("contract",a.getObjValD "contract"),("document",exit)])
  return toJson issues

private def scopeMonth (s : Json) : R Nat := do
  let m ← nat s "month"
  ensure (validDate (m*100+1) && (← nat s "revision") > 0) "invalidPeriod"
  for k in ["organization","snapshot","release"] do
    let _ ← payText s k
  return m

private def indexLines (items : List Json) (keys : List String) :
    R (Std.TreeMap (List String) Json) := do
  let mut ix := ({} : Std.TreeMap (List String) Json)
  for item in items do
    let key ← keys.mapM (payText item)
    ensure (!ix.contains key) "duplicateKey"
    ix := ix.insert key item
  return ix

private def resultOf (issues : Array Json) : Json :=
  obj [("matched",toJson issues.isEmpty),("issues",toJson issues)]

private def sameScope (a b : Json) : Bool :=
  ["organization","month","release","snapshot","revision"].all fun k =>
    a.getObjValD k == b.getObjValD k

def snapshotCheck (j : Json) : R Json := do
  let src := j.getObjValD "source"
  let tgt := j.getObjValD "target"
  let month ← scopeMonth src
  ensure (sameScope src tgt) "scopeMismatch"
  let control := if has j "control" then j.getObjValD "control" else src
  ensure (sameScope src control) "rosterScope"
  let keys := ["person","contract","department"]
  let roster ← indexLines (← rows control "roster") keys
  let actual ← indexLines (← rows j "actual") keys
  let external ← indexLines (← rows j "external") keys
  ensure (!roster.isEmpty) "emptyRoster"
  for line in roster.values ++ external.values ++ actual.values do
    for k in ["organization","snapshot","release","revision","month"] do
      ensure (!has line k || line.getObjValD k == src.getObjValD k) "lineScope"
  let mut issues := #[]
  for k in Std.TreeSet.ofList (roster.keys ++ actual.keys ++ external.keys) do
    let fault := if !roster.contains k then "outsideRoster"
      else if !actual.contains k then (if external.contains k then "missingLean" else "missingBoth")
      else if !external.contains k then "missingSource" else ""
    if fault != "" then issues := issues.push (flagRow "V004" fault (keys.zip (k.map toJson)))
  let docs ← indexLines (← rows src "documents") ["id"]
  for (id,r) in docs do
    let m ← nat r "month"
    ensure (validDate (m*100+1)) "invalidDocumentMonth"
    if m == month && !(← field r "posted" (α := Bool)) && !(← field r "deleted" (α := Bool)) then
      issues := issues.push (flagRow "ZU08" "unposted" [("document",toJson (id.headD ""))])
  return (resultOf issues).setObjVal! "separateRoster" (toJson (has j "control"))

private def compareAmounts (source actual : List Json) (keys metrics : List String)
    (rule : String) : R (Array Json) := do
  let left ← indexLines source keys
  let right ← indexLines actual keys
  let mut issues := #[]
  for k in Std.TreeSet.ofList (left.keys ++ right.keys) do
    let id := keys.zip (k.map toJson)
    let some x := left[k]? | do
      issues := issues.push (flagRow rule "extra" id)
      continue
    let some y := right[k]? | do
      issues := issues.push (flagRow rule "missing" id)
      continue
    for f in metrics do
      let expected ← field x f (α := Int)
      let found ← field y f (α := Int)
      if expected != found then
        issues := issues.push (flagRow rule "difference" (id ++
          [("field",toJson f),("expected",toJson expected),("actual",toJson found),
           ("delta",toJson (found-expected))]))
  return issues

def ledgerCheck (j : Json) : R Json := do
  let source := j.getObjValD "source"
  let m ← scopeMonth source
  let rules := rulesFor m true
  ensure ((← str source "rules") == rules.version) "editionMismatch"
  let label := toString (m/100) ++ (if m%100 < 10 then "-0" else "-") ++ toString (m%100)
  let external ← rows source "payroll"
  for line in external do
    ensure (!has line "period" || line.getObjValD "period" == toJson label) "lineScope"
  let actual := (← rows j "actual").filter fun r => r.getObjValD "period" == toJson label
  let scope ← snapshotCheck (j.setObjVal! "external" (toJson external) |>.setObjVal! "actual" (toJson actual))
  let mut issues := (← rows scope "issues").toArray
  for r in actual do
    ensure (r.getObjValD "organization" == source.getObjValD "organization") "registerOrganization"
    if !(← rows r "warnings").isEmpty then
      issues := issues.push (flagRow "KZ01" "reviewPayroll" [("person",r.getObjValD "person")])
  let metrics := ["gross","opv","vosms","basic_deduction","taxable","ipn","net",
    "opvr","oppv","oosms","so","sn","gross_plus_employer"]
  let diff ← compareAmounts external actual ["person","contract","department"] metrics "F144"
  return (resultOf (issues ++ diff)).mergeObj (obj [("period",toJson label),
    ("separateRoster",scope.getObjValD "separateRoster"),
    ("version",toJson rules.version),("mrp",toJson rules.mrp),("mzp",toJson rules.mzp),
    ("opvrPermille",toJson rules.opvrPermille),("rows",toJson actual.length)])

def filingReceipt (j : Json) : R Json := do
  let receipt := j.getObjValD "receipt"
  let status ← payText receipt "status"
  let id ← payText receipt "id"
  ensure (["accepted","rejected","pending"].contains status) "receiptStatus"
  let hashes := j.getObjValD "artifacts"
  let linked := has hashes "declaration" &&
    ["scope","manifest","artifacts"].all (fun k => has j k && j.getObjValD k == receipt.getObjValD k)
  let authenticated ← opt j "authenticated" false
  let exportScope := (← opt j "evidence" "") == "export"
  return obj [("id",toJson id),("linked",toJson linked),
    ("filingVerified",toJson (linked && authenticated && exportScope && status == "accepted")),("status",toJson status),
    ("accepted",toJson (linked && status == "accepted")),("authenticated",toJson authenticated)]

def statementCheck (j : Json) : R Json := do
  let date ← nat j "date"
  let s := j.getObjValD "statement"
  let locked := has j "frozen"
  let original := if locked then j.getObjValD "frozen" else s
  let policy ← str j "policy"
  ensure (validDate date && validDate ((← nat original "month")*100+1) &&
    ["strict","debt"].contains policy) "statementScope"
  let mut issues := #[]
  let id ← payText original "id"
  for k in ["person","contract","project"] do discard (payText original k)
  let amount ← nat original "amount"
  let net ← nat j "net"
  ensure (amount > 0) "emptyStatement"
  if locked then
    if original != s then issues := issues.push (flagRow "ZU22" "immutableStatement")
  else
    if !(← projectActive (← rows j "projects") (← payText s "project") date) then
      issues := issues.push (flagRow "ZU25" "inactiveProject")
    if amount > net then issues := issues.push (flagRow "ZU20" "excessStatement")
  -- Older statements have only an accrual month. Preserve the distinction in the result.
  let sent ← opt original "sent" ((← nat original "month")*100+1)
  ensure (validDate sent && (!has original "sent" || sent ≤ date)) "invalidDispatch"
  let mut seen : Std.HashSet String := {}
  let mut credits : Std.HashMap String Nat := {}
  let mut paid := 0
  let mut previous := 0
  for e in ← rows j "events" do
    let eid ← payText e "id"
    let n ← nat e "amount"
    let day ← nat e "date"
    ensure (!seen.contains eid) "duplicateEvent"
    seen := seen.insert eid
    ensure (locked && (← str e "statement") == id && n > 0 &&
      validDate day && previous ≤ day && day ≤ date) "eventScope"
    ensure (day ≥ sent) "eventBeforeDispatch"
    for k in ["person","contract","project","line","organization","revision"] do
      ensure (!has e k || (has original k && e.getObjValD k == original.getObjValD k)) "eventIdentity"
    previous := day
    match ← str e "kind" with
    | "credit" =>
      ensure (paid+n ≤ amount) "excessCredit"
      credits := credits.insert eid n
      paid := paid+n
    | "return" =>
      let ref ← payText e "reference"
      let available := credits.getD ref 0
      ensure (available ≥ n) "excessReturn"
      credits := credits.insert ref (available-n)
      paid := paid-n
    | _ => throw "eventKind"
  if paid > net && (policy == "strict" || !nonblank j "basis") then
    issues := issues.push (flagRow "ZU21" "belowPaid")
  if locked && amount > net && paid < amount && !nonblank j "cancellation" then
    issues := issues.push (flagRow "V031" "cancelUnsettled")
  return (resultOf issues).mergeObj (obj [("paid",toJson paid),("dispatchKnown",toJson (has original "sent")),("debt",toJson (paid-net)),
    ("remaining",toJson (net-paid)),("automaticWithholding",toJson 0)])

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

def shiftAudit (j : Json) : R Json := do
  let plan ← splitRoster (← rows j "approved")
  let fact ← splitRoster (← rows j "t13")
  let absences ← splitRoster (← rows j "absences") true
  let contracts ← indexLines (← opt j "contracts" ([] : List Json)) ["person","contract"]
  let cuts ← field j "periodEnds" (α := List Nat)
  ensure (!plan.isEmpty && !cuts.isEmpty && cuts.all validDate &&
    cuts == (cuts.eraseDups.mergeSort (· ≤ ·))) "periodScope"
  let mut issues := #[]
  let pinned := has j "approvedPeriodEnds"
  if (← opt j "approvedPeriodEnds" cuts) != cuts then
    issues := issues.push (flagRow "PCC02" "periodChanged")
  let mut pieces := #[]
  let mut worked : Std.HashMap (String × Nat) (List WorkSpan) := {}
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
      for (x,y,other) in prior do
        let start := max a x
        let stopAt := min b y
        if other != contract && start < stopAt then
          let peer := ("otherContract",toJson other)::key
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
      worked := worked.insert (person,d) ((a,b,contract)::prior)
      if (absences.getD k []).any (fun (x,y,_) => x < b && a < y) then
        issues := issues.push (flagRow "V048" "absenceOverlap" key)
      let night := nightMinutes a b + (b - max a 1440)
      pieces := pieces.push (obj (key ++ [("periodEnd",toJson stop),("start",toJson a),
        ("stop",toJson b),("minutes",toJson (b-a)),("night",toJson night),
        ("rollbackMinutes",toJson (b - max a 1440)),
        ("holidayMinutes",toJson (if holiday d then b-a else 0)),
        ("holidayNight",toJson (if holiday d then night else 0))]))
  return ((resultOf issues).setObjVal! "pieces" (toJson pieces)).setObjVal!
    "periodsPinned" (toJson pinned)

def deliveryCheck (j : Json) : R Json := do
  let src := j.getObjValD "dispatch"
  let resp := j.getObjValD "response"
  let _ ← scopeMonth src
  let route ← payText src "route"
  ensure (["organization","month","snapshot","revision","release","route"].all
    (fun k => src.getObjValD k == resp.getObjValD k)) "deliveryScope"
  let items ← indexLines (← rows src "items") ["id"]
  let answers ← indexLines (← rows resp "answers") ["id"]
  let templates ← field src "templates" (α := List String)
  ensure (!items.isEmpty && !templates.isEmpty && templates.eraseDups == templates) "emptyDispatch"
  let controlled := has src "catalog" || has src "mandates"
  let catalog ← indexLines (← opt src "catalog" ([] : List Json)) ["id"]
  let mandates ← indexLines (← opt src "mandates" ([] : List Json)) ["id"]
  let mut receipts : Std.HashSet String := {}
  let mut issues := #[]
  let mut retry := #[]
  for key in Std.TreeSet.ofList (items.keys ++ answers.keys) do
    let attrs := [("id",toJson (key.headD ""))]
    let some item := items[key]? | throw "unsolicitedAnswer"
    for f in ["channel","recipient"] do discard (payText item f)
    ensure (Transport.lowerHex (← payText item "digest") &&
      templates.contains (← payText item "template")) "invalidTemplate"
    if controlled then
      let sent ← nat item "sent"
      ensure (validDate sent) "dispatchDate"
      let old := issues.size
      let layout := catalog.getD [← payText item "template"] Json.null
      let auth := mandates.getD [← payText item "authority"] Json.null
      let fields ← field item "fields" (α := List String)
      let required ← opt layout "required" ([] : List String)
      if required.isEmpty || !(← paymentActive layout sent) ||
          fields.eraseDups != fields || !required.all fields.contains then
        issues := issues.push (flagRow "F033" "invalidLayout" attrs)
      if !["recipient","channel"].all (fun k => item.getObjValD k == auth.getObjValD k) ||
          !(← paymentActive auth sent) || !(← opt auth "active" true) then
        issues := issues.push (flagRow "V019" "invalidMandate" attrs)
      if old != issues.size then continue
    let attempt ← opt item "attempt" (1 : Nat)
    ensure (attempt > 0) "invalidAttempt"
    let some ack := answers[key]? | do
      issues := issues.push (flagRow "V004" "missingAnswer" attrs)
      continue
    let receipt ← payText ack "receipt"
    ensure (!receipts.contains receipt) "reusedReceipt"
    receipts := receipts.insert receipt
    if attempt != (← opt ack "attempt" (1 : Nat)) then
      issues := issues.push (flagRow "V004" "staleAttempt" attrs)
      continue
    if !["recipient","digest","channel","template"].all (fun k => item.getObjValD k == ack.getObjValD k) then
      issues := issues.push (flagRow "V019" "wrongDelivery" attrs)
      continue
    let status ← payText ack "status"
    if status != (if route == "payslip" then "received" else "accepted") then
      issues := issues.push (flagRow "V004" "incomplete" (("status",toJson status)::attrs))
      if status == "retry" then retry := retry.push (key.headD "")
  return ((resultOf issues).setObjVal! "retry" (toJson retry)).setObjVal! "controlled" (toJson controlled)

def signalReview (j : Json) : R Json := do
  let today ← nat j "asOf"
  ensure (validDate today)
  let groups ← indexLines (← rows j "groups") ["id"]
  let signals ← indexLines (← rows j "signals") ["id"]
  let decisions ← indexLines (← rows j "decisions") ["id"]
  let mut pending := #[]
  let mut issues := #[]
  for (key,s) in signals do
    let owner ← payText s "owner"
    let priority ← payText s "priority"
    discard (payText s "document")
    discard (nat s "threshold")
    ensure (["P0","P1","P2","P3"].contains priority && (← nat s "revision") > 0) "signalScope"
    let some g := groups[[← payText s "group"]]? | throw "unknownGroup"
    let close ← nat g "close"
    let lead ← nat s "lead"
    ensure (validDate close && lead ≤ ordinal close) "signalDeadline"
    let due := allDates.getD (ordinal close-lead) close
    if let some d := decisions[key]? then
      let expiry ← opt d "until" 20271231
      ensure (validDate expiry) "invalidExpiry"
      let same := ["revision","threshold","actual","priority","owner","group","lead",
        "document","snapshot","organization","month","rule"].all
        (fun k => s.getObjValD k == d.getObjValD k)
      if same && d.getObjValD "close" == toJson close && today ≤ expiry && (← payText d "author") != owner && nonblank d "reason" &&
        (← str d "action") == "waive" && priority != "P0" then continue
    let info := [("id",s.getObjValD "id"),("owner",toJson owner),("due",toJson due),
      ("overdue",toJson (decide (today > due)))]
    pending := pending.push (obj info)
    if ["P0","P1"].contains priority then issues := issues.push (flagRow "PCC07" "openSignal" info)
  return (resultOf issues).setObjVal! "open" (toJson pending)

private def acceptedReport (stage : String) (m r : Json) : R Bool := do
  if stage == "P49" then
    let ym ← nat m "month"
    let q := toString (ym / 100) ++ "-Q" ++ toString ((ym % 100 - 1) / 3 + 1)
    let receipt := r.getObjValD "receipt"
    let scope := r.getObjValD "scope"
    return (← opt r "quarter" "") == q &&
      ["organization","snapshot","release"].all (fun k => scope.getObjValD k == m.getObjValD k) &&
      ["linked","accepted","authenticated"].all (fun k => receipt.getObjValD k == toJson true) &&
      (← opt r "endToEnd" false) && (← opt r "evidence" "") == "export" &&
      (← opt r "filingVerified" false) && (← opt r "warnings" ([] : List Json)).isEmpty
  if !(← rows r "issues").isEmpty then return false
  if ["P53","P54"].contains stage && !(← opt r "controlled" false) then return false
  if stage == "P47" && !(← opt r "separateRoster" false) then return false
  let key := match stage with
    | "P46" => "ready"
    | "P52" => "reconciled"
    | "P55" => "costMatched"
    | _ => "matched"
  return (← opt r key false)

-- Host verifies the signature and file digests and replays the actual pilot archive.
-- This decision only concerns the submitted evidence; never issue a live authorization.
def acceptanceGate (j : Json) : R Json := do
  let m := j.getObjValD "manifest"
  let ym ← scopeMonth m
  let a := j.getObjValD "approval"
  let profile ← payText m "profile"
  ensure (["company","institution"].contains profile && sameScope m a &&
    (← payText a "manifest") == (← payText j "pin") &&
    (← payText a "author") != (← payText a "reviewer")) "approvalScope"
  let replay := j.getObjValD "replay"
  let restored ← field replay "reproduced" (α := Bool)
  let mut blocked := #[]
  let mut missing := #[]
  let stages := ["P46","P47","P48","P49","P50","P51","P52","P53","P54","P57"] ++
    if profile == "institution" then ["P55"] else []
  let scope := replay.getObjValD "scope"
  let refs ← field replay "references" (α := List String)
  let proofs := m.getObjValD "proofs"
  let hashes := refs.eraseDups.filterMap fun ref => (str proofs ref).toOption
  let complete := !refs.isEmpty && hashes.all Transport.lowerHex &&
    hashes.eraseDups.length == refs.eraseDups.length
  if !complete || !sameScope scope m || scope.getObjValD "evidence" != toJson "export" ||
      !restored || !(← field replay "eligible" (α := Bool)) ||
      (← nat replay "lastMonth") != ym || (← field replay "organizations" (α := List String)).eraseDups !=
        [← payText m "organization"] then
    blocked := blocked.push "P45"
  let reports := j.getObjValD "reports"
  for k in stages do
    if !has reports k then
      missing := missing.push k
      continue
    let entry := reports.getObjValD k
    ensure (sameScope m entry && (← payText entry "stage") == k) "reportScope"
    if !(← acceptedReport k m (entry.getObjValD "result")) then blocked := blocked.push k
  return obj [("matched",toJson (missing.isEmpty && blocked.isEmpty)),("restored",toJson restored),
    ("notApplicable",toJson (if profile == "company" && has reports "P55" then ["P55"] else [])),
    ("blocked",toJson blocked),("missing",toJson missing),("productionApproved",toJson false)]

end Payroll.Domain
