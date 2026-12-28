import LeanPayrollKZ.FilingEvidence
import LeanPayrollKZ.PersonnelControls
import LeanPayrollKZ.Authority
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
  let date ← nat j "asOf"
  ensure (validDate date)
  let countries ← opt j "countries" ([] : List String)
  let mut holders : Std.HashMap String (List String) := {}
  let mut people : Std.HashMap String (List Json) := {}
  let mut issues := (← numberIssues j) ++ (← caseFileIssues j) ++ (← classificationIssues j)
  for r in active do
    let id ← payText r "person"
    people := people.insert id (r :: people.getD id [])
  let mut former : Std.HashSet String := {}
  for r in ← rows j "archive" do former := former.insert (← payText r "person")
  let persons ← rows j "people"
  for v in persons do
    let id ← payText v "id"
    let contracts := people.getD id []
    if contracts.isEmpty && (!former.contains id ||
        !has (j.getObjValD "personnelPolicy") "requiredFields") then continue
    let add := fun k code => flagRow k code [("person",toJson id),("contract",Json.null)]
    if contracts.length > 1 then
      let mut mains := 0
      for c in contracts do
        if ← opt c "main" false then mains := mains+1
      if mains != 1 then issues := issues.push (add "ZU01" "mainEmployment")
    if has v "iin" then
      let iin := (str v "iin").toOption.getD ""
      if !validIin iin then issues := issues.push (add "ZU04" "invalidIin")
      else holders := holders.insert iin (id :: holders.getD iin [])
    if has v "citizenship" then
      let c := (str v "citizenship").toOption.getD ""
      if c.length != 2 || !c.toList.all Char.isUpper || (!countries.isEmpty && !countries.contains c) then
        issues := issues.push (add "ZU06" "invalidCitizenship")
    if !contracts.isEmpty && has v "identity" then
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
    if (kind == "transfer" && was && !now) || (kind == "exit" && (was || now)) then
      if let some fault ← checkHandover j o then issues := issues.push fault
    liable := if now && kind != "exit" then liable.insert key else liable.erase key
  for a in ← rows j "archive" do
    ensure (orders.any fun o => o.getObjValD "id" == a.getObjValD "exitOrder" &&
      o.getObjValD "kind" == toJson "exit" &&
      ["person","contract"].all (fun k => a.getObjValD k == o.getObjValD k)) "exitOrder"
  return toJson issues

def scopeMonth (s : Json) : R Nat := do
  let m ← nat s "month"
  ensure (validDate (m*100+1) && (← nat s "revision") > 0) "invalidPeriod"
  for k in ["organization","snapshot","release"] do
    let _ ← payText s k
  return m

def indexLines (items : List Json) (keys : List String) :
    R (Std.TreeMap (List String) Json) := do
  let mut ix := ({} : Std.TreeMap (List String) Json)
  for item in items do
    let key ← keys.mapM (payText item)
    ensure (!ix.contains key) "duplicateKey"
    ix := ix.insert key item
  return ix

def resultOf (issues : Array Json) : Json :=
  obj [("matched",toJson issues.isEmpty),("issues",toJson issues)]

def sameScope (a b : Json) : Bool :=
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
  if docs.isEmpty && !(has j "control" && has control "documents" && nonblank control "emptyReason") then
    issues := issues.push (flagRow "V004" "unconfirmedJournal" [])
  if has j "control" && has control "documents" then
    let expected ← indexLines (← rows control "documents") ["id"]
    for key in Std.TreeSet.ofList (expected.keys ++ docs.keys) do
      if expected[key]? != docs[key]? then
        issues := issues.push (flagRow "V004" "journalMismatch" [("document",toJson (key.headD ""))])
  for (id,r) in docs do
    for k in ["organization","snapshot","release","revision"] do
      ensure (!has r k || r.getObjValD k == src.getObjValD k) "documentScope"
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
  let register ← rows j "actual"
  for r in register do
    ensure (r.getObjValD "organization" == source.getObjValD "organization") "registerOrganization"
    discard (payText r "period")
  let actual := register.filter fun r => r.getObjValD "period" == toJson label
  let scope ← snapshotCheck (j.setObjVal! "external" (toJson external) |>.setObjVal! "actual" (toJson actual))
  let mut issues := (← rows scope "issues").toArray
  for r in actual do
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
  let scope := j.getObjValD "scope"
  let trusted := authenticated && signedGrant (j.getObjValD "trust") receipt scope
      "filing" "filingService" ((str j "manifest").toOption.getD "") &&
    ((nat scope "asOf").toOption.getD 0) ≤ ((nat receipt "signedOn").toOption.getD 0)
  let exportScope := (← opt j "evidence" "") == "export"
  let strict := has j "template" || has ((j.getObjValD "trust").getObjValD "registry") "filings"
  let edition := linked && templateVerified j
  let submitted := linked && authenticated && trusted && exportScope && (!strict || edition)
  let accepted := submitted && status == "accepted"
  return obj [("id",toJson id),("linked",toJson linked),("revision",receipt.getObjValD "revision"),
    ("trusted",toJson trusted),("filingVerified",toJson accepted),("status",toJson status),
    ("templateVerified",toJson edition),("submitted",toJson submitted),("accepted",toJson accepted),("authenticated",toJson authenticated)]

-- Combine only verified transport facts with a separately calculated comparison.
def filingOutcome (j : Json) : R Json := do
  let r := j.getObjValD "receipt"
  let yes := fun k => r.getObjValD k == toJson true
  let status ← str j "status"
  let matched := (← opt j "endToEnd" false) && status == "matched"
  let submitted := ["trusted","authenticated","linked","submitted"].all yes
  let accepted := submitted && yes "accepted" && yes "filingVerified"
  let edition := yes "templateVerified"
  let complete := matched && accepted && edition
  return obj [("status",toJson (if !complete && status == "matched" then "review" else status)),
    ("comparisonMatched",toJson matched),("submissionVerified",toJson submitted),
    ("acceptanceVerified",toJson accepted),("templateVerified",toJson edition),
    ("filingVerified",toJson accepted),("endToEnd",toJson complete),
    ("reconciledAndAccepted",toJson complete)]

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
  let mut incomplete := false
  let mut receipts : Std.HashSet String := {}
  let mut credits : Std.HashMap String Nat := {}
  let mut paid := 0
  let mut previous := 0
  for e in ← rows j "events" do
    let eid ← payText e "id"
    let n ← nat e "amount"
    let day ← nat e "date"
    ensure (!seen.contains eid) "duplicateEvent"
    seen := seen.insert eid
    if has e "receipt" then
      let receipt ← payText e "receipt"
      ensure (!receipts.contains receipt) "duplicateExecution"
      receipts := receipts.insert receipt
    ensure (locked && (← str e "statement") == id && n > 0 &&
      validDate day && previous ≤ day && day ≤ date) "eventScope"
    ensure (day ≥ sent) "eventBeforeDispatch"
    for k in ["person","contract","line","channel","organization","revision"] do
      if has original k && !has e k then incomplete := true
    for k in ["person","contract","project","line","organization","revision","channel"] do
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
  if incomplete then issues := issues.push (flagRow "KZ20" "missingPaymentIdentity")
  return (resultOf issues).mergeObj (obj [("paid",toJson paid),("dispatchKnown",toJson (has original "sent")),("debt",toJson (paid-net)),
    ("remaining",toJson (net-paid)),("automaticWithholding",toJson 0)])

-- A closed December payroll may be delivered after the payroll calendar ends.
def deliveryActive (r : Json) (day : Nat) : R Bool := do
  let first ← opt r "start" 20230101
  let last ← opt r "end" 20271231
  ensure (civilStamp first && civilStamp last && first ≤ last) "deliveryWindow"
  if has r "revokedOn" then
    let revoked ← nat r "revokedOn"
    ensure (civilStamp revoked) "revocationDate"
    if day ≥ revoked then return false
  return first ≤ day && day ≤ last && (← opt r "active" true)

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
      ensure (civilStamp sent) "dispatchDate"
      let old := issues.size
      let layout := catalog.getD [← payText item "template"] Json.null
      let auth := mandates.getD [← payText item "authority"] Json.null
      let fields ← field item "fields" (α := List String)
      let required ← opt layout "required" ([] : List String)
      if required.isEmpty || !(← deliveryActive layout sent) ||
          fields.eraseDups != fields || !required.all fields.contains then
        issues := issues.push (flagRow "F033" "invalidLayout" attrs)
      if !["recipient","channel"].all (fun k => item.getObjValD k == auth.getObjValD k) ||
          !(← deliveryActive auth sent) then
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
    let requiredFields := ["recipient","digest","channel","template"] ++
      if controlled then ["authority","sent","fields"] else []
    if !requiredFields.all (fun k => item.getObjValD k == ack.getObjValD k) then
      issues := issues.push (flagRow "V019" "wrongDelivery" attrs)
      continue
    let status ← payText ack "status"
    if status != (if route == "payslip" then "received" else "accepted") then
      issues := issues.push (flagRow "V004" "incomplete" (("status",toJson status)::attrs))
      if status == "retry" then retry := retry.push (key.headD "")
  return ((resultOf issues).setObjVal! "retry" (toJson retry)).setObjVal! "controlled" (toJson controlled)

private def decisionDates := (allDates ++ yearDates 2028).toArray

def signalReview (j : Json) : R Json := do
  let today ← nat j "asOf"
  ensure (civilStamp today)
  let groups ← indexLines (← rows j "groups") ["id"]
  let signals ← indexLines (← rows j "signals") ["id"]
  let decisions ← indexLines (← rows j "decisions") ["id"]
  for key in decisions.keys do ensure (signals.contains key) "orphanDecision"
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
    ensure (civilStamp close && lead ≤ ordinal close) "signalDeadline"
    let some due := decisionDates[ordinal close-lead]? | throw "signalDeadline"
    if let some d := decisions[key]? then
      let expiry ← opt d "until" 20271231
      ensure (civilStamp expiry) "invalidExpiry"
      let same := ["revision","threshold","actual","priority","owner","group","lead",
        "document","snapshot","organization","month","rule","release","base","date",
        "person","contract","department","line","version","expected","finding","paymentDate"].all
        (fun k => s.getObjValD k == d.getObjValD k)
      if same && d.getObjValD "close" == toJson close && today ≤ expiry && (← payText d "author") != owner && nonblank d "reason" &&
        (← str d "action") == "waive" && priority != "P0" then continue
    let info := [("id",s.getObjValD "id"),("owner",toJson owner),("due",toJson due),
      ("overdue",toJson (decide (today > due)))]
    pending := pending.push (obj info)
    if ["P0","P1"].contains priority then issues := issues.push (flagRow "PCC07" "openSignal" info)
  return (resultOf issues).setObjVal! "open" (toJson pending)

end Payroll.Domain
