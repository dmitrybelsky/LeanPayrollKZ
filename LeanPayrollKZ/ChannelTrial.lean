import LeanPayrollKZ.Integration
import LeanPayrollKZ.Assurance

namespace Payroll.Domain
open Lean

-- Local normalised views for sites whose native formats are not public.
private def supplement (route : String) (p : Json) : R Unit := do
  let fields : List String × List String ← match route with
    | "epm" => pure (["unit","program","position","grade"],["headcount","gross","employer"])
    | "fiori" => do
      ensure (["kk","ru","en"].contains (← str p "language")) "language"
      pure (["person","language","document"],[])
    | "smartErg" => do
      ensure ((← nat p "gross") == (← nat p "net") + (← nat p "withheld")) "slipAmount"
      pure (["person"],["gross","withheld","net"])
    | "pcc" => do
      ensure ((← str p "status") == "closed") "controlOpen"
      pure (["control","group","status"],[])
    | "jde" | "workday" | "datalake" => do
      let digest ← str p "before"
      ensure (Transport.lowerHex digest && digest == (← str p "after") &&
        (← nat p "rows") > 0) "conversionMismatch"
      pure (["dataset","before","after"],["rows"])
    | _ => throw "unsupportedRoute"
  let (names,numbers) := fields
  ensure ((← p.getObj?).size == names.length + numbers.length) "payloadFields"
  for k in names do discard <| payText p k
  for k in numbers do discard <| nat p k

-- The signed envelope includes the exact payload, routing table and all attempts.
-- No network action is authorised by this evidence check.
private def extraRoutes := ["epm","smartErg","fiori","pcc","jde","workday","datalake"]

private def invalidZero (route : String) (payload : Json) : Bool :=
  ["bus.accounting","sap.finance","meals"].contains route &&
    payload.getObjValD "amount" == toJson 0

def channelRequest (j : Json) : R Json := do
  let route ← payText j "route"
  let items ← rows j "rows"
  ensure (!items.isEmpty) "emptyBatch"
  for item in items do
    let payload := item.getObjValD "payload"
    ensure (!invalidZero route payload) "zeroAmount"
    if extraRoutes.contains route then supplement route payload
  if extraRoutes.contains route then return obj [("deadlines",.arr #[])]
  routeCheck j

def channelStatus (j : Json) : R Json := do
  let state := j.getObjValD "state"
  if state == Json.null then
    return obj [("id",toJson (← payText j "id")),("status",toJson "unknown")]
  ensure (state.getObjValD "version" == j.getObjValD "version" &&
    state.getObjValD "digest" == j.getObjValD "digest" &&
    state.getObjValD "id" == j.getObjValD "id") "conflictingDigest"
  return state

private def trialRow (item spec : Json) (ym : Nat) : R Json := do
  let route ← str item "route"
  ensure ((← nat item "version") > 0 && (← str item "schema") == "kz/1" &&
    (← str spec "schema") == "kz/1") "channelVersion"
  discard <| payText spec "authority"
  let first ← nat item "sent"
  ensure (civilStamp first && first/100 ≥ ym && (← deliveryActive spec first)) "mandate"
  let source ← payText spec "source"
  let recipient ← payText spec "recipient"
  let via ← payText spec "via"
  ensure (source != recipient && (route != "bus.accounting" ||
    (via == "1C:Bus" && ["ZUP","UPP"].contains source && recipient == "Accounting")) &&
    (route != "enbek" || recipient == "ESUTD")) "channelRouting"
  let payload := item.getObjValD "payload"
  if extraRoutes.contains route then
    supplement route payload
    return obj [("deadlines",toJson (#[] : Array Json))]
  if route == "bank" then
    ensure ((← str item "reference") == (← str payload "document")) "bankReference"
  if route == "enbek" then
    ensure ((← nat payload "date") / 100 == ym) "payloadDate"
  return ← routeCheck (spec.mergeObj (obj [("month",toJson ym),("rows",toJson [item])]))

private def checkAttempt (item a : Json) (ym signedOn earliest n : Nat) (previous : String) :
    R (String × Nat × Bool) := do
  let sent ← nat a "sent"
  let atDay ← nat a "at"
  let status ← payText a "status"
  let code ← str a "code"
  ensure ((← nat a "attempt") == n && (← str a "previous") == previous &&
    civilStamp sent && civilStamp atDay && sent/100 ≥ ym && earliest ≤ sent &&
    sent ≤ atDay && atDay ≤ signedOn) "attemptChain"
  ensure (["accepted","rejected","unknown"].contains status &&
    (if status == "rejected" then Transport.nonblank code else code == "")) "channelStatus"
  let route ← str item "route"
  if route == "enbek" then
    ensure (sent ≥ (← nat (item.getObjValD "payload") "date")) "prematureEvent"
  if route == "bank" then
    discard <| signatureCheck (obj [("today",toJson sent),("actor",item.getObjValD "actor"),
      ("evidence",a.getObjValD "signature")])
  return (status,atDay,status == "rejected" && code == "temporary")

-- A source document or a dated personnel fact is stable across retries.
-- Envelope IDs, attempt numbers, amounts and mode of submission are not keys.
private def businessKey (route : String) (p : Json) : R (List String) := do
  let names := match route with
    | "enbek" => ["person","contract","action","date"]
    | "bus.accounting" => ["document","debit","credit"]
    | "bank" | "bank.statement" | "docs.request" | "docs.result" => ["document"]
    | "minhealth" => ["person","certificate"]
    | "education" | "eks" | "smartErg" => ["person"]
    | "hcm.unit" | "warehouse" => ["unit"]
    | "hcm.schedule" | "hcm.attendance" | "hcm.time" | "meals" => ["person","date"]
    | "hcm.absence" => ["person","date","kind"]
    | "sap.center" => ["center"]
    | "sap.order" => ["order"]
    | "sap.vendor" => ["person","contract","date"]
    | "sap.finance" => ["person","document","kind"]
    | "epm" => ["unit","program","position","grade"]
    | "fiori" => ["person","document","language"]
    | "pcc" => ["control","group"]
    | "jde" | "workday" | "datalake" => ["dataset"]
    | _ => []
  ensure (!names.isEmpty) "unsupportedRoute"
  let fields ← names.mapM fun k => do
    if k == "date" then return toString (← nat p k)
    payText p k
  return route :: fields

def channelKeys (j : Json) : R Json := do
  let mut keys := obj []
  let mut seen : Std.HashSet (List String) := {}
  for item in ← rows j "items" do
    let id ← payText item "id"
    let route ← if has j "route" then payText j "route" else payText item "route"
    ensure ((← opt item "schema" "kz/1") == "kz/1") "channelVersion"
    let key ← businessKey route (item.getObjValD "payload")
    ensure (!has keys id && !seen.contains key) "duplicateBusinessEvent"
    seen := seen.insert key
    keys := keys.setObjVal! id (toJson key)
  return keys

def channelTrial (j : Json) : R Json := do
  let src := j.getObjValD "dispatch"
  let resp := j.getObjValD "response"
  let ym ← scopeMonth src
  let signedOn ← nat resp "signedOn"
  ensure (civilStamp signedOn && signedOn/100 ≥ ym && sameScope src resp &&
    (← str resp "purpose") == "exchange" &&
    src.getObjValD "interfaces" == resp.getObjValD "interfaces") "channelScope"
  let interfaces ← indexLines (← rows src "interfaces") ["route"]
  let items ← indexLines (← rows src "items") ["id"]
  let mut answers ← indexLines (← rows resp "answers") ["id"]
  let mut routes : Std.HashSet String := {}
  let mut keys : Std.HashSet (String × String) := {}
  let mut receipts : Std.HashSet String := {}
  let mut signatures : Std.HashSet String := {}
  let mut issues := #[]
  let mut retry := #[]
  let mut unresolved := #[]
  let mut deadlines : Array Json := #[]
  let mut outcomes := #[]
  let mut business : Std.HashSet (List String) := {}
  for (key,item) in items do
    let id ← payText item "id"
    let route ← payText item "route"
    let ref ← payText item "reference"
    let some spec := interfaces[[route]]? | throw "channelMissing"
    let check ← trialRow item spec ym
    let payload := item.getObjValD "payload"
    let identity ← businessKey route payload
    ensure (!business.contains identity) "duplicateBusinessEvent"
    business := business.insert identity
    let zero := invalidZero route payload
    let limit := ((← rows check "deadlines").headD Json.null).getObjValD "due"
    ensure ((← nat item "sent") ≤ signedOn) "futureDispatch"
    deadlines := deadlines ++ (← rows check "deadlines").toArray
    ensure (!keys.contains (route,ref)) "duplicateOperation"
    keys := keys.insert (route,ref)
    routes := routes.insert route
    let mut status := "unknown"
    let mut previous := ""
    let mut atDay := 0
    let mut n := 1
    let mut allowed := false
    let mut reason := ""
    if let some ack := answers[key]? then
      answers := answers.erase key
      ensure (ack.getObjValD "item" == item) "payloadMismatch"
      let history ← rows ack "history"
      ensure (!history.isEmpty) "emptyHistory"
      for a in history do
        ensure (n == 1 || allowed) "retryForbidden"
        ensure ((← payText a "authority") == (← str spec "authority") &&
          (n != 1 || a.getObjValD "sent" == item.getObjValD "sent") &&
          (← deliveryActive spec (← nat a "sent"))) "mandate"
        let (result,day,again) ← checkAttempt item a ym signedOn atDay n previous
        if route == "bank" then
          let sig ← payText (a.getObjValD "signature") "id"
          ensure (!signatures.contains sig) "duplicateSignature"
          signatures := signatures.insert sig
        previous ← payText a "receipt"
        ensure (!receipts.contains previous) "duplicateReceipt"
        receipts := receipts.insert previous
        reason ← str a "code"
        status := result
        allowed := again
        atDay := day
        n := n+1
    let observed := if status == "accepted" then atDay else signedOn
    let late := limit.getNat?.toOption.any (· < observed)
    if late || zero then
      allowed := false
      reason := if zero then "zeroAmount" else "deadlineReview"
      issues := issues.push (obj [("id",toJson id),("code",toJson reason)])
    outcomes := outcomes.push (obj [("id",toJson id),("status",toJson status),("late",toJson late),
      ("code",toJson reason),("attempts",toJson (n-1)),("receipt",toJson previous)])
    if status != "accepted" then
      issues := issues.push (obj [("id",toJson id),("code",toJson status)])
    if status == "unknown" then unresolved := unresolved.push id
    if allowed then
      retry := retry.push (obj [("id",toJson id),("previous",toJson previous),("attempt",toJson n)])
  ensure (answers.isEmpty && !items.isEmpty && routes.size == interfaces.size) "channelCoverage"
  return (resultOf issues).mergeObj (obj [("controlled",toJson true),("retry",toJson retry),
    ("results",toJson outcomes),("unresolved",toJson unresolved),("deadlines",toJson deadlines),
    ("routes",toJson (interfaces.keys.map (·.headD "")))])

private def checkPrior (old current : Json) : R Bool := do
  ensure (old.getObjValD "item" == current.getObjValD "item") "changedOperation"
  let prior ← rows old "history"
  let next ← rows current "history"
  ensure (!prior.isEmpty && next.length ≥ prior.length) "historyRollback"
  if next.take prior.length == prior then return next.length > prior.length
  -- A status enquiry may settle an indeterminate attempt without another send.
  let some last := prior.getLast? | throw "emptyHistory"
  let some settled := next[prior.length-1]? | throw "historyRollback"
  ensure ((← str last "status") == "unknown" && (← str settled "status") != "unknown" &&
    next.take (prior.length-1) == prior.dropLast &&
    ["sent","signature"].all (fun k => last.getObjValD k == settled.getObjValD k) &&
    (← nat settled "at") ≥ (← nat last "at")) "historyConflict"
  return true

def channelEvidence (j : Json) : R Json := do
  let request := j.getObjValD "request"
  let data := request.getObjValD "data"
  let src := data.getObjValD "dispatch"
  let context := j.getObjValD "trust"
  let policy := (context.getObjValD "registry").getObjValD "policy"
  let resp := j.getObjValD "response"
  let pin ← str j "manifest"
  let scope := obj (["organization","month","snapshot","release","revision"].map
    (fun k => (k,src.getObjValD k)))
  ensure (sameScope request src && (← str request "stage") == "P54" &&
    (← str request "evidence") == "export" &&
    context.getObjValD "payload" == data.getObjValD "response" &&
    (policy.getObjValD "approvedInputs").getObjValD "P54" == toJson pin &&
    signedGrant context resp scope "exchange" "gateway" pin) "exchangeAuthority"
  let r ← channelTrial (obj [("dispatch",src),("response",resp)])
  ensure (r.getObjValD "routes" == policy.getObjValD "routes") "routePolicy"
  let mut seen : Std.HashSet String := {}
  let prior ← indexLines (← rows j "prior") ["id"]
  let answers ← indexLines (← rows resp "answers") ["id"]
  let interfaces ← indexLines (← rows src "interfaces") ["route"]
  for (k,old) in prior do
    let route ← str (old.getObjValD "item") "route"
    ensure (old.getObjValD "month" == src.getObjValD "month" &&
      (← nat old "signedOn") ≤ (← nat resp "signedOn") &&
      interfaces[[route]]? == some (old.getObjValD "interface")) "changedRoute"
    let some ack := answers[k]? | throw "missingHistory"
    if !(← checkPrior old ack) then seen := seen.insert (← str old "id")
  let retry ← rows r "retry"
  return r.setObjVal! "retry" (toJson (retry.filter (fun a =>
    !seen.contains ((str a "id").toOption.getD ""))))

end Payroll.Domain
