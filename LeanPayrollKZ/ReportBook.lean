import LeanPayrollKZ.Execution

namespace Payroll.Domain
open Lean

private def columns := ["gross","opv","opvTransferred","ipn","vosms","withheld","net",
  "paid","balance","opvr","oppv","oosms","so","sn","employer"]

private def sumBook (rs : List Json) : R Json := do
  let mut total := obj []
  for k in columns do
    let values : List Int ← rs.mapM (field · k)
    total := total.setObjVal! k (toJson values.sum)
  return total

private def slipOf (r p : Json) : R Json := do
  let gross ← nat r "gross"
  let items ← rows p "items"
  let mut amount := 0
  for item in items do
    ensure (["base","bonus","leave","sick","supplement","other"].contains (← str item "kind")) "earningsKind"
    let _ ← payText item "document"
    let _ ← payText item "account"
    amount := amount + (← nat item "amount")
  ensure (!items.isEmpty && amount == gross) "componentMismatch"
  let transfer ← p.getObjVal? "opvTransfer"
  let _ ← payText transfer "document"
  let sent ← nat transfer "amount"
  let opv ← nat r "opv"
  let held ← nat r "withheld"
  let net : Int ← field r "net"
  let collection := r.getObjValD "collection"
  let mut collected := 0
  let mut orders := #[]
  for order in ← opt collection "orders" ([] : List Json) do
    let taken ← nat order "taken"
    collected := collected + taken
    orders := orders.push (obj [("amount",toJson taken),("document",toJson (← payText order "document"))])
  ensure (collected == (← opt collection "total" 0)) "collectionTotal"
  ensure (held == collected + opv + (← nat r "ipn") + (← nat r "vosms") && net == (gross : Int) - held)
    "deductionDetailRequired"
  let _ ← payText p "name"
  ensure (["admin","other"].contains (← str p "category")) "category"
  let mut slip := obj [("items",toJson items),("opvTransfer",transfer),("opvTransferred",toJson sent),
    ("opvDifference",toJson ((opv : Int) - sent))]
  for k in ["person","department","contract","organization","period"] ++ columns.erase "opvTransferred" do
    slip := slip.setObjVal! k (← r.getObjVal? k)
  for k in ["name","category","funding"] do
    slip := slip.setObjVal! k (toJson (← payText p k))
  slip := slip.setObjVal! "orders" (toJson orders)
  return slip.setObjVal! "warnings" (r.getObjValD "warnings")

private def forms (slips profiles : List Json) (ym : Nat) : R Json := do
  let mut groups : Std.TreeMap (String × String × String) (List Json) := {}
  let mut accounts : Std.TreeMap (String × String × String) Nat := {}
  let mut cards := #[]
  let mut military := #[]
  let mut sick := #[]
  let mut memo := #[]
  let mut roster : Std.HashMap String Json := {}
  for p in profiles do roster := roster.insert (← str p "person") p
  for x in slips do
    let who ← str x "person"
    let name ← str x "name"
    let dep ← str x "department"
    ensure (dep != "*") "reservedDepartment"
    let group := (← str x "category", dep, ← str x "funding")
    groups := groups.insert group (x :: groups.getD group [])
    let some p := roster[who]? | throw "missingProfile"
    let hired ← nat p "hired"
    let m := hired/100%100
    ensure (hired ≥ 19000101 && hired/100 ≤ ym && m ≥ 1 && m ≤ 12 && hired%100 > 0 &&
      hired%100 ≤ ((monthLengths (hired/10000))[m-1]?).getD 0) "hireDate"
    let card := obj [("person",toJson who),("name",toJson name),("department",toJson dep),
      ("title",toJson (← payText p "title")),("hired",toJson hired),("contract",x.getObjValD "contract")]
    cards := cards.push (card.setObjVal! "minutes" (toJson (← nat p "minutes")))
    if (← field p "military" : Bool) then military := military.push card
    for item in ← rows x "items" do
      let a ← nat item "amount"
      let kind ← str item "kind"
      let account ← str item "account"
      let entry := obj [("account",toJson account),("kind",toJson kind),("amount",toJson a),
        ("document",item.getObjValD "document"),("department",toJson dep),("person",toJson who),
        ("funding",x.getObjValD "funding")]
      if kind == "sick" then sick := sick.push entry
      memo := memo.push entry
      for unit in ["*",dep] do
        let k := (if kind == "base" then "base" else "additional",unit,account)
        accounts := accounts.insert k (accounts.getD k 0 + a)
  let totals ← groups.toList.mapM fun ((category,dep,funding),rs) => do
    let t ← sumBook rs
    return ((t.setObjVal! "category" (toJson category)).setObjVal! "department"
      (toJson dep)).setObjVal! "funding" (toJson funding)
  let sums := accounts.toList.map fun ((subgroup,dep,account),amount) =>
    obj [("section",toJson subgroup),("department",toJson dep),("account",toJson account),("amount",toJson amount)]
  return obj [("groups",toJson totals),("accounts",toJson sums),("sick",toJson sick),
    ("military",toJson military),("cards",toJson cards),("memo5",toJson memo)]

-- Payroll subset of form 405. Preserve unsupported amounts for review.
private def memo405 (d : Nat) (total sections : Json) : R Json := do
  let edition := if d < 20240807 then "390" else if d < 20250509 then "474"
    else if d < 20260701 then "187" else "386"
  let mut sick := 0
  for r in ← rows sections "sick" do sick := sick + (← nat r "amount")
  let other := (← nat total "withheld") - (← nat total "opv") -
    (← nat total "ipn") - (← nat total "vosms")
  let mut lines := #[]
  let mut review := #[]
  let entries := [("gross","7010","3241",(← nat total "gross") - sick),
    ("sick","3244","3241",sick),("opv","3241","3142",← nat total "opv"),
    ("ipn","3241","3121",← nat total "ipn"),("vosms","3241","3152",← nat total "vosms"),
    ("other","3241","3242",other),("sn","7040","3122",← nat total "sn"),
    ("so","3122","3141",← nat total "so"),("oosms","7150","3151",← nat total "oosms"),
    ("opvr","7032","3144",← nat total "opvr"),("oppv","7031","3145",← nat total "oppv")]
  for (kind,debit,credit,amount) in entries do
    if amount == 0 then continue
    let row := obj [("kind",toJson kind),("amount",toJson amount)]
    if edition == "390" && ["opvr","oppv"].contains kind then
      review := review.push row
    else
      lines := lines.push ((row.setObjVal! "debit" (toJson debit)).setObjVal! "credit" (toJson credit))
  return obj [("date",toJson d),("edition",toJson edition),("lines",toJson lines),
    ("unmapped",toJson review),("draft",toJson true)]

def reportBook (j : Json) : R Json := do
  let org ← payText j "organization"
  let month ← nat j "month"
  let _ ← payText j "run"
  let version ← nat j "version"
  ensure (validDate (month*100+1) && version > 0) "bookScope"
  let label := toString (month/100) ++ (if month%100 < 10 then "-0" else "-") ++ toString (month%100)
  let mut people : Std.HashMap String Json := {}
  for p in ← rows j "profiles" do
    let key ← payText p "person"
    ensure (!people.contains key) "duplicateProfile"
    people := people.insert key p
  let mut result := #[]
  let mut receipts : Std.HashSet String := {}
  for r in ← rows j "payroll" do
    let key ← payText r "person"
    let some p := people[key]? | throw "missingProfile"
    ensure ((← str r "organization") == org && (← str r "period") == label) "bookScope"
    let warnings : List String ← field r "warnings"
    ensure (warnings.all fun w => ["alimonyTransfer3Days","pendingTransfer"].contains w) "payrollWarning"
    people := people.erase key
    let grounds := obj [("opv",toJson (if month < 202307 then "pension" else "social")),
      ("ipn",toJson "tax"),("vosms",toJson "health")]
    let mut slip := (← slipOf r p).setObjVal! "grounds" grounds
    if has p "execution" then
      let exec := (p.getObjValD "execution").setObjVal! "month" (toJson month)
      let due ← payDeadline exec
      for e in ← rows exec "events" do
        let receipt ← payText e "receipt"
        ensure (!receipts.contains receipt) "duplicateExecution"
        receipts := receipts.insert receipt
      let inputs := ((exec.setObjVal! "net" (r.getObjValD "net")).setObjVal! "paid"
        (r.getObjValD "paid")).setObjVal! "due" due
      let cash ← payExecution inputs
      ensure (!(← rows cash "issues").any fun f => f.getObjValD "rule" == toJson "KZ20")
        "executionMismatch"
      slip := (slip.setObjVal! "paid" (cash.getObjValD "settled")).setObjVal! "balance" (cash.getObjValD "debt")
      slip := slip.setObjVal! "paymentIssues" (cash.getObjValD "issues")
    result := result.push slip
  ensure (people.isEmpty && !result.isEmpty) "profileScope"
  let slips := result.toList.mergeSort fun a b =>
    (str a "name").toOption.getD "" ≤ (str b "name").toOption.getD ""
  let sections ← forms slips (← rows j "profiles") month
  let total ← sumBook slips
  let mut book := sections.setObjVal! "totals" total
  if has j "memoDate" then
    let d ← nat j "memoDate"
    ensure (validDate d && d/100 ≥ month) "memoDate"
    book := book.setObjVal! "form405" (← memo405 d total sections)
  for k in ["organization","month","run","version"] do book := book.setObjVal! k (j.getObjValD k)
  return book.setObjVal! "slips" (toJson slips)


def sameBook (x y : Json) : Bool :=
  ["organization","month","run","version","checksum"].all fun k =>
    has x k && x.getObjValD k == y.getObjValD k

def slipAudit (j : Json) : R Json := do
  let scope ← j.getObjVal? "target"
  for k in ["run","organization","checksum"] do
    let _ ← payText scope k
  ensure (validDate ((← nat scope "month")*100+1) && (← nat scope "version") > 0)
  if !sameBook scope (j.getObjValD "archive") then
    let issue := obj [("rule",toJson "V018"),("code",toJson "archiveMismatch")]
    return obj [("ready",toJson false),("issues",toJson [issue])]
  let expected : List String ← field j "expected"
  ensure (!expected.isEmpty) "emptyScope"
  let mut statuses : Std.HashMap String String := {}
  for r in ← rows j "issued" do
    let who ← payText r "person"
    let status ← str r "status"
    ensure (sameBook scope r && !statuses.contains who &&
      ["generated","published","received"].contains status) "wrongIssue"
    statuses := statuses.insert who status
  let mut people : Std.HashSet String := {}
  let mut issues := #[]
  let mut waiting := #[]
  for who in expected do
    ensure (!who.trim.isEmpty && !people.contains who) "invalidRecipient"
    people := people.insert who
    let status := statuses.getD who "missing"
    statuses := statuses.erase who
    if status == "missing" || status == "generated" then
      issues := issues.push (obj [("person",toJson who),("rule",toJson "V019"),
        ("code",toJson (if status == "missing" then status else "unpublished"))])
    if status == "published" then waiting := waiting.push who
  ensure statuses.isEmpty "wrongIssue"
  return obj [("ready",toJson issues.isEmpty),("issues",toJson issues),("awaitingReceipt",toJson waiting)]


-- Claims come from the trusted adapter, never from the request body.
def gatewayAccess (j : Json) : R Json := do
  let grant ← j.getObjVal? "grant"
  let q ← j.getObjVal? "request"
  let op ← payText q "op"
  let today ← nat j "today"
  let untilDate ← nat grant "until"
  let scopes : List String ← field grant "scopes"
  let org ← payText q "organization"
  let route ← opt q "route" ""
  let permission := if ["send","answer","compare","inbox","status"].contains op then op ++ "/" ++ route else op
  ensure (scopes.contains permission && org == (← str grant "organization") &&
    validDate today && validDate untilDate && today ≤ untilDate && today ≥ (← opt grant "from" 20230101) &&
    !(← opt grant "revoked" false)) "forbidden"
  ensure (validDate ((← nat q "month")*100+1)) "unsupportedMonth"
  if ["read","receive"].contains op then
    ensure ((← payText q "person") == (← payText grant "person")) "forbidden"
  return toJson true

def slipStep (j : Json) : R Json := do
  let q ← j.getObjVal? "request"
  let archive := j.getObjValD "archive"
  let previous := j.getObjValD "previous"
  let op ← str q "op"
  if op == "archive" then
    let _ ← payText q "reason"
    ensure (sameBook q (j.getObjValD "candidate")) "staleApproval"
    ensure ((← nat q "version") == (← opt archive "version" 0) + 1) "invalidVersion"
    return toJson "archived"
  ensure (sameBook q archive) "staleVersion"
  let person ← payText q "person"
  let channel ← payText q "channel"
  ensure (["bot","mobile","email","cabinet","smartErg","fiori"].contains channel) "deliveryChannel"
  let status ← opt previous "status" ""
  if op == "generate" then
    ensure (status == "") "duplicateSlip"
    return toJson "generated"
  ensure (sameBook previous q && previous.getObjValD "person" == toJson person &&
    previous.getObjValD "channel" == toJson channel) "wrongRecipient"
  if op == "publish" then
    ensure (status == "generated") "alreadyPublished"
    return toJson "published"
  ensure (status == "published" || status == "received") "notPublished"
  if op == "read" then
    ensure (["ru","kk","en"].contains (← str q "lang")) "language"
    return toJson status
  ensure (op == "receive" && status == "published" &&
    (← payText q "digest") == (← payText previous "digest")) "invalidReceipt"
  let _ ← payText q "receipt"
  return toJson "received"


-- Uniqueness is enforced again by SQLite in the same write transaction.
def dispatchPolicy (j : Json) : R Json := do
  let kind ← str j "kind"
  if kind == "approval" then
    ensure ((← payText j "approved") == (← payText j "checksum")) "staleApproval"
  else
    ensure (kind == "pay" || kind == "advance")
    if j.getObjValD "previous" != Json.null then
      ensure (kind == "pay" && j.getObjValD "previous" == j.getObjValD "priorAdvance") "existingSalaryOrAdvance"
  return toJson true

def pendingIndexes (j : Json) : R Json := do
  let statuses ← rows j "statuses"
  return toJson (statuses.zipIdx.filterMap fun (s,index) =>
    if s == toJson "pending" then some index else none)

def bookAccess (j : Json) : R Json := do
  let op ← str j "op"
  let target := j.getObjValD "target"
  let current := sameBook target (j.getObjValD "archive")
  if !current && op == "audit" then return toJson "auditMismatch"
  ensure (current || op == "history") "staleVersion"
  if has j "snapshot" then ensure (sameBook target (j.getObjValD "snapshot")) "wrongBook"
  return toJson "load"

end Payroll.Domain
