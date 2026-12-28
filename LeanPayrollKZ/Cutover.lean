import LeanPayrollKZ.Execution

namespace Payroll.Domain
open Lean


def anomalyPilot (j : Json) : R Json := do
  let checkKeys (x : Json) (ks : List String) : R Unit :=
    match x.getObj? with
    | .error _ => throw "objectExpected"
    | .ok o => ensure (o.size == ks.length && ks.all (has x)) "invalidKeys"
  checkKeys j ["month", "cases"]
  let month ← nat j "month"
  ensure (validDate (month*100+1)) "invalidMonth"
  let caseRows ← rows j "cases"
  ensure (!caseRows.isEmpty) "emptyCases"
  let data ← caseRows.mapM fun c => do
    checkKeys c ["id", "actual", "history", "outcome", "reason"]
    let id ← payText c "id"
    let actual ← nat c "actual"
    let history ← (field c "history" : R (List Nat))
    let outcome ← str c "outcome"
    let reason ← str c "reason"
    ensure (outcome == "confirmed" || outcome == "explained" || outcome == "open") "invalidOutcome"
    ensure (outcome == "open" || !reason.trim.isEmpty) "reasonRequired"
    pure (id, actual, history, outcome, reason)
  let mut ids : Std.HashSet String := {}
  for (id,_,_,_,_) in data do
    ensure (!ids.contains id) "duplicateSignal"
    ids := ids.insert id
  let assessed := data.map fun (id, actual, history, outcome, reason) =>
    let ordered := history.mergeSort (fun a b => a ≤ b)
    let median := ordered.getD ((ordered.length - 1) / 2) 0
    let distance := if actual ≥ median then actual - median else median - actual
    let score := if median == 0 then 0 else distance * 10000 / median
    (id, score, reason, outcome, history.length < 3 || median == 0)
  let ranked := (assessed.filter fun (_, _, _, _, bad) => !bad).mergeSort
    (fun (id₁, score₁, _m, _, _) (id₂, score₂, _n, _, _) =>
      if score₁ != score₂ then score₁ ≥ score₂
      else id₁ ≤ id₂)
  let insufficient := assessed.filterMap fun (id, _, _, _, bad) =>
    if bad then some id else none
  let rankingJson := ranked.map fun (id, score, reason, outcome, _) =>
    obj [("id", toJson id), ("scoreBP", toJson score),
      ("outcome", toJson outcome), ("reason", toJson reason), ("regularChecks", toJson true)]
  let top := ranked.take 20
  let confirmed := (top.filter fun (_, _, _, outcome, _) => outcome == "confirmed").length
  let explained := (top.filter fun (_, _, _, outcome, _) => outcome == "explained").length
  let openCount := (top.filter fun (_, _, _, outcome, _) => outcome == "open").length
  let quality := obj [("confirmed", toJson confirmed), ("closed", toJson (confirmed + explained)),
    ("open", toJson openCount)]
  let allClosed := (ranked.filter (fun r => r.2.2.2.1 != "open")).length
  let allConfirmed := (ranked.filter (fun r => r.2.2.2.1 == "confirmed")).length
  let population := obj [("closed",toJson allClosed),("confirmed",toJson allConfirmed),
    ("open",toJson (ranked.length-allClosed)),("confirmedBP",if allClosed == 0 then Json.null
      else toJson (roundRatio (10000*allConfirmed) allClosed))]
  pure (obj [("population",population),("ranking", toJson rankingJson), ("insufficient", toJson insufficient),
    ("quality", quality), ("automaticDecision", toJson false), ("regularChecks", toJson true)])


private def pilotValues (items : List Json) : R (Std.TreeMap (List String) Int) := do
  let mut values : Std.TreeMap (List String) Int := {}
  for r in items do
    let k ← ["person","contract","kind"].mapM (payText r)
    ensure (!values.contains k) "duplicateParallelRow"
    values := values.insert k (← field r "amount")
  ensure (!values.isEmpty) "emptyParallelRun"
  return values

private def evidenced (j : Json) (name : String) : Bool :=
  match str j name with
  | .ok v => !v.trim.isEmpty
  | _ => false

def parallelRun (j : Json) : R Json := do
  let d ← nat j "asOf"
  ensure (validDate d) "asOf"
  let mut ids : Std.HashSet String := {}
  let mut areas := #[]
  let mut complete := true
  for a in ← rows j "areas" do
    let id ← payText a "id"
    let owner ← payText a "owner"
    ensure (!ids.contains id) "duplicateArea"
    ids := ids.insert id
    let mut streak := 0
    let mut prev := 0
    let mut diffs := #[]
    let mut docs : Std.HashSet String := {}
    let mut sources := none
    for p in ← rows a "periods" do
      let m ← nat p "month"
      ensure (validDate (m*100+1) && prev < m && anniversary (m*100+1) 1 ≤ d) "parallelPeriod"
      let pair := (← payText p "source",← payText p "target")
      ensure (pair.1.toLower != pair.2.toLower) "sameSource"
      if sources != some pair || anniversary (prev*100+1) 1 != m*100+1 then streak := 0
      sources := some pair
      prev := m
      for key in ["sourceDoc","targetDoc"] do
        let doc ← payText p key
        ensure (!docs.contains doc) "snapshotReplay"
        docs := docs.insert doc
      let old := diffs.size
      let x ← pilotValues (← rows p "legacy")
      let y ← pilotValues (← rows p "trial")
      for k in Std.TreeSet.ofList (x.keys ++ y.keys) do
        if x[k]? != y[k]? then
          diffs := diffs.push (obj [("month",toJson m),("key",toJson k),("legacy",toJson x[k]?),
            ("trial",toJson y[k]?),("rule",toJson "F061")])
      if (← payText p "law") != (← payText p "targetLaw") then
        diffs := diffs.push (flagRow "F183" "lawMismatch" [("month",toJson m)])
      if (← nat p "critical") > 0 then
        diffs := diffs.push (flagRow "F061" "critical" [("month",toJson m)])
      streak := if old == diffs.size then streak+1 else 0
    let eligible := streak ≥ 2 && evidenced a "training" && evidenced a "decision" &&
      anniversary (prev*100+1) 1 / 100 == d/100
    complete := complete && eligible
    areas := areas.push (obj [("id",toJson id),("owner",toJson owner),("clean",toJson streak),
      ("differences",toJson diffs),("eligible",toJson eligible)])
  ensure (!areas.isEmpty) "emptyAreas"
  return obj [("areas",toJson areas),("eligible",toJson complete)]


def trialWindow (j : Json) : R Json := do
  let a ← nat j "start"
  let b ← nat j "asOf"
  let week ← nat j "week"
  ensure (validDate a && validDate b && a ≤ b && validSchedule week 40) "trialDates"
  let mut reset := 0
  for failure in ← rows j "incidents" do
    let date ← nat failure "date"
    let kind ← str failure "kind"
    ensure (validDate date && a ≤ date && date ≤ b &&
      ["critical","outage","other"].contains kind) "incident"
    if kind != "other" then reset := max reset date
  let days := allDates.filter fun d => a ≤ d && reset < d && d ≤ b && dayNorm d week 40 > 0
  let missing := ["report","exchange","act"].filter fun k => !evidenced j k
  return obj [("cleanDays",toJson days.length),("reset",toJson reset),("missing",toJson missing),
    ("eligible",toJson (days.length ≥ 20 && missing.isEmpty))]


private def ustSupported (v : String) : Bool := Id.run do
  let [version,build] := v.splitOn "b" | return false
  let [a,b,c] := version.splitOn "." | return false
  let some parts := [a,b,c,build].mapM String.toNat? | return false
  return compare parts [5,2,45,11] != .lt

def pilotPolicy (j : Json) : R Json := do
  let projects ← field j "projects" (α := List String)
  ensure (!projects.isEmpty && projects.eraseDups == projects && projects.all
    (["B","C","K","E","I","N","UPP","UST","SAP","Oracle","DOS","local"].contains)) "projectScope"
  let hasProject := projects.contains
  let mut issues := #[]
  let versions := [("B","3.0"),("C","3.1"),("K","3.1.2")].filter fun x => hasProject x.1
  ensure (versions.length ≤ 1) "incompatibleProjects"
  for (p,v) in versions do
    if (← opt j "sourceVersion" "") != "2.0" || (← opt j "targetVersion" "") != v ||
      (p == "C" && (← opt j "openingDate" 0) != 20250101) then issues := issues.push "F055"
  if (← opt j "survey" "") != "site" || (← opt j "migration" "") != "site" then issues := issues.push "F057"
  let remote ← field j "remote" (α := Bool)
  if hasProject "N" && remote then issues := issues.push "F147"
  if remote && !hasProject "N" && !evidenced j "remoteAuthority" then issues := issues.push "F142"
  if (hasProject "I" && (← opt j "academicHours" 0) < 16) ||
     (hasProject "E" && !["accountants","hrPayroll","practicalExam"].all (evidenced j)) then
    issues := issues.push "F063"
  if hasProject "UPP" then
    let sources := j.getObjValD "sources"
    let ops : List Json ← opt j "operations" []
    let mut ids : Std.HashSet (String × String) := {}
    let mut kinds : Std.HashSet String := {}
    let mut bad := ops.isEmpty
    for op in ops do
      let k := (← payText op "kind",← payText op "id")
      let origin ← payText op "origin"
      if ids.contains k || (← str op "channel") != "bus" || sources.getObjValD k.1 != toJson origin then bad := true
      ids := ids.insert k
      kinds := kinds.insert k.1
    if kinds.size != (← sources.getObj?).size then bad := true
    if bad then issues := issues.push "F058"
  let mut late : Bool := (← opt j "warrantyDays" 0) < 90
  for t in ← rows j "tickets" do
    let p ← str t "priority"
    ensure (["critical","other"].contains p) "ticketPriority"
    if (← nat t "workingMinutes") > (if p == "critical" then 120 else 480) then late := true
  if late then issues := issues.push "F148"
  if hasProject "UST" && !ustSupported (← opt j "ust" "") then issues := issues.push "F151"
  if hasProject "Oracle" && (← opt j "closingHours" 0) != 24 then issues := issues.push "F167"
  if hasProject "SAP" then
    let links : List String ← opt j "interfaces" []
    if !["JDE EnterpriseOne","Workday","DataLake"].all links.contains then issues := issues.push "F184"
    let cycles : List String ← opt j "cycles" []
    if cycles.eraseDups != cycles || cycles.length < 5 || cycles.head? != some "test" ||
        !cycles.contains "rehearsal" || cycles.getLast? != some "production" then issues := issues.push "F185"
  return obj [("violations",toJson issues)]


-- A reference is declarative evidence. Its signature and the external system are not authenticated here.
private def pilotDocs : List (String × List String) :=
  [("F057",["survey","siteProtocol"]),("F063",["instructions","training"]),
   ("F064",["server","client"]),("F126",["policy","settings"]),
   ("F127",["earnings","deductions","printTemplates"]),("F128",["extensions","updateTest"]),
   ("F140",["tariffImport","webinar"]),("F142",["environment","copyDisposition"]),
   ("F146",["backup","rollback","newOperations"]),("F148",["warranty","firstCalculation","firstClose"]),
   ("F149",["formulas","average","balances","accounts","claims","indexation","form200"]),
   ("F180",["continuity","settlementClose"]),("F181",["history","rotation","payrollRegression"]),
   ("F182",["structure","time","payroll","pcc"]),("F186",["keyUsers","stabilization","handover"])]

def pilotAudit (j : Json) : R Json := do
  let policy ← j.getObjVal? "policy"
  let checks ← pilotPolicy policy
  let areas ← rows j "areas"
  let ids ← areas.mapM (fun a => payText a "id")
  let scope ← field j "expectedAreas" (α := List String)
  ensure (scope.length == ids.length && ids.all scope.contains) "areaScope"
  let mut violations ← rows checks "violations"
  for area in areas do
    let mut org := ""
    for p in ← rows area "periods" do
      let src ← opt p "sourceOrganization" ""
      if org.isEmpty then org := src
      if src.trim.isEmpty || src != org || src != (← opt p "targetOrganization" "") then
        violations := toJson "organizationMismatch" :: violations
      let year := (← nat p "month") / 100
      if !supportedYear year || (← str p "law") != "KZ-" ++ toString year then
        violations := toJson "F183" :: violations
  let parallel ← parallelRun j
  let window ← trialWindow ((← j.getObjVal? "window").setObjVal! "asOf" (j.getObjValD "asOf"))
  let projects ← rows policy "projects"
  if projects.contains (toJson "SAP") then
    let cycles ← field policy "cycles" (α := List String)
    let results ← opt policy "cycleResults" ([] : List Json)
    let mut docs : Std.HashSet String := {}
    for name in cycles, proof in results do
      let doc ← payText proof "document"
      if (← str proof "cycle") == name && (← str proof "result") == "passed" then
        docs := docs.insert doc
    if results.length != cycles.length || docs.size != cycles.length then
      violations := toJson "F185" :: violations
  let evidence := j.getObjValD "evidence"
  let mut missing := obj []
  let mut required := pilotDocs
  if projects.contains (toJson "DOS") then required := ("F130",["dbf","encodingTest","accountsImport"])::required
  if projects.contains (toJson "UST") then required := ("F151",["installation","upgrade","support"])::required
  if projects.contains (toJson "SAP") then required := ("F184",["jdeTest","workdayTest","lakeTest"])::required
  if projects.contains (toJson "Oracle") then required := ("F167",["onCall"])::required
  for (code,fields) in required do
    let pending := fields.filter fun k => !evidenced evidence k
    if !pending.isEmpty then missing := missing.setObjVal! code (toJson pending)
  let refs := (required.flatMap Prod.snd).filterMap fun k => (str evidence k).toOption
  if refs.eraseDups.length != refs.length then violations := toJson "duplicateEvidence" :: violations
  let ok := violations.isEmpty && (← missing.getObj?).size == 0 &&
    (← field parallel "eligible" : Bool) && (← field window "eligible" : Bool)
  return obj [("eligible",toJson ok),("missing",missing),("window",window),("parallel",parallel),
    ("violations",toJson violations),("productionApproved",toJson false)]

end Payroll.Domain
