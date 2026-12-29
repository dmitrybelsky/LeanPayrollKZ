import LeanPayrollKZ.Settlement
import LeanPayrollKZ.ResidenceRules
import LeanPayrollKZ.SocialTotal
import LeanPayrollKZ.FilingWindow

namespace Payroll.Domain.Mixed
open Lean

-- Each metric has one monetary basis. Order matches the eight r142 checks.
private structure Metric where
  script : Nat
  line : String
  oldCol : String
  newCol : String

private def metrics : List Metric := [
  ⟨128,"200.01.007","AB","X"⟩, ⟨168,"200.00.002","AD","Z"⟩,
  ⟨219,"200.00.011","AE","AA"⟩, ⟨244,"200.00.005","AJ","AF"⟩,
  ⟨336,"200.00.001","AC","Y"⟩, ⟨553,"200.01.001","P","O"⟩,
  ⟨607,"200.00.008","AI","AE"⟩, ⟨652,"200.00.010","AL","AH"⟩]

private structure Entry where
  person : String
  category : String
  form : String
  month : Nat
  origin : String
  values : Array Int
  deriving ToJson

private def entry (o : Json) (i : Nat) (origin : String) (values : Array Int) : R Entry := do
  return ⟨← str o "person", ← str o "category", ← str o "form", i, origin, values⟩

private def ordinaryBase (r : Json) (ym : Nat) : R Nat := do
  let rules := rulesFor ym true
  return snBase ((← nat r "gross") - (← nat r "opv") - (← nat r "vosms")) rules.mrp false

-- Read obligations and cash independently of the declaration totals.
-- In Q4 the employee annex is annual, but this bridge is always quarterly.
private def collect (j : Json) (year : Nat) (months : List String) :
    R (Array Entry × List String) := do
  let obligations := (← rows j "obligations").toArray
  let mut items := #[]
  let mut issues := []
  for o in obligations do
    let m ← str o "period"
    if has o "opening" || !months.contains m then continue
    let t := o.getObjValD "terms"
    let r := o.getObjValD "row"
    let border := t.getObjValD "crossBorder"
    let status := obj [("tax",toJson (← opt border "tax" "resident")),
      ("citizenship",toJson (← opt border "citizenship" "KZ"))]
    let route ← annexCode (obj [("year",toJson year),("status",status)])
    if route != o.getObjValD "form" then issues := "sourceRoute"::issues
    if (← str t "regime") != "company" && (← str t "regime") != "contract" ||
        has t "sector" || has o "unallocated" then issues := "specialScope"::issues
    let base ← if year == 2025 && (← str t "regime") == "company" then
        ordinaryBase r (← nat t "month") else pure 0
    items := items.push (← entry o (months.idxOf m) ("accrual:" ++ m)
      #[0,0,← field r "vosms",← field r "sn",0,← field r "gross",
        Int.ofNat (← checkedSocialTotal r),← field r "oosms", Int.ofNat base])
  for e in ← rows j "events" do
    let m := monthKey ((← nat e "date")/100)
    if !months.contains m then continue
    let some o := obligations[← nat e "source"]? | throw "missingObligation"
    if has o "unallocated" || !["ipn","paidIncome","opv"].all (has e) then
      issues := "missingAllocation"::issues
    let k : Int := if (← str e "kind") == "return" then -1 else 1
    items := items.push (← entry o (months.idxOf m) ("cash:" ++ (← str e "id"))
      #[k*(← opt e "paidIncome" (0:Int)), k*(← opt e "opv" (0:Int)),0,0,
        k*(← opt e "ipn" (0:Int)),0,0,0,0])
  for a in ← opt j "advanceEntries" ([] : List Json) do
    let m := monthKey ((← nat a "date")/100)
    ensure (months.contains m && a.getObjValD "incomeCode" == toJson "1050") "advanceQuarterMismatch"
    let gross : Int ← field a "correctedIncome"
    let paid := if (← str (a.getObjValD "placement") "cash") == "reported" then 0 else gross
    items := items.push ⟨← str a "person","1050","200.02",months.idxOf m,
      "advance:" ++ (← str a "advance"), #[paid,0,0,0,← field a "correctedIpn",gross,0,0,0]⟩
  return (items, issues.eraseDups)

def control (request : Json) : R Json := do
  let j := request.getObjValD "ledger"
  let year ← nat j "year"
  ensure (year == 2025 || year == 2026) "mixedYear"
  let months : List String ← field j "months"
  ensure (months.length == 3) "invalidQuarter"
  let (items,missing) ← collect j year months
  let mut issues := missing
  let actual := request.getObjValD "amounts"
  let people ← rows request "people"
  for row in people do
    if row.getObjValD "branch" == toJson true then issues := "branchAllocation"::issues
    if year == 2025 && row.getObjValD "incomeCode" == toJson "1050" &&
        row.getObjValD "status" != toJson "2" then issues := "advanceStatus"::issues
  if (← opt request "unresolved" false) then issues := "unresolvedRules"::issues
  let errors ← rows request "errors"
  let mut checks := #[]
  let mut explained := #[]
  let mut mismatch := false
  let active := if year == 2025 && has actual "200.01.016" then
      metrics ++ [⟨421,"200.01.016","AG","AC"⟩] else metrics
  for metric in active, idx in [:active.length] do
    let col := if year == 2025 then metric.oldCol else metric.newCol
    let mut raw : Array Int := #[0,0,0]
    let mut foreign : Std.TreeMap (String × String) Int := {}
    let mut outside : Int := 0
    for x in items do
      let n := x.values[idx]!
      raw := raw.set! x.month (raw[x.month]! + n)
      if x.form == "200.02" then
        let key := (x.person,x.category)
        foreign := foreign.insert key (foreign.getD key 0 + n)
      else outside := outside + n
    let expected := raw.map (roundSigned · 100)
    let total := expected.toList.sum
    let expected02 := (foreign.toList.map fun x => roundSigned x.2 100).sum
    let mut annex : Int := 0
    for row in people do
      if (← opt row "branch" false) && ![128,553,421].contains metric.script then continue
      annex := annex + (← opt row col (0:Int))
    let values : List Int ← opt actual metric.line ([] : List Int)
    let reported := values.getLast?.getD 0
    let balanced := values == expected.toList ++ [total] && annex == expected02
    if !balanced then mismatch := true
    let gap := total - expected02 - roundSigned outside 100
    let target := "field_" ++ metric.line.replace "." "_" ++ "_4"
    let found := errors.any fun e =>
      e.getObjValD "rule" == toJson "SONO" && e.getObjValD "message" == toJson "263765" &&
      e.getObjValD "id" == toJson metric.script && ((str e "target").toOption.getD "").endsWith target
    if year == 2025 && found && balanced && reported != annex && issues.isEmpty &&
        (outside != 0 || gap != 0) then
      explained := explained.push metric.script
    checks := checks.push (obj [("line",toJson metric.line),("column",toJson col),
      ("id",if year == 2025 then toJson metric.script else Json.null),
      ("reported",toJson reported),("expected",toJson total),("monthsTiyn",toJson raw),
      ("annex02",toJson annex),("expected02",toJson expected02),
      ("outside02",toJson (roundSigned outside 100)),("outsideTiyn",toJson outside),
      ("rounding",toJson gap),("residual",toJson (reported-annex-roundSigned outside 100-gap)),
      ("balanced",toJson balanced)])
  let unexplained := errors.filter fun e => !explained.any (fun i => e.getObjValD "id" == toJson i)
  let status := if mismatch then "different" else if !issues.isEmpty || !unexplained.isEmpty then "review" else "balanced"
  return obj [("status",toJson status),("checks",toJson checks),("explained",toJson explained),
    ("unexplained",toJson unexplained),("issues",toJson issues),("sources",toJson items)]

-- Additional money fields of ordinary 2025–26 returns. Apply only when the
-- payroll supplies a single unmodified wage basis. Never infer a base by
-- dividing a rounded fund payment by its rate.
def supplement (j : Json) : R Json := do
  let year ← nat j "year"
  ensure ([2025,2026].contains year) "mixedYear"
  let months : List String ← field j "months"
  ensure (months.length == 3) "invalidQuarter"
  let mut monthly : Array (Array Nat) := Array.replicate 3 (Array.replicate 7 0)
  let mut owners : Std.TreeMap String (Nat × Nat × Nat) := {}
  let mut resident02 : Std.TreeMap String (Nat × Nat × Nat × Nat) := {}
  let mut wages := 0
  for o in ← rows j "obligations" do
    let label ← str o "period"
    if has o "opening" || !label.startsWith (toString year ++ "-") then continue
    let t := o.getObjValD "terms"
    let r := o.getObjValD "row"
    let gross ← nat r "gross"
    if (← str t "regime") != "company" || (← str t "status") != "ordinary" ||
        has r "services" || has t "sector" || (← nat r "oppv") != 0 ||
        (← opt r "expenses" ([] : List Json)) != [] || (← nat t "gross") != gross then
      return obj []
    let ym ← nat t "month"
    let rules := rulesFor ym true
    let base ← ordinaryBase r ym
    let tax ← payment rules (base * (if rules.legacy then 110 else 60)) 1000
    let health ← nat r "vosms"
    let social ← nat r "so"
    if tax - (if rules.legacy then social else 0) != (← nat r "sn") then return obj []
    let person ← str o "person"
    let (v,x,y) := owners.getD person (0,0,0)
    owners := owners.insert person (v+health,x+base,y+tax)
    if !months.contains label then continue
    if year == 2025 && o.getObjValD "form" == toJson "200.02" &&
        (t.getObjValD "crossBorder").getObjValD "tax" == toJson "resident" then
      let (a,b,c,z) := resident02.getD person (0,0,0,0)
      resident02 := resident02.insert person (a+health,b+base,c+tax,z+(← nat r "basic_deduction"))
    wages := wages + gross
    let pension := if (← nat r "opv") == 0 then 0 else capBase gross (50*rules.mzp)
    let employer := if (← nat r "opvr") == 0 then 0 else max rules.mzp (capBase gross (50*rules.mzp))
    let osms := capBase gross ((if rules.legacy then 10 else 40)*rules.mzp)
    let vosms := capBase gross ((if rules.legacy then 10 else 20)*rules.mzp)
    let amounts := #[pension,0,employer,base,gross,if (← nat r "oosms") == 0 then 0 else osms,
        if health == 0 then 0 else vosms]
    let idx := months.idxOf label
    monthly := monthly.set! idx (monthly[idx]!.zipWith (· + ·) amounts)
  let mut extra := obj [("200.01.001.A",toJson (roundRatio wages 100)),
    ("200.01.001.B",toJson 0),("200.01.001.C",toJson 0),("200.01.001.D",toJson 0)]
  for code in ["009","010","011","016","017","019","020"], i in [:7] do
    let ms := monthly.map (fun a => roundRatio a[i]! 100)
    extra := extra.setObjVal! ("200.01." ++ code) (toJson (ms.push ms.toList.sum))
  let (paid, income, assessed) := if year == 2025 then ("V","X","Y") else ("T","U","V")
  let detail := owners.toList.map fun (person,(v,x,y)) =>
    (person,obj [(paid,toJson (roundRatio v 100)),(income,toJson (roundRatio x 100)),
      (assessed,toJson (roundRatio y 100))])
  let workers := resident02.toList.map fun (person,(health,base,tax,deduction)) =>
    let values := obj [("AE",toJson (roundRatio health 100)),("AG",toJson (roundRatio base 100)),
      ("AH",toJson (roundRatio tax 100))]
    (person,if deduction == 0 then values else values.setObjVal! "W" (toJson (roundRatio deduction 100)))
  return obj [("resident02",obj workers),("lines",extra),("annual",obj detail),("advance",if year == 2025 then obj [("AM",toJson 0),("AH",toJson 0)] else obj [])]

end Payroll.Domain.Mixed

namespace Payroll.Domain.Mixed
open Lean

-- Only the arithmetic proof can be green with open template diagnostics.
-- Evidence is required for each original quarter, even with zero movements.
def summarize (request : Json) : R Json := do
  let mut seen := []
  let mut blocked := #[]
  let mut compared := 0
  let mut different := decide ((← nat request "historyDifferences") > 0)
  let mut count := 0
  let mut explained := 0
  let mut templateComplete := true
  for source in ← rows request "quarters" do
    let q ← str source "quarter"
    ensure (!seen.contains q) "duplicateQuarter"
    seen := q :: seen
    let xml := q.startsWith "2025-"
    ensure ((← str source "edition") == (if xml then "39" else "695")) "wrongEdition"
    let n ← nat source "compared"
    compared := compared + n
    let raw ← nat source "packageErrors"
    let covered ← nat source "explained"
    ensure (covered ≤ raw && (xml || raw == 0)) "invalidExplanation"
    count := count + raw
    explained := explained + covered
    let state ← str source "bridge"
    let warnings ← field source "warnings" (α := List String)
    let review := warnings.any fun w => !["advanceFilingReview","specialProfileReview"].contains w
    if (← nat source "differences") > 0 || state == "different" then different := true
    if n == 0 || state != "balanced" || raw != covered || review ||
        (← nat source "missing") + (← nat source "unsupported") +
        (← nat source "sourceIssues") + (← nat source "unresolved") > 0 then
      blocked := blocked.push q
    if (← nat source "unbound") + (← nat source "radioConflicts") > 0 then
      templateComplete := false
  ensure (seen.length == 8) "incompleteTwoYears"
  for y in ["2025","2026"] do
    for q in ["1","2","3","4"] do
      ensure (seen.contains (y ++ "-Q" ++ q)) "incompleteTwoYears"
  let status := if different then "different" else if blocked.isEmpty then "balanced" else "review"
  return obj [("status",toJson status),("scope",toJson "computedMoney"),
    ("compared",toJson compared),("blockedQuarters",toJson blocked),
    ("packageErrors",toJson count),("explained",toJson explained),
    ("unexplained",toJson (count-explained)),("templateComplete",toJson templateComplete),
    ("packagePassed",toJson (count == 0 && templateComplete && blocked.isEmpty)),
    ("filingVerified",toJson false)]

end Payroll.Domain.Mixed
