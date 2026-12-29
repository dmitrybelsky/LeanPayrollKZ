import LeanPayrollKZ.Strict200
import LeanPayrollKZ.Control016
import LeanPayrollKZ.MixedControl

namespace Payroll.Domain.IsnaEvidence
open Lean

-- Ordinary, non-closing 2025 head office. Never spread annual X across quarters.
theorem incompatible (current prior ag : Nat) (h : prior > 0) :
    ag + current ≠ ag + (prior + current) := by omega

private def pairs (x : Json) : R (List (String × Json)) := do
  return (← x.getObj?).fold (fun xs k v => (k,v)::xs) []

private def combine (x y : Json) : R Json := do
  let mut z := x
  for (k,v) in ← pairs y do
    ensure (!has z k || z.getObjValD k == v) "inconsistentLedger"
    z := z.setObjVal! k v
  return z

-- Compare both directions, including explicit zero, absent slots and unexpected lines.
private def diff (path : String) (expected actual : Json) : R (List Json) := do
  let mut errors := []
  for k in (((← pairs expected) ++ (← pairs actual)).map Prod.fst).eraseDups do
    let a := actual.getObjValD k
    let e := expected.getObjValD k
    if a != e then
      errors := obj [("field",toJson (path ++ k)),("expected",e),("actual",a)] :: errors
  return errors

private def sumCol (people : List Json) (form col : String) : R Nat := do
  let mut s := 0
  for p in people do
    if (← str p "form") == form then s := s + (← opt (p.getObjValD "columns") col 0)
  return s * 100

private def reconcile (q extra : Json) : R (List Json) := do
  let actual := q.getObjValD "actual"
  let expected ← combine (q.getObjValD "lines") (extra.getObjValD "lines")
  let mut errors ← diff "" expected (actual.getObjValD "lines")
  let mut remaining ← rows actual "people"
  for p in ← rows q "persons" do
    let form ← str p "form"
    let id ← str p "person"
    let advance := (← opt p "incomeCode" "") == "1050"
    let key := fun (r : Json) => r.getObjValD "person" == toJson id &&
      r.getObjValD "form" == toJson form
    let [r] := remaining.filter key | throw "missingOrAmbiguousPerson"
    remaining := remaining.filter (!key ·)
    let mut cols ← combine (p.getObjValD "columns") (← opt p "attributes" (obj []))
    if advance then
      ensure (form == "200.02" && (← str r "E") == "2" && (← str r "I") == "1050")
        "advanceClassification"
      cols ← combine cols (extra.getObjValD "advance")
    else
      ensure ((← str p "category") == "1") "unsupportedEmployee"
      if form == "200.05" then
        ensure ((← str r "D") == "1") "employeeClassification"
        cols ← combine cols ((extra.getObjValD "annual").getObjValD id)
      else
        ensure (form == "200.02" && (← str r "E") == "1") "employeeClassification"
        cols ← combine cols ((extra.getObjValD "resident02").getObjValD id)
        cols := cols.setObjVal! "O" (toJson 10)
        if has cols "W" then ensure ((← str r "V") == "1") "standardDeduction"
    errors := (← diff (form ++ ".") cols (r.getObjValD "columns")) ++ errors
  ensure remaining.isEmpty "unexpectedPerson"
  return errors

private abbrev Tax := Std.TreeMap String Nat

-- The register is in tiyn. Form lines round by month, 02 by person/quarter,
-- 05 by person/year. Check every cell before attributing an annual residual.
private def addTax (t : Tax) (id : String) (ipn : Nat) : Tax :=
  t.insert id (t.getD id 0 + ipn)

private def rounded (n : Nat) : Nat := roundRatio n 100 * 100

private def verifyTax (t : Tax) (people : List Json) (form col : String) : R Bool := do
  let subset := people.filter (·.getObjValD "form" == toJson form)
  if t.size != subset.length then return false
  for r in subset do
    let some raw := t.get? (← str r "person") | return false
    if (← nat (r.getObjValD "columns") col) * 100 != rounded raw then return false
  return true

def audit (j : Json) : R Json := do
  let qs ← rows j "quarters"
  let requests := qs.map (·.getObjValD "request")
  let annual ← Strict200.annual (obj [("year",toJson 2025),("quarters",toJson requests)])
  let mut result := #[]
  let mut literal := true
  let mut ledgerOK := true
  let mut issues : List String := []
  let mut completeBase := true
  let mut annualBase := 0
  let mut annualX := 0
  let mut annualAG := 0
  let mut domestic : Tax := {}
  let mut monthlySum := 0
  let mut annexSum := 0
  let mut exactTax := true
  for q in qs, request in requests, n in [1:5] do
    let input := q.getObjValD "ledger"
    let months : List String ← field input "months"
    ensure ((← nat input "year") == 2025 && (← nat input "quarter") == n &&
      months == [1,2,3].map (fun m => monthKey (202500+(n-1)*3+m))) "quarterMismatch"
    let extra ← Mixed.supplement input
    ensure (has extra "lines") "unsupportedPayrollBasis"
    let errors ← reconcile q extra
    let actual := q.getObjValD "actual"
    let people ← rows actual "people"
    let mut base := #[0,0,0]
    let mut ipn := #[0,0,0]
    let mut foreignTax : Tax := {}
    let mut resident := 0
    let mut foreignBase := 0
    for o in ← rows input "obligations" do
      let m ← str o "period"
      if has o "opening" || !months.contains m then continue
      let t := o.getObjValD "terms"
      let row := o.getObjValD "row"
      let border := t.getObjValD "crossBorder"
      let country ← opt border "citizenship" "KZ"
      let isKZ := country == "KZ"
      ensure ((← opt border "tax" "resident") == "resident" &&
        (← str o "form") == (if isKZ then "200.05" else "200.02")) "unsupportedRoute"
      let b ← Mixed.ordinaryBase row (← nat t "month")
      base := base.modify (months.idxOf m) (· + b)
      let tax ← nat row "ipn"
      ipn := ipn.modify (months.idxOf m) (· + tax)
      if isKZ then
        resident := resident + b
        domestic := addTax domestic (← str o "person") tax
      else
        ensure (people.any fun p => p.getObjValD "person" == o.getObjValD "person" &&
          p.getObjValD "D" == toJson country) "citizenshipMismatch"
        foreignBase := foreignBase + b
        foreignTax := addTax foreignTax (← str o "person") tax
    for a in ← rows input "advanceEntries" do
      let m := monthKey ((← nat a "date")/100)
      ensure (months.contains m && (← str a "incomeCode") == "1050") "advanceQuarterMismatch"
      let tax ← nat a "correctedIpn"
      foreignTax := addTax foreignTax (← str a "person") tax
      ipn := ipn.modify (months.idxOf m) (· + tax)
    let monthly := ipn.map rounded
    let monthSum := monthly.toList.sum
    let z ← sumCol people "200.02" "Z"
    let residentQ ← sumCol people "200.05" "Q"
    let stated ← nat (request.getObjValD "lines") "01.003"
    monthlySum := monthlySum + stated
    annexSum := annexSum + z + residentQ
    let ipnLine := (actual.getObjValD "lines").getObjValD "200.01.003"
    let matchesMonths := ipnLine == toJson ((monthly.push monthSum).map (· / 100))
    exactTax := exactTax && matchesMonths && stated == monthSum &&
      (← verifyTax foreignTax people "200.02" "Z") &&
      (← verifyTax (if n == 4 then domestic else {}) people "200.05" "Q")
    let ag ← sumCol people "200.02" "AG"
    let x ← sumCol people "200.05" "X"
    let reported := (request.getObjValD "lines").getObjValD "01.016"
    let amount := (fromJson? (α := Nat) reported).toOption
    let delta := amount.map (fun a => (a : Int) - ag - x)
    let good := errors.isEmpty && ag == foreignBase && amount == some (resident + ag)
    ledgerOK := ledgerOK && good
    completeBase := completeBase && amount.isSome
    annualBase := annualBase + amount.getD 0
    annualX := annualX + x
    annualAG := annualAG + ag
    let raw ← Strict200.quarter request
    issues := issues ++ (← field raw "incomeReviews" : List String)
    literal := literal && (← field raw "passed")
    let codes ← (people.filter (fun p => p.getObjValD "form" == toJson "200.02")).mapM
      (fun p => str p "I")
    result := result.push (obj [("period",toJson n),("incomeCodes",toJson codes),
      ("monthlyBaseTiyn",toJson base),("residentBaseTiyn",toJson resident),
      ("monthlyIpnTiyn",toJson ipn),("roundedMonthsTiyn",toJson monthly),
      ("annex02IpnTiyn",toJson z),("annex05IpnTiyn",toJson residentQ),
      ("quarterIpnGapTiyn",if !domestic.isEmpty then Json.null else toJson ((z : Int) - stated)),
      ("agTiyn",toJson ag),("xTiyn",toJson x),("reported016Tiyn",reported),
      ("literalDeltaTiyn",toJson delta),("scopeConflict",toJson (good && delta != some 0)),
      ("differencesKZT",toJson errors)])
  let gap := (annexSum : Int) - monthlySum
  for check in ← rows annual "checks" do
    if (← str check "source") == "year:02.Z+05.Q" then
      ensure ((← nat check "actual") == monthlySum && (← nat check "expected") == annexSum)
        "inconsistentTaxTotals"
    else if !(← field check "passed" : Bool) then ledgerOK := false
  ledgerOK := ledgerOK && annualBase == annualAG + annualX && exactTax
  return obj [("control016",← Control016.analyze requests result),
    ("ledgerPassed",toJson ledgerOK),("literalPassed",toJson literal),
    ("roundingGapTiyn",toJson gap),("roundingExplained",toJson (ledgerOK && gap != 0)),
    ("monthlyIpnSumTiyn",toJson monthlySum),("annexIpnSumTiyn",toJson annexSum),
    ("issues",toJson issues.eraseDups),
    ("annual016Tiyn",if completeBase then toJson annualBase else Json.null),
    ("annualXTiyn",toJson annualX),("annualAGTiyn",toJson annualAG),
    ("quarters",toJson result)]

end Payroll.Domain.IsnaEvidence
