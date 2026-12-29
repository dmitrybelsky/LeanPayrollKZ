import LeanPayrollKZ.SocialTotal
import LeanPayrollKZ.FilingWindow

namespace Payroll.Domain
open Lean

private def displayCell (code slot : String) (v : Int) (audit : Array Json) : Int × Array Json :=
  let shown := roundSigned v 100
  let delta := shown*100-v
  (shown, if delta == 0 then audit else audit.push (obj [("line",toJson code),("slot",toJson slot),
    ("rawTiyn",toJson v),("shown",toJson shown),("changeTiyn",toJson delta)]))

private def singleLine (year : Nat) := if year ≥ 2026 then "200.00.015" else "200.00.014"

def formTotals (j : Json) : R Json := do
  let year ← nat j "year"
  ensure (supportedYear year)
  let monthly ← j.getObjVal? "monthly"
  let fields := (← monthly.getObj?).fold (fun keys k _ => k::keys) []
  let mut lines := []
  let mut exact := []
  let mut rounding := []
  let mut audit := #[]
  for k in fields.reverse do
    let vs : List Int ← field monthly k
    ensure (vs.length == 3) "invalidQuarter"
    if k == singleLine year then
      exact := (k,toJson (vs ++ [vs.sum]))::exact
      continue
    let mut amounts := []
    for v in vs, slot in ["I","II","III"] do
      let (n,a) := displayCell k slot v audit
      audit := a
      amounts := n::amounts
    let total := amounts.sum
    let gap := total - roundSigned vs.sum 100
    if gap != 0 then rounding := (k,toJson gap)::rounding
    lines := (k,toJson (amounts.reverse ++ [total]))::lines
  let prior : List (Int × Int) ← field j "before"
  let closing : List (Int × Int) ← field j "outstanding"
  for (k,amounts) in [("200.01.004",closing.map Prod.fst),("200.01.005",prior.map Prod.snd),
      ("200.01.006",closing.map Prod.snd)] do
    let (n,a) := displayCell k "IV" (amounts.map Int.toNat).sum audit
    audit := a
    lines := (k,toJson n)::lines
  let review := (prior ++ closing).any fun (a,b) => a < 0 || b < 0 || (a == 0 && b != 0)
  return obj [("lines",obj lines),("exact",obj exact),("rounding",obj rounding),("audit",toJson audit),
    ("review",toJson review),("edition",toJson (if year ≥ 2026 then "695" else "39"))]

private def cashCols (form : String) (year : Nat) :=
  if form == "200.02" then (if year ≥ 2026 then ["X","Y","Z"] else ["AB","AC","AD"])
  else if year ≥ 2026 then ["Q","R","S"] else ["S","T","U"]

private def detailCols (form : String) (year : Nat) :=
  (if form == "200.02" then (if year ≥ 2026 then "O R S V AE AF AG AH AI" else "P T U Z AI AJ AK AL AM")
   else if year ≥ 2026 then "H K L O W X Y Z AA" else "H K L Q Z AA AB AC AD").splitOn " "

-- Nonresident contributions use the same edition mapping as the full ledger.
def nonresidentIncomeColumns (year : Nat) : List String :=
  let accrual := detailCols "200.02" year
  [accrual[0]!,accrual[3]!] ++ (cashCols "200.02" year).take 2

def formAccrual (j : Json) : R Json := do
  let year ← nat j "year"
  let form ← str j "form"
  let r ← j.getObjVal? "row"
  let m := j.getObjValD "terms"
  let service := r.getObjValD "services"
  let ep := r.getObjValD "single"
  ensure (supportedYear year) "invalidQuarter"
  if year == 2023 then
    for source in [r,service,ep] do
      if has source "opvr" then ensure ((← nat source "opvr") == 0) "prematureOPVR"
  -- Ordinary services have no employer pension, including a second contract with the employee.
  if m.getObjValD "regime" == toJson "contract" then
    ensure ((← opt r "opvr" (0:Nat)) == 0) "serviceOPVR"
  if has r "services" then
    ensure ((← opt service "opvr" (0:Nat)) == 0) "serviceOPVR"
  if year < 2025 then
    if m.getObjValD "regime" == toJson "contract" then
      ensure ((← opt r "so" (0:Nat)) == 0) "prematureServiceSO"
    if has r "services" then
      let wageSO ← opt r "so" (0:Nat)
      ensure ((← opt service "so" (0:Nat)) == 0 &&
        (← opt service "totalSO" wageSO) == wageSO) "prematureServiceSO"
  let monthly ← opt j "monthly" false
  let needsSO := has r "services" || (monthly && m.getObjValD "regime" != toJson "single")
  let so ← if needsSO then checkedSocialTotal r else pure 0
  let mut cells := []
  let mut detail := []
  let mut services := []
  let mut warnings := []
  let mut skip := false
  if monthly then
    let regime ← str m "regime"
    cells := [("200.00.003",← r.getObjVal? "oppv")]
    if regime == "single" then
      if year == 2023 && (← nat j "quarter") == 1 then
        warnings := ["firstSingleEditionReview"]
        skip := true
      else cells := (singleLine year,← ep.getObjVal? "due")::cells
    else
      if (m.getObjValD "sector").getObjValD "kind" == toJson "agriculture" then
        let split ← r.getObjVal? "sectorAudit"
        let a : Int ← field split "ordinaryTax"
        let b : Int ← field split "specialTax"
        ensure (a+b == (← field r "sn" : Int)) "sectorMismatch"
        cells := ("200.00.005",toJson a)::("200.00.006",toJson b)::cells
      else
        let code := if regime == "agriculture" then "006"
          else if ["entrepreneur","farm"].contains regime then "007" else "005"
        cells := ("200.00." ++ code, ← r.getObjVal? "sn")::cells
      cells := ("200.00.008",toJson so)::cells
      for (code,k) in [("200.01.001","gross"),("200.01.003","ipn"),("200.01.008","taxable"),
          ("200.00.010","oosms"),("200.00.011","vosms"),("200.00.013","opvr")] do
        if year ≥ 2024 || k != "opvr" then cells := (code,← r.getObjVal? k)::cells
  if !skip && (← opt j "detail" true) then
    if form == "200.06" then
      for (col,k) in [("E","gross"),("F","full"),("G","ipn"),("H","opv"),("I","vosms"),
          ("J","so"),("K","oosms"),("L","opvr"),("M","due")] do
        let src := if k == "full" || k == "due" then ep else r
        if year ≥ 2024 || k != "opvr" then detail := (col,← src.getObjVal? k)::detail
    else
      ensure (form == "200.02" || form == "200.05")
      for col in cashCols form year do detail := (col,toJson 0)::detail
      for k in ["gross","opv","vosms","ipn","so","sn","oppv","oosms","opvr"], col in detailCols form year do
        if year == 2023 && k == "opvr" then continue
        let other ← opt service (if k == "gross" then "fee" else k) (0:Int)
        let v : Int ← field r k
        detail := (col,toJson (if k == "so" then v else v-other))::detail
        if service != Json.null then services := (col,toJson other)::services
  return obj [("cells",obj cells),("detail",obj detail),("services",obj services),("warnings",toJson warnings)]

def formCash (j : Json) : R Json := do
  let year ← nat j "year"
  let form ← str j "form"
  let e ← j.getObjVal? "event"
  let kind ← str e "kind"
  ensure (kind == "payment" || kind == "return") "invalidKind"
  ensure ((← nat e "amount") > 0) "invalidAmount"
  let sign : Int := if kind == "return" then -1 else 1
  let mut cells := []
  let mut detail := []
  for k in ["paidIncome","ipn","opv"], code in ["200.01.007","200.00.001","200.00.002"],
      col in cashCols form year do
    let n := sign * (← opt e k (0:Nat))
    cells := (code,toJson n)::cells
    detail := (col,toJson n)::detail
  return obj [("cells",obj cells),("detail",obj detail),("cash",toJson (sign * (← nat e "amount"))),
    ("tax",toJson (sign * (← opt e "ipn" (0:Int))))]

def contractRate (j : Json) : R Json := do
  let (base,d) ← field j "base" (α := Int × Nat)
  let (rate,r) ← field j "rate" (α := Int × Nat)
  ensure (d > 0 && r > 0) "zeroDenominator"
  return toJson (roundSigned (base*rate) (d*r*100))



private abbrev Detail := Std.TreeMap (String × String × String) Json
private abbrev Monthly := Std.TreeMap String (Array Int)
private def pairs (x : Json) : R (List (String × Json)) := do
  return ((← x.getObj?).fold (fun acc k v => (k,v)::acc) []).reverse

private def addColumns (detail : Detail) (form person category : String) (cells : Json) : R Detail := do
  let key := (form,person,category)
  let mut target := detail.getD key (obj [])
  if cells == obj [] then return detail
  for (k,x) in ← pairs cells do
    let v := (← opt target k (0:Int)) + (← x.getInt?)
    target := target.setObjVal! k (toJson v)
  return detail.insert key target

private def addMonthly (monthly : Monthly) (slot : Nat) (cells : Json) : R Monthly := do
  let mut result := monthly
  for (k,x) in ← pairs cells do
    ensure (slot < 3) "invalidQuarter"
    let old := result.getD k #[0,0,0]
    result := result.insert k (old.set! slot (old[slot]! + (← x.getInt?)))
  return result

private def debtCol (form : String) (year : Nat) : String :=
  if form == "200.02" then (if year ≥ 2026 then "W" else "AA") else if year ≥ 2026 then "P" else "R"

private def badDebt (v : Int × Int) := v.1 < 0 || v.2 < 0 || (v.1 == 0 && v.2 != 0)

private def canonicalPeriod (p : String) : Bool := Id.run do
  let [ys,ms] := p.splitOn "-" | return false
  let some y := ys.toNat? | return false
  let some m := ms.toNat? | return false
  return 1000 ≤ y && y ≤ 9999 && 1 ≤ m && m ≤ 12 && monthKey (100*y+m) == p

-- A liquidation return may close before the end of the payroll month.
def serviceCutoff (m : Json) (cutoff : Nat) : R Unit := do
  let check := fun (date : Nat) (code : String) => ensure (validDate date && date ≤ cutoff) code
  if has m "serviceAct" then
    check (← nat (m.getObjValD "serviceAct") "signedOn") "futureServiceAct"
  for facts in [m.getObjValD "contractFacts", (m.getObjValD "services").getObjValD "facts"] do
    if facts == Json.null then continue
    check (← nat facts "signedOn") "futureContract"
    if has facts "renewedOn" then check (← nat facts "renewedOn") "futureContract"

def formLedger (j : Json) : R Json := do
  let year ← nat j "year"
  let q ← nat j "quarter"
  let annual : Bool ← field j "annual"
  let months : List String ← field j "months"
  let window ← filingWindow (j.setObjVal! "asOf" (toJson (← opt j "asOf" (year*10000+1231))))
  ensure (window.getObjValD "annual" == toJson annual &&
    window.getObjValD "months" == toJson months) "invalidQuarter"
  let cutoff ← nat window "last"
  let initial := months.head!
  let start ← str window "start"
  let detailDates := window.getObjValD "details"
  let includes := fun (form p : String) =>
    has detailDates form && p ≥ ((str detailDates form).toOption.getD "")
  let sources := (← rows j "obligations").toArray
  let mut opening : Array (Option (Int × Int)) := #[]
  let mut closing : Array (Int × Int) := #[]
  let mut warnings : List String := []
  let mut mask := []
  let mut persons : Detail := {}
  let mut payments := #[]
  -- Track components by source across partial payments, including prior quarters.
  let mut recognized : Std.HashMap (Nat × String) Int := {}
  let mut monthly : Monthly := {}
  let mut fees := 0
  for code in ["200.00.001","200.00.002","200.00.008","200.01.007"] do
    monthly := monthly.insert code #[0,0,0]
  for o in sources do
    let p ← str o "period"
    let carried ← opt o "opening" false
    ensure (canonicalPeriod p && p ≤ monthKey (cutoff/100) && (!carried || p < start)) "accrualScope"
    let r ← o.getObjVal? "row"
    let form ← str o "form"
    let name ← str o "person"
    let balance := (← field r "net" (α := Int), ← field r "ipn" (α := Int))
    closing := closing.push balance
    opening := opening.push (if carried || p < initial then some balance else none)
    if has o "unallocated" then warnings := (← str o "unallocated")::warnings
    if carried || p < start then continue
    let m ← o.getObjVal? "terms"
    serviceCutoff m cutoff
    if has j "advanceEntries" && p ≥ initial then
      if m.getObjValD "regime" == toJson "contract" then fees := fees + (← nat r "gross")
      else if has r "services" then fees := fees + (← nat (r.getObjValD "services") "fee")
    warnings := (← opt r "warnings" ([] : List String)) ++ warnings
    if (← str m "regime") != "company" || ["sector","services","crossBorder"].any (has m) ||
        r.getObjValD "expenses" != Json.null && r.getObjValD "expenses" != toJson 0 && r.getObjValD "expenses" != Json.arr #[] then
      warnings := "specialProfileReview"::warnings
    let detail := includes form p
    let result ← formAccrual (o.mergeObj (obj [("year",toJson year),("quarter",toJson q),
      ("detail",toJson detail),("monthly",toJson (decide (p ≥ initial)))]))
    warnings := (← field result "warnings" (α := List String)) ++ warnings
    monthly ← addMonthly monthly (months.idxOf p) (result.getObjValD "cells")
    persons ← addColumns persons form name (← str o "category") (result.getObjValD "detail")
    persons ← addColumns persons form name "2" (result.getObjValD "services")
    if detail && has r "services" && !has o "parts" then mask := (form,name)::mask
  -- Already wired advances affect the return only. Do not create another
  -- payment, wage obligation, social base or outstanding cash balance.
  let mut seen : Std.HashSet String := {}
  for a in ← opt j "advanceEntries" ([] : List Json) do
    let id ← str a "advance"
    ensure (!seen.contains id) "duplicateAdvancePlacement"
    seen := seen.insert id
    let d ← nat a "date"
    ensure (validDate d && d ≤ cutoff && months.contains (monthKey (d/100))) "advanceQuarterMismatch"
    let original ← opt j "initialAdvances" false
    let income ← nat a (if original then "income" else "correctedIncome")
    let ipn ← nat a (if original then "ipn" else "correctedIpn")
    ensure (a.getObjValD "treatment" == toJson "standard20" &&
      a.getObjValD "incomeCode" == toJson "1050") "advanceClassification"
    let decision := a.getObjValD "placement"
    if (← str decision "classification") == "gph" then fees := fees + income
    let paid := if (← str decision "cash") == "reported" then 0 else income
    let cells := obj [("200.01.001",toJson income),("200.01.003",toJson ipn),
      ("200.01.007",toJson paid),("200.01.008",toJson income),("200.00.001",toJson ipn)]
    monthly ← addMonthly monthly (months.idxOf (monthKey (d/100))) cells
    let cols := (nonresidentIncomeColumns year).zip ([income,ipn,paid,ipn].map toJson)
    persons ← addColumns persons "200.02" (← str a "person") "1050" (obj cols)
  for e in ← rows j "events" do
    let i ← nat e "source"
    let some o := sources[i]? | throw "missingObligation"
    let d ← nat e "date"
    ensure (validDate d && d ≤ cutoff) "eventScope"
    for k in ["person","period"] do
      ensure (!has e k || e.getObjValD k == o.getObjValD k) "eventIdentity"
    let p := monthKey (d/100)
    ensure ((← str o "period") ≤ p) "eventScope"
    let form ← str o "form"
    let name ← str o "person"
    let kind ← str e "kind"
    if !["ipn","opv","paidIncome"].all (has e) then warnings := "missingAllocation"::warnings
    let row := o.getObjValD "row"
    for (key,cap) in [("opv","opv"),("ipn","ipn"),("paidIncome","gross")] do
      let delta : Int := (← opt e key (0:Nat))
      let value := recognized.getD (i,key) 0 + (if kind == "return" then -delta else delta)
      recognized := recognized.insert (i,key) value
      if value < 0 || value > (← opt row cap value) then
        warnings := "cashAllocationReview"::warnings
    if has e "paidIncome" then
      let gross ← nat e "paidIncome"
      let held := (← opt e "opv" (0:Nat)) + (← opt e "ipn" (0:Nat))
      if held + (← nat e "amount") > gross then warnings := "cashAllocationReview"::warnings
    if kind == "return" && ["ipn","opv","paidIncome"].any (fun k => has e k && e.getObjValD k != toJson 0) then
      warnings := "returnTaxReview"::warnings
    let v ← formCash (obj [("year",toJson year),("form",toJson form),("event",e)])
    let cash : Int ← field v "cash"
    let tax : Int ← field v "tax"
    let settle := fun (a : Int × Int) => (a.1-cash,a.2-tax)
    closing := closing.set! i (settle closing[i]!)
    if p < initial then
      let some before := opening[i]! | throw "missingObligation"
      opening := opening.set! i (some (settle before))
    if form == "200.06" then continue
    if p ≥ initial then monthly ← addMonthly monthly (months.idxOf p) (v.getObjValD "cells")
    if !includes form p then continue
    if has o "unallocated" || (!has o "parts" && has (o.getObjValD "row") "services") then
      mask := (form,name)::mask
      if o.getObjValD "unallocated" == toJson "openingIncomeReview" then mask := ("200.02",name)::mask
      continue
    let cat ← if has o "parts" && e.getObjValD "incomeType" == toJson "contract" then pure "2" else str o "category"
    if form == "200.05" && cat == "2" && kind == "payment" then
      payments := payments.push (obj [("accrual",o.getObjValD "period"),("date",toJson d)])
    persons ← addColumns persons form name cat (v.getObjValD "detail")
  let mut before := []
  let mut after := []
  for o in sources, a in opening, b in closing do
    if badDebt b || a.any badDebt then warnings := "balanceReview"::warnings
    let form ← str o "form"
    if form == "200.06" then continue
    if let some value := a then before := value::before
    after := b::after
    if !includes form (← str o "period") then continue
    let name ← str o "person"
    let col := debtCol form year
    let parts := o.getObjValD "parts"
    if has parts "contract" && has parts "wage" then
      for (cat,k) in [("1","wage"),("2","contract")] do
        let net : Int ← field (parts.getObjValD k) "amount"
        persons ← addColumns persons form name cat (obj [(col,toJson net.toNat)])
    else if !has o "unallocated" && !has (o.getObjValD "row") "services" then
      persons ← addColumns persons form name (← str o "category") (obj [(col,toJson b.1.toNat)])
  if !mask.isEmpty then warnings := "splitPaymentReview"::warnings
  let mut details := #[]
  for ((form,name,cat),amounts) in persons.toList do
    let hidden := if cat != "1050" && mask.contains (form,name) then debtCol form year :: cashCols form year else []
    let columns := obj ((← pairs amounts).filter fun x => !hidden.contains x.1)
    let row := obj [("form",toJson form),("person",toJson name),("category",toJson cat),("columns",columns)]
    -- Rate is an attribute of the row. It must not be rounded as tiyn or
    -- included in an additive amendment when a second lot is recognized.
    let item := if cat == "1050" then
        row.mergeObj (obj [("incomeCode",toJson cat),
          ("attributes",obj [(if year ≥ 2026 then "N" else "O",toJson 20)])])
      else row
    details := details.push item
  let raw := obj (monthly.toList.map fun (k,v) => (k,toJson v))
  let totals ← formTotals (obj [("year",toJson year),("monthly",raw),("before",toJson before),("outstanding",toJson after)])
  let totals := if has j "advanceEntries" then totals.setObjVal! "lines"
    ((totals.getObjValD "lines").setObjVal! "200.01.001.E" (toJson (roundRatio fees 100))) else totals
  return totals.mergeObj (obj [("persons",toJson details),("servicePayments",toJson payments),
    ("warnings",toJson warnings.eraseDups)])

end Payroll.Domain
