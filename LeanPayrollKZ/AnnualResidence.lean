import LeanPayrollKZ.AnnualPayroll

namespace Payroll.Domain.Existing
open Lean

-- The domestic presence test is independent of treaty-specific service windows.
private def yearDays (year : Nat) (r : Json) : R Nat := do
  let stays ← field r "stays" (α := List (Nat × Nat))
  let mut spans := []
  let mut last := 0
  for (lo,hi) in stays do
    ensure (validDate lo && validDate hi && last < lo && lo ≤ hi &&
      lo/10000 ≥ year-1 && hi/10000 ≤ year) "annualStays"
    spans := (serialDay lo, serialDay hi + 1) :: spans
    last := hi
  let mut best := 0
  for d in allDates do
    if d/10000 == year then
      best := max best (present spans (serialDay (d-10000)+1) (serialDay d+1))
  return best

private structure AnnualAct where
  income : Nat
  raw : Nat := 0
  reversed : Nat := 0
  refunded : Int := 0
  ordinary : Nat := 0
  unpaid : Nat := 0

private abbrev ById := Std.TreeMap String Json

-- Resolve the original credit even after successive bank returns and reissues.
private def paymentRoot (e : Json) (payments : ById) : R String := do
  let mut id ← str e "original"
  for _ in [:payments.size] do
    let some p := payments[id]? | throw "annualPayment"
    if has p "gross" then return id
    id ← if has p "original" then str p "original" else str p "reissueOf"
  throw "annualPayment"

private def foreignIncome (a : Json) (payments proofs : ById) : R Nat := do
  let entries ← rows (a.getObjValD "cashTax") "entries"
  let mut charged : Std.TreeMap String Nat := {}
  let mut relieved : Std.HashSet String := {}
  let proof := proofs.getD (← str a "document") Json.null
  for e in entries do
    let id ← str e "id"
    match ← str e "kind" with
    | "payment" =>
      let some p := payments[id]? | throw "annualPayment"
      let value ← opt (e.getObjValD "fx") "value" (← nat e "gross")
      charged := charged.insert id value
      if (a.getObjValD "treaty").getObjValD "exempt" == toJson true then
        let day ← nat e "date"
        let ref ← opt p "certificateRef" ""
        let mut candidates := []
        for c in ← rows proof "certificates" do
          if (← nat c "validFrom") ≤ day && day ≤ (← nat c "validThrough") &&
            (ref.isEmpty || (← str c "certificate") == ref) then candidates := c :: candidates
        ensure (candidates.length ≤ 1) "annualCertificateReview"
        if let c :: _ := candidates then
          let received ← nat c "received"
          if received ≤ day && received ≤ (← nat e "deadline") then relieved := relieved.insert id
    | "reverse" =>
      let root ← paymentRoot e payments
      let some left := charged[root]? | throw "annualPayment"
      let value ← field (if has e "fx" then e.getObjValD "fx" else e)
        (if has e "fx" then "value" else "gross") (α := Int)
      ensure (value < 0 && value.natAbs ≤ left) "annualReversal"
      charged := charged.insert root (left-value.natAbs)
    | "relief" => relieved := relieved.insert (← str e "original")
    | "reinstate" => relieved := relieved.erase (← str e "original")
    | _ => pure ()
  return (charged.toList.filter (fun x => !relieved.contains x.1) |>.map Prod.snd).sum

private def priceAct (a : Json) (payments proofs : ById) (resident : Bool) : R AnnualAct := do
  let gross ← nat a "gross"
  if !has a "cashTax" then
    ensure ((← field a "balance" : Int) == 0) "annualUnsettledAct"
    let exempt := (a.getObjValD "treaty").getObjValD "exempt" == toJson true
    let income := if !resident && exempt then 0 else gross
    return {income, ordinary := ← nat a "ipn"}
  let ledger := a.getObjValD "cashTax"
  let mut line : AnnualAct := {income := gross, unpaid := ← nat ledger "remainingGross"}
  for event in ← rows ledger "entries" do
    match ← str event "kind" with
    | "payment" =>
      let some p := payments[← str event "id"]? | throw "annualPayment"
      line := {line with raw := line.raw + (← nat p "ipn")}
      if resident && has event "fx" then
        let fx := event.getObjValD "fx"
        ensure (has fx "fullIncome") "annualRecognitionRate"
        line := {line with income := ← nat fx "fullIncome"}
    | "reverse" =>
      line := {line with reversed := line.reversed + (← field event "ipn" (α := Int)).natAbs}
    | "refund" | "refundReturn" =>
      line := {line with refunded := line.refunded + (← field event "amount" (α := Int))}
    | _ => pure ()
  if resident then return line
  return {line with income := ← foreignIncome a payments proofs}

-- Keep the original payroll intact. A reversal cancels a payment, not the signed act.
private def annualLine (controls : PayControls) (calculate : Json → Json) (source : OriginalLedger) (r : Json) (actual : Array Json) (payments proofs : ById)
    (year asOf : Nat) : R Json := do
  let person ← payText r "person"
  let confirmed ← nat r "confirmedOn"
  for k in ["document","approvedBy","baseEvidence"] do discard (payText r k)
  ensure (validDate confirmed && year*10000+1231 ≤ confirmed && confirmed ≤ asOf) "annualConfirmation"
  let days ← yearDays year r
  let basis ← payText r "basis"
  let tax ← str r "tax"
  let resident := tax == "resident"
  ensure (resident || tax == "nonresident") "annualStatus"
  if basis == "days" then
    ensure (resident == decide (days ≥ 183)) "annualStatus"
    if !resident then discard (payText r "noCentreProof")
  else if basis == "centre" then
    ensure resident "annualStatus"
    discard (payText r "centreProof")
  else if basis == "treaty" then discard (payText r "tieBreaker")
  else throw "annualStatus"
  let other ← nat r "otherBase"
  let deduction ← nat r "deduction"
  let mut acc : AnnualAct := {income := 0}
  let mut fees : Std.TreeMap Nat Nat := {}
  let mut dated := #[]
  let mut acts := #[]
  for row in actual do
    if row.getObjValD "person" != toJson person then continue
    for a in ← opt row "acts" ([] : List Json) do
      if (← nat a "signedOn")/10000 != year then continue
      let x ← priceAct a payments proofs resident
      let ym := (← nat a "signedOn")/100
      let socialFee ← if resident then pure x.income else nat a "gross"
      dated := dated.push (← nat a "signedOn", ← str a "document", socialFee)
      fees := fees.insert ym (fees.getD ym 0+x.income)
      acc := ⟨acc.income+x.income,acc.raw+x.raw,acc.reversed+x.reversed,acc.refunded+x.refunded,
              acc.ordinary+x.ordinary,acc.unpaid+x.unpaid⟩
      acts := acts.push (obj [("act",a.getObjValD "document"),("income",toJson x.income),
        ("originalIpn",a.getObjValD "ipn"),("withheld",toJson (x.raw+x.ordinary)),
        ("reversed",toJson x.reversed),("refunded",toJson x.refunded),("remainingGross",toJson x.unpaid)])
  let joint := has r "payroll"
  ensure ((!acts.isEmpty || joint) && deduction ≤ acc.income && (← nat r "otherIpn") == acc.ordinary) "annualCoverage"
  ensure (!joint || (other == 0 && deduction == 0)) "annualDoubleBase"
  let report ← if joint then replayPayroll controls actual calculate source r fees dated else pure Json.null
  let adjusted := report.getObjValD "target"
  let taxable ← opt adjusted "taxable" (acc.income-deduction)
  ensure (resident || (other == 0 && deduction == 0)) "annualNonresidentBase"
  let target ← if joint then nat adjusted "ipn" else pure (if resident then
      residentTaxFor (year*100+12) (other+taxable) - residentTaxFor (year*100+12) other
    else roundRatio taxable 5)
  let wage ← opt (report.getObjValD "zup") "wageIpn" (0 : Int)
  let withheld := wage+acc.raw+acc.ordinary
  let net := (withheld : Int)-acc.reversed-acc.refunded
  ensure (net ≥ 0) "annualWithholding"
  let delta := (target : Int)-net
  let meta := obj (["person","year","tax","basis","document","confirmedOn","approvedBy","baseEvidence",
    "otherBase","deduction"].map fun k => (k,r.getObjValD k))
  let meta := if joint then meta.setObjVal! "payroll" report else meta
  return meta.mergeObj (obj [("days",toJson days),("acts",toJson acts),("taxable",toJson taxable),
    ("targetIpn",toJson target),("withheld",toJson withheld),("reversed",toJson acc.reversed),
    ("refunded",toJson acc.refunded),("netWithheld",toJson net),("remainingGross",toJson acc.unpaid),
    ("delta",toJson delta),("additional",toJson delta.toNat),("refund",toJson (-delta).toNat)])

def reconcileYears (calculate : Json → Json) (sources : Std.TreeMap String OriginalLedger) (j scope result : Json) (actual : Array Json) (warnings : Array Json)
    (first last stop asOf : Nat) : R (Json × Array Json) := do
  let decisions ← opt (scope.getObjValD "unified") "annualResidence" ([] : List Json)
  if decisions.isEmpty then return (result,warnings)
  let mut controls : PayControls := {}
  for c in ← rows j "external" do controls := controls.insert (← payKey c) c
  let mut payments : Std.TreeMap String Json := {}
  for e in ← rows (j.getObjValD "events") "payments" do
    payments := payments.insert (← payText e "id") e
  let mut proofs : ById := {}
  let services ← rows (scope.getObjValD "unified") "services"
  for s in ← rows (j.getObjValD "flows") "services" do
    let id ← str (s.getObjValD "act") "document"
    let some policy := services.find? (fun t => t.getObjValD "document" == toJson id) | throw "annualAct"
    let z := (s.getObjValD "terms").getObjValD "treaty"
    let certs ← opt policy "certificates" ([] : List Json)
    proofs := proofs.insert id (obj [("certificates",toJson (z :: certs))])
  let mut lines : Std.TreeMap (Nat × String) Json := {}
  let mut flags := warnings
  for r in decisions do
    let person ← payText r "person"
    let y ← nat r "year"
    ensure ([2025,2026].contains y && first ≤ y && (y < last || (y == last && stop == 12)) &&
      !lines.contains (y,person)) "annualScope"
    let some source := sources[person]? | throw "annualCoverage"
    let line ← annualLine controls calculate source r actual payments proofs y asOf
    lines := lines.insert (y,person) line
    if has line "payroll" then
      let payroll := line.getObjValD "payroll"
      let changes ← rows payroll "months"
      if changes.any (fun m => m.getObjValD "original" != m.getObjValD "target") then
        flags := flags.push (obj [("person",toJson person),("year",toJson y),("warning",toJson "annualPayrollReview")])
    if line.getObjValD "delta" != toJson 0 || (← nat line "remainingGross") > 0 then
      flags := flags.push (obj [("person",toJson person),("year",toJson y),("warning",toJson "annualIpnReview")])
  return (result.setObjVal! "annualResidence" (toJson lines.values),flags)

end Payroll.Domain.Existing
