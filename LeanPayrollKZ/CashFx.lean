import LeanPayrollKZ.PayrollEvidence

namespace Payroll.Domain.Existing
open Lean

private structure Quote where
  id : String
  currency : String
  date : Nat
  kind : String
  nominal : Nat
  numerator : Nat
  denominator : Nat
  source : String
  deriving FromJson, ToJson

-- The quote is numerator / denominator tenge for nominal major units.
private def Quote.convert (q : Quote) (minor scale : Nat) : Nat :=
  roundRatio (minor*q.numerator*100) (scale*q.denominator*q.nominal)

private abbrev Quotes := Std.TreeMap (String × String × Nat) Quote

private def readQuotes (u : Json) (asOf : Nat) : R Quotes := do
  let mut result : Quotes := {}
  let mut ids : Std.HashSet String := {}
  for raw in ← opt u "fxRates" ([] : List Json) do
    let q ← fromJson? (α := Quote) raw
    let key := (q.currency,q.kind,q.date)
    ensure (q.currency.length == 3 && q.currency.toList.all Char.isUpper && q.currency != "KZT" &&
      q.nominal > 0 && q.numerator > 0 && q.denominator > 0 && !q.source.trim.isEmpty &&
      !q.id.trim.isEmpty && ["book","market","official"].contains q.kind &&
      (validDate q.date || (q.date == 20221230 && q.kind == "market")) && q.date ≤ asOf && toJson q == raw) "invalidQuote"
    ensure (!result.contains key && !ids.contains q.id) "duplicateQuote"
    result := result.insert key q
    ids := ids.insert q.id
  return result

private structure FxAct where
  fee : Nat
  minor : Nat
  scale : Nat
  book : Quote
  recognition : Option Quote
  used : Nat := 0

private def paymentRate (quotes : Quotes) (currency : String) (d : Nat) : R Quote := do
  let (kind,day) ← if d < 20260101 then do
      -- 30 December 2022 was the last Friday before the calendar starts.
      let prior := (allDates.filter (fun t => t < d && dayNorm t 5 40 > 0)).getLast?
      pure ("market",prior.getD 20221230)
    else pure ("official",d)
  let some q := quotes[(currency,kind,day)]? | throw ("missingQuote " ++ currency ++ " " ++ toString day)
  return q

private structure FxCredit where
  doc : String
  rate : Quote
  remaining : Nat

-- A wire exists independently of a signed act. An offset consumes its
-- remaining foreign units, carrying the wire's valuation into settlement.
private structure Advance where
  issue : Json
  quote : Quote
  scale : Nat
  units : Nat
  tax : Nat
  deadline : Nat
  applied : Nat := 0
  returned : Nat := 0
  settled : Nat := 0
  refunded : Nat := 0
  restored : Nat := 0
  allocatedTax : Nat := 0
  events : Array Json := #[]

private def residentAtExpiry (u head : Json) (due : Nat) : R Bool := do
  for r in ← opt u "annualResidence" ([] : List Json) do
    if r.getObjValD "person" == head.getObjValD "person" && r.getObjValD "year" == toJson (due/10000) then
      return r.getObjValD "tax" == toJson "resident"
  for r in ← opt u "residencePeriods" ([] : List Json) do
    if r.getObjValD "person" == head.getObjValD "person" &&
        (← nat r "first") ≤ due && due ≤ (← nat r "last") then
      return r.getObjValD "tax" == toJson "resident"
  return false

private structure TaxDecision where
  advance : String
  document : String
  approvedBy : String
  confirmedOn : Nat
  timing : String
  valuation : String
  rate : String
  treatment : String
  withheld : Nat
  withholdingProof? : Option String
  deriving FromJson, ToJson

private def priceExpiry (terms : TaxDecision) (entry : Json) (lot : Advance)
    (quotes : Quotes) (asOf : Nat) : R Json := do
  let day ← nat entry "date"
  ensure (terms.treatment == "standard20" && !terms.document.trim.isEmpty &&
    !terms.approvedBy.trim.isEmpty && validDate terms.confirmedOn &&
    day ≤ terms.confirmedOn && terms.confirmedOn ≤ asOf) "advanceTaxDecision"
  let q ← match terms.valuation with
    | "recognition" => paymentRate quotes lot.quote.currency day
    | "issue" => pure lot.quote
    | _ => throw "advanceTaxValuation"
  ensure (q.id == terms.rate) "advanceTaxRate"
  let book ← nat entry "income"
  let units ← nat entry "foreignNet"
  let income := if terms.valuation == "issue" then book else q.convert units lot.scale
  let tax := roundRatio income 5
  ensure (terms.withheld ≤ tax && (terms.withheld > 0) == terms.withholdingProof?.isSome &&
    terms.withholdingProof?.all (fun s => !s.trim.isEmpty)) "advanceTaxWithheld"
  return (toJson terms).mergeObj (obj [("person",entry.getObjValD "person"),
    ("contract",entry.getObjValD "contract"),("date",toJson day),("quote",toJson q),
    ("book",toJson book),("income",toJson income),("ipn",toJson tax),
    ("foreignNet",entry.getObjValD "foreignNet"),("scale",toJson lot.scale)])

-- Reprice the residual, preserving the historical rounding tail on issue basis.
def residualValue (tax : Json) (issued remaining : Nat) : R Nat := do
  let q ← field tax "quote" (α := Quote)
  let scale ← nat tax "scale"
  if (← str tax "valuation") == "issue" then
    return q.convert issued scale - q.convert (issued-remaining) scale
  return q.convert remaining scale

-- The extension of the performance window and the day income arises
-- are independent decisions. Neither changes the original anniversary.
def expiryWindow (deadline : Nat) (timing : String) : R (Nat × Nat) := do
  let cutoff ← if ["workingExpiry","workingFollowingDay"].contains timing then do
      let some d := allDates.find? fun d => d ≥ deadline && dayNorm d 5 40 > 0
        | throw "advanceTaxPeriod"
      pure d
    else pure deadline
  let following := ["followingDay","workingFollowingDay"].contains timing
  return (cutoff, if following then civilNext cutoff else cutoff)

private def recognizeAdvance (u : Json) (lot : Advance) (head : Json) (asOf : Nat)
    (timing : String) : R Json := do
  if lot.deadline < 20250101 || lot.deadline > min asOf 20261231 then return head
  let (cutoff,due) ← expiryWindow lot.deadline timing
  ensure (validDate due && due ≤ min asOf 20261231) "advanceTaxPeriod"
  let mut closed := 0
  let mut late := #[]
  for ev in lot.events do
    -- A signed act discharges the obligation even if booked later.
    if (← opt ev "signedOn" (← nat ev "date")) ≤ cutoff then
      closed := closed + (← nat ev "foreignNet")
    else late := late.push ev
  if closed == lot.units then
    if cutoff > lot.deadline then
      return head.setObjVal! "settledBy" (toJson cutoff)
    return head
  let contracts ← opt u "advanceContracts" ([] : List Json)
  let some policy := contracts.find? (fun x => ["person","contract"].all fun k =>
    x.getObjValD k == head.getObjValD k) | throw "advanceContract"
  if ← residentAtExpiry u head due then return head.setObjVal! "expiryReview" (toJson "resident")
  if lot.tax != 0 then return head.setObjVal! "expiryReview" (toJson "priorTax")
  if (← opt policy "expiryBasis" "review") != "ordinary" then
    return head.setObjVal! "expiryReview" (toJson "basis")
  let evidence ← payText policy "expiryEvidence"
  let amount ← nat lot.issue "amount"
  let value := fun n => lot.quote.convert n lot.scale
  let income := amount - value closed
  -- Allocate historical value cumulatively. A late return changes the
  -- open balance and FX result, never the original recognition event.
  let mut cursor := closed
  let mut returned := 0
  for ev in late do
    let n ← nat ev "foreignNet"
    if (← str ev "kind") == "return" then returned := returned + (value (cursor+n) - value cursor)
    cursor := cursor+n
  let openBook := amount - value cursor
  ensure (openBook + lot.settled + lot.restored == amount) "advanceConservation"
  let entry := obj [("advance",head.getObjValD "id"),("person",head.getObjValD "person"),
    ("contract",head.getObjValD "contract"),("date",toJson due),
    ("currency",head.getObjValD "currency"),("scale",toJson lot.scale),
    ("foreignNet",toJson (lot.units-closed)),("income",toJson income),
    ("rate",toJson lot.quote.id),("evidence",toJson evidence),
    ("returnedAfter",toJson returned),("offsetAfter",toJson (income-returned-openBook)),
    ("openBook",toJson openBook),("subsequent",toJson (late.map (·.getObjValD "id")))]
  return head.setObjVal! "recognition" entry

private structure Offset where
  quote : Quote
  amount : Nat
  proof : Json

private def advances (j u : Json) (asOf : Nat) (payments : List Json) (quotes : Quotes)
    (agreements : Std.TreeMap String FxAct) (terms : Std.TreeMap String Json) :
    R (Std.TreeMap String Offset × Array Json) := do
  let contracts ← indexLines (← opt u "advanceContracts" ([] : List Json)) ["person","contract"]
  let raw := j.getObjValD "events"
  let mut ordered := #[]
  let mut ids : Std.HashSet String := {}
  let mut operations : Std.HashSet String := {}
  for r in ← opt raw "ipnAdjustments" ([] : List Json) do ids := ids.insert (← payText r "id")
  for p in payments do
    ids := ids.insert (← payText p "id")
    operations := operations.insert (← payText p "operation")
    if has p "advanceRef" then
      ensure ((← str p "kind") == "credit" && has p "gross" &&
        !["original","refundOf","reissueOf"].any (has p)) "advanceOffset"
      ordered := ordered.push (((← nat p "date"),(← nat p "minute"),(← str p "id")),p)
    else ensure (!has p "offsetDocument") "advanceOffset"
  for e in ← opt raw "fxAdvances" ([] : List Json) do
    let id ← payText e "id"
    let op ← payText e "operation"
    discard (payText e "document")
    ensure (!ids.contains id && !operations.contains op) "duplicateAdvance"
    ids := ids.insert id
    operations := operations.insert op
    ensure (["advance","return"].contains (← str e "kind") &&
      (← e.getObj?).size == (if has e "original" then 13 else 12) && !has e "advanceRef") "advanceFields"
    ordered := ordered.push (((← nat e "date"),(← nat e "minute"),id),e)
  let mut lots : Std.TreeMap String Advance := {}
  let mut offsets : Std.TreeMap String Offset := {}
  for ((day,minute,id),e) in ordered.toList.mergeSort (fun a b => compare a.1 b.1 != .gt) do
    let who ← payText e "person"
    let contract ← payText e "contract"
    let some policy := contracts[[who,contract]]? | throw "advanceContract"
    discard (payText policy "document")
    discard (payText policy "approvedBy")
    let scale ← nat policy "scale"
    let code ← payText policy "currency"
    let tax ← str policy "tax"
    let n ← nat e "foreignNet"
    let amount ← nat e "amount"
    ensure (validDate day && day ≤ asOf && (20250101 ≤ day || tax == "nonresident") && day ≤ 20261231 && minute < 1440 &&
      n > 0 && amount > 0 && (← str e "currency") == code && [1,10,100,1000].contains scale &&
      ["resident","nonresident"].contains tax) "advanceScope"
    let kind ← str e "kind"
    if kind == "advance" then
      let q ← paymentRate quotes code day
      ensure (!has e "original" && q.convert n scale == amount) "advanceTransfer"
      let due := if tax == "resident" then 0 else anniversary day (if day < 20260101 then 24 else 12)
      lots := lots.insert id {issue := e, quote := q, scale, units := n, tax := ← nat e "ipn", deadline := due}
      continue
    let ref ← payText e (if kind == "return" then "original" else "advanceRef")
    let some lot := lots[ref]? | throw "unknownAdvance"
    let sent ← nat lot.issue "date"
    let used := lot.applied+lot.returned
    ensure (lot.issue.getObjValD "person" == toJson who && lot.issue.getObjValD "contract" == toJson contract &&
      sent*1440+(← nat lot.issue "minute") < day*1440+minute && used+n ≤ lot.units) "advanceCapacity"
    let historic := lot.quote.convert (used+n) scale - lot.quote.convert used scale
    let stamp := obj [("id",toJson id),("date",toJson day),("minute",toJson minute),
      ("foreignNet",toJson n),("amount",toJson amount),("historical",toJson historic)]
    if kind == "return" then
      let q ← paymentRate quotes code day
      ensure (q.convert n scale == amount && (← nat e "ipn") == 0) "advanceReturn"
      let event := stamp.mergeObj (obj [("kind",toJson "return"),("rate",toJson q),
        ("difference",toJson ((historic : Int)-amount)),("document",e.getObjValD "document")])
      lots := lots.insert ref {lot with
        returned := lot.returned+n, restored := lot.restored+historic,
        refunded := lot.refunded+amount, events := lot.events.push event}
    else
      let doc ← payText e "act"
      let evidence ← payText e "offsetDocument"
      let some agreement := agreements[doc]? | throw "advanceAct"
      let signed ← nat ((terms.getD doc Json.null).getObjValD "act") "signedOn"
      ensure (sent < signed && signed ≤ day && agreement.scale == scale &&
        agreement.book.currency == code && amount == historic) "advanceOffset"
      let allocated := roundRatio (lot.tax*(lot.applied+n)) lot.units - lot.allocatedTax
      ensure (allocated ≤ (← nat e "ipn")) "advanceTaxReview"
      let event := stamp.mergeObj (obj [("kind",toJson "offset"),("act",toJson doc),
        ("document",toJson evidence),("advanceRef",toJson ref),("sent",toJson sent),
        ("prepaidIpn",toJson allocated)])
      let event := if sent < 20250101 then event.setObjVal! "signedOn" (toJson signed) else event
      lots := lots.insert ref {lot with
        applied := lot.applied+n, settled := lot.settled+amount,
        allocatedTax := lot.allocatedTax+allocated, events := lot.events.push event}
      offsets := offsets.insert id ⟨lot.quote,historic,event⟩
  let mut decisions : Std.TreeMap String TaxDecision := {}
  for raw in ← opt u "advanceTax" ([] : List Json) do
    let x ← fromJson? (α := TaxDecision) raw
    ensure (toJson x == raw && !decisions.contains x.advance &&
      ["expiry","followingDay","workingExpiry","workingFollowingDay"].contains x.timing) "advanceTaxDecision"
    decisions := decisions.insert x.advance x
  let mut reports := #[]
  for (_,lot) in lots do
    let left := lot.units-lot.returned-lot.applied
    let amount ← nat lot.issue "amount"
    ensure (lot.settled+lot.restored ≤ amount && (left > 0 || lot.settled+lot.restored == amount)) "advanceConservation"
    let head := obj (["id","document","operation","person","contract","date","currency","ipn"].map
      fun k => (k,lot.issue.getObjValD k))
    let mut head := head
    let key ← str head "id"
    let timing := (decisions[key]?.map (·.timing)).getD "expiry"
    head ← recognizeAdvance u lot head asOf timing
    if let some x := decisions[key]? then
      if has head "settledBy" then
        let zero := obj [("date",head.getObjValD "settledBy"),("income",toJson 0),("foreignNet",toJson 0)]
        discard (priceExpiry x zero lot quotes asOf)
      else
        ensure (has head "recognition") "advanceTaxScope"
        let tax ← priceExpiry x (head.getObjValD "recognition") lot quotes asOf
        head := head.setObjVal! "assessment" tax
      decisions := decisions.erase key
    reports := reports.push (head.mergeObj (obj [("rate",toJson lot.quote),("issued",toJson lot.units),
      ("scale",toJson lot.scale),("paid",toJson amount),("deadline",toJson lot.deadline),
      ("applied",toJson lot.applied),("returned",toJson lot.returned),("remaining",toJson left),
      ("settled",toJson lot.settled),("refunded",toJson lot.refunded),
      ("remainingBook",toJson (amount-lot.settled-lot.restored)),("unallocatedIpn",toJson (lot.tax-lot.allocatedTax)),
      ("fxDifference",toJson ((lot.restored : Int)-lot.refunded)),("events",toJson lot.events)]))
  ensure decisions.isEmpty "advanceTaxScope"
  return (offsets,reports)

def priceCash (j u : Json) (asOf : Nat) (payments : List Json) : R (List Json × Array Json) := do
  let quotes ← readQuotes u asOf
  let mut agreements : Std.TreeMap String FxAct := {}
  let services ← opt u "services" ([] : List Json)
  let mut terms : Std.TreeMap String Json := {}
  for s in ← opt (j.getObjValD "flows") "services" ([] : List Json) do
    terms := terms.insert (← payText (s.getObjValD "act") "document") s
  for item in services do
    if !has item "foreignFee" then continue
    let doc ← payText item "document"
    let some act := terms[doc]? | throw "unknownFxAct"
    let f := item.getObjValD "foreignFee"
    let code ← payText f "currency"
    let day ← nat (act.getObjValD "act") "signedOn"
    let some book := quotes[(code,"book",day)]? | throw "missingBookQuote"
    let fee ← nat (act.getObjValD "terms") "fee"
    let minor ← nat f "minor"
    let scale ← nat f "scale"
    ensure ((← opt item "cashBasis" false) && book.id == (← payText f "bookRate") &&
      [1,10,100,1000].contains scale && minor > 0 && book.convert minor scale == fee) "fxAgreement"
    let accrued ← opt f "recognitionOn" day
    if accrued != day then
      discard (payText f "recognitionEvidence")
      ensure (has f "recognitionRate" && validDate accrued && accrued/100 == day/100 &&
        day ≤ accrued) "recognitionPeriod"
    let recognition ← if has f "recognitionRate" then do
        let kind := if accrued < 20260101 then "market" else "official"
        let some q := quotes[(code,kind,accrued)]? | throw "missingRecognitionRate"
        ensure (q.id == (← payText f "recognitionRate")) "recognitionRate"
        pure (some q)
      else pure none
    agreements := agreements.insert doc {fee,minor,scale,book,recognition}
  let (offsets,reports) ← advances j u asOf payments quotes agreements terms
  let mut ordered := #[]
  for e in payments do
    let doc ← opt e "act" ""
    let currency ← opt e "currency" "KZT"
    if currency == "KZT" then
      ensure (!has e "foreignGross" && !has e "foreignNet" && !(agreements.contains doc && has e "gross"))
        "fxCurrency"
    else
      ensure (agreements.contains doc) "unapprovedFx"
      ordered := ordered.push (((← nat e "date"),(← nat e "minute"),(← payText e "id")),e)
  -- Reversal is a separate decision, ordered between the return and any new payment.
  let mut undos : Std.HashSet String := {}
  for r in ← opt (j.getObjValD "events") "ipnAdjustments" ([] : List Json) do
    if (← str r "action") != "reverse" then continue
    let doc ← payText r "act"
    ensure (agreements.contains doc == has r "foreignGross") "fxReversalUnits"
    if agreements.contains doc then
      let id ← payText r "id"
      undos := undos.insert id
      ordered := ordered.push (((← nat r "date"),(← nat r "minute"),id),r)
  let mut credits : Std.TreeMap String FxCredit := {}
  let mut returns : Std.TreeMap String (String × Nat × Nat) := {}
  let mut result : Std.TreeMap String Json := {}
  for ((day,_,id),e) in ordered.toList.mergeSort (fun a b => compare a.1 b.1 != .gt) do
    let doc ← payText e "act"
    let some a := agreements[doc]? | throw "unapprovedFx"
    if undos.contains id then
      let ref ← payText e "original"
      let some (origin,_,_) := returns[ref]? | throw "fxReversalReturn"
      let units ← nat e "foreignGross"
      ensure (origin == doc && units > 0 && units ≤ a.used) "fxReversalScope"
      returns := returns.erase ref
      agreements := agreements.insert doc {a with used := a.used-units}
      continue
    ensure ((← str e "currency") == a.book.currency && validDate day && day ≤ asOf) "fxCurrency"
    let q ← if let some offset := offsets[id]? then pure offset.quote else paymentRate quotes a.book.currency day
    let net ← nat e "foreignNet"
    let transfer := (offsets[id]?.map (·.amount)).getD (q.convert net a.scale)
    let isReturn := (← str e "kind") == "return"
    if isReturn || has e "reissueOf" then
      ensure (net > 0 && transfer > 0 && transfer == (← nat e "amount") &&
        !["foreignGross","gross","ipn","other","refundOf"].any (has e)) "fxTransfer"
      let release ← if isReturn then do
          let ref ← payText e "original"
          let some c := credits[ref]? | throw "fxOriginal"
          ensure (doc == c.doc && net ≤ c.remaining && !has e "reissueOf") "fxReturn"
          let left := c.remaining-net
          let historic := c.rate.convert c.remaining a.scale - c.rate.convert left a.scale
          credits := credits.insert ref {c with remaining := left}
          returns := returns.insert id (doc,net,historic)
          pure historic
        else do
          let ref ← payText e "reissueOf"
          let some (origin,units,historic) := returns[ref]? | throw "fxReissue"
          ensure (origin == doc && net == units) "fxReissue"
          returns := returns.erase ref
          credits := credits.insert id ⟨doc,q,net⟩
          pure historic
      let diff := if isReturn then (release : Int)-transfer else (transfer : Int)-release
      let fx := (toJson q).mergeObj (obj [("foreignNet",toJson net),("scale",toJson a.scale),
        ("originalAmount",toJson release),("value",toJson transfer),("difference",toJson diff)])
      result := result.insert id (e.setObjVal! "cashFx" fx)
      continue
    ensure (a.recognition.all (fun r => r.date ≤ day)) "recognitionAfterPayment"
    let gross ← nat e "foreignGross"
    ensure (gross > 0 && net > 0 && net ≤ gross && a.used+gross ≤ a.minor) "fxCapacity"
    let book := a.book.convert (a.used+gross) a.scale - a.book.convert a.used a.scale
    ensure (book == (← nat e "gross")) "fxBookShare"
    let value := q.convert gross a.scale
    credits := credits.insert id ⟨doc,q,net⟩
    ensure (transfer > 0 && transfer == (← nat e "amount")) "fxTransfer"
    let fx := (toJson q).mergeObj (obj [("foreignGross",toJson gross),("foreignNet",toJson net),
      ("scale",toJson a.scale),("bookRate",toJson a.book.id),("book",toJson book),
      ("value",toJson value),("difference",toJson ((value : Int)-book))])
    let fx := if let some offset := offsets[id]? then fx.setObjVal! "advance" offset.proof else fx
    let fx := match a.recognition with
      | none => fx
      | some r =>
        let income := r.convert (a.used+gross) a.scale - r.convert a.used a.scale
        fx.mergeObj (obj [("recognition",toJson r),("taxGross",toJson income),
          ("fullIncome",toJson (r.convert a.minor a.scale))])
    result := result.insert id (e.setObjVal! "cashFx" fx)
    agreements := agreements.insert doc {a with used := a.used+gross}
  for e in payments do
    if (← opt e "currency" "KZT") == "KZT" then
      ensure (!credits.contains (← opt e "original" "") && !returns.contains (← opt e "reissueOf" "")) "fxCurrency"
  return (payments.map (fun e => result.getD ((str e "id").toOption.getD "") e),reports)

end Payroll.Domain.Existing
