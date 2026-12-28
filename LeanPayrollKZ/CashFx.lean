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
      validDate q.date && q.date ≤ asOf && toJson q == raw) "invalidQuote"
    ensure (!result.contains key && !ids.contains q.id) "duplicateQuote"
    result := result.insert key q
    ids := ids.insert q.id
  return result

private structure FxAct where
  fee : Nat
  minor : Nat
  scale : Nat
  book : Quote
  used : Nat := 0

private def paymentRate (quotes : Quotes) (currency : String) (d : Nat) : R Quote := do
  let (kind,day) ← if d < 20260101 then do
      let some prior := (allDates.filter (fun t => t < d && dayNorm t 5 40 > 0)).getLast?
        | throw "noPriorWorkday"
      pure ("market",prior)
    else pure ("official",d)
  let some q := quotes[(currency,kind,day)]? | throw ("missingQuote " ++ currency ++ " " ++ toString day)
  return q

private structure FxCredit where
  doc : String
  rate : Quote
  remaining : Nat

def priceCash (j u : Json) (asOf : Nat) (payments : List Json) : R (List Json) := do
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
    agreements := agreements.insert doc {fee,minor,scale,book}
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
  let mut credits : Std.TreeMap String FxCredit := {}
  let mut returns : Std.TreeMap String (String × Nat × Nat) := {}
  let mut result : Std.TreeMap String Json := {}
  for ((day,_,id),e) in ordered.toList.mergeSort (fun a b => compare a.1 b.1 != .gt) do
    let doc ← payText e "act"
    let some a := agreements[doc]? | throw "unapprovedFx"
    ensure ((← str e "currency") == a.book.currency && validDate day && day ≤ asOf) "fxCurrency"
    let q ← paymentRate quotes a.book.currency day
    let net ← nat e "foreignNet"
    let transfer := q.convert net a.scale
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
    let residence := e.getObjValD "cashResidence"
    if residence.getObjValD "tax" == toJson "resident" then
      ensure (residence.getObjValD "fxBasis" == toJson "book" &&
        (payText residence "fxDecision").isOk) "residentFxReview"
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
    result := result.insert id (e.setObjVal! "cashFx" fx)
    agreements := agreements.insert doc {a with used := a.used+gross}
  for e in payments do
    if (← opt e "currency" "KZT") == "KZT" then
      ensure (!credits.contains (← opt e "original" "") && !returns.contains (← opt e "reissueOf" "")) "fxCurrency"
  return payments.map (fun e => result.getD ((str e "id").toOption.getD "") e)

end Payroll.Domain.Existing
