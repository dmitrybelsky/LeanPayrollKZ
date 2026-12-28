import LeanPayrollKZ.ServiceActs

namespace Payroll.Domain.Existing
open Lean

abbrev Job := String × String
abbrev Key := Job × String

def job (r : Json) : R Job := do
  return (← payText r "person", ← payText r "contract")

structure ShiftMonth where
  document : String
  department : String
  order : String
  version : String
  approvedOn : Nat
  terms : List Json
  minutes : Nat := 0
  night : Nat := 0
  special : Nat := 0
  overlap : Nat := 0
  overtime : Nat := 0
  base : Nat := 0
  nightPay : Int := 0
  pay : Nat := 0
  premium : Nat := 0
  pieces : Array Json := #[]

structure Flows where
  shifts : Std.TreeMap Key ShiftMonth := {}
  norms : Std.TreeMap Key Nat := {}
  absences : Std.TreeSet (String × String × Nat) := {}
  leaveBalances : Std.TreeMap Key (Array Json) := {}
  benefits : Std.TreeMap Key Int := {}
  services : Std.TreeMap (String × Nat) Json := {}
  postings : Std.TreeMap Key (Array Json) := {}
  warnings : Array Json := #[]

private def post (state : Flows) (key : Key) (doc version kind : String) (value : Int) (postedOn : Nat) : Flows :=
  let entry := obj [("document",toJson doc),("version",toJson version),("kind",toJson kind),("value",toJson value),("postedOn",toJson postedOn)]
  {state with postings := state.postings.insert key ((state.postings.getD key #[]).push entry)}

-- The overlap supplement is the residual after rounding each cumulative
-- tariff, so splitting one charge never creates a second night payment.
def specialAmount (pay base night : Int) := pay - base - night

theorem shift_total (pay base night overtime : Int) :
    base + night + specialAmount pay base night + overtime = pay + overtime := by
  unfold specialAmount
  omega

private def readShifts (inputs policy : Json) (org : String) (asOf : Nat) : R Flows := do
  let mut state : Flows := {}
  let mut approved ← indexLines (← rows policy "shifts") ["id"]
  let mut seen : Std.HashSet String := {}
  let mut attendance : Std.TreeMap (String × Nat) (List (Nat × Nat)) := {}
  for item in ← rows inputs "shifts" do
    let doc ← payText item "id"
    let some a := approved[[doc]]? | throw "shiftDocument"
    approved := approved.erase [doc]
    let q ← item.getObjVal? "request"
    let version ← payText q "version"
    ensure (["version","windows"].all (fun k => q.getObjValD k == a.getObjValD k)) "shiftApproval"
    let history ← opt item "history" ([] : List Json)
    let mut journal := #[]
    let mut priorRun := Json.null
    let mut latest := 0
    for entry in history ++ [q] do
      let confirmation := entry.getObjValD "confirmation"
      let day ← nat confirmation "approvedOn"
      ensure ((← payText entry "organization") == org && !has entry "archive" &&
        latest ≤ day && day ≤ asOf) "shiftApproval"
      latest := day
      for receipt in ← rows confirmation "attempts" do
        let id ← payText receipt "receipt"
        ensure (!seen.contains id) "reusedShiftReceipt"
        seen := seen.insert id
      let mut raw := entry
      if has raw "correction" then
        let change := raw.getObjValD "correction"
        if !has change "previous" then
          raw := raw.setObjVal! "correction" (change.setObjVal! "previous" priorRun)
      if !has raw "calculation" then
        let lines ← shiftCharges raw
        let ref := doc ++ "/" ++ (← payText raw "version")
        let run := obj [("ids",toJson [ref ++ "/pay",ref ++ "/ot"]),("inputs",raw),("lines",lines)]
        raw := raw.setObjVal! "calculation" run
      priorRun := raw.getObjValD "calculation"
      journal := journal.push raw
    let report ← shiftJournal (obj [("history",toJson journal.pop),("request",journal.back?.getD Json.null)])
    ensure (["matched","calculationCurrent","periodsPinned"].all
      (fun k => report.getObjValD k == toJson true)) "shiftAudit"
    let terms ← rows q "terms"
    for charge in ← rows report "charges" do
      let w ← charge.getObjVal? "window"
      let last ← nat w "periodEnd"
      ensure (last ≤ asOf) "futureWindow"
      let owner ← job w
      let parts ← rows charge "pieces"
      let first := parts.headD Json.null
      let dept ← payText first "department"
      let order ← payText first "order"
      let linked ← terms.filterM fun t => do
        return (← job t) == owner && (← str t "id") == order
      ensure (!linked.isEmpty) "shiftTerms"
      let empty : ShiftMonth := {document := doc, department := dept, order, version, approvedOn := latest, terms := linked}
      let period := (← nat w "first") / 100
      let mut ym := period
      let mut expected := 0
      let splits ← opt w "monthlyNorms" ([] : List Nat)
      for i in [:13] do
        if ym > last / 100 then break
        let k := (owner,periodLabel ym)
        let n ← if period == last/100 then nat w "norm" else
          match splits[i]? with
          | some n => pure n
          | none => throw "monthlyNorms"
        expected := expected + n
        let prev := state.shifts.getD k empty
        ensure (prev.document == doc && prev.order == order && prev.department == dept) "shiftAssignment"
        state := {state with
          norms := state.norms.insert k (state.norms.getD k 0 + n),
          shifts := state.shifts.insert k prev}
        ym := if ym%100 == 12 then ym+89 else ym+1
        if ym > last / 100 then
          ensure (splits.length == (if period == last/100 then 0 else i+1)) "monthlyNorms"
      ensure (ym > last/100 && expected == (← nat w "norm")) "shiftNorm"
      let hour ← nat w "hour"
      let bp ← nat w "nightBP"
      let mut units := 0
      let mut nightUnits := 0
      let mut base := 0
      let mut premium := 0
      let mut amount := 0
      let mut rollback := 0
      for piece in parts do
        let date ← nat piece "date"
        let start ← nat piece "start"
        let stop ← nat piece "stop"
        let spans := attendance.getD (owner.1,date) []
        ensure (!spans.any (fun (a,b) => start < b && a < stop)) "overlappingShiftDocuments"
        attendance := attendance.insert (owner.1,date) ((start,stop)::spans)
        let k := (owner,periodLabel (date/100))
        let old := state.shifts.getD k empty
        ensure (old.document == doc && old.department == (← payText piece "department") &&
          old.order == (← payText piece "order") && (← job piece) == owner) "shiftAssignment"
        let paid ← nat piece "amount"
        let extra ← nat piece "rollbackMinutes"
        let early ← if extra > 0 then nat charge "rollbackPremium" else pure 0
        let special : Bool ← field piece "special"
        let minutes ← nat piece "minutes"
        let night ← nat piece "night"
        -- Difference of rounded cumulative values, as in chargeWindow.
        units := units + minutes * 10000
        nightUnits := nightUnits + night * (bp - 10000)
        let newBase := roundRatio (hour*units) 600000
        let newPremium := roundRatio (hour*(units+nightUnits)) 600000 - newBase
        let next := {old with
          base := old.base + (newBase - base)
          nightPay := old.nightPay + newPremium - premium
          minutes := old.minutes + minutes
          night := old.night + night
          special := old.special + (if special then minutes else 0)
          overlap := old.overlap + (if special then night else 0)
          overtime := old.overtime + extra
          pay := old.pay + paid
          premium := old.premium + early
          pieces := old.pieces.push piece}
        base := newBase
        premium := newPremium
        rollback := rollback + extra
        amount := amount + paid + early
        state := {state with
          shifts := state.shifts.insert k next
          absences := state.absences.insert (owner.1,owner.2,date)}
      ensure (base == (← nat charge "base") && premium == (← nat charge "nightPremium")) "shiftSplit"
      let late := (← nat charge "overtimePremium") - (← nat charge "rollbackPremium")
      ensure (amount + late == (← nat charge "amount")) "shiftConservation"
      let close := (owner, periodLabel (last/100))
      let prior := state.shifts.getD close empty
      let overtime := (← nat charge "overtime") - rollback
      if overtime > 0 then
        ensure (prior.document == doc) "shiftClose"
        let closed := {prior with premium := prior.premium + late, overtime := prior.overtime + overtime}
        state := {state with shifts := state.shifts.insert close closed}
  ensure approved.isEmpty "missingShift"
  for (k,s) in state.shifts do
    state := post state k s.document s.version "shift" s.base s.approvedOn
    let specialPay := specialAmount s.pay s.base s.nightPay
    if s.night > 0 || s.nightPay != 0 then state := post state k s.document s.version "night" s.nightPay s.approvedOn
    if s.special > 0 || specialPay != 0 then state := post state k s.document s.version "special" specialPay s.approvedOn
    if s.overtime > 0 then state := post state k s.document s.version "overtime" s.premium s.approvedOn
  return state

private def readLeaves (calculate : Json → Json) (state : Flows) (inputs policy events : Json)
    (org : String) (asOf : Nat) : R Flows := do
  let mut result := state
  let mut approved ← indexLines (← rows policy "leaves") ["person","order"]
  let mut payments ← indexLines (← rows events "payments") ["id"]
  for q in ← rows inputs "leaves" do
    let person ← payText q "person"
    let order ← payText q "order"
    let some a := approved[[person,order]]? | throw "leaveDocument"
    approved := approved.erase [person,order]
    let ledger ← benefitRevisions calculate q
    let changes ← rows ledger "changes"
    ensure ((← str q "mode") == "benefitRevisions" &&
      (changes.getLast?.getD Json.null).getObjValD "id" == a.getObjValD "version") "staleLeave"
    let days ← leaveDays ledger org result.absences
    result := {result with absences := days}
    for change in changes do
      let version ← payText change "id"
      ensure ((← nat change "date") ≤ asOf) "futureLeave"
      for w in ← rows change "warnings" do
        result := {result with warnings := result.warnings.push (obj [
          ("person",toJson person),("order",toJson order),("version",toJson version),("warning",w)])}
      for delta in ← rows change "items" do
        ensure ((← str delta "employer") == org) "foreignLeave"
        let k := ((person,← payText delta "contract"),periodLabel (← nat delta "month"))
        let value : Int ← field delta "total"
        result := {result with benefits := result.benefits.insert k (result.benefits.getD k 0 + value)}
        for kind in ["leave","sickness","compensation"] do
          let n : Int ← field delta kind
          if n != 0 then result := post result k order version kind n (← nat change "date")
    for b in ← rows ledger "balances" do
      ensure ((← str b "employer") == org) "foreignLeave"
      let k := ((person,← payText b "contract"),periodLabel (← nat b "month"))
      let detail := b.mergeObj (obj [("order",toJson order),("version",a.getObjValD "version")])
      let items := (result.leaveBalances.getD k #[]).push detail
      result := {result with leaveBalances := result.leaveBalances.insert k items}
      if (← field b "balance" (α := Int)) < 0 then
        result := {result with warnings := result.warnings.push (b.mergeObj (obj [
          ("person",toJson person),("order",toJson order),("warning",toJson "overpaymentReview")]))}
    for payment in ← rows ledger "payments" do
      let id ← payText payment "id"
      let some actual := payments[[id]]? | throw "missingLeavePayment"
      payments := payments.erase [id]
      ensure ((← payText actual "person") == person && (← payText payment "employer") == org &&
        ["cash","credit"].contains (← str actual "kind") &&
        ["contract","date","month","amount"].all (fun k => actual.getObjValD k == payment.getObjValD k))
        "leavePaymentMismatch"
  ensure approved.isEmpty "missingLeave"
  return result

def readFlows (calculate : Json → Json) (j scope : Json) (org : String) (asOf : Nat) : R Flows := do
  if !has scope "unified" then
    ensure (!has j "flows" && !has j "components") "unapprovedFlows"
    return {}
  let policy ← scope.getObjVal? "unified"
  let inputs ← j.getObjVal? "flows"
  ensure (has j "components" && ["organization","snapshot","revision"].all
    (fun k => inputs.getObjValD k == scope.getObjValD k)) "flowScope"
  let shifts ← readShifts inputs policy org asOf
  let mut result ← readLeaves calculate shifts inputs policy (j.getObjValD "events") org asOf
  let mut approved ← indexLines (← rows policy "services") ["document"]
  let mut cash : Std.TreeMap String (List Json) := {}
  let mut decisionsSeen : Std.HashSet String := {}
  for r in ← opt (j.getObjValD "events") "ipnAdjustments" ([] : List Json) do
    let doc ← payText r "act"
    let id ← payText r "id"
    let some a := approved[[doc]]? | throw "unknownAdjustmentAct"
    ensure ((← opt a "cashBasis" false) && !decisionsSeen.contains id &&
      (← nat r "date") ≤ asOf && !has r "kind" && !has r "amount") "cashAdjustment"
    for k in ["document","approvedBy","reason"] do discard (payText r k)
    decisionsSeen := decisionsSeen.insert id
    let event := r.setObjVal! "kind" (toJson "adjustment")
    cash := cash.insert doc (event :: cash.getD doc [])
  for e in ← rows (j.getObjValD "events") "payments" do
    ensure (!decisionsSeen.contains (← payText e "id")) "cashAdjustment"
    let doc ← opt e "act" ""
    if let some a := approved[[doc]]? then
      if ← opt a "cashBasis" false then
        ensure ((← job a) == (← job e) && (← nat e "month") == (← nat a "month")) "cashOwner"
        cash := cash.insert doc (e :: cash.getD doc [])
        continue
    ensure (!["ipn","gross","refundOf","reissueOf","other","certificateRef"].any (has e)) "unapprovedCash"
  let mut grouped : Std.TreeMap (String × Nat) (List Json) := {}
  for item in ← rows inputs "services" do
    let act ← item.getObjVal? "act"
    let terms ← item.getObjVal? "terms"
    let doc ← payText act "document"
    let some a := approved[[doc]]? | throw "serviceDocument"
    approved := approved.erase [doc]
    let owner ← job item
    let ym ← nat item "month"
    let id := (owner.1,ym)
    let fee ← nat terms "fee"
    ensure ((← job a) == owner && (← nat a "month") == ym && (← nat act "signedOn") ≤ asOf &&
      (← field terms "independent" : Bool) && fee > 0 && has terms "facts") "serviceScope"
    let k := (owner,periodLabel ym)
    ensure (!result.benefits.contains k && !result.shifts.contains k) "serviceContract"
    let data := obj [("department",toJson (← payText a "department")),("contract",toJson owner.2),
      ("person",toJson owner.1),("document",toJson doc),("act",act),("terms",terms)]
    let data := if has a "opening" then data.setObjVal! "opening" (a.getObjValD "opening") else data
    let mut data := data
    if has a "certificates" then
      let certs ← field a "certificates" (α := List ResidenceCertificate)
      ensure ((← opt a "cashBasis" false) && !certs.isEmpty &&
        toJson certs == a.getObjValD "certificates" && certs.all (·.received ≤ asOf)) "certificateScope"
      data := data.setObjVal! "certificates" (toJson certs)
    if ← opt a "cashBasis" false then
      ensure (has terms "treaty" && ym ≥ 202501 && ym ≤ 202612) "cashTreatyRequired"
      data := data.setObjVal! "cash" (toJson (cash.getD doc []))
    grouped := grouped.insert id (data :: grouped.getD id [])
  let mut decisions : Std.TreeMap (String × Nat) Json := {}
  for d in ← opt policy "serviceDecisions" ([] : List Json) do
    let k := (← payText d "person",← nat d "month")
    ensure (grouped.contains k && !decisions.contains k) "invalidServiceDecision"
    decisions := decisions.insert k d
  for (id,entries) in grouped do
    let month ← serviceMonth id.2 asOf entries decisions[id]?
    for a in ← rows month "acts" do
      let k := ((id.1,← str a "contract"),periodLabel id.2)
      result := post result k (← str a "document") "1" "service"
        (← nat (a.getObjValD "terms") "fee") (← nat (a.getObjValD "act") "signedOn")
    if id.2 / 100 == 2025 && (← byContract entries).length > 1 &&
        entries.any (fun r => ((nat (r.getObjValD "act") "signedOn").toOption.getD 0) < 20250208) then
      result := {result with warnings := result.warnings.push (obj [
        ("period",toJson (periodLabel id.2)),("person",toJson id.1),("warning",toJson "beforeClarification")])}
    result := {result with services := result.services.insert id month}
  ensure approved.isEmpty "missingService"
  return result

deriving instance FromJson for Slip

def serviceInput (m service : Json) (parts : List Json) : R Json := do
  let terms ← service.getObjVal? "terms"
  let act ← service.getObjVal? "act"
  ensure (!["servicePortions","serviceAct","services","gross","contracts","contractFacts","targetNet","assignment",
    "earnings","expenses","segments","payMix","sector"].any (has m)) "serviceProfile"
  let data := m.setObjVal! "serviceAct" act
  let data := if has service "servicePortions" then data.setObjVal! "servicePortions"
    (service.getObjValD "servicePortions") else data
  if parts.isEmpty then
    ensure ((← str m "regime") == "contract" && !has terms "treaty" &&
      !has terms "socialRounding" && !has terms "socialLimit") "serviceProfile"
    return (data.setObjVal! "contractFacts" (terms.getObjValD "facts")).setObjVal! "gross" (terms.getObjValD "fee")
  ensure ((← str m "regime") == "company") "serviceProfile"
  let total := (← parts.mapM (nat · "gross")).sum
  return (data.setObjVal! "gross" (toJson total)).setObjVal! "services" terms

-- The mixed assessment includes service deductions and fee, but its SO and
-- employer cost belong to employment. Service SO is withheld from the fee.
def serviceRows (item service input : Json) (parts : List Json) : R (List Json) := do
  let s ← field item "slip" (α := Slip)
  let mut wages := []
  let fee ← nat (service.getObjValD "terms") "fee"
  let source := if parts.isEmpty then item.getObjValD "slip" else item.getObjValD "services"
  let opv ← nat source "opv"
  let health ← nat source "vosms"
  let social ← nat source "so"
  let basic ← nat source (if parts.isEmpty then "basic_deduction" else "basic")
  let taxable ← nat source "taxable"
  let tax : Int ← field source "ipn"
  let held := (opv+health+social : Nat) + tax
  let net := (fee:Int)-held
  let oppv ← nat item "oppv"
  let collected ← opt (item.getObjValD "collection") "total" (0 : Nat)
  ensure (net ≥ 0 && tax ≥ 0) "serviceAllocation"
  if !parts.isEmpty then
    ensure (fee ≤ s.gross && fee ≤ s.gross_plus_employer && opv ≤ s.opv && health ≤ s.vosms &&
      taxable ≤ s.taxable && basic ≤ s.basic_deduction) "serviceSplit"
    let wage := {s with
      gross := s.gross-fee
      gross_plus_employer := s.gross_plus_employer-fee
      opv := s.opv-opv
      vosms := s.vosms-health
      ipn := s.ipn-tax
      basic_deduction := s.basic_deduction-basic
      taxable := s.taxable-taxable
      net := s.net + collected - net}
    let shares ← parts.mapM (fromJson? (α := ContractShare))
    wages ← fromJson? (← allocatePay shares wage (← nat item "month") (← opt input "hazardous" (0 : Nat)) oppv 0 [])
  let acts ← splitActs service source item basic taxable tax.toNat
  let allocated ← distributeWrits item input (wages ++ acts)
  let mut contracts ← joinActs (allocated.drop wages.length)
  if acts.length == 1 then
    contracts := contracts.map fun line => line.mergeObj (obj [
      ("serviceTiming",item.getObjValD "serviceTiming"),("serviceCalculation",source)])
  let all := allocated.take wages.length ++ contracts
  for name in ["gross","opv","vosms","ipn","net","opvr","oppv","oosms","sn","employer",
      "gross_plus_employer","taxable","basic_deduction","withheld","so"] do
    let total := (← all.mapM (fun a => field a name (α := Int))).sum
    let reference := if ["oppv","employer","withheld"].contains name then item else item.getObjValD "slip"
    let extra := if name == "so" && !parts.isEmpty then social else 0
    ensure (total == (← field reference name (α := Int)) + extra) ("serviceConservation " ++ name)
  return all

def componentCheck (actDetail : Bool) (result : Json) (actual : Array Json) (control : List Json) : R Json := do
  let keys := ["organization","department","person","contract","period","document","version","kind"]
  let mut expected := #[]
  for r in actual do
    let base := obj ((keys.take 5).map fun k => (k,r.getObjValD k))
    for c in ← rows r "components" do expected := expected.push (base.mergeObj c)
    if actDetail then
      for act in ← opt r "acts" ([] : List Json) do
        for name in ["opv","vosms","so","ipn","collected","net"] do
          expected := expected.push (base.mergeObj (obj [("document",act.getObjValD "document"),
            ("version",toJson "1"),("kind",toJson ("act." ++ name)),("value",act.getObjValD name)]))
  let a ← indexLines expected.toList keys
  for r in control do discard (field r "value" (α := Int))
  let b ← indexLines control keys
  let mut issues := (← rows result "differences").toArray
  let mut compared := 0
  for k in Std.TreeSet.ofList (a.keys ++ b.keys) do
    let x := (a.getD k Json.null).getObjValD "value"
    let y := (b.getD k Json.null).getObjValD "value"
    if a.contains k && b.contains k then compared := compared + 1
    if x != y then
      let delta := match x.getInt?,y.getInt? with
        | .ok l,.ok r => toJson (r-l)
        | _,_ => Json.null
      issues := issues.push (obj (keys.zip (k.map toJson) ++ [("field",toJson "component"),
        ("lean",x),("zup",y),("delta",delta)]))
  let initial ← str result "status"
  let status := if !issues.isEmpty then "different" else if expected.isEmpty then "partial" else initial
  return result.mergeObj (obj [("differences",toJson issues),("status",toJson status),("componentsCompared",toJson compared)])

def checkFlowHistory (prior current : Json) : R Unit := do
  ensure (has prior "flows" == has current "flows") "changedEvidence"
  if !has prior "flows" then return
  let old := prior.getObjValD "flows"
  let now := current.getObjValD "flows"
  for (name,keys) in [("shifts",["id"]),("leaves",["person","order"]),("services",["person","contract"])] do
    let byId := fun (r : Json) => if name == "services" then
      r.setObjVal! "document" ((r.getObjValD "act").getObjValD "document") else r
    let keys := if name == "services" then ["document"] else keys
    let after ← indexLines ((← rows now name).map byId) keys
    for entry in (← rows old name).map byId do
      let id ← keys.mapM (payText entry)
      let some next := after[id]? | throw "changedEvidence"
      if name == "shifts" then
        let before := (← opt entry "history" ([] : List Json)) ++ [entry.getObjValD "request"]
        let updated := (← opt next "history" ([] : List Json)) ++ [next.getObjValD "request"]
        ensure (updated.take before.length == before) "changedEvidence"
      else if name == "leaves" then
        for key in ["versions","payments"] do
          let before ← rows entry key
          ensure ((← rows next key).take before.length == before) "changedEvidence"
      else ensure (entry == next) "changedEvidence"

end Payroll.Domain.Existing
