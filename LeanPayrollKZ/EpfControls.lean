import LeanPayrollKZ.ZupEpf
import LeanPayrollKZ.Cashflow

namespace Payroll.Domain.EpfControls
open Lean

-- EPF carries unrounded decimal strings in tenge. Reject any lost fraction.
private def money (row : Json) (key : String) : R Int := do
  let s ← str row key
  let neg := s.startsWith "-"
  let pieces := (if neg then s.drop 1 else s).splitOn "."
  let major := pieces.headD ""
  let frac := pieces[1]?.getD "00"
  ensure (pieces.length ≤ 2 && major.length ≤ 18 && frac.length ≤ 2 &&
    !major.isEmpty && !frac.isEmpty && major.toList.all Char.isDigit &&
    frac.toList.all Char.isDigit) "epfAmount"
  let some n := (major ++ frac ++ (if frac.length == 1 then "0" else "")).toNat? | throw "epfAmount"
  return if neg then -(n : Int) else n

private def period (m : Nat) := s!"{m/100}-{if m%100 < 10 then "0" else ""}{m%100}"

def task (j : Json) : R Json := do
  let start ← nat j "start"
  let stop ← nat j "stop"
  let date ← nat j "asOf"
  let y := stop / 100
  let q := stop % 100 / 3
  ensure ((y == 2025 || y == 2026) && q ≥ 1 && q ≤ 4 && stop == y*100+q*3 &&
    (start == y*100+1 || start == stop-2) && validDate date && date/100 == stop &&
    ((← field j "liquidation") || civilNext date / 100 != stop)) "epfQuarter"
  ensure (ZupEpf.uuid (← str j "organization") && (← str j "release").startsWith "3.1." &&
    !(← str j "snapshot").isEmpty) "epfControlScope"
  let selected ← str j "register"
  ensure (["", "ВзаиморасчетыССотрудниками", "ЗарплатаКВыплате",
    "БухгалтерскиеВзаиморасчетыССотрудниками"].contains selected) "epfBalanceSource"
  let ref ← str j "reportRef"
  ensure (ref == "" || ZupEpf.uuid ref) "epfReportRef"
  return j.setObjVal! "quarter" (toJson s!"{y}-Q{q}")

private structure Account where
  net : Int := 0
  paid : Int := 0
  refunded : Int := 0
  closing : Int := 0
  ipn : Int := 0
  opv : Int := 0
  paidIncome : Int := 0
  allocated : Bool := true

private structure Transfer where
  base : Json
  amount : Nat := 0
  allocated : Bool := true
  ipn : Nat := 0
  opv : Nat := 0
  income : Nat := 0

private def event (v : Transfer) : Json :=
  let e := v.base.setObjVal! "amount" (toJson v.amount)
  if !v.allocated then e else
    ((e.setObjVal! "ipn" (toJson v.ipn)).setObjVal! "opv" (toJson v.opv)).setObjVal! "paidIncome" (toJson v.income)

private def id (ref employee : String) (m : Nat) := s!"{ref}/{employee}/{m}"

private def allocation (row : Json) : R (Bool × Nat × Nat × Nat) := do
  let keys := ["ipn","opv","paidIncome"]
  if !keys.all (has row) then
    for k in keys do
      if has row k then ensure ((← money row k) ≥ 0) "epfAllocation"
    return (false,0,0,0)
  let a ← money row "ipn"
  let b ← money row "opv"
  let c ← money row "paidIncome"
  ensure (a ≥ 0 && b ≥ 0 && c ≥ 0) "epfAllocation"
  return (true,a.toNat,b.toNat,c.toNat)

private def checkSources (j : Json) (selected : String) : R (Array String) := do
  let mut issues := #[]
  let mut counts : Std.TreeMap (String × String) Nat := {}
  let mut register := ""
  for src in ← rows j "sources" do
    let role ← str src "role"
    let name ← str src "source"
    ensure ((← str src "status") == "ok") "epfControlAccess"
    ensure (!counts.contains (role,name) && !name.isEmpty) "epfDuplicateSource"
    if ["ledger","opening","closing"].contains role then
      ensure (name.startsWith "AccumulationRegister_" && (register == "" || name == register)) "epfBalanceSource"
      ensure (selected == "" || name == "AccumulationRegister_" ++ selected) "epfBalanceSource"
      register := name
    else if role == "bank" then
      ensure (name.startsWith "Document_") "epfPaymentSource"
      if ((← opt src "dateField" "").endsWith ".Дата") && !issues.contains "documentDateOnly" then
        issues := issues.push "documentDateOnly"
    else ensure (role == "form") "epfControlRole"
    counts := counts.insert (role,name) (← nat src "count")
  for role in ["ledger","bank","opening","closing","form"] do
    ensure (counts.toList.any (fun e => e.1.1 == role)) "epfMissingControl"
  for row in ← rows j "rows" do
    let key := (← str row "role",← str row "source")
    let n := counts.getD key 0
    ensure (n > 0) "epfControlCount"
    counts := counts.insert key (n-1)
  ensure (counts.toList.all (fun e => e.2 == 0)) "epfControlCount"
  return issues

def collect (j : Json) : R Json := do
  let t ← task (← j.getObjVal? "task")
  let start ← nat t "start"
  let last ← nat t "asOf"
  let mut people : Std.TreeMap String String := {}
  for emp in ← rows j "employees" do
    for (ref,_) in (← (← emp.getObjVal? "refs").getObj?).fold (fun a k v => (k,v)::a) [] do
      ensure (ZupEpf.uuid ref && !people.contains ref) "epfEmployee"
      people := people.insert ref (← str emp "person")
  let mut issues ← checkSources j (← str t "register")
  let mut accounts : Std.TreeMap (String × Nat) Account := {}
  let mut transfers : Std.TreeMap (String × String) Transfer := {}
  let mut seen : Std.TreeSet (String × String × Nat) := {}
  let mut balances : Std.TreeSet (String × String × Nat) := {}
  let mut initial : Std.TreeMap (String × Nat) (Int × Int × Int × String) := {}
  for r in ← rows j "rows" do
    let role ← str r "role"
    if role == "form" then continue
    let employee ← str r "employee"
    let some person := people.get? employee | throw "unmappedEmployee"
    let m ← nat r "month"
    ensure (validDate (100*m+1) && m ≤ last / 100) "epfControlMonth"
    let key := (person,m)
    let amount ← money r "amount"
    let a := accounts.getD key {}
    if role == "opening" || role == "closing" then
      ensure (!balances.contains (role,employee,m)) "epfDuplicateBalance"
      balances := balances.insert (role,employee,m)
      if role == "opening" then
        ensure (m < start) "epfOpening"
        let ipn ← money r "ipn"
        let opv ← money r "opv"
        ensure (ipn ≥ 0 && opv ≥ 0) "epfOpening"
        let kind ← opt r "incomeType" "wage"
        let (net,tax,pension,oldKind) := initial.getD key (0,0,0,kind)
        ensure (kind == oldKind) "epfOpeningType"
        initial := initial.insert key (net+amount,tax+ipn,pension+opv,kind)
        accounts := accounts.insert key {a with net := a.net+amount}
      else accounts := accounts.insert key {a with closing := a.closing+amount}
      continue
    let ref ← str r "ref"
    let line ← nat r "line"
    ensure (ZupEpf.uuid ref && line > 0 && !seen.contains (role,ref,line)) "epfDuplicateMovement"
    seen := seen.insert (role,ref,line)
    let date ← nat r "date"
    ensure (validDate date && date/100 ≥ start && date ≤ last && date/100 ≥ m) "epfControlDate"
    let kind ← str r "kind"
    if role == "ledger" && kind == "accrual" then
      ensure (m ≥ start) "epfPriorAccrual"
      accounts := accounts.insert key {a with net := a.net+amount}
      continue
    ensure (["payment","return"].contains kind && amount > 0) "epfMovement"
    let (known,ipn,opv,income) ← allocation r
    if !known && !issues.contains "missingAllocation" then issues := issues.push "missingAllocation"
    let token := id ref employee m
    let mut base := obj [("id",toJson token),("date",toJson date),("kind",toJson kind),
      ("person",toJson person),("period",toJson (period m))]
    if kind == "return" then
      let orig ← str r "reference"
      ensure (ZupEpf.uuid orig && orig != ref) "epfReturnReference"
      base := base.setObjVal! "reference" (toJson (id orig employee m))
    let v := transfers.getD (role,token) {base}
    ensure (v.base == base) "epfConflictingMovement"
    transfers := transfers.insert (role,token) {v with
      amount := v.amount+amount.toNat
      allocated := known && v.allocated, ipn := v.ipn+ipn, opv := v.opv+opv, income := v.income+income}
    if role == "ledger" then
      let sign : Int := if kind == "payment" then 1 else -1
      accounts := accounts.insert key {a with
        paid := a.paid + (if kind == "payment" then amount else 0)
        refunded := a.refunded + (if kind == "return" then amount else 0)
        allocated := a.allocated && known
        ipn := a.ipn+sign*ipn, opv := a.opv+sign*opv, paidIncome := a.paidIncome+sign*income}
  let mut opening := #[]
  for ((person,m),(net,tax,pension,kind)) in initial.toList do
    opening := opening.push (obj [("person",toJson person),("period",toJson (period m)),
      ("net",toJson net),("ipn",toJson tax),("opv",toJson pension),("incomeType",toJson kind)])
  let mut ledger := #[]
  for ((person,m),a) in accounts.toList do
    let mut row := obj [("person",toJson person),("period",toJson (period m)),
      ("net",toJson a.net),("paid",toJson a.paid),("returned",toJson a.refunded),
      ("balance",toJson a.closing),("due",toJson a.closing.toNat),("overpaid",toJson (-a.closing).toNat)]
    if a.allocated then
      row := ((row.setObjVal! "ipnPaid" (toJson a.ipn)).setObjVal! "opvPaid" (toJson a.opv)).setObjVal! "paidIncome" (toJson a.paidIncome)
    ledger := ledger.push row
  let mut events := #[]
  let mut movements := #[]
  let mut months : Std.TreeMap String (List Json) := {}
  for ((role,_),v) in transfers.toList do
    let e := event v
    if role == "bank" then events := events.push e
    else
      movements := movements.push e
      let k := period ((← nat e "date") / 100)
      months := months.insert k (e::months.getD k [])
  let mut cash := #[]
  for (k,es) in months.toList do
    cash := cash.push (k,← cashMonth (toJson es))
  let mut request := obj [("quarter",← t.getObjVal? "quarter"),("confirmed",toJson true)]
  if ← field t "liquidation" (α := Bool) then request := request.setObjVal! "liquidation" (toJson last)
  let payments := obj [("asOf",toJson last),("events",toJson events),("opening",toJson opening),
    ("corrections",← j.getObjVal? "corrections"),("forms",toJson [request])]
  let control := obj [("accounts",toJson ledger),("movements",toJson movements),("cash",obj cash.toList)]
  return obj [("payments",payments),("balances",control),("issues",toJson issues)]

end Payroll.Domain.EpfControls
