import LeanPayrollKZ.RuleInput

namespace Payroll.Domain.ZupEpf
open Lean

private def monthIndex (ym : Nat) : R Nat := do
  ensure (202501 ≤ ym && ym ≤ 202612 && 1 ≤ ym%100 && ym%100 ≤ 12) "epfPeriod"
  return ym/100 * 12 + ym%100

private def discover (o : Json) : R Json := do
  let entity ← str o "entity"
  let table ← str o "table"
  let fields ← o.getObjVal? "fields"
  let kind := (entity.splitOn "_").headD ""
  ensure (["Document","AccumulationRegister","CalculationRegister","InformationRegister"].contains kind &&
    entity.length > kind.length+1 && (kind == "Document" || table.isEmpty)) "epfEntity"
  ensure ((← fields.getObj?).size > 0) "epfFields"
  for (_,v) in (← fields.getObj?).fold (fun xs k v => (k,v)::xs) [] do
    ensure (!(← v.getStr?).isEmpty) "epfFieldType"
  let mut mapping := obj []
  for (role, choices) in [("org",["Организация"]),("month",["МесяцНачисления","Месяц","ПериодРегистрации","Период","Дата"]),
      ("employee",["Сотрудник","ФизическоеЛицо"]),("amount",["Результат","Сумма","Начислено"])] do
    if let some key := choices.find? (has fields ·) then
      mapping := mapping.setObjVal! role (toJson key)
  let selector := if table.isEmpty then entity else entity ++ "." ++ table
  let hasScope := (← opt fields "Организация" "") == "СправочникСсылка.Организации" &&
    (← opt fields (← opt mapping "month" "") "") == "Дата"
  return obj [("entity",toJson entity),("table",toJson table),("fields",mapping),
    ("selector",toJson selector),("scoped",toJson hasScope)]

private def uuid (s : String) : Bool :=
  let parts := s.splitOn "-"
  parts.map String.length == [8,4,4,4,12] && s != "00000000-0000-0000-0000-000000000000" &&
    parts.all (fun t => t.toList.all (fun c => "0123456789abcdefABCDEF".contains c))

private def inRange (s : String) (lo hi : Nat) : Bool := Id.run do
  let [d,t] := s.splitOn "T" | return false
  let dp := d.splitOn "-"
  let tp := t.splitOn ":"
  let [h,m,sec] := tp.map (fun x => x.toNat?.getD 100) | return false
  let day := (String.join dp).toNat?.getD 0
  return dp.map String.length == [4,2,2] && tp.map String.length == [2,2,2] &&
    h < 24 && m < 60 && sec < 60 && validDate day && lo ≤ day/100 && day/100 ≤ hi

-- Never use floating point for 1C numeric resources, including negative corrections.
private def decimalText (s : String) : Bool :=
  let parts := (if s.startsWith "-" then s.drop 1 else s).splitOn "."
  parts.length ≤ 2 && parts.all (fun p => !p.isEmpty && p.toList.all Char.isDigit)

private def checkValues (row fields : Json) (month : String) (doc table : Bool) : R Unit := do
  for key in (← row.getObj?).fold (fun xs k _ => k::xs) [] do
    ensure (has fields key) "epfColumn"
    let value ← row.getObjVal? key
    let kind ← str fields key
    if key == "LineNumber" then
      ensure (value.getNat?.toOption.getD 0 > 0) "epfValue"
    else if ["Active","Posted","DeletionMark"].contains key then
      ensure (value.getBool?.isOk && kind == "Булево") "epfValue"
    else if ["Сотрудник","ФизическоеЛицо"].contains key then
      ensure (uuid (value.getStr?.toOption.getD "")) "epfValue"
    else if key == "RecordType" then
      ensure (["Receipt","Expense"].contains (value.getStr?.toOption.getD "")) "epfValue"
    else if kind == "Число" then
      ensure (decimalText (value.getStr?.toOption.getD "")) "epfValue"
    else if !["Ref_Key","Recorder","Организация",month,"Сумма","Результат","Начислено"].contains key then
      throw "epfColumn"
  if doc then
    ensure (has row "Posted" && has row "DeletionMark" && (!table || has row "LineNumber")) "epfValue"
  else
    for key in ["Recorder","LineNumber","Active","RecordType"] do
      ensure (!has fields key || has row key) "epfValue"

private def checkSource (j o src : Json) (catalog : Bool) : R String := do
  let status ← str o "status"
  let data ← rows o "rows"
  ensure (data.length == (← nat o "count") && data.length ≤ 50000) "epfCount"
  if catalog then
    ensure (status == "catalog" && data.isEmpty) "epfStatus"
    return status
  if status != "ok" then
    ensure (["scope","denied","unsupported","query","limit"].contains status && data.isEmpty) "epfStatus"
    return status
  if data.isEmpty then return "empty"
  let mapping ← src.getObjVal? "fields"
  let fields ← o.getObjVal? "fields"
  let org ← str mapping "org"
  let month ← str mapping "month"
  let amount ← opt mapping "amount" ""
  let typesOK := (← str fields org) == "СправочникСсылка.Организации" &&
    (← str fields month) == "Дата" && (amount == "" || (← opt fields amount "") == "Число")
  let doc := (← str o "entity").startsWith "Document_"
  let table := (← str o "table") != ""
  let lo ← nat j "start"
  let hi ← nat j "stop"
  let organization ← str j "organization"
  let mut seen : Std.TreeSet (String × Nat) := {}
  for row in data do
    checkValues row fields month doc table
    ensure ((← str row org) == organization) "epfRowOrganization"
    ensure (inRange (← str row month) lo hi) "epfRowPeriod"
    if doc || (has row "Recorder" && has row "LineNumber") then
      let ref ← str row (if doc then "Ref_Key" else "Recorder")
      ensure (uuid ref) "epfReference"
      let line ← if doc && !table then pure 0 else nat row "LineNumber"
      ensure (!seen.contains (ref,line)) "epfDuplicateRow"
      seen := seen.insert (ref,line)
  return if typesOK then "ok" else "typeReview"

private def indexCatalog (j c : Json) : R (Std.TreeMap (String × String) Json) := do
  ensure ((← str c "mode") == "catalog" && (← str c "format") == (← str j "format")) "epfCatalog"
  for k in ["configuration","release","platform"] do
    ensure ((← str c k) == (← str j k)) "epfReleaseChanged"
  let mut index : Std.TreeMap (String × String) Json := {}
  for o in ← rows c "objects" do
    let key := (← str o "entity", ← str o "table")
    ensure (!index.contains key) "epfDuplicateObject"
    let _ ← checkSource c o (← discover o) true
    index := index.insert key (← o.getObjVal? "fields")
  return index

private def checkBinding (j : Json) (objects : List Json) : R Unit := do
  let config ← j.getObjVal? "binding"
  ensure ((← str j "mode") == "data" && has j "baseline") "epfCatalogRequired"
  ensure ((← str config "organizationRef") == (← str j "organization") &&
    (← str config "release") == (← str j "release") &&
    (← nat config "start") == (← nat j "start") &&
    (← nat config "stop") == (← nat j "stop")) "epfConfigScope"
  let specs ← rows config "sources"
  ensure (specs.length == objects.length) "epfConfigSources"
  for spec in specs do
    let entity ← str spec "entity"
    let table ← opt spec "table" ""
    let some o := objects.find? (fun o => (str o "entity").toOption == some entity &&
        (str o "table").toOption == some table) | throw "epfConfigSources"
    let fields ← o.getObjVal? "fields"
    let mapping ← spec.getObjVal? "fields"
    let discovered ← (← discover o).getObjVal? "fields"
    for k in ["month","org"] do
      ensure ((← str mapping k) == (← str discovered k)) "epfConfigScope"
    let employee ← str mapping "employee"
    ensure (["Сотрудник","ФизическоеЛицо"].contains employee && has fields employee) "epfEmployee"
    if entity.startsWith "Document_" then
      ensure ((← str fields (← str mapping "amount")) == "Число") "epfMetricType"
    else
      let metrics ← (← spec.getObjVal? "metrics").getObj?
      for v in metrics.fold (fun xs _ v => v::xs) [] do
        ensure ((← str fields (← v.getStr?)) == "Число") "epfMetricType"

def inspectPacket (j : Json) : R Json := do
  ensure ((← str j "format") == "LeanPayrollKZ.EPF/1") "epfFormat"
  let start ← monthIndex (← nat j "start")
  let stop ← monthIndex (← nat j "stop")
  ensure (start ≤ stop) "epfPeriod"
  let objects ← rows j "objects"
  ensure (!objects.isEmpty) "epfEmpty"
  let release ← str j "release"
  let configuration ← str j "configuration"
  let platform := (← str j "platform").splitOn "."
  ensure (platform.length == 4 && platform.all (fun x => x.toNat?.isSome)) "epfPlatform"
  let version := release.splitOn "."
  ensure (version.length == 4 && version.all (fun x => x.toNat?.isSome)) "epfRelease"
  let recognized := release.startsWith "3.1." && configuration.startsWith "ЗарплатаИУправлениеПерсоналом" &&
    (configuration.splitOn "Казахстан").length > 1
  let mut issues := if recognized then [] else ["configurationReview"]
  let mode ← str j "mode"
  let catalog := mode == "catalog"
  ensure (catalog || mode == "data") "epfMode"
  let org ← str j "organization"
  ensure (if catalog then org.isEmpty else uuid org) "epfOrganization"
  let checked := has j "baseline"
  let index ← if checked then indexCatalog j (← j.getObjVal? "baseline") else pure {}
  let mut seen : Std.TreeSet (String × String) := {}
  let mut total := 0
  let mut sources := #[]
  for o in objects do
    let key := (← str o "entity", ← str o "table")
    ensure (!seen.contains key) "epfDuplicateObject"
    seen := seen.insert key
    if checked then
      ensure (index.get? key == some (← o.getObjVal? "fields")) "epfSchemaChanged"
    let src ← discover o
    let status ← checkSource j o src catalog
    total := total + (← nat o "count")
    ensure (total ≤ 50000) "epfCount"
    if !catalog && status != "ok" && !issues.contains status then issues := status::issues
    sources := sources.push ((src.setObjVal! "status" (toJson status)).setObjVal! "count" (toJson (← nat o "count")))
  if has j "binding" && issues.isEmpty then checkBinding j objects
  let status := if !issues.isEmpty then "review" else if catalog then "catalog" else "extracted"
  return obj [("status",toJson status),("payrollVerified",toJson false),("schemaChecked",toJson checked),
    ("release",toJson release),("platform",toJson (← str j "platform")),
    ("configuration",toJson configuration),("months",toJson (stop-start+1)),
    ("issues",toJson issues),("sources",toJson sources)]

end Payroll.Domain.ZupEpf
