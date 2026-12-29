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

-- Only aliases for resources the EPF actually projects. Never match a prefix
-- (ОПВ, ОПВР and ОППВ are different measures).
private def metrics : List (String × List String) :=
  [("gross",["Начислено"]), ("opv",["ОПВ","СуммаОПВ"]), ("vosms",["ВОСМС","СуммаВОСМС"]),
   ("ipn",["ИПН","СуммаИПН"]), ("net",["НаРуки","КВыплате"]), ("opvr",["ОПВР","СуммаОПВР"]),
   ("oppv",["ОППВ","СуммаОППВ"]), ("oosms",["ООСМС","СуммаООСМС"]), ("so",["СО","СуммаСО"]),
   ("sn",["СН","СуммаСН"]), ("gross_plus_employer",["Затраты"])]

private def autoMap (objects : List Json) (recognized : Bool) : R Json := do
  let mut specs := #[]
  let mut selectors := #[]
  let mut candidates : Std.TreeMap String (Array String) := {}
  let mut issues := if recognized then [] else ["configurationReview"]
  for o in objects do
    let info ← discover o
    let name ← str info "selector"
    let entity ← str info "entity"
    let doc := entity.startsWith "Document_"
    let fields ← o.getObjVal? "fields"
    let isType := fun k t => (str fields k).toOption == some t
    if !(← field info "scoped") || !isType "Сотрудник" "СправочникСсылка.Сотрудники" then continue
    let month ← str (← info.getObjVal? "fields") "month"
    let mapping := obj [("org",toJson "Организация"),("month",toJson month),("employee",toJson "Сотрудник")]
    let mut spec := obj [("entity",toJson entity),("fields",mapping)]
    if doc then
      if !["Document_НачислениеЗарплатыИВзносов","Document_НачислениеЗарплаты",
          "Document_НачислениеЗарплатыРаботникамОрганизаций"].contains entity ||
          (← str o "table") != "Начисления" then continue
      let amounts := ["Результат","Сумма","Начислено"].filter (fun k => isType k "Число")
      let docs := candidates.getD "document" #[]
      candidates := candidates.insert "document" (docs ++ (amounts.map (fun a => name ++ "." ++ a)).toArray)
      let [amount] := amounts | issues := ("amount:" ++ name)::issues; continue
      if !isType "Posted" "Булево" || !isType "DeletionMark" "Булево" ||
          !isType "Ref_Key" "UUID" || !isType "LineNumber" "Число" then
        issues := ("identity:" ++ name)::issues
        continue
      spec := spec.setObjVal! "fields" (mapping.setObjVal! "amount" (toJson amount))
      spec := spec.setObjVal! "table" (toJson "Начисления")
      spec := spec.setObjVal! "order" (toJson ["Ref_Key"])
      if has fields ("Header_" ++ amount) || has fields "Header_Сотрудник" then
        issues := ("shadow:" ++ name)::issues
    else
      if !isType "Recorder" "UUID" || !isType "LineNumber" "Число" || !isType "Active" "Булево" then continue
      let mut found := []
      let register := String.intercalate "_" (entity.splitOn "_").tail
      for (role,names) in metrics do
        let tax := ["ИПН","СН","СО","ОПВ","ОПВР","ОППВ","ООСМС","ВОСМС"].contains register
        let aliases := if tax && names.contains register then "Сумма"::names else names
        for key in aliases do
          if isType key "Число" then
            candidates := candidates.insert role ((candidates.getD role #[]).push (name ++ "." ++ key))
            found := (role,toJson key)::found
      if found.isEmpty then continue
      if has fields "RecordType" then issues := ("direction:" ++ name)::issues
      spec := spec.setObjVal! "metrics" (obj found)
      spec := spec.setObjVal! "order" (toJson ["Recorder","LineNumber"])
    let months := ["МесяцНачисления","Месяц","ПериодРегистрации","Период"].filter (has fields ·)
    if months.length != 1 || has fields "Header_Организация" || has fields ("Header_" ++ month) then
      issues := ("period:" ++ name)::issues
    selectors := selectors.push name
    specs := specs.push spec
  for role in "document" :: metrics.map Prod.fst do
    match (candidates.getD role #[]).size with
    | 0 => issues := ("missing:" ++ role)::issues
    | 1 => pure ()
    | _ => issues := ("ambiguous:" ++ role)::issues
  return obj [("status",toJson (if issues.isEmpty then "ready" else "review")),
    ("issues",toJson issues),("selectors",toJson selectors),
    ("selection",toJson (if issues.isEmpty then String.intercalate "," selectors.toList else "")),
    ("candidates",obj (candidates.toList.map (fun (key,values) => (key,toJson values)))),
    ("sources",if issues.isEmpty then toJson specs else toJson (#[] : Array Json))]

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
  let result := obj [("status",toJson status),("payrollVerified",toJson false),("schemaChecked",toJson checked),
    ("release",toJson release),("platform",toJson (← str j "platform")),
    ("configuration",toJson configuration),("months",toJson (stop-start+1)),
    ("issues",toJson issues),("sources",toJson sources)]
  if catalog then return result.setObjVal! "mapping" (← autoMap objects recognized)
  return result

-- V2 has bounded pages, independent of the total number of rows. Only the
-- importer owns the cursor. It never takes previous counters from the file.
def beginBatch (head : Json) : R Json := do
  ensure ((← str head "mode") == "batch" && (← str head "format") == "LeanPayrollKZ.EPF/2") "epfFormat"
  let size ← nat head "pageSize"
  ensure (size > 0 && size ≤ 5000) "epfPageSize"
  ensure (uuid (← str head "exportId")) "epfExportId"
  ensure (uuid (← str head "organization")) "epfOrganization"
  let objects ← rows head "objects"
  let catalog := obj [
    ("format",toJson "LeanPayrollKZ.EPF/1"),("mode",toJson "catalog"),("organization",toJson ""),
    ("configuration",toJson (← str head "configuration")), ("platform",toJson (← str head "platform")),
    ("release",toJson (← str head "release")),("start",toJson (← nat head "start")),
    ("stop",toJson (← nat head "stop")),("objects",toJson objects)]
  let input ← if has head "baseline" then
    pure (catalog.setObjVal! "baseline" (← head.getObjVal? "baseline")) else pure catalog
  let report ← inspectPacket input
  if has head "binding" then checkBinding (head.setObjVal! "mode" (toJson "data")) objects
  let zero := obj [("pages",toJson 0),("count",toJson 0)]
  return obj [("sources",← report.getObjVal? "sources"),("issues",← report.getObjVal? "issues"),
    ("months",← report.getObjVal? "months"),("last",toJson 0),("counts",toJson (List.replicate objects.length zero))]

def stepBatch (j : Json) : R Json := do
  let head ← j.getObjVal? "header"
  let state ← j.getObjVal? "state"
  let frame ← j.getObjVal? "frame"
  let mode ← str frame "mode"
  ensure ((← str frame "exportId") == (← str head "exportId")) "epfMixedExport"
  let counts := (← rows state "counts").toArray
  let sources := (← rows state "sources").toArray
  let mut issues : List String ← field state "issues"
  if mode == "page" then
    let n ← nat frame "source"
    ensure (n > 0 && n ≤ counts.size && n ≥ (← nat state "last")) "epfSourceOrder"
    let some current := counts[n-1]? | throw "epfSourceOrder"
    let some src := sources[n-1]? | throw "epfSourceOrder"
    let some o := (← rows head "objects")[n-1]? | throw "epfSourceOrder"
    let size ← nat head "pageSize"
    let num ← nat frame "number"
    let count ← nat frame "count"
    let before ← nat current "count"
    ensure (num == (← nat current "pages")+1 && before == (num-1)*size) "epfPageOrder"
    ensure (count > 0 && count ≤ size) "epfPageSize"
    let part := ((o.setObjVal! "rows" (← frame.getObjVal? "rows")).setObjVal! "count" (toJson count)).setObjVal! "status" (toJson "ok")
    let status ← checkSource head part src false
    ensure (status == "ok") "epfPageType"
    let next := obj [("pages",toJson num),("count",toJson (before+count))]
    return (state.setObjVal! "last" (toJson n)).setObjVal! "counts" (toJson (counts.set! (n-1) next))
  ensure (mode == "end") "epfFrame"
  let totals := (← rows frame "totals").toArray
  ensure (totals.size == counts.size && sources.size == counts.size) "epfTotals"
  let mut allRows := 0
  let mut pages := 0
  let mut out := #[]
  for i in [:totals.size] do
    let some expected := counts[i]? | throw "epfTotals"
    let some actual := totals[i]? | throw "epfTotals"
    let some src := sources[i]? | throw "epfTotals"
    let n ← nat expected "count"
    let p ← nat expected "pages"
    ensure (n == (← nat actual "count") && p == (← nat actual "pages")) "epfTotals"
    let s ← str actual "status"
    ensure (s == "ok" || (n == 0 && ["denied","query","scope","unsupported"].contains s)) "epfStatus"
    let status := if s == "ok" && n == 0 then "empty" else s
    if status != "ok" && !issues.contains status then issues := status::issues
    allRows := allRows + n
    pages := pages + p
    out := out.push (((src.setObjVal! "status" (toJson status)).setObjVal! "count" (toJson n)).setObjVal! "pages" (toJson p))
  ensure (allRows == (← nat frame "count")) "epfTotals"
  return obj [("status",toJson (if issues.isEmpty then "extracted" else "review")),("sources",toJson out),
    ("months",← state.getObjVal? "months"),("rowCount",toJson allRows),("pages",toJson pages),("issues",toJson issues),("payrollVerified",toJson false),
    ("release",toJson (← str head "release")),("platform",toJson (← str head "platform")),
    ("configuration",toJson (← str head "configuration")),("exportId",toJson (← str head "exportId"))]

end Payroll.Domain.ZupEpf
