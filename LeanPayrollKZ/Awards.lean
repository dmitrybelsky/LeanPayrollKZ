import LeanPayrollKZ.RuleInput

namespace Payroll.Domain
open Lean

private def awardPrice (a : Json) (base ym : Nat) : R Nat := do
  ensure ((["fixed","bp","tiers","mrp"].filter (has a)).length == 1)
  if has a "fixed" then nat a "fixed"
  else if has a "mrp" then return (← nat a "mrp") * (rulesFor ym true).mrp
  else if has a "bp" then return roundRatio ((← opt a "bdo" base)*(← nat a "bp")) 10000
  else
    let above := (← nat a "units") - (← nat a "plan")
    let tiers ← rows a "tiers"
    let mut total := 0
    let mut prev : Option (Nat × Nat) := none
    for tier in tiers do
      let lo ← nat tier "after"
      if let some (start,p) := prev then
        ensure (lo > start)
        total := total + (min above lo - start)*p
      else ensure (lo == 0)
      prev := some (lo, ← nat tier "price")
    let some (start,p) := prev | throw "missingTier"
    return total + (above-start)*p

private def versionsFor (a : Json) (catalog : List Json) (dates : List Nat) (ym : Nat) :
    R (List Json × String) := do
  if !has a "rule" then return ([a],"")
  let first ← nat a "from"
  let last ← nat a "to"
  let lo := max first (ym*100+1)
  let hi := min last (ym*100+31)
  if lo > hi then return ([],"")
  let mut vs : List (Nat × Nat × Json) := []
  for r in catalog do
    if r.getObjValD "rule" != a.getObjValD "rule" then continue
    let l ← nat r "from"
    let h ← nat r "to"
    if l > hi || h < lo then continue
    ensure (l ≤ h)
    vs := (l,h,r) :: vs
  if vs.isEmpty || dates.any (fun d => lo ≤ d && d ≤ hi &&
      (vs.filter fun (l,h,_) => l ≤ d && d ≤ h).length != 1) then return ([], "versionCoverage")
  if vs.length > 1 && vs.any (fun (_,_,r) => !has r "bp" || has r "bdo") then return ([], "fixedSplit")
  let sorted := vs.reverse.mergeSort fun a b => a.1 ≤ b.1
  return (sorted.map (fun (l,h,r) =>
    (((r.setObjVal! "order" (a.getObjValD "order")).setObjVal! "version" (r.getObjValD "id")).setObjVal!
      "from" (toJson (max l first))).setObjVal! "to" (toJson (min last h))), "")

def awards (j : Json) : R Json := do
  let ym ← nat j "month"
  ensure (validDate (ym*100+1))
  let catalog ← opt j "catalog" ([] : List Json)
  let lines ← (← rows j "lines").mapM fun x => do pure (← nat x "date", ← nat x "base")
  let mut gross : Int := 0
  if has j "salary" then gross ← field j "salary"
  else
    for line in ← rows j "lines" do
      gross := gross + (← nat line "base") + (← nat line "premium")
  let mut avg := gross
  let mut reserve := 0
  let mut out := #[]
  let mut issues := #[]
  for input in ← rows j "awards" do
    let id ← str input "id"
    let (versions,issue) ← versionsFor input catalog (lines.map Prod.fst) ym
    if issue != "" then issues := issues.push (id,issue,"")
    for a in versions do
      let k ← str a "kind"
      let first ← opt a "from" (ym*100+1)
      let last ← opt a "to" 20271231
      let includeAvg : Bool ← field a "average"
      ensure (first ≤ last)
      if first/100 > ym || last/100 < ym then continue
      let order := a.getObjValD "order"
      if order == Json.null || order == toJson "" then
        issues := issues.push (id,"missingOrder",k)
        continue
      let base := ((lines.filter fun (d,_) => first ≤ d && d ≤ last).map Prod.snd).sum
      let full ← awardPrice a base ym
      let reduction ← opt a "reduction" 0
      ensure (reduction ≤ full)
      let value := full - reduction
      if k == "reserve" || k == "vacationReserve" then
        ensure (!includeAvg)
        reserve := reserve + value
      else
        gross := gross + value
        if includeAvg then avg := avg + value
      out := out.push (obj [("id",toJson id),("version",a.getObjValD "version"),("kind",toJson k),
        ("order",order),("basis",toJson base),("amount",toJson value),("average",toJson includeAvg)])
  for event in ← opt j "benefits" ([] : List Json) do
    for x in ← rows event "lines" do
      if (← nat x "month") == ym then gross := gross + (← field x "amount" : Int)
  return obj [("issues",toJson issues),("awards",toJson out),("gross",toJson gross),
    ("averageBase",toJson avg),("reserve",toJson reserve)]

end Payroll.Domain
