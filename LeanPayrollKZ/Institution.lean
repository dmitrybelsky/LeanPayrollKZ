import LeanPayrollKZ.Taxes
import LeanPayrollKZ.Assurance

namespace Payroll.Domain
open Lean

-- Resolution 1193, annexes 2 and 3. Integer hundredths, in ascending service bands.
private def tariffGrid : String → List Nat
  | "A1-1" => [642, 660, 679, 697, 717, 737, 758, 779]
  | "A1-1-1" => [611, 628, 646, 663, 682, 701, 721, 740]
  | "A1-2" => [573, 590, 606, 623, 640, 658, 677, 695]
  | "A1-2-1" => [543, 560, 575, 592, 608, 625, 642, 660]
  | "A1-3" => [513, 527, 541, 557, 572, 589, 605, 622]
  | "A1-3-1" => [486, 501, 515, 529, 543, 559, 574, 591]
  | "A1-4" => [465, 475, 490, 503, 517, 531, 547, 562]
  | "A2-1" => [584, 601, 617, 635, 652, 671, 690, 710]
  | "A2-1-1" => [552, 570, 586, 603, 619, 637, 655, 673]
  | "A2-2" => [523, 536, 551, 567, 582, 598, 615, 633]
  | "A2-2-1" => [500, 514, 528, 543, 558, 574, 589, 606]
  | "A2-3" => [475, 488, 502, 516, 531, 545, 561, 577]
  | "A2-3-1" => [454, 468, 481, 495, 509, 523, 538, 553]
  | "A2-4" => [444, 457, 470, 483, 496, 510, 524, 539]
  | "A3-1" => [529, 547, 562, 578, 594, 611, 628, 646]
  | "A3-1-1" => [505, 519, 534, 549, 564, 580, 596, 613]
  | "A3-2" => [493, 505, 519, 534, 548, 563, 579, 595]
  | "A3-2-1" => [470, 483, 497, 511, 524, 539, 554, 569]
  | "A3-3" => [458, 469, 480, 491, 503, 515, 527, 540]
  | "A3-3-1" => [439, 451, 464, 478, 491, 504, 518, 533]
  | "A3-4" => [434, 446, 457, 469, 481, 494, 506, 519]
  | "B1-1" => [560, 571, 582, 593, 604, 615, 627, 639, 651, 663, 675]
  | "B1-2" => [509, 519, 529, 539, 549, 559, 570, 581, 592, 603, 614]
  | "B1-3" => [463, 472, 481, 490, 498, 508, 518, 528, 538, 548, 558]
  | "B1-4" => [440, 449, 457, 466, 475, 484, 493, 503, 512, 521, 531]
  | "B1-5" => [428, 437, 445, 453, 462, 470, 479, 487, 497, 506, 516]
  | "eduB2-1" => [467, 474, 481, 488, 495, 501, 508, 516, 524, 532, 541]
  | "eduB2-2" => [439, 450, 457, 465, 472, 479, 486, 495, 503, 512, 520]
  | "eduB2-3" => [436, 444, 451, 459, 466, 474, 481, 490, 499, 508, 516]
  | "eduB2-4" => [410, 414, 419, 423, 427, 433, 438, 449, 459, 467, 473]
  | "eduB3-1" => [413, 418, 424, 429, 436, 442, 449, 455, 462, 469, 475]
  | "eduB3-2" => [385, 391, 397, 403, 409, 416, 423, 430, 437, 444, 451]
  | "eduB3-3" => [382, 388, 394, 400, 407, 414, 421, 428, 436, 443, 450]
  | "eduB3-4" => [352, 358, 364, 371, 378, 385, 394, 400, 406, 412, 419]
  | "eduB4-1" => [395, 399, 405, 411, 416, 422, 428, 434, 440, 445, 452]
  | "eduB4-2" => [373, 379, 385, 392, 397, 404, 410, 417, 425, 432, 439]
  | "eduB4-3" => [367, 373, 379, 385, 391, 397, 403, 409, 416, 422, 429]
  | "eduB4-4" => [332, 336, 341, 345, 349, 353, 357, 361, 365, 369, 373]
  | "medB2-1" => [526, 532, 539, 546, 553, 560, 567, 575, 583, 591, 599]
  | "medB2-2" => [478, 485, 492, 499, 506, 514, 521, 529, 538, 546, 554]
  | "medB2-3" => [466, 474, 481, 489, 496, 504, 511, 520, 529, 538, 546]
  | "medB2-4" => [413, 417, 421, 426, 430, 435, 440, 451, 461, 470, 477]
  | "medB3-1" => [490, 496, 501, 507, 514, 521, 528, 535, 542, 549, 555]
  | "medB3-2" => [422, 428, 434, 439, 446, 453, 460, 467, 474, 481, 488]
  | "medB3-3" => [410, 416, 422, 428, 436, 443, 450, 457, 464, 472, 479]
  | "medB3-4" => [352, 358, 364, 371, 378, 385, 394, 400, 406, 412, 419]
  | "medB4-1" => [396, 401, 406, 410, 416, 422, 428, 434, 440, 446, 453]
  | "medB4-2" => [375, 381, 388, 394, 399, 406, 412, 419, 426, 434, 441]
  | "medB4-3" => [369, 376, 380, 386, 392, 398, 404, 410, 416, 422, 429]
  | "medB4-4" => [332, 336, 341, 345, 349, 353, 357, 361, 365, 369, 373]
  | "otherB2-1" => [458, 465, 472, 480, 487, 494, 502, 510, 519, 528, 536]
  | "otherB2-2" => [436, 444, 452, 460, 467, 475, 483, 492, 500, 509, 518]
  | "otherB2-3" => [426, 434, 442, 449, 457, 465, 472, 481, 490, 499, 508]
  | "otherB2-4" => [410, 414, 419, 423, 427, 433, 438, 449, 459, 467, 473]
  | "otherB3-1" => [399, 405, 411, 417, 423, 429, 435, 442, 449, 456, 464]
  | "otherB3-2" => [372, 378, 384, 391, 397, 403, 410, 416, 424, 431, 439]
  | "otherB3-3" => [363, 370, 376, 383, 389, 395, 402, 408, 416, 421, 429]
  | "otherB3-4" => [332, 336, 341, 345, 349, 353, 357, 361, 365, 369, 373]
  | "C1" => [424, 434, 444, 454, 464, 475, 486, 498, 509, 518, 531]
  | "C2" => [410, 414, 419, 423, 427, 443, 446, 451, 461, 471, 483]
  | "C3" => [331, 335, 339, 343, 346, 350, 354, 357, 361, 365, 368]
  | "D" => [295, 298, 301, 304, 308, 312, 316, 319, 322, 325, 329]
  | "W8" => [306]
  | "W7" => [300]
  | "W6" => [297]
  | "W5" => [293]
  | "W4" => [290]
  | "W3" => [286]
  | "W2" => [284]
  | "W1" => [281]
  | _ => []

private def serviceYears (since date : Nat) : R Nat := do
  let y := since/10000
  let m := since/100%100
  let leap := y%4 == 0 && (y%100 != 0 || y%400 == 0)
  let last := if m == 2 then (if leap then 29 else 28) else if [4,6,9,11].contains m then 30 else 31
  ensure (since ≤ date && y ≥ 1900 && 1 ≤ m && m ≤ 12 && 1 ≤ since%100 && since%100 ≤ last) "serviceDate"
  let n := date/10000-y
  return if anniversary since (n*12) ≤ date then n else n-1


def sectorRate (j : Json) : R Json := do
  let d ← nat j "date"
  ensure (validDate d) "tariffDate"
  let p ← str j "profile"
  let grade ← payText j "grade"
  let years ← serviceYears (← nat j "serviceFrom") d
  if p == "state" then
    let salary ← opt j "approvedSalary" 0
    ensure (salary > 0 && !(← opt j "authority" "").trim.isEmpty) "stateScale"
    return obj [("salary",toJson salary),("years",toJson years),("article",toJson (if d < 20260701 then 53 else 48))]
  ensure (!has j "approvedSalary") "fixedSalaryConflict"
  let manager := grade.startsWith "A"
  let edu := ["teacher","preschool"].contains p
  let medical := p == "medical"
  let worker := p == "worker"
  let b := grade.startsWith "B"
  ensure ((edu && b) || (medical && (manager || b)) || (worker && grade.startsWith "W") ||
    (p == "general" && (manager || b || grade == "D" || grade.startsWith "C"))) "profileGrade"
  let key := if !b || grade.startsWith "B1-" then grade else
    (if edu then "edu" else if medical then "med" else "other") ++ grade
  let grid := tariffGrid key
  let bands := if worker then [] else if manager then [3,6,9,12,16,20,25] else [1,2,3,5,7,10,13,16,20,25]
  let i := (bands.filter (· ≤ years)).length
  let some c := grid[i]? | throw "unknownGrade"
  let coeff := if d ≥ 20240124 then c else if grade == "D" && i == 0 then 294 else
    if worker then ([277,281,284,289,292,296,299,306][((grade.drop 1).toNat?.getD 0)-1]?).getD 0 else c
  let senior := manager || grade.startsWith "B1-" || grade.startsWith "B2-"
  let factor := if medical then
      if d < 20230901 then (if senior then 273 else 205) else (if senior then 342 else 234)
    else if edu then (if p == "preschool" && d ≥ 20230901 then 260 else 200)
    else if d < 20240101 then 145 else if d < 20250101 then 171 else 200
  let rural ← opt j "ruralBP" 0
  ensure (rural == 0 || (rural ≥ 2500 && !(← opt j "localAct" "").trim.isEmpty)) "ruralBasis"
  let salary := roundRatio (1769700*coeff*factor*(10000+rural)) 100000000
  return obj [("salary",toJson salary),("coefficient",toJson coeff),("factor",toJson factor),
    ("years",toJson years),("ruralBP",toJson rural),("bdo",toJson 1769700)]


private def categoryPercent (category : String) : R Nat :=
  match category with
    | "master" => pure 50
    | "researcher" => pure 40
    | "expert" => pure 35
    | "moderator" => pure 30
    | "none" => pure 0
    | _ => throw "category"

private def teacherParts (r : Json) (categoryWeight norm standard : Nat) : R (List (String × Nat)) := do
  discard <| payText r "council"
  discard <| payText r "loadType"
  let mut result := [("category",roundRatio categoryWeight (norm*standard*100))]
  let lead ← opt r "classLead" false
  let books ← opt r "notebooks" "none"
  let room ← opt r "cabinet" false
  if !lead && books == "none" && !room then return result
  ensure ((← str r "profile") == "teacher") "schoolOnly"
  let band ← str r "band"
  let size ← nat r "pupils"
  ensure (size > 0 && ["primary","secondary"].contains band) "classScope"
  let half := size < 15 && !(← opt r "specialSchool" false)
  let divisor := if half then 2 else 1
  let actual ← nat r "paidMinutes"
  let paidLoad ← nat r "paidLoad"
  let extra := fun percent divisor minutes =>
    roundRatio (17697*percent*minutes) (norm*standard*divisor)
  if lead then
    result := ("classLead",extra (if band == "primary" then 50 else 60) divisor paidLoad) :: result
  if books != "none" then
    let _ ← payText r "curriculum"
    let primary := band == "primary"
    ensure ((if primary then ["primary","secondLanguage"] else ["language","science"]).contains books) "subject"
    let minutes := if primary && (← opt r "mainTeacher" false) then standard*actual else paidLoad
    let share := if ["language","secondLanguage"].contains books then 50 else 40
    result := ("notebooks",extra share divisor minutes) :: result
  if room then result := ("cabinet",extra 20 1 paidLoad) :: result
  return result

private def sectorLine (ym : Nat) (r : Json) : R Json := do
  let mut line := obj []
  for k in ["id","org","person","contract","position","order","profile","grade"] do
    line := line.setObjVal! k (toJson (← payText r k))
  let p ← str r "profile"
  let teacher := ["teacher","preschool"].contains p
  let standard := if p == "teacher" then 960 else if p == "preschool" then 1440 else 10000
  let load ← if teacher then nat r "weekly" else opt r "fteBP" 10000
  let norm ← nat r "norm"
  ensure (norm > 0 && load > 0) "load"
  let sub := r.getObjValD "replacement"
  let mut hourly := false
  let mut denominator := norm
  let mut amountLoad := load
  if has r "replacement" then
    let a ← nat sub "start"
    let b ← nat sub "through"
    let _ ← payText sub "order"
    ensure (teacher && validDate a && validDate b && a ≤ b && a/100 ≤ ym && ym ≤ b/100 &&
      (← field sub "main" : Bool)) "replacementScope"
    hourly := b < anniversary a 2
    if hourly then
      denominator ← nat sub "averageMinutes"
      ensure (denominator > 0) "hourlyNorm"
      amountLoad := standard
    else
      line := line.setObjVal! "repriceFrom" (toJson a)
    line := line.setObjVal! "hourly" (toJson hourly)
  let changes : List Json ← opt r "changes" []
  let mut previous := 0
  let mut peak := load
  for change in changes do
    let date ← nat change "date"
    ensure (teacher && !hourly && validDate date && date/100 == ym && date > previous &&
      (← nat change "weekly") > 0 && !(← opt change "council" "").trim.isEmpty &&
      !(← opt change "order" "").trim.isEmpty && (← change.getObj?).size == 4) "loadDecision"
    previous := date
    peak := max peak (← nat change "weekly")
  let rates ← opt r "rateChanges" ([] : List Json)
  let categories ← opt r "categoryChanges" ([] : List Json)
  for decisions in [rates,categories] do
    let mut prev := 0
    for c in decisions do
      let d ← nat c "date"
      ensure (validDate d && d/100 == ym && prev < d && (← c.getObj?).size == 3) "rateDecision"
      prev := d
  for c in rates do
    ensure (p == "state" && (← nat c "approvedSalary") > 0 && (payText c "authority").isOk) "rateDecision"
  for c in categories do
    ensure (teacher && (payText c "order").isOk) "categoryDecision"
    discard <| categoryPercent (← str c "category")
  let mut categoryWeight := 0
  let mut pending := changes
  let mut order ← str r "order"
  let mut paidLoad := 0
  let mut days := #[]
  let mut last := 0
  let mut actual := 0
  let mut planned := 0
  let mut weighted := 0
  for v in ← rows r "days" do
    let date ← nat v "date"
    let plan ← nat v "plan"
    let mut worked ← nat v "actual"
    ensure (!has v "absence" || worked == 0) "absenceOverlap"
    if has r "replacement" && worked > 0 then
      ensure ((← nat sub "start") ≤ date && date ≤ (← nat sub "through")) "replacementRange"
      if hourly && (← opt v "vacation" false) && !(← opt v "classesHeld" false) then worked := 0
    ensure (validDate date && date/100 == ym && date > last && plan > 0 && plan ≤ 1440 && worked ≤ plan) "timeScope"
    last := date
    for change in pending do
      if (← nat change "date") > date then break
      amountLoad ← nat change "weekly"
      order ← str change "order"
      pending := pending.drop 1
    paidLoad := paidLoad + worked*amountLoad
    let mut current := r
    for c in rates do
      if (← nat c "date") > date then break
      current := r.mergeObj c
    let rate ← sectorRate (current.setObjVal! "date" (toJson date))
    let weight := (← nat rate "salary")*worked*amountLoad
    weighted := weighted + weight
    if teacher then
      let mut category ← opt r "category" "none"
      for c in categories do
        if (← nat c "date") > date then break
        category ← str c "category"
      categoryWeight := categoryWeight + weight * (← categoryPercent category)
    actual := actual+worked
    planned := planned+plan
    days := days.push (v.mergeObj (obj [("rate",rate),("paid",toJson worked),
      ("order",toJson order),("load",toJson amountLoad)]))
  ensure (planned == norm) "normMismatch"
  let mut parts := [("base",roundRatio (weighted) (standard*denominator))]
  if teacher then
    parts := parts ++ (← teacherParts (r.mergeObj (obj [("paidMinutes",toJson actual),("paidLoad",toJson paidLoad)])) categoryWeight denominator standard)
  let extras : List Json ← opt r "extras" []
  for extra in extras do
    let code ← payText extra "code"
    let _ ← payText extra "document"
    ensure (!["base","notebooks","classLead","cabinet","category"].contains code &&
      !parts.any (fun x => x.1 == code)) "extraCode"
    ensure ((["amount","bdoBP","salaryBP"].filter (has extra)).length == 1) "extraBasis"
    let dated := has extra "start" || has extra "end"
    let mut minutes := 0
    let mut portion := 0
    let mut salaries := 0
    if dated then
      let a ← nat extra "start"
      let b ← nat extra "end"
      ensure (validDate a && validDate b && a ≤ b && a/100 ≤ ym && ym ≤ b/100) "extraDates"
      for day in days do
        let d ← nat day "date"
        if a ≤ d && d ≤ b then
          let paid ← nat day "paid"
          let units := paid * (← nat day "load")
          minutes := minutes + paid
          portion := portion + units
          salaries := salaries + units * (← nat (day.getObjValD "rate") "salary")
    else
      portion := paidLoad
      salaries := weighted
    let value ← if has extra "amount" then do
        let amount ← nat extra "amount"
        pure (if dated then roundRatio (amount*minutes) denominator else amount)
      else if has extra "bdoBP" then pure (roundRatio (1769700*portion*(← nat extra "bdoBP")) (denominator*standard*10000))
      else pure (roundRatio (salaries*(← nat extra "salaryBP")) (denominator*standard*10000))
    parts := (code,value)::parts
  for k in ["rateChanges","categoryChanges"] do
    if has r k then line := line.setObjVal! k (r.getObjValD k)
  line := line.setObjVal! "changes" (toJson changes)
  line := line.setObjVal! "extras" (toJson extras)
  return line.mergeObj (obj [("days",toJson days),("actual",toJson actual),("norm",toJson norm),
    ("load",toJson peak),("standard",toJson standard),("loadType",r.getObjValD "loadType"),
    ("parts",obj (parts.map fun (k,v) => (k,toJson v))),("gross",toJson (parts.map (·.2)).sum)])

def tariffSheet (j : Json) : R Json := do
  let ym ← nat j "month"
  ensure (validDate (ym*100+1)) "invalidMonth"
  let mut lines := #[]
  let mut ids : Std.HashSet String := {}
  let mut assignments : Std.HashSet (List String) := {}
  let mut gross := 0
  for r in ← rows j "rows" do
    let id ← payText r "id"
    ensure (!ids.contains id) "duplicateTariff"
    ids := ids.insert id
    let key ← ["org","person","contract","position"].mapM (payText r)
    let assignment := key ++ [← opt r "loadType" ""]
    ensure (!assignments.contains assignment) "duplicateAssignment"
    assignments := assignments.insert assignment
    let line ← sectorLine ym r
    gross := gross + (← nat line "gross")
    lines := lines.push line
  ensure (!lines.isEmpty) "emptyTariff"
  return obj [("month",toJson ym),("lines",toJson lines),("gross",toJson gross)]


private def costTotals (plan gross employer : Nat) :=
  obj [("planCost",toJson plan),("gross",toJson gross),("employer",toJson employer),
    ("cost",toJson (gross+employer)),("variance",toJson ((gross:Int)+employer-plan))]

private def vacancyMatches (u : Json) (ym : Nat) : R Bool := do
  let v := u.getObjValD "vacancy"
  discard <| payText v "document"
  return (← nat v "month") == ym && ["org","program","source","revision","plan"].all
    (fun k => v.getObjValD k == u.getObjValD k)

-- An approved section fixes the tariff inputs, including the complete time sheet.
private def checkSection (u spec : Json) : R Unit := do
  ensure (["source","revision","plan","vacancy"].all (fun k =>
    u.getObjValD k == spec.getObjValD k)) "unapprovedPlan"
  let roster ← indexLines (← rows spec "assignments") ["id"]
  ensure (roster.toList == (← indexLines (← rows u "actual") ["id"]).toList) "staffSchedule"
  let codes ← field spec "costCodes" (α := List String)
  ensure (!codes.isEmpty && codes.eraseDups == codes &&
    codes.all (fun k => !k.trim.isEmpty && k.trim == k)) "costCodes"
  let controls ← indexLines (← rows u "control") ["id"]
  for entry in ← rows u "costLedger" do
    let parts := entry.getObjValD "parts"
    let some control := controls[[← payText entry "id"]]? | throw "missingControl"
    ensure (control.getObjValD "parts" == parts) "costBreakdown"
    let values ← codes.mapM (nat parts)
    ensure ((← parts.getObj?).size == codes.length &&
      values.sum == (← nat entry "employer")) "costComponents"

private structure PositionCost where
  people : Std.HashSet String := {}
  gross : Nat := 0
  employer : Nat := 0

private def employerCodes := ["opvr","oosms","so","sn","oppv"]

-- Amounts in this schedule are monthly. A rule must cover the entire month.
private def coversMonth (ym : Nat) (r : Json) : R Bool := do
  let a ← nat r "start"
  let b ← nat r "end"
  let last := ym*100 + ((monthLengths (ym/100))[ym%100-1]?).getD 0
  return validDate a && validDate b && a ≤ ym*100+1 && last ≤ b

private def charges (ym gross : Nat) (rules : List Json) : R (Json × Nat) := do
  let mut parts := obj []
  let mut total := 0
  ensure (!rules.isEmpty) "missingCharges"
  for r in rules do
    let code ← payText r "code"
    ensure (!employerCodes.contains code) "statutoryProfileRequired"
    let denominator ← nat r "denominator"
    ensure (!has parts code && denominator > 0 && (← coversMonth ym r)) "chargeScope"
    let base := min gross (← opt r "cap" gross)
    let value := roundRatio (base * (← nat r "numerator")) denominator
    parts := parts.setObjVal! code (toJson value)
    total := total + value
  return (parts,total)

-- Delegate caps, relief and rounding to the same dated engine as a monthly payslip.
private def payrollAssessment (ym gross : Nat) (profile : Json) (shares : Option (List Json)) : R Json := do
  let birth ← nat profile "birthYear"
  let status ← payText profile "status"
  let change ← field profile "employmentChange" (α := Bool)
  ensure ((← profile.getObj?).size == 3) "unsupportedProfile"
  let m : TaxMonth ← fromJson? (obj [("month",toJson ym),("gross",toJson gross),("contracts",toJson shares),
    ("regime",toJson "company"),("status",toJson status),("basic",toJson true),
    ("employmentChange",toJson change)])
  let ledger : TaxLedger := ⟨"taxes",birth,⟨0,0,0,0⟩,none,none,none,none,[m]⟩
  let [item] ← rows (← assessTaxes ledger) "months" | throw "taxMonth"
  return item

private def payrollCharges (ym gross : Nat) (profile : Json) : R (Json × Nat) := do
  let item ← payrollAssessment ym gross profile none
  let mut parts := obj []
  for code in employerCodes do
    let source := if code == "oppv" then item else item.getObjValD "slip"
    parts := parts.setObjVal! code (toJson (← nat source code))
  let total := (← employerCodes.mapM (nat parts)).sum
  ensure (total == (← nat item "employer")) "employerTotal"
  return (parts,total)

private def planCharges (spec : Json) (ym gross slots free : Nat) : R (Json × Nat × Nat) := do
  if !has spec "planProfiles" then
    let (parts,total) ← charges ym gross (← rows spec "charges")
    return (parts,total,roundRatio ((gross+total)*free) slots)
  let profiles ← rows spec "planProfiles"
  let weights ← profiles.mapM (nat · "quantity")
  ensure (!has spec "charges" && weights.sum == slots && weights.all (· > 0)) "planProfiles"
  let mut parts := obj []
  let mut total := 0
  let mut vacant := 0
  let mut saving := 0
  for p in profiles, value in ← shareMoney gross weights do
    let profile := obj (["birthYear","status","employmentChange"].map (fun k => (k,p.getObjValD k)))
    ensure ((← p.getObj?).size == 5) "planProfiles"
    let (items,cost) ← payrollCharges ym value profile
    for code in employerCodes do
      parts := parts.setObjVal! code (toJson ((← opt parts code 0) + (← nat items code)))
    total := total + cost
    if ← field p "vacant" (α := Bool) then
      vacant := vacant + (← nat p "quantity")
      saving := saving + value + cost
  ensure (vacant == free) "planProfiles"
  return (parts,total,saving)

private def quantity (line : Json) : R Nat := do
  return (← nat line "load") * (720000 / (← nat line "standard"))

-- A person's contracts share monthly ceilings even across separate funding programs.
private def assessAssignments (ym : Nat) (positions : List Json) :
    R (Std.HashMap (String × String) (Json × Nat)) := do
  let mut groups : Std.TreeMap (String × String) (List Json) := {}
  for pos in positions do
    for row in ← rows pos "assignments" do
      ensure (has pos "planProfiles" == has row "payrollProfile") "chargeMode"
      let key := (← payText row "org",← payText row "person")
      groups := groups.insert key (row :: groups.getD key [])
  let mut result := {}
  for ((org,_),group) in groups.toList do
    let profile := (group.headD Json.null).getObjValD "payrollProfile"
    ensure (group.all (fun r => r.getObjValD "payrollProfile" == profile)) "payrollProfileConflict"
    if profile == Json.null then
      ensure (!group.any (has · "payrollProfile")) "unsupportedProfile"
      continue
    let mut shares := #[]
    for row in group do
      let line ← sectorLine ym row
      shares := shares.push (obj [("contract",line.getObjValD "contract"),("gross",line.getObjValD "gross")])
    let gross := (← shares.toList.mapM (nat · "gross")).sum
    let item ← payrollAssessment ym gross profile (some shares.toList)
    let allocations ← indexLines (← rows item "allocations") ["contract"]
    for row in group do
      let some a := allocations[[← payText row "contract"]]? | throw "missingAllocation"
      let parts := obj (employerCodes.map (fun k => (k,a.getObjValD k)))
      result := result.insert (org,← payText row "id") (parts,← nat a "employer")
  return result

private def datedSaving (ym amount : Nat) (v unit spec : Json) : R Nat := do
  if ← coversMonth ym v then return amount
  let start ← nat v "start"
  let days := ((monthLengths (ym/100))[ym%100-1]?).getD 0
  let last ← nat v "end"
  let calendar := unit.getObjValD "vacancySchedule"
  ensure (validDate start && start/100 == ym && validDate last && last ≥ ym*100+days &&
    calendar.getObjValD "document" == v.getObjValD "document" &&
    ["position","grade"].all (fun k => calendar.getObjValD k == spec.getObjValD k)) "vacancyScope"
  let weights ← field calendar "minutes" (α := List Nat)
  ensure (weights.length == days && weights.sum > 0 && weights.all (· ≤ 1440)) "vacancySchedule"
  return roundRatio (amount*(weights.drop (start%100-1)).sum) weights.sum

private def rebuildWorkforce (j report : Json) : R Json := do
  let basis := j.getObjValD "basis"
  let ym ← nat j "month"
  discard <| payText basis "document"
  ensure (ym ≥ 202301 && has j "staffing" && ["parent","month"].all (fun k =>
    basis.getObjValD k == j.getObjValD k)) "basisScope"
  let keys := ["org","program","position","grade"]
  let mut positions ← indexLines (← rows basis "positions") keys
  let units ← indexLines (← rows j "units") ["org","program"]
  let approved ← indexLines (← rows (j.getObjValD "staffing") "sections") ["org","program"]
  let assessed ← assessAssignments ym positions.values
  let mut vacancies : Std.HashSet String := {}
  let mut issues := (← rows report "issues").toArray
  let mut details := #[]
  for flow in ← rows report "flows" do
    let key ← keys.mapM (payText flow)
    let some spec := positions[key]? | throw "missingPosition"
    positions := positions.erase key
    let attrs := [("key",toJson key)]
    let unit := units.getD (key.take 2) Json.null
    let tariff := spec.getObjValD "tariff"
    let samePosition := fun (r : Json) => ["org","grade","position"].all (fun k =>
      spec.getObjValD k == r.getObjValD k)
    let plan ← sectorLine ym tariff
    let slots := (← nat flow "slotsBP")*72
    ensure (samePosition tariff && (← quantity plan) == slots &&
      (← nat plan "actual") == (← nat plan "norm")) "plannedLoad"
    let gross ← nat plan "gross"
    let (parts,cost,saving) ← planCharges spec ym gross slots (slots - (← nat flow "occupied"))
    let approvedUnit := approved.getD (key.take 2) Json.null
    let codes ← field approvedUnit "costCodes" (α := List String)
    if (← parts.getObj?).size != codes.length || !codes.all (has parts) then
      issues := issues.push (flagRow "F077" "unapprovedComponents" attrs)
    let orders ← indexLines (← rows approvedUnit "plan") ["position","grade"]
    let authorized := orders.getD (key.drop 2) Json.null
    if authorized.getObjValD "order" != tariff.getObjValD "order" then
      let last := ym*100 + ((monthLengths (ym/100))[ym%100-1]?).getD 0
      let links ← opt approvedUnit "tariffLinks" ([] : List Json)
      let candidates := links.filter fun link =>
        ["position","grade","order"].all (fun k => link.getObjValD k == authorized.getObjValD k) &&
        link.getObjValD "tariff" == tariff.getObjValD "order" &&
        (payText link "basis").isOk && ((nat link "start").toOption.any fun d => civilStamp d && d ≤ ym*100+1) &&
        ((nat link "end").toOption.any fun d => civilStamp d && last ≤ d)
      if candidates.length != 1 then
        issues := issues.push (flagRow "F070" "unapprovedTariffOrder" attrs)
    ensure (gross > 0) "zeroBudget"
    if gross != (← nat flow "planGross") || gross + cost != (← nat flow "planCost") then
      issues := issues.push (flagRow "F077" "planRecalculation" (attrs ++
        [("gross",toJson gross),("employer",toJson cost)]))
    let roster ← indexLines ((← rows unit "actual").filter samePosition) ["id"]
    let controls ← indexLines (← rows unit "control") ["id"]
    let assignments ← indexLines (← rows spec "assignments") ["id"]
    ensure (assignments.keys == roster.keys) "assignmentScope"
    let mut actual := 0
    let mut occupied := 0
    let mut calculated := #[]
    for (id,row) in assignments.toList do
      let line ← sectorLine ym row
      let c := controls.getD id Json.null
      ensure (samePosition row && ["person","contract"].all (fun k => row.getObjValD k == c.getObjValD k))
        "basisAssignment"
      let salary ← nat line "gross"
      let (items,employer) ← if has spec "planProfiles" then do
          let some item := assessed[(← str row "org",← str row "id")]? | throw "missingAllocation"
          pure item
        else charges ym salary (← rows spec "charges")
      let ref := ("id",line.getObjValD "id")::attrs
      if roster[id]? != some row || salary != (← nat c "gross") then
        issues := issues.push (flagRow "F075" "tariffRecalculation" (("gross",toJson salary)::ref))
      if items != c.getObjValD "parts" || employer != (← nat c "employer") then
        issues := issues.push (flagRow "F166" "chargeRecalculation" (("parts",items)::ref))
      actual := actual + salary + employer
      occupied := occupied + (← quantity line)
      calculated := calculated.push (obj [("id",line.getObjValD "id"),("salary",line.getObjValD "parts"),
        ("charges",items)])
    ensure (occupied ≤ slots && occupied == (← nat flow "occupied")) "basisOccupancy"
    let free := slots - occupied
    let v := spec.getObjValD "vacancy"
    let mut recognized := saving
    if free > 0 then
      let id ← payText v "id"
      let doc ← payText v "document"
      recognized ← datedSaving ym saving v approvedUnit spec
      ensure (!vacancies.contains id && (← nat v "quantity") == free &&
        (!has unit "vacancy" || (unit.getObjValD "vacancy").getObjValD "document" == toJson doc))
        "vacancyScope"
      vacancies := vacancies.insert id
    else ensure (!has spec "vacancy") "unexpectedVacancy"
    details := details.push (obj (attrs ++ [("salary",plan.getObjValD "parts"),("charges",parts),
      ("assignments",toJson calculated),("vacancy",v),("vacancySaving",toJson recognized),
      ("otherVariance",toJson ((actual:Int) + recognized - (gross+cost : Nat)))]))
  ensure positions.isEmpty "extraPosition"
  let ok := issues.isEmpty && report.getObjValD "fundVerified" == toJson true
  return report.mergeObj (obj [("issues",toJson issues),("basisVerified",toJson ok),
    ("breakdown",toJson details),("matched",toJson ok),("fundVerified",toJson ok),("costMatched",toJson ok)])

def workforce (j : Json) : R Json := do
  let ym ← nat j "month"
  let parent ← payText j "parent"
  let expected ← field j "expected" (α := List String)
  let units ← rows j "units"
  let full := has j "staffing"
  let catalog := j.getObjValD "staffing"
  ensure (validDate (ym*100+1) && !units.isEmpty && expected.eraseDups == expected &&
    (full || expected.length == units.length)) "unitScope"
  let mut sections ← indexLines (← opt catalog "sections" ([] : List Json)) ["org","program"]
  if full then
    discard <| payText catalog "document"
    ensure ((← nat catalog "month") == ym && (← str catalog "parent") == parent) "staffingScope"
  let mut seen : Std.HashSet String := {}
  let mut identities : Std.HashSet (String × String) := {}
  let mut flows := #[]
  let mut planGross := 0
  let mut staff : Std.HashSet String := {}
  let mut programs := obj []
  let mut plan := 0
  let mut employer := 0
  let mut gross := 0
  let mut reports := #[]
  let mut issues := #[]
  let mut coverage := true
  let mut grossOk := true
  let strict := units.any (has · "costLedger")
  for u in units do
    let org ← payText u "org"
    let program ← payText u "program"
    ensure (expected.contains org && (full || !seen.contains org)) "unitScope"
    if full then
      let some approved := sections[[org,program]]? | throw "unexpectedProgram"
      sections := sections.erase [org,program]
      checkSection u approved
    let mut amounts : Std.HashMap (String × String) PositionCost := {}
    let mut plannedGross := 0
    seen := seen.insert org
    let source ← payText u "source"
    ensure (["ZUP","Fusion","local"].contains source && (← nat u "revision") > 0) "sourceRevision"
    let mut budget := 0
    let mut cap : Std.HashMap (String × String) Nat := {}
    let mut used : Std.HashMap (String × String) Nat := {}
    for pos in ← rows u "plan" do
      let key := (← payText pos "position",← payText pos "grade")
      let _ ← payText pos "order"
      let slots ← nat pos "slotsBP"
      ensure (!cap.contains key && slots > 0) "staffPlan"
      cap := cap.insert key slots
      plannedGross := plannedGross + (← nat pos "gross")
      budget := budget + (← nat pos "gross") + (← nat pos "employer")
    ensure (!cap.isEmpty) "staffPlan"
    let actual ← rows u "actual"
    let sheet ← if actual.isEmpty then pure (obj [("gross",toJson 0),("lines",toJson actual)])
      else tariffSheet (obj [("month",toJson ym),("rows",toJson actual)])
    let mut checks : Std.HashMap String Json := {}
    for c in ← rows u "control" do
      let id ← payText c "id"
      ensure (!checks.contains id) "duplicateControl"
      checks := checks.insert id c
    let mut ledger : Std.HashMap String Json := {}
    for c in ← opt u "costLedger" ([] : List Json) do
      let id ← payText c "id"
      ensure (!ledger.contains id) "duplicateCost"
      ledger := ledger.insert id c
    if !has u "costLedger" || (if actual.isEmpty then
        !(vacancyMatches u ym).toOption.getD false else has u "vacancy") then
      coverage := false
      issues := issues.push (flagRow "F077" "missingCoverage"
        [("org",toJson org),("program",toJson program)])
    let mut costs := 0
    let mut people : Std.HashSet String := {}
    for line in ← rows sheet "lines" do
      ensure ((← str line "org") == org) "unitScope"
      let id ← str line "id"
      let person ← str line "person"
      staff := staff.insert person
      people := people.insert person
      let k := (← str line "position",← str line "grade")
      let some limit := cap[k]? | throw "unplannedPosition"
      -- 720000 is a common denominator for 960, 1440 and 10000.
      let qty := used.getD k 0 + (← nat line "load") * (720000 / (← nat line "standard"))
      ensure (qty ≤ limit*72) "staffCapacity"
      used := used.insert k qty
      let some c := checks[id]? | throw "missingControl"
      checks := checks.erase id
      ensure (["person","contract"].all (fun f => line.getObjValD f == c.getObjValD f)) "employeeScope"
      let diff := ((← nat c "gross"):Int) - (← nat line "gross")
      if strict then
        let attrs := [("org",toJson org),("program",toJson program),("id",toJson id)]
        match ledger[id]? with
        | none =>
          coverage := false
          issues := issues.push (flagRow "F166" "missingCost" attrs)
        | some v =>
          ledger := ledger.erase id
          ensure (["person","contract"].all (fun f => v.getObjValD f == c.getObjValD f)) "costIdentity"
          let delta := ((← nat c "employer") : Int) - (← nat v "employer")
          if delta != 0 then
            issues := issues.push (flagRow "F166" "employerMismatch" (("delta",toJson delta)::attrs))
      if diff != 0 then grossOk := false
      if diff != 0 then issues := issues.push (flagRow "F166" "grossMismatch"
        [("org",toJson org),("id",toJson id),("delta",toJson diff)])
      if full then
        ensure (!identities.contains (org,id)) "duplicateFunding"
        identities := identities.insert (org,id)
        let prev := amounts.getD k {}
        amounts := amounts.insert k {
          people := prev.people.insert person,
          gross := prev.gross + (← nat line "gross"), employer := prev.employer + (← nat c "employer") }
      costs := costs + (← nat c "employer")
    if !ledger.isEmpty then
      coverage := false
      issues := issues.push (flagRow "F166" "missingActual" [("org",toJson org)])
    ensure (checks.isEmpty) "extraControl"
    let salary ← nat sheet "gross"
    let prior := programs.getObjValD program
    if full then
      for pos in ← rows u "plan" do
        let k := (← str pos "position",← str pos "grade")
        let val := amounts.getD k {}
        let pg ← nat pos "gross"
        flows := flows.push (obj [("org",toJson org),("program",toJson program),
          ("source",toJson source),("revision",u.getObjValD "revision"),
          ("position",toJson k.1),("grade",toJson k.2),("people",toJson val.people.size),
          ("occupied",toJson (used.getD k 0)),("slotsBP",toJson (cap.getD k 0)),
          ("planGross",toJson pg),("planCost",toJson (pg + (← nat pos "employer"))),
          ("gross",toJson val.gross),("employer",toJson val.employer),
          ("cost",toJson (val.gross+val.employer))])
    planGross := planGross + plannedGross
    let totals := costTotals ((← opt prior "planCost" 0)+budget)
      ((← opt prior "gross" 0)+salary) ((← opt prior "employer" 0)+costs)
    programs := programs.setObjVal! program
      (totals.setObjVal! "planGross" (toJson ((← opt prior "planGross" 0)+plannedGross)))
    gross := gross+salary
    plan := plan+budget
    employer := employer+costs
    reports := reports.push ((costTotals budget salary costs).mergeObj (obj
      [("org",toJson org),("source",toJson source),("revision",u.getObjValD "revision"),
       ("program",toJson program),("people",toJson people.size),("planGross",toJson plannedGross),("plan",u.getObjValD "plan"),
       ("lines",sheet.getObjValD "lines"),("control",u.getObjValD "control")]))
  ensure (sections.isEmpty && seen.size == expected.length) "missingProgram"
  if full then
    let keys := ["org","program","position","grade"]
    let expectedFlows ← indexLines flows.toList keys
    let observed ← indexLines (← rows j "flows") keys
    for k in Std.TreeSet.ofList (expectedFlows.keys ++ observed.keys) do
      if expectedFlows[k]? != observed[k]? then
        issues := issues.push (flagRow "F166" "flowMismatch" [("key",toJson k),
          ("expected",expectedFlows.getD k Json.null),("actual",observed.getD k Json.null)])
  let report := (costTotals plan gross employer).mergeObj (obj [("parent",toJson parent),("month",toJson ym),
    ("planGross",toJson planGross),("flows",toJson flows),
    ("fundVerified",toJson (full && coverage && issues.isEmpty)),
    ("people",toJson staff.size),("units",toJson reports),("programs",programs),
    ("coverageComplete",toJson coverage),("grossMatched",toJson grossOk),
    ("costMatched",toJson (coverage && issues.isEmpty)),("issues",toJson issues),
    ("matched",toJson (coverage && issues.isEmpty))])
  if has j "basis" then return ← rebuildWorkforce j report
  return report

end Payroll.Domain
