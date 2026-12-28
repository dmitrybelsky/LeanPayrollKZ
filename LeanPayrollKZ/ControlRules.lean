import LeanPayrollKZ.RuleInput
import LeanPayrollKZ.LeaveRights
namespace Payroll.Domain
open Lean

-- v1 names only evaluators callable by controlReview. A policy cannot
-- introduce a new implementation merely by listing a code twice.
def reviewCodes := ["C010","C026","C027","C028","C030","C031","C035","C039",
  "C041","C042","C043","C044","C045","C047","C048O","C049","V007","V009",
  "V010","V011","V012","V015","V032","ZU24"]

def ratioCodes := ["C035","C043","C048O","C049","V010","V011"]

private def issue (code kind name : String) (extra : List (String × Json) := []) :=
  obj ([("rule",toJson code),("kind",toJson kind),("field",toJson name)] ++ extra)

private def compareLimit (code name : String) (limit x y : Int) (mode := "gt") : Option Json := Id.run do
  let ratio := mode == "ratio"
  let change := x-y
  let actual := [("actual",toJson x),("base",toJson y)]
  if ratio && y ≤ 0 then return some (issue code (if y == 0 then "zeroBase" else "negativeBase") name actual)
  let numerator := if code == "C035" || code == "C049" then x.natAbs else change.natAbs
  let hit := match mode with
    | "ratio" => decide ((numerator:Int)*10000 > limit*y)
    | "lt" => decide (x < limit)
    | "abs" => decide (change.natAbs > limit.natAbs)
    | "inclusive" => decide (change.natAbs ≥ limit.natAbs)
    | _ => decide (x > limit)
  if !hit then return none
  let delta := if mode == "gt" || mode == "lt" then x-limit else change
  return some (issue code "threshold" name (actual ++ [("limit",toJson limit),("delta",toJson delta),
    ("unit",toJson (if ratio then "bp" else "absolute"))]))

private def threshold (code : String) (limit : Int) (j : Json) : R (Option Json) := do
  let f := j.getObjValD "fact"
  let e := j.getObjValD "entry"
  let money := f.getObjValD "money"
  let m := f.getObjValD "metrics"
  let prior := e.getObjValD "prior"
  let check := fun name x y mode => compareLimit code name limit x y mode
  match code with
  | "C026" => return check "gross" (← field money "gross") 0 "gt"
  | "C030" => return check "net" (← field money "net") 0 "gt"
  | "C039" => return check "net" (← field money "net") 0 "lt"
  | "C027" => return check "retro" (← field m "retro") 0 "abs"
  | "C035" => return check "overtimePay" (← field m "overtimePay") (← field money "gross") "ratio"
  | "C041" => return check "overtimePay" (← field m "overtimePay") 0 "gt"
  | "C042" | "C043" => return check "net" (← field money "net") (← field prior "net") (if code == "C043" then "ratio" else "abs")
  | "C044" => return check "depth" ((← field j "closeDay" : Int)-(← field j "retroDay" : Int)) 0 "gt"
  | "C048O" => return check "offCycle" (← field m "offCycle") (← field e "offCycleBase") "ratio"
  | "C049" => return check "offCycle" (← field m "offCycle") (← field e "annual") "ratio"
  | "V010" => return check "gross" (← field money "gross") (← field prior "gross") "ratio"
  | "V011" =>
    let raw ← prior.getObjVal? "bonuses"
    let .ok history := fromJson? (α := List Int) raw | return some (issue code "shortHistory" "bonus")
    if history.isEmpty || history.length != (← opt (j.getObjValD "config") "months" 3) then
      return some (issue code "shortHistory" "bonus")
    return check "bonusTimesMonths" ((← field m "bonus" : Int)*history.length) history.sum "ratio"
  | "V012" =>
    if !has m "supplement" then return some (issue code "missingLine" "supplement")
    return check "supplement" (← field m "supplement") (← field prior "supplement") "inclusive"
  | "V032" => return check "bonus" (← field m "bonus") 0 "gt"
  | _ => return some (issue "V014" "missingLimit" code)

def thresholds (j : Json) : R Json := do
  let c ← j.getObjVal? "config"
  let limits ← c.getObjVal? "limits"
  let needed : List String ← field j "required"
  let keys := (← limits.getObj?).fold (fun names k _ => k::names) needed
  let mut out := #[]
  for code in keys.eraseDups.mergeSort (· ≤ ·) do
    let raw := limits.getObjValD code
    let value := if code == "V032" && raw.getObj?.isOk then
        raw.getObjValD (((j.getObjValD "entry").getObjValD "position").getStr?.toOption.getD "")
      else raw
    let .ok limit := value.getNat? | do
      out := out.push (issue "V014" "missingLimit" code)
      continue
    match threshold code limit j with
    | .error _ => out := out.push (issue code "missingMetric" code)
    | .ok (some i) => out := out.push i
    | .ok none => pure ()
  return toJson out

def approve (j : Json) : R Json := do
  let stages : List String ← field j "stages"
  let actions ← rows j "decisions"
  let actors ← actions.mapM fun x => str x "actor"
  let dates ← actions.mapM fun x => nat x "date"
  let valid := !actors.isEmpty && actors == stages && actors.eraseDups == actors &&
    dates == dates.mergeSort (· ≤ ·) && !provided j "open"
  if !valid then return toJson false
  return toJson (decide (dates.getLast! ≤ (← nat j "deadline")))

def decision (j : Json) : R Json := do
  let action ← str j "action"
  let today ← nat j "today"
  let signs ← j.getObjVal? "signs"
  let mut states := #[]
  let mut blocked := false
  for t in ← rows j "tasks" do
    let valid := (← opt t "until" 0) ≥ today
    let overdue := !valid && (← opt t "due" today) < today
    states := states.push (obj [("resolution",toJson (if valid then "exception" else "open")),("overdue",toJson overdue)])
    if !valid then blocked := true
  let mut reason := ""
  if action == "approve" || action == "submit" then
    if blocked then reason := "blocked"
    else if !(← field j "explained" (α := Bool)) then reason := "explanationRequired"
    else if action == "approve" && (!has signs "submit" || signs.getObjValD "submit" == j.getObjValD "user") then
      reason := "sequence"
  return obj [("states",toJson states),("blocked",toJson blocked),("reason",toJson reason)]

def deltas (j : Json) : R Json := do
  let a ← j.getObjVal? "before"
  let b ← j.getObjVal? "after"
  let keys : List String ← field j "fields"
  let keep ← opt j "zero" false
  let mut result := []
  for k in keys do
    let .ok old := opt a k (0:Int) | continue
    let .ok value := opt b k (0:Int) | continue
    if keep || old != value then result := (k,toJson (value-old))::result
  return obj result

end Payroll.Domain
