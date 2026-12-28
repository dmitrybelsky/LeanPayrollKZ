import LeanPayrollKZ.Assurance

namespace Payroll.Domain
open Lean

-- One hourly tariff per contract and accounting window. Norm and off days
-- are from the approved roster. No minutes are inferred from the money.
private def chargeWindow (w : Json) (parts : List Json) : R Json := do
  let first ← nat w "first"
  let last ← nat w "periodEnd"
  let norm ← nat w "norm"
  let hour ← nat w "hour"
  let nightBP ← nat w "nightBP"
  let specialBP ← nat w "specialBP"
  let overtimeBP ← nat w "overtimeBP"
  let off ← opt w "offDays" ([] : List Nat)
  ensure (validDate first && first ≤ last && hour > 0 &&
    [nightBP,specialBP,overtimeBP].all (· ≥ 15000) &&
    off.all (fun d => validDate d && first ≤ d && d ≤ last)) "windowTariff"
  let mut minutes := 0
  let mut night := 0
  let mut special := 0
  let mut post := 0
  let mut overlap := 0
  let mut repeated := 0
  let mut detail := #[]
  let amount := fun (units : Nat) => roundRatio (hour * units) 600000
  let mut paid := 0
  for part in parts do
    let d ← nat part "date"
    ensure (first ≤ d && d ≤ last) "windowDay"
    let n ← nat part "night"
    let m ← nat part "minutes"
    let s := holiday d || mandatoryOff d || off.contains d
    minutes := minutes + m
    night := night + n
    repeated := repeated + (← nat part "rollbackMinutes")
    if s then
      special := special + m
      overlap := overlap + n
      if d ≥ 20260608 then post := post + m
    let edition := if d < 20230701 then "2023-H1" else if d < 20260608 then "preJune" else "postJune"
    let cumulative := amount (minutes * 10000 + night * (nightBP - 10000) +
      special * (specialBP - 10000) + overlap * 10000)
    detail := detail.push (part.mergeObj (obj [("special",toJson s),("edition",toJson edition),
      ("amount",toJson (cumulative - paid))]))
    paid := cumulative
  let method ← opt w "method" "byDate"
  let crosses := first < 20260608 && last ≥ 20260608
  if crosses && (overtimeMinutes minutes norm 0 != overtimeMinutes minutes norm special) then
    discard (payText w "method")
    discard (payText w "decision")
  ensure (method == "byDate" || (crosses && ["old","atClose"].contains method &&
    (payText w "decision").isOk)) "transitionMethod"
  let excluded := if method == "old" then 0 else if method == "atClose" then special else post
  let overtime := max repeated (overtimeMinutes minutes norm excluded)
  -- Each overlapping minute carries both full rates. Differences of rounded
  -- cumulative amounts keep all components tied to the same total.
  let regular := minutes * 10000
  let withNight := regular + night * (nightBP - 10000)
  let withOff := withNight + special * (specialBP - 10000) + overlap * 10000
  let gross := amount (withOff + overtime * (overtimeBP - 10000))
  return obj [("window",w),("pieces",toJson detail),("minutes",toJson minutes),("night",toJson night),
    ("special",toJson special),("overlap",toJson overlap),("excluded",toJson excluded),
    ("overtime",toJson overtime),("base",toJson (amount regular)),
    ("nightPremium",toJson (amount withNight - amount regular)),
    ("specialPremium",toJson (amount withOff - amount withNight)),
    ("rollbackPremium",toJson (amount (withOff + repeated * (overtimeBP - 10000)) - amount withOff)),
    ("overtimePremium",toJson (gross - amount withOff)),("amount",toJson gross)]

def chargePieces (j : Json) (pieces : Array Json) : R Json := do
  discard (payText j "organization")
  let cuts ← field j "periodEnds" (α := List Nat)
  let mut groups : Std.TreeMap (String × String × Nat) (List Json) := {}
  for piece in pieces do
    let k := (← payText piece "person",← payText piece "contract",← nat piece "periodEnd")
    groups := groups.insert k (piece :: groups.getD k [])
  let mut result := #[]
  for w in ← rows j "windows" do
    let k := (← payText w "person",← payText w "contract",← nat w "periodEnd")
    let some parts := groups[k]? | throw "unexpectedWindow"
    let first ← nat w "first"
    ensure (!cuts.any (fun d => first ≤ d && d < k.2.2)) "overlappingWindows"
    result := result.push (← chargeWindow w parts.reverse)
    groups := groups.erase k
  ensure (groups.isEmpty && !result.isEmpty) "missingWindow"
  return toJson result

end Payroll.Domain
