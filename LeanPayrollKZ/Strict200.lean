import LeanPayrollKZ.RuleInput

namespace Payroll.Domain.Strict200
open Lean

-- All monetary values cross the wire as integer tiyn. Empty is not a supplied zero.
private structure Link where
  line : String
  foreignCol : String
  residentCol : String
  deriving Inhabited

private def links (old : Bool) : List Link :=
  if old then
    [⟨"00.001","AC","T"⟩, ⟨"00.002","AD","U"⟩, ⟨"00.003","AK","AB"⟩,
     ⟨"00.005","AJ","AA"⟩, ⟨"00.008","AI","Z"⟩, ⟨"00.010","AL","AC"⟩,
     ⟨"00.011","AE","V"⟩, ⟨"00.013","AM","AD"⟩,
     ⟨"01.001","P","H"⟩, ⟨"01.007","AB","S"⟩, ⟨"01.016","AG","X"⟩]
  else
    [⟨"00.001","Y","R"⟩, ⟨"00.002","Z","S"⟩, ⟨"00.003","AG","Y"⟩,
     ⟨"00.005","AF","X"⟩, ⟨"00.008","AE","W"⟩, ⟨"00.010","AH","Z"⟩,
     ⟨"00.011","AA","T"⟩, ⟨"00.013","AI","AA"⟩,
     ⟨"01.001","O","H"⟩, ⟨"01.007","X","Q"⟩, ⟨"01.016","AC","U"⟩]

private def floors : List Link :=
  [⟨"01.010","AG",""⟩, ⟨"01.011","AI",""⟩, ⟨"01.017","AE",""⟩,
   ⟨"01.019","AH",""⟩, ⟨"01.020","AA",""⟩]

private def col (q : Json) (code colName : String) (headOnly : Bool) : R Nat := do
  let mut total := 0
  for row in ← rows q code do
    if headOnly && (← opt row "branch" false) then continue
    total := total + (← opt row colName 0)
  return total

private def test (line source : String) (actual expected : Nat) (minimum := false) : Json :=
  obj [("line",toJson line),("source",toJson source),("actual",toJson actual),
    ("expected",toJson expected),("relation",toJson (if minimum then "ge" else "eq")),
    ("passed",toJson (if minimum then actual ≥ expected else actual == expected : Bool))]

private def report (checks : Array Json) : R Json := do
  ensure (!checks.isEmpty) "emptyControl"
  let passed ← checks.toList.allM fun c => field (α := Bool) c "passed"
  return obj [("checks",toJson checks),("passed",toJson passed)]

private def lineValue (q : Json) (key : String) : R Nat := opt (q.getObjValD "lines") key 0

-- Column D of the two FLC workbooks. Presence is collected before any defaults.
private def required (line : String) (present keys : List String) : Json :=
  let missing := keys.eraseDups.filter (!present.contains ·)
  obj [("source",toJson "required:fields"),("line",toJson line),
       ("missing",toJson missing),("passed",toJson missing.isEmpty)]

private def requiredFields (q : Json) (old : Bool) : R (Array Json) := do
  let mut checks := #[]
  let mut personKeys : List String := []
  let branches ← rows q "branches"
  for code in ["02","05","06"] do
    for (row,i) in (← rows q code).zipIdx do
      let p : List String ← field row "present"
      let mut keys := ["A","B"]
      if code == "02" then
        if old then
          keys := keys ++ ["E"]
          if (← opt row "resident" false) then
            keys := keys ++ ["C","H_1","H_2","H_3","V"]
          else keys := keys ++ ["D","F","G"]
          if p.contains "P" then keys := keys ++ ["I","Z","AB","AH"]
          if p.contains "J" then keys := keys ++ ["K","L"]
          if p.contains "V" then keys := "W" :: keys
          if p.contains "X" then keys := "Y" :: keys
        else
          keys := keys ++ ["C","D","E","F","G1","G2","G3","H","O","V","X","N"]
          if !p.contains "L" then keys := "Y" :: keys
          if !branches.isEmpty then keys := "M" :: keys
          if p.contains "I" then keys := "J" :: keys
          if p.contains "I" || p.contains "J" then keys := "K" :: keys
          if p.contains "T" || p.contains "U" then keys := keys ++ ["T","U"]
      else if code == "05" then
        keys := keys ++ ["C","D","H","K","L","Q","R","S","T","U","V","X","Y","Z","AA"]
        keys := keys ++ (if old then ["AC","AD"] else ["O","P","W"])
        if p.contains "I" then keys := "J" :: keys
        if p.contains "M" then keys := "N" :: keys
        if old && p.contains "O" then keys := "P" :: keys
      else
        keys := keys ++ ["C","E","F","G","H","I","J","K","L","M","N"]
        if old then keys := "O" :: keys
      checks := checks.push (required (code ++ "#" ++ toString (i+1)) p keys)
      personKeys := ((p.map (code ++ ·)) ++ personKeys).eraseDups
  let slots : List String ← field q "slots"
  for month in ["I","II","III"] do
    let atMonth := fun (k : String) => k ++ "." ++ month
    let mut keys := []
    for (x,y) in [("001","003"),("001","009"),("007","008"),("013","014"),("014","015")] do
      if slots.contains (atMonth ("01." ++ x)) then keys := ("01." ++ y) :: keys
    for (a,b,k) in (if old then
        [("P","H","001"),("AB","S","007"),("AK","AB","010"),("AM","AD","011"),
         ("AG","X","016"),("AI","Z","017"),("AL","AC","019"),("AE","V","020")]
      else
        [("O","H","001"),("X","Q","007"),("AG","Y","010"),("AI","AA","011"),
         ("AC","U","016"),("AE","W","017"),("AH","Z","019"),("AA","T","020")]) do
      if personKeys.contains ("02" ++ a) || personKeys.contains ("05" ++ b) then
        keys := ("01." ++ k) :: keys
    for (base,tax) in [("007","001"),("009","002"),("010","003"),("012","004"),
         ("016","005"),("017","008"),("018","009"),("019","010"),("020","011"),
         ("021","012"),("011","013")] do
      if slots.contains (atMonth ("01." ++ base)) then keys := ("00." ++ tax) :: keys
    if personKeys.contains "06F" then keys := (if old then "00.014" else "00.015") :: keys
    checks := checks.push (required month slots (keys.map atMonth))
  for (p,i) in (← field q "branchFields" : List (List String)).zipIdx do
    let keys := ["1","2","3"] ++ (if personKeys.contains "06F" then ["009.I","009.II","009.III"] else [])
    checks := checks.push (required ("03#" ++ toString (i+1)) p keys)
  for (p,i) in (← field q "contractFields" : List (List String)).zipIdx do
    let keys := ["1","2","3"].filter (fun n => p.contains ("base" ++ n))
    checks := checks.push (required ("04#" ++ toString (i+1)) p keys)
  return checks


def quarter (q : Json) : R Json := do
  let year ← nat q "year"
  let period ← nat q "period"
  ensure ([2025,2026].contains year && period ≥ 1 && period ≤ 4) "wrongEdition"
  let old := year == 2025
  let closing ← field (α := Bool) q "closing"
  let firstFinal := closing && period == 1
  let mut checks ← requiredFields q old
  let lines ← q.getObjVal? "lines"
  let mut count := 0
  for link in links old ++ (if old then [] else floors) do
    let headOnly := link.line.startsWith "00."
    let base ← col q "02" link.foreignCol headOnly
    let actual ← lineValue q link.line
    if has lines link.line then count := count + 1
    if !has lines link.line && base == 0 && (← col q "05" link.residentCol headOnly) == 0 then
      continue
    -- 2025 column F: first-quarter liquidation only, except 01.016 (row 76).
    if old && (firstFinal && link.line != "00.013" || link.line == "01.016") then
      let residents ← col q "05" link.residentCol headOnly
      checks := checks.push (test link.line ("KGD25:02." ++ link.foreignCol ++ "+05." ++
        link.residentCol) actual (base + residents))
    else if !old || base > 0 then
      let source := if old then "local:02." else "KGD26:02."
      checks := checks.push (test link.line (source ++ link.foreignCol) actual base true)
  -- The 05 amounts are annual. Only a first-quarter closing permits direct
  -- comparison to the current quarter. Sum all branches, not just the first.
  let branches ← rows q "branches"
  if firstFinal then
    for link in links old, branchKey in ["001","002","003","004","005","006","007","008"] do
      let mut branchTotal := 0
      for b in branches do
        branchTotal := branchTotal + (← opt b branchKey 0)
      let persons := (← col q "02" link.foreignCol false) + (← col q "05" link.residentCol false)
      let assigned := (← col q "02" link.foreignCol true) + (← col q "05" link.residentCol true)
      checks := checks.push (test ("03." ++ branchKey) "local:branch" branchTotal (persons-assigned))
      checks := checks.push (test link.line "local:closing" (← lineValue q link.line) assigned)
  let key := if old then "00.014" else "00.015"
  let single ← rows q "06"
  let mut sum := 0
  for r in single do
    let amount ← nat r "F"
    let components ← ["G","H","I","J","K","L"].mapM fun c => opt r c 0
    checks := checks.push (test "06.M" "local:G..L" (← nat r "M") components.sum)
    sum := sum + amount
  if !single.isEmpty || ((old || period == 4 || closing) && has lines key) then
    checks := checks.push (test key "KGD:06.F" (← lineValue q key) sum)
  ensure (count > 0 || has lines key) "emptyDeclaration"
  for item in ← rows q "local" do
    checks := checks.push (test (← str item "line") "local:months"
      (← nat item "total") ((← field item "months" : List Nat).sum))
  let out ← report checks
  if !old then return out
  -- 2025 ISNA sheet 02 G18 lists the dictionary, not an E/I compatibility test.
  -- Keep substantive questions separate from the literal workbook result.
  let mut reviews := []
  for r in ← rows q "02" do
    if !has r "incomeCode" then continue
    let code ← str r "incomeCode"
    let some n := code.toNat? | throw "incomeDictionary25"
    ensure (code == toString n && 1010 ≤ n && n ≤ 1340 && n % 10 == 0) "incomeDictionary25"
    if (← field r "resident" : Bool) then
      let issue := if n == 1200 then "residentEmployment1200" else "residentIncomeNeedsBasis"
      reviews := issue :: reviews
  return out.setObjVal! "incomeReviews" (toJson reviews.eraseDups)

-- Supplemental annual bridge, never substituted for an official quarterly check.
def annual (j : Json) : R Json := do
  let qs ← rows j "quarters"
  let year ← nat j "year"
  ensure ([2025,2026].contains year && qs.length == 4) "annualScope"
  for q in qs, n in [1:5] do
    ensure ((← nat q "period") == n && (← nat q "year") == year &&
      !(← field q "closing" : Bool)) "annualScope"
  let mut checks := #[]
  for link in links (year == 2025) ++
      [if year == 2025 then Link.mk "01.003" "Z" "Q" else Link.mk "01.003" "V" "O"] do
    let headOnly := link.line.startsWith "00."
    let actual ← qs.mapM fun q => lineValue q link.line
    let foreignRows ← qs.mapM fun q => col q "02" link.foreignCol headOnly
    let resident ← col qs[3]! "05" link.residentCol headOnly
    if link.line == "01.016" && !qs.any (fun q => has (q.getObjValD "lines") link.line)
        && resident + foreignRows.sum == 0 then continue
    checks := checks.push (test link.line ("year:02." ++ link.foreignCol ++ "+05." ++
      link.residentCol) actual.sum (foreignRows.sum + resident))
  return ← report checks

end Payroll.Domain.Strict200
