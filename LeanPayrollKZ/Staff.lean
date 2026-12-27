import LeanPayrollKZ.Calendar

namespace Payroll.Staff
open Lean

abbrev Range := Nat × Nat
abbrev Groups := List (String × List Range)

def bad {α : Type} : Except String α := .error "invalidPersonnel"
def req (ok : Bool) : Except String Unit := if ok then pure () else bad
def val (j : Json) (k : String) : Option Json := (j.getObjVal? k).toOption
def has (j : Json) (k : String) : Bool := (val j k).isSome
def asNat (j : Json) : Except String Nat := match j.getNat?.toOption with | some n => pure n | none => bad
def natField (j : Json) (k : String) : Except String Nat := match val j k with | some v => asNat v | none => bad
def strField (j : Json) (k : String) : Except String String := match val j k with | some (.str s) => pure s | _ => bad
def arrField (j : Json) (k : String) : Except String (Array Json) :=
  match val j k with | none => pure #[] | some (.arr a) => pure a | _ => bad
def text? (j : Json) (k : String) : Option String :=
  match val j k with | some (.str s) => if s.isEmpty then none else some s | _ => none
def truth (j : Json) (k : String) : Bool := match val j k with | some (.bool true) => true | _ => false
-- Earlier service can precede every version of the payroll calendar.
def lengthsOf (y : Nat) :=
  monthLengths (if y%100 == 0 && y%400 != 0 then 2023 else y)
def mLen (y m : Nat) : Nat := ((lengthsOf y)[m-1]?).getD 0
def dateJson (j : Json) : Except String Nat := do
  let d ← asNat j
  let m := d/100%100
  req (d/10000 ≥ 1 && d/10000 ≤ 9999 && m ≥ 1 && m ≤ 12 && d%100 ≥ 1 && d%100 ≤ mLen (d/10000) m)
  pure d
def dateField (j : Json) (k : String) : Except String Nat := match val j k with | some v => dateJson v | none => bad
def optDate (j : Json) (k : String) (default : Nat) : Except String Nat :=
  match val j k with | none => pure default | some v => dateJson v

def nextDay (d : Nat) : Nat :=
  let y := d / 10000; let m := d / 100 % 100
  if d % 100 < mLen y m then d + 1
  else if m == 12 then (y + 1) * 10000 + 101
  else y * 10000 + (m + 1) * 100 + 1
def pred (d : Nat) : Nat :=
  let y := d / 10000; let m := d / 100 % 100
  if d % 100 > 1 then d - 1
  else if m == 1 then (y - 1) * 10000 + 1231
  else y * 10000 + (m - 1) * 100 + mLen y (m - 1)
def serial (d : Nat) : Nat :=
  let y := d / 10000
  let n := y-1
  n*365+n/4-n/100+n/400+((lengthsOf y).take (d/100%100-1)).sum+d%100-1
def annualDate (d years : Nat) :=
  let y := d/10000 + years
  let m := d/100%100
  y*10000+m*100+min (d%100) (mLen y m)
def distance (a b : Nat) : Nat := serial b - serial a
def addDays (d : Nat) : Nat → Nat
  | 0 => d
  | n + 1 => addDays (nextDay d) n

def rangeBefore (a b : Range) : Bool := a.1 < b.1 || (a.1 == b.1 && a.2 ≤ b.2)
def mergeRanges (rs : List Range) : Except String (List Range) := do
  let rec loop (acc : List Range) : List Range → Except String (List Range)
    | [] => pure acc.reverse
    | (a, b) :: xs => do
      req (a ≤ b)
      match acc with
      | [] => loop [(a, b)] xs
      | (s, e) :: tail =>
        if a ≤ nextDay e then loop ((s, max e b) :: tail) xs
        else loop ((a, b) :: acc) xs
  loop [] (rs.mergeSort rangeBefore)
def duration (rs : List Range) : Except String Nat := do
  let merged ← mergeRanges rs
  pure (merged.foldl (fun n r => n + distance r.1 r.2 + 1) 0)

def addGroup (p : String) (r : Range) : Groups → Groups
  | [] => [(p, [r])]
  | (q, rs) :: gs => if p == q then (q, r :: rs) :: gs else (q, rs) :: addGroup p r gs
def lookupGroup (p : String) : Groups → Option (List Range)
  | [] => none
  | (q, rs) :: gs => if p == q then some rs else lookupGroup p gs

def collect (cutoff : Nat) : List Json → List Range → Groups → Except String (List Range × Groups)
  | [], rs, gs => pure (rs, gs)
  | row :: rows, rs, gs => do
    let career := has row "through"
    let a ← dateField row (if career then "date" else "start")
    let z ← dateField row (if career then "through" else "end")
    if a > cutoff then collect cutoff rows rs gs else do
      let b := min cutoff z
      req (a ≤ b)
      if truth row "civil" then collect cutoff rows rs gs else
        let r := (a, b)
        match text? row "profession" with
        | some p => collect cutoff rows (r :: rs) (addGroup p r gs)
        | none => collect cutoff rows (r :: rs) gs

def issue (rule code : String) (row : Json) (extra : List (String × Json)) : Except String Json := do
  let document ← strField row "id"; let person ← strField row "person"; let contract ← strField row "contract"
  pure (Json.mkObj ([("rule", toJson rule), ("code", toJson code), ("document", toJson document),
    ("person", toJson person), ("contract", toJson contract)] ++ extra))

def certRanges (kind : String) : List Json → List Range → Except String (List Range)
  | [], rs => mergeRanges rs
  | q :: qs, rs => do
    let qkind ← strField q "kind"
    if qkind != kind then certRanges kind qs rs else do
      let document ← strField q "document"
      if document.isEmpty then bad else do
        let a ← dateField q "start"; let b ← dateField q "end"
        certRanges kind qs ((a, b) :: rs)

def gaps (row : Json) (kind : String) (start last : Nat) (cs : List Range) (issues : Array Json) : Except String (Array Json) := do
  let rec loop (start : Nat) (issues : Array Json) : List Range → Except String (Array Json)
    | [] => pure issues
    | (lo, hi) :: rest =>
      if start > last then pure issues else do
        let issues ← if lo > start then do
          let j ← issue "V057" "qualificationGap" row
            [("allowance", toJson kind), ("start", toJson start), ("end", toJson (min last (pred lo)))]
          pure (issues.push j)
        else pure issues
        loop (max start (nextDay hi)) issues rest
  loop start issues (cs ++ [(nextDay last, nextDay last)])

def allowanceAll (cutoff a b : Nat) (quals : Array Json) (row : Json) : List Json → Array Json → Except String (Array Json)
  | [], issues => pure issues
  | allowance :: rest, issues => do
    let kind ← strField allowance "kind"
    let certs ← certRanges kind quals.toList []
    let s ← optDate allowance "start" a; let e ← optDate allowance "end" b
    let issues ← gaps row kind (max a s) (min b e) certs issues
    allowanceAll cutoff a b quals row rest issues

def adjust (threshold : Nat) : List Range → Nat
  | r :: s :: xs =>
    let t := if nextDay r.2 ≤ threshold then addDays threshold (distance r.2 s.1 - 1) else threshold
    adjust t (s :: xs)
  | _ => threshold
def maxDue : List (Nat × Nat) → Option (Nat × Nat)
  | [] => none
  | x :: xs => some (xs.foldl (fun a b => if b.1 > a.1 || (b.1 == a.1 && b.2 > a.2) then b else a) x)

def checkScale (cutoff b : Nat) (ranges : List Range) (groups : Groups) (row : Json)
    (scale : Array Json) (issues upcoming : Array Json) : Except String (Array Json × Array Json) := do
  if scale.isEmpty then pure (issues, upcoming) else do
    let source := match text? row "profession" with | some p => (lookupGroup p groups).getD [] | none => ranges
    let base ← mergeRanges source
    req (!base.isEmpty)
    let first := base.head!.1
    let rec walk (levels : List Json) (due : List (Nat × Nat)) (issues upcoming : Array Json) : Except String (Array Json × Array Json) := do
      match levels with
      | [] =>
        match maxDue due with
        | none => pure (issues, upcoming)
        | some (effective, bp) =>
          let actual := (val row "appliedBP").getD .null
          let same := match actual.getNat?.toOption with | some n => n == bp | none => false
          if same then pure (issues, upcoming) else do
            let j ← issue "V058" "serviceRate" row
              [("effective", toJson effective), ("expected", toJson bp), ("actual", actual)]
            pure (issues.push j, upcoming)
      | level :: rest => do
        let years ← natField level "years"; let bp ← natField level "bp"; let timing ← strField level "when"
        req (timing == "nextMonth" || timing == "anniversary")
        let threshold := adjust (annualDate first years) base
        let effective := if timing == "nextMonth" then
          let y := threshold / 10000; let m := threshold / 100 % 100
          if m == 12 then (y + 1) * 10000 + 101 else y * 10000 + (m + 1) * 100 + 1
        else threshold
        if effective ≤ b then walk rest ((effective, bp) :: due) issues upcoming
        else if threshold ≤ b && b == cutoff then do
          let person ← strField row "person"; let contract ← strField row "contract"
          let j := Json.mkObj [("person", toJson person), ("contract", toJson contract),
            ("date", toJson threshold), ("effective", toJson effective), ("bp", toJson bp)]
          walk rest due issues (upcoming.push j)
        else walk rest due issues upcoming
    walk scale.toList [] issues upcoming

def auditRow (cutoff : Nat) (ranges : List Range) (groups : Groups) (quals : Array Json)
    (row : Json) (issues upcoming : Array Json) : Except String (Array Json × Array Json) := do
  let d ← dateField row "date"; let b ← dateField row "through"
  let a := max d (cutoff / 100 * 100 + 1)
  if a > b then pure (issues, upcoming) else do
    let allowances ← arrField row "allowances"
    let issues ← allowanceAll cutoff a b quals row allowances.toList issues
    let scale ← arrField row "scale"
    checkScale cutoff b ranges groups row scale issues upcoming

def auditAll (cutoff : Nat) (ranges : List Range) (groups : Groups) (quals : Array Json) :
    List Json → Array Json → Array Json → Except String (Array Json × Array Json)
  | [], issues, upcoming => pure (issues, upcoming)
  | row :: rows, issues, upcoming => do
    let (issues, upcoming) ← auditRow cutoff ranges groups quals row issues upcoming
    auditAll cutoff ranges groups quals rows issues upcoming

def service (data : Lean.Json) : Except String Lean.Json := do
  let cutoff ← dateField data "asOf"
  req (validDate cutoff)
  let previous ← arrField data "previous"; let career ← arrField data "career"
  let quals ← arrField data "qualifications"
  let (ranges, groups) ← collect cutoff (career.toList ++ previous.toList) [] []
  let total ← duration ranges
  let professional ← groups.mapM (fun g => do let n ← duration g.2; pure (g.1, toJson n))
  let (issues, upcoming) ← auditAll cutoff ranges groups quals career.toList #[] #[]
  pure (Json.mkObj [("total", toJson total), ("professional", Json.mkObj professional),
    ("upcoming", .arr upcoming), ("issues", .arr issues)])

end Payroll.Staff
