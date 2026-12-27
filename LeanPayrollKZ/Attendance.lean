import LeanPayrollKZ.RuleInput

namespace Payroll.Domain
open Lean

-- Civil date keys are used only for grouping. No arithmetic across date keys.
private abbrev Spans := List (Nat × Nat)
private def lengthOf (s : Spans) := (s.map fun (a,b) => b-a).sum

private def cut (s other : Spans) : Spans :=
  other.foldl (fun xs (a,b) => xs.flatMap fun (l,r) =>
    if b ≤ l || r ≤ a then [(l,r)] else
    (if l < a then [(l,a)] else []) ++ (if b < r then [(b,r)] else [])) s

private def intervals (j : Json) : R Spans := do
  let d ← nat j "date"
  ensure (evidenceDate d) "invalidDate"
  let bs : Spans ← opt j "breaks" []
  let paid ← paidSpans (← nat j "start") (← nat j "end") (bs.mergeSort fun a b => a.1 ≤ b.1)
  return paid.flatMap fun (a,b) => (splitSpan a b).map fun (i,l,r) =>
    let base := 1440 * (if i == 0 then d else civilNext d)
    (base+l, base+r)

private def datesOf (s : Spans) := (s.map fun p => p.1/1440).eraseDups
private def onDate (s : Spans) (d : Nat) := s.filter fun p => p.1/1440 == d
private def forPeriod (s : Spans) : Json := Id.run do
  let d := s.head!.1/1440
  let localize := fun (x : Nat) => x%1440 + if x/1440 == d then 0 else 1440
  let mut bs : Spans := []
  for (_,b) in s, (c,_) in s.drop 1 do
    let stop := localize (b-1)+1
    if stop < localize c then bs := (stop, localize c)::bs
  return obj [("date",toJson d), ("start",toJson (localize s.head!.1)),
    ("stop",toJson (localize (s.getLast!.2-1)+1)), ("breaks",toJson bs.reverse)]

def attendance (j : Json) : R Json := do
  let ym ← nat j "month"
  let first ← nat j "first"
  let last ← nat j "last"
  let inferred : Bool ← field j "inferred"
  let mut plan := []
  for x in ← rows j "plan" do
    plan := cut (← intervals x) plan ++ plan
  let mut absent := []
  let mut duplicates := #[]
  let mut absenceOverlap := #[]
  let mut outside := #[]
  let mut conflicts := #[]
  let mut approved := #[]
  for x in ← rows j "absent" do
    let s ← intervals x
    let fresh := cut s absent
    conflicts := conflicts.push (lengthOf s - lengthOf fresh)
    absent := fresh ++ absent
    approved := approved.push s
  let mut seen := []
  let mut shifts := #[]
  let mut lines := #[]
  for x in ← rows j "actual" do
    let s ← intervals x
    let sid ← str x "id"
    outside := outside.push (!(datesOf s).any fun d => d/100 == ym)
    let paid := if inferred then cut s absent else s
    let clock := cut paid seen
    duplicates := duplicates.push (lengthOf paid - lengthOf clock)
    seen := clock ++ seen
    if !clock.isEmpty then shifts := shifts.push (forPeriod clock)
    absenceOverlap := absenceOverlap.push (lengthOf clock - lengthOf (cut clock absent))
    for d in datesOf clock do
      if d/100 != ym then continue
      let spans := (onDate clock d).map fun (a,b) => (a-d*1440,b-d*1440)
      lines := lines.push (obj [("shift",toJson sid),("date",toJson d),
        ("minutes",toJson (lengthOf spans)), ("intervals",toJson spans),
        ("night",toJson (spans.map fun (a,b) => nightMinutes a b).sum)])
  let inMonth := fun (s : Spans) => s.filter fun x => x.1/1440/100 == ym
  let expected := inMonth (cut plan absent)
  let diff := lengthOf (cut expected seen) + lengthOf (cut (inMonth seen) expected)
  let norms := (datesOf expected).filterMap fun d =>
    if first ≤ d && d ≤ last then some (d, lengthOf (onDate expected d)) else none
  let mut coverage := #[]
  for indices in ← opt j "groups" ([] : List (List Nat)) do
    let mut missed := inMonth plan
    for i in indices do
      let some span := approved[i]? | throw "unknownAbsence"
      missed := cut missed span
    let counts := (datesOf (inMonth plan)).map fun d =>
      lengthOf (onDate plan d) - lengthOf (onDate missed d)
    coverage := coverage.push ((counts.filter (· > 0)).length, counts.sum)
  return obj [("norm",toJson (norms.map Prod.snd).sum), ("norms",toJson norms),
    ("duplicates",toJson duplicates), ("absenceOverlap",toJson absenceOverlap),
    ("outside",toJson outside), ("conflicts",toJson conflicts), ("coverage",toJson coverage),
    ("lines",toJson lines), ("shifts",toJson shifts), ("deviation",toJson diff)]

end Payroll.Domain
