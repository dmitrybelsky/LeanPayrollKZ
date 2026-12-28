import LeanPayrollKZ.RuleInput

namespace Payroll.Domain
open Lean

-- Civil date keys are used only for grouping. No arithmetic across date keys.
-- Reserve a disjoint slot for the second occurrence of 23:00–24:00.
-- A slot is a grouping key, never the length of an ordinary civil day.
private def stride := 1500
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
  let stop ← nat j "end"
  let paid ← paidSpans (← nat j "start") stop (bs.mergeSort fun a b => a.1 ≤ b.1)
  let reported ← if has j "rollbackMinutes" then some <$> nat j "rollbackMinutes" else pure none
  let extra ← paidRollback d stop reported
  let spans := paid.flatMap fun (a,b) => (splitSpan a b).map fun (i,l,r) =>
    let base := stride * (if i == 0 then d else civilNext d)
    (base+l, base+r)
  if extra == 0 then return spans
  let offset := stride*d + 1440
  return ((offset,offset+extra)::spans).mergeSort (fun a b => a.1 ≤ b.1)

private def partialRepeat (s : Spans) : Bool :=
  s.any fun (a,b) => a%stride ≥ 1440 && b-a < 60

private def datesOf (s : Spans) := (s.map fun p => p.1/stride).eraseDups
private def onDate (s : Spans) (d : Nat) := s.filter fun p => p.1/stride == d
private def forPeriod (clock : Spans) : R Json := do
  let s := clock.filter fun p => p.1%stride < 1440
  let extra := lengthOf clock - lengthOf s
  let some (first,_) := s.head? | throw "rollbackReview"
  let d := first/stride
  ensure (extra == 0 || d == 20240229) "rollbackReview"
  let localize := fun (x : Nat) => x%stride + if x/stride == d then 0 else 1440
  let mut bs : Spans := []
  for (_,b) in s, (c,_) in s.drop 1 do
    let stop := localize (b-1)+1
    if stop < localize c then bs := (stop, localize c)::bs
  let finish := localize (s.getLast!.2-1)+1
  if extra > 0 && finish < 1440 then bs := (finish,1440)::bs
  let stop := if extra > 0 then max finish 1440 else finish
  let shift := obj [("date",toJson d), ("start",toJson (localize first)),
    ("stop",toJson stop), ("breaks",toJson bs.reverse)]
  return if d == 20240229 && stop ≥ 1440 then shift.setObjVal! "rollbackMinutes" (toJson extra) else shift

def attendance (j : Json) : R Json := do
  let ym ← nat j "month"
  let first ← nat j "first"
  let last ← nat j "last"
  let inferred : Bool ← field j "inferred"
  let mut plan := []
  for x in ← rows j "plan" do
    let s ← intervals x
    ensure (!(partialRepeat s && partialRepeat plan)) "rollbackReview"
    plan := cut s plan ++ plan
  let mut absent := []
  let mut duplicates := #[]
  let mut absenceOverlap := #[]
  let mut outside := #[]
  let mut conflicts := #[]
  let mut approved := #[]
  for x in ← rows j "absent" do
    let s ← intervals x
    ensure (!(partialRepeat s && (partialRepeat absent || partialRepeat plan))) "rollbackReview"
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
    ensure (!(partialRepeat s && (partialRepeat absent || partialRepeat seen))) "rollbackReview"
    let paid := if inferred then cut s absent else s
    let clock := cut paid seen
    duplicates := duplicates.push (lengthOf paid - lengthOf clock)
    seen := clock ++ seen
    if !clock.isEmpty then shifts := shifts.push (← forPeriod clock)
    absenceOverlap := absenceOverlap.push (lengthOf clock - lengthOf (cut clock absent))
    for d in datesOf clock do
      if d/100 != ym then continue
      let spans := (onDate clock d).map fun (a,b) => (a-d*stride,b-d*stride)
      lines := lines.push (obj [("shift",toJson sid),("date",toJson d),
        ("minutes",toJson (lengthOf spans)), ("intervals",toJson spans),
        ("night",toJson (spans.map fun (a,b) => nightMinutes a b + (b - max a 1440)).sum)])
  let inMonth := fun (s : Spans) => s.filter fun x => x.1/stride/100 == ym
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
