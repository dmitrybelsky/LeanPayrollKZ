import Std

namespace Payroll

def roundRatio (n d : Nat) : Nat :=
  (n + d / 2) / d

def roundSigned (n : Int) (d : Nat) : Int :=
  if n < 0 then -(roundRatio n.natAbs d : Int)
  else (roundRatio n.natAbs d : Int)

def nightMinutes (a b : Nat) : Nat :=
  (min b 360 - min a 360) + (min b 1440 - max a 1320)

theorem nightMinutes_additive (a b c : Nat) (hab : a ≤ b) (hbc : b ≤ c)
    (hc : c ≤ 1440) :
    nightMinutes a c = nightMinutes a b + nightMinutes b c := by
  unfold nightMinutes
  omega

def overtimeMinutes (actual norm special : Nat) : Nat :=
  actual - norm - special

-- Net minutes in the second occurrence of 23:00–24:00, in local time.
def paidRollback (day stop : Nat) (reported : Option Nat) : Except String Nat := do
  let crosses := day == 20240229 && stop ≥ 1440
  if crosses && reported.isNone then throw "clockChangeRequired"
  let minutes := reported.getD 0
  if minutes > 60 || (!crosses && reported.isSome) then throw "invalidRollback"
  return minutes

def paidSpans (start stop : Nat) (breaks : List (Nat × Nat)) :
    Except String (List (Nat × Nat)) :=
  if start ≥ 1440 ∨ stop ≤ start ∨ stop > start + 1440 then
    .error "invalidShift"
  else
    let rec go (cursor : Nat) (bs : List (Nat × Nat)) :
        Except String (List (Nat × Nat)) :=
      match bs with
      | [] => .ok (if cursor < stop then [(cursor, stop)] else [])
      | (a, b) :: rest =>
        if a < cursor ∨ b ≤ a ∨ stop < b then
          .error "invalidBreak"
        else
          match go b rest with
          | .error msg => .error msg
          | .ok spans =>
            .ok (if cursor < a then (cursor, a) :: spans else spans)
    match go start breaks with
    | .ok [] => .error "invalidBreak"
    | result => result

def splitSpan (a b : Nat) : List (Nat × Nat × Nat) :=
  if b ≤ 1440 then
    [(0, a, b)]
  else if 1440 ≤ a then
    [(1, a - 1440, b - 1440)]
  else
    [(0, a, 1440), (1, 0, b - 1440)]

end Payroll
