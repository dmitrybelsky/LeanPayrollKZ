import Std

/- Independent examples for the case catalogue. The input schedules, approved
   bases and policy choices are assumptions, not decisions made by Lean.
   Money is in whole KZT except for the explicit tiyn test. -/
namespace LeanPayrollKZ.Cases

-- K37. A supplied list contains work dates strictly after termination.
def thirdDay (dates : List Nat) : Option Nat := dates[2]?

example : thirdDay [20260827, 20260828, 20260901] = some 20260901 ∧
    thirdDay [20260827, 20260828, 20260831] = some 20260831 ∧
    thirdDay [20260827, 20260828, 20260829, 20260831] = some 20260829 ∧
    thirdDay [20260827, 20260828, 20260829] = some 20260829 ∧
    thirdDay [] = none := by decide

-- K38. Input days are in descending order, starting on the contractual date.
def preceding (days : List (Nat × Bool)) : Option Nat :=
  (days.find? (fun row => row.2)).map Prod.fst

example : preceding [(10,false),(9,false),(8,true)] = some 8 ∧
    preceding [(10,false),(9,true)] = some 9 ∧ preceding [] = none := by decide

-- K39. Tranche exposure equals the sum of daily outstanding balances.
theorem exposure (a b d₁ d₂ : Nat) :
    a * d₁ + b * (d₁ + d₂) = (a + b) * d₁ + b * d₂ := by
  simp only [Nat.add_mul, Nat.mul_add, Nat.add_assoc]
example : 40000 * 1 + 60000 * 3 = 220000 ∧
    100000 + 60000 + 60000 = 220000 := by decide

-- K40. Missing evidence is not a zero transfer.
example : (none : Option Nat) ≠ some 0 := by decide

-- K41–42. Minutes after local midnight, before any display rounding.
def night (m : Nat) : Bool := decide (m < 360 ∨ (1320 ≤ m ∧ m < 1440))
example : 719 < 12 * 60 ∧ 720 ≥ 12 * 60 ∧
    [1319,1320,359,360].map night = [false,true,true,false] := by decide

-- K45. A history with revisions 0..n-1 must not contain holes or duplicates.
def consecutive (revs : List Nat) := revs == List.range revs.length
example : consecutive [0,1,2] ∧ !consecutive [0,2] ∧
    !consecutive [0,1,1,2] ∧ !consecutive [0,2,1] := by decide

-- K46. Tax numerator in hundredths of KZT on a precomputed annual base.
def tax100 (limit income : Nat) :=
  10 * min limit income + 15 * (income - limit)

theorem crossing (t before after : Nat) (h : before ≤ t) :
    tax100 t (t + after) = tax100 t (t - before) + 10 * before + 15 * after := by
  unfold tax100
  rw [Nat.min_eq_left (by omega : t ≤ t + after),
      Nat.min_eq_right (by omega : t - before ≤ t)]
  omega

example : let t := 8500 * 4325
          tax100 t (t+100) - tax100 t (t-100) = 2500 := by decide

-- K47. A balanced total does not prove that every row is assigned correctly.
theorem reassign (a b delta : Int) :
    (a - delta) + (b + delta) = a + b := by omega
example : 100000 + 60000 = 99900 + 60100 ∧
    ([1,2] : List Nat).Nodup ∧ ¬ ([1,1] : List Nat).Nodup := by decide

-- K27, K48. Return the eligible base, without guessing a rounding policy.
def pensionBase (minimum income : Nat) := min (50 * minimum) income
theorem saturated (m x : Nat) (h : 50 * m ≤ x) :
    pensionBase m x = 50 * m := Nat.min_eq_left h

example : [4249990,4250000,4250010].map (pensionBase 85000) =
    [4249990,4250000,4250000] ∧ pensionBase 110000 5500001 = 5500000 := by decide
example : [424999999,425000000,425000001].map (pensionBase 8500000) =
    [424999999,425000000,425000000] := by decide

-- K11, K12, K16, K23, K31, K32, K35. Inputs chosen for exact arithmetic.
example : 4 * 225000 = 3 * 300000 ∧ 4 * 225000 < 3 * 300001 := by decide
example : (200000 - 129750) / 10 = 7025 ∧
    (200000 - 129750 - 29750) / 10 = 4050 ∧ 7025 - 4050 = 2975 := by decide
example : 3 * 12 * 2000 = 72000 := by decide
example : 14 * 4325 * 6 = 3633 * 100 ∧ 44000 * 6 = 2640 * 100 := by decide
example : 40000 * 2 = 800 * 100 ∧ 40000 * 3 = 1200 * 100 ∧
    85000 * 5 = 4250 * 100 ∧ 85000 * 35 = 2975 * 1000 := by decide
example : min 130000 (25 * 4325) + min 130000 (25 * 4693) = 225450 := by decide
example : 30 * 4325 - 100000 = 29750 ∧ 60000 - 29750 = 30250 := by decide

end LeanPayrollKZ.Cases
