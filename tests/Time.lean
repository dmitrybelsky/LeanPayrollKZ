import LeanPayrollKZ

open Payroll

#guard roundRatio 0 7 == 0
#guard roundRatio 1 2 == 1
#guard roundRatio 5 2 == 3
#guard roundRatio 49 100 == 0
#guard roundRatio 50 100 == 1

#guard roundSigned 1 2 == 1
#guard roundSigned (-1) 2 == -1
#guard roundSigned 7 3 == 2
#guard roundSigned (-8) 3 == -3

#guard nightMinutes 0 1440 == 480
#guard nightMinutes 300 1380 == 120
#guard nightMinutes 1319 1321 == 1
#guard nightMinutes 1320 1320 == 0

#guard overtimeMinutes 600 480 0 == 120
#guard overtimeMinutes 700 480 60 == 160
#guard overtimeMinutes 500 480 60 == 0

#guard dayNorm 20260831 5 40 == 480
#guard dayNorm 20260831 6 36 == 360
#guard dayNorm 20260324 5 40 == 0
#guard dayNorm 20260324 6 36 == 0
#guard dayNorm 20260325 5 40 == 0
#guard dayNorm 20260325 6 40 == 420
#guard dayNorm 20270703 5 40 == 480
#guard dayNorm 20270703 6 36 == 360
#guard dayNorm 20270705 5 40 == 0
#guard dayNorm 20270705 6 36 == 360
#guard dayNorm 20271211 5 36 == 432
#guard dayNorm 20271211 6 40 == 300
#guard dayNorm 20271217 5 36 == 0
#guard dayNorm 20271217 6 40 == 420

#guard (paidSpans 1320 1800 [(1560,1620)]).toOption == some [(1320,1560),(1620,1800)]
#guard (paidSpans 0 90 [(0,90)]).toOption == none
#guard (paidSpans 60 90 [(65,70),(70,75)]).toOption == some [(60,65),(75,90)]
#guard splitSpan 1320 1560 == [(0,1320,1440),(1,0,120)]
#guard splitSpan 1440 1500 == [(1,0,60)]

-- One hour simultaneously night, holiday and roster day off.
#guard weight (totals [⟨20270101,0,60,60,true,true⟩]) == 360
#guard [49,50,149,150].map (fun n => (payment (rulesFor 202612 true) n 1 .medical).toOption)
  == [some 0, some 100, some 100, some 200]
#guard [0,1,100,101].map (fun n => (payment (rulesFor 202612 true) n 1 .social).toOption)
  == [some 0, some 100, some 100, some 200]
#guard (payment (rulesFor 202612 true) 1 2).toOption == some 1

#guard ordinal 20230101 == 0
#guard ordinal 20240301 == ordinal 20240228 + 2
#guard ordinal 20250101 == 731
#guard dayNorm 20240229 5 40 == 480
#guard dayNorm 20230229 5 40 == 0
#guard dayNorm 20230701 5 40 == 480
#guard dayNorm 20230707 5 40 == 0
#guard dayNorm 20230707 6 40 == 420
#guard dayNorm 20240504 5 40 == 480
#guard dayNorm 20240508 5 40 == 0
#guard dayNorm 20240508 6 40 == 420
#guard dayNorm 20240617 5 40 == 480
#guard mandatoryOff 20240616
#guard dayNorm 20250103 6 40 == 0
#guard dayNorm 20250105 6 40 == 420
#guard dayNorm 20250105 5 40 == 480
#guard dayNorm 20250901 5 40 == 0
#guard dayNorm 20250901 6 40 == 420
#guard holiday 20250830
#guard !holiday 20260830

-- Same period, three scopes for the exclusion. One minute can change the result.
#guard overtimeMinutes 600 480 0 == 120
#guard overtimeMinutes 600 480 60 == 60
#guard overtimeMinutes 600 480 (90+60) == 0
#guard overtimeMinutes 540 480 60 == 0
#guard overtimeMinutes 541 480 60 == 1
#guard (separationDays 20261211 "seasonalLiquidation").toOption.map List.length == some 14
#guard (separationDays 20240131 "reduction").toOption.map List.length == some 29
#guard (separationDays 20240131 "productionDrop").toOption.map List.length == some 60

-- Reversing a correction must reverse the rounded amount, including exact halves.
example (n : Int) (d : Nat) : roundSigned (-n) d = - roundSigned n d := by
  by_cases h : n = 0
  · subst n
    have hz : roundRatio 0 d = 0 := by
      by_cases hd : d = 0
      · simp [roundRatio, hd]
      unfold roundRatio
      apply Nat.div_eq_of_lt
      omega
    simp [roundSigned, hz]
  simp only [roundSigned, Int.natAbs_neg]
  split <;> split <;> first | omega | simp_all
