import LeanPayrollKZ
open Payroll

#guard averagePay 100 0 5 = none
#guard averagePay 100 4 3 = some 75
#guard averagePay 100 3 1 = some 33
#guard averagePay 101 2 1 = some 51
#guard sickLimit 1000 0 20000 false = 20000
#guard sickLimit 1000 20000 10000 false = 5000
#guard sickLimit 1000 25000 10000 false = 0
#guard sickLimit 1000 26000 10000 true = 10000
#guard (advanceTotals [("a", 100), ("b", 50)]).toOption = some 150
#guard (advanceTotals [("a", 100), ("a", 100), ("b", 50)]).toOption = some 150
#guard (advanceTotals [("a", 100), ("a", 101)]).toOption = none
#guard (advanceTotals [("", 100)]).toOption = none
#guard (advanceTotals [("a", 0)]).toOption = none
#guard balanceDue 1000 700 = (300 : Int)
#guard balanceDue 700 1000 = (-300 : Int)
#guard leaveDates 20260107 2 = some [20260107, 20260108]
#guard leaveDates 20260101 3 = some [20260103, 20260104, 20260105]
#guard leaveDates 20260315 7 = some [20260315, 20260316, 20260317, 20260318, 20260319, 20260320, 20260324]
#guard leaveDates 20270314 7 = some [20270314, 20270316, 20270317, 20270318, 20270319, 20270320, 20270324]
#guard leaveDates 20261215 3 = some [20261215, 20261217, 20261218]
#guard leaveDates 20261230 4 = some [20261230, 20261231, 20270103, 20270104]
#guard leaveDates 20221231 1 = none
#guard leaveDates 20260230 1 = none
#guard leaveDates 20260107 0 = none
#guard leaveDates 20271230 4 = none

#guard sickLimit 432500 0 13000000 false = 10812500
#guard sickLimit 469300 0 13000000 false = 11732500
#guard nthWorking 20260826 5 40 3 false = some 20260831
#guard nthWorking 20260826 6 40 3 false = some 20260829
#guard nthWorking 20261214 5 40 3 true = some 20261209
#guard sickLimit 345000 0 13000000 false 202306 = 5175000
#guard sickLimit 345000 0 13000000 false 202307 = 8625000
#guard sickLimit 345000 100000 13000000 true 202306 = 13000000
#guard nthWorking 20230104 5 40 3 true = some 20221228
#guard leaveDates 20230829 2 = some [20230829, 20230831]
