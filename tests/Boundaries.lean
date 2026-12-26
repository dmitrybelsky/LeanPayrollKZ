import LeanPayrollKZ

open Payroll

-- T10: capBase at employee and employer health insurance ceilings and OPV.
#guard capBase 169999999 170000000 == 169999999
#guard capBase 170000000 170000000 == 170000000
#guard capBase 170000001 170000000 == 170000000
#guard capBase 339999999 340000000 == 339999999
#guard capBase 340000000 340000000 == 340000000
#guard capBase 340000001 340000000 == 340000000
#guard capBase 0 425000000 == 0
#guard capBase 1 0 == 0
#guard capBase 169999999 425000000 == 169999999
#guard capBase 170000001 425000000 == 170000001
#guard capBase 339999999 425000000 == 339999999
#guard capBase 340000001 425000000 == 340000001
#guard capBase 424999999 425000000 == 424999999
#guard capBase 425000000 425000000 == 425000000
#guard capBase 425000001 425000000 == 425000000

-- socialBase at 1 and 7 MZP, with ±100 tenge and ±1 tiyn.
#guard socialBase 0 8500000 == 0
#guard socialBase 8490000 8500000 == 8500000
#guard socialBase 8499999 8500000 == 8500000
#guard socialBase 8500000 8500000 == 8500000
#guard socialBase 8500001 8500000 == 8500001
#guard socialBase 8510000 8500000 == 8510000
#guard socialBase 59490000 8500000 == 59490000
#guard socialBase 59499999 8500000 == 59499999
#guard socialBase 59500000 8500000 == 59500000
#guard socialBase 59500001 8500000 == 59500000
#guard socialBase 59510000 8500000 == 59500000

-- snBase zero handling, 100-tiyn floor and 14-MRP floor.
#guard snBase 0 432500 false == 0
#guard snBase 0 432500 true == 0
#guard snBase 6054999 432500 false == 6055000
#guard snBase 6055000 432500 false == 6055000
#guard snBase 6055001 432500 false == 6055001
#guard snBase 99 432500 true == 99
#guard snBase 99 432500 false == 99
#guard snBase 100 432500 false == 6055000
#guard snBase 100 432500 true == 100
#guard snBase 101 432500 true == 101
#guard snBase 6055000 432500 true == 6055000

-- 2027 MRP boundary.
#guard snBase 6570199 469300 false == 6570200
#guard snBase 6570200 469300 false == 6570200
#guard snBase 6570201 469300 false == 6570201

-- 2026 annual tax at 8500 MRP ±100 tenge.
#guard annualTax 0 432500 == 0
#guard annualTax 3676240000 432500 == 367624000
#guard annualTax 3676250000 432500 == 367625000
#guard annualTax 3676260000 432500 == 367626500

-- 2027 annual tax bracket boundary.
#guard annualTax 3989040000 469300 == 398904000
#guard annualTax 3989050000 469300 == 398905000
#guard annualTax 3989060000 469300 == 398906500

-- T05: signed cumulative-tax deltas.
#guard deltaTax 3676260000 432500 367624000 == 2500
#guard deltaTax 3676260000 432500 367625000 == 1500
#guard deltaTax 3676250000 432500 367626000 == (-1000 : Int)
#guard deltaTax 3676250000 432500 367625000 == 0

-- OPVR age exemption and 1-MZP boundary.
#guard opvrBase 0 8500000 2000 == 0
#guard opvrBase 425000000 8500000 1974 == 0
#guard opvrBase 8499999 8500000 1975 == 8500000
#guard opvrBase 8500000 8500000 1975 == 8500000
#guard opvrBase 8500001 8500000 1975 == 8500001

-- interior 7, 20 and 40 MZP boundaries.
#guard opvrBase 59499999 8500000 1990 == 59499999
#guard opvrBase 59500000 8500000 1990 == 59500000
#guard opvrBase 59500001 8500000 1990 == 59500001
#guard opvrBase 169999999 8500000 1990 == 169999999
#guard opvrBase 170000000 8500000 1990 == 170000000
#guard opvrBase 170000001 8500000 1990 == 170000001
#guard opvrBase 339999999 8500000 1990 == 339999999
#guard opvrBase 340000000 8500000 1990 == 340000000
#guard opvrBase 340000001 8500000 1990 == 340000001

-- 50-MZP ceiling.
#guard opvrBase 424999999 8500000 1990 == 424999999
#guard opvrBase 425000000 8500000 1990 == 425000000
#guard opvrBase 425000001 8500000 1990 == 425000000

-- Worked time: valid half-open spans and rejected malformed input.
#guard worked [] == some 0
#guard worked [(0, 60), (60, 120)] == some 120
#guard worked [(540, 600), (1380, 1440)] == some 120
#guard worked [(1439, 1440)] == some 1
#guard worked [(120, 180), (60, 120)] == none
#guard worked [(0, 61), (60, 120)] == none
#guard worked [(60, 60)] == none
#guard worked [(61, 60)] == none
#guard worked [(0, 1441)] == none

-- T02/T09: amounts in tiyn.
#guard (prorate 40000000 4800 4800 9600).toOption == some 20000000
#guard (match prorate 40000000 4800 0 9600 with
        | .error "incompleteDay" => true
        | _ => false)
#guard snBase 4000000 432500 false * 6 / 100 == 363300
#guard snBase 4000000 432500 true * 6 / 100 == 240000

-- K12: one month's unused basic deduction is a disputed policy input.
#guard annualTax (10000000 - 12975000) 432500 == 0
#guard annualTax (20000000 - 12975000) 432500 == 702500
#guard annualTax (30000000 - 2 * 12975000) 432500 == 405000

-- A library caller must get the same hold as a CLI caller, even if other
-- facts still have to be collected.
#guard (match calculate ⟨"2026-12", [], "", 1990, 0, "", none, [], ["K18"]⟩ with
        | .error "reviewRequired" => true
        | _ => false)
