"""Independent cash and carry oracle. Small pensions stay below the basic deduction."""

from itertools import product

from test_extras import line, pension
from test_leave_chain import recovery
from test_payroll import compute


def main():
    checks = 0
    for net, protected, senior, returned in product(
        (1, 1999999, 2000000, 2000001, 3999999, 4000000),
        (0, 1, 700001),
        (0, 1, 800000, 2000000),
        (0, 1, 2599999, 2600000),
    ):
        exempt = min(net, protected)
        limit = (net - exempt) // 2
        writ = line("K", "alimony", amount=senior)
        first = pension(202612, net, writ, excluded=exempt)
        second = pension(202701, 8000000, line("K", "alimony", amount=0))
        data = recovery(first, second)
        data["leaveRecovery"]["claims"][0]["returned"] = returned
        result = compute(data)
        if "error" in result:
            raise AssertionError((net, exempt, senior, returned, result))
        december, january = result["months"]
        debt = 2600000 - returned
        senior_paid = min(limit, senior)
        paid = min(limit - senior_paid, debt)
        carried = debt - paid
        jan_paid = min(carried, 4000000 - (senior - senior_paid))
        actual = (
            december["balance"],
            january["balance"],
            next(o["opening"] for o in january["collection"]["orders"] if o["id"] == "D2"),
            result["leaveDebts"][0]["outstanding"],
        )
        expected = (
            net - senior_paid - paid,
            8000000 - (senior - senior_paid) - jan_paid,
            carried,
            carried - jan_paid,
        )
        if actual != expected:
            raise AssertionError((net, exempt, senior, returned, expected, actual))
        checks += 1
    print(checks, "leave recovery checks passed")


if __name__ == "__main__":
    main()
