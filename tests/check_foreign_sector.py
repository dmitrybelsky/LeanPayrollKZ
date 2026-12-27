"""Independent decimal calculations against the public batch interface."""

import random
from decimal import ROUND_HALF_UP, Decimal

from check_social_windows import check
from test_extended import foreign, ledger
from test_foreign_sector import dual, mixed_sector


def rounded(value):
    return int(value.to_integral_value(rounding=ROUND_HALF_UP))


def verify():
    rng = random.Random(1314)
    for year, mrp, minimum in [
        (2023, 3450, 70000),
        (2024, 3692, 85000),
        (2025, 3932, 85000),
        (2026, 4325, 85000),
        (2027, 4693, 110000),
    ]:
        threshold = 8500 * mrp * 100

        def wage_tax(ytd):
            extra = max(0, ytd - threshold) if year >= 2026 else 0
            return rounded(Decimal("0.10") * ytd + Decimal("0.05") * extra)

        inputs, expected = [], []
        ym = year * 100 + 1
        for i in range(100):
            # Put the crossing within a few tiyn of a band or rounding boundary.
            jan = rng.randrange(1, threshold - 100)
            feb = threshold - jan + rng.randrange(-15, 16)
            fee = rng.randrange(1, threshold)
            inputs.append(ledger(foreign(ym, jan), dual(ym + 1, feb, fee)))
            wage = (
                wage_tax(jan + feb) - wage_tax(jan) if year >= 2026 else wage_tax(feb)
            )
            expected.append((wage + rounded(Decimal("0.20") * fee), jan + feb))
        for r, want in zip(check(inputs), expected, strict=True):
            s = r["months"][1]["slip"]
            assert (s["ipn"], s["closing"]["taxable"]) == want, (year, s, want)
        # Exact multiples remove apportionment ties. Include the OPV and health caps.
        inputs, expected = [], []
        for i in range(100):
            gross = rng.randrange(5, 200) * minimum * 100
            part = rng.randrange(1, 10)
            m = mixed_sector(
                ym, "agriculture", gross * (10 - part) // 10, gross * part // 10
            )
            if year < 2026:
                m["agroRelief"] = True
            inputs.append(ledger(m))
            opv = min(50 * minimum * 100, gross) // 10
            health = min((10 if year < 2026 else 20) * minimum * 100, gross) // 50
            base = gross - opv - health
            if year < 2026:
                so_rate = Decimal("0.035" if year < 2025 else "0.05")
                so = min(7 * minimum * 100, gross - opv) * so_rate
                sn = base * Decimal("0.095" if year < 2025 else "0.11") - so
                special = sn * part / 10
                want = int(sn - special) + rounded(special * Decimal("0.30"))
            else:
                want = rounded(base * (Decimal("0.06") - Decimal("0.042") * part / 10))
            expected.append((opv, health, want))
        for r, want in zip(check(inputs), expected, strict=True):
            s = r["months"][0]["slip"]
            assert (s["opv"], s["vosms"], s["sn"]) == want, (year, s, want)
    print("500 nonresident + 500 mixed agriculture cases")


if __name__ == "__main__":
    verify()
