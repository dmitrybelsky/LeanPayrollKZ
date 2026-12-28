"""Verify tariff coefficients against local 1193 editions, in annex order."""

import argparse
import html
import sys
from decimal import Decimal as D
from pathlib import Path
import re

sys.path.insert(0, str(Path(__file__).resolve().parents[1] / "app"))
from lean_bridge import rule  # noqa: E402


def main():
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("directory", type=Path)
    root = parser.parse_args().directory
    total = 0
    for year, edition in [
        (2023, "09.12.2022"),
        (2024, "17.07.2024"),
        (2025, "31.12.2025"),
        (2026, "19.11.2026"),
        (2027, "P1500001193"),
    ]:
        source = (root / edition).read_text(encoding="utf-8")
        text = html.unescape(re.sub(r"<[^>]+>", "", source.replace("</p>", "\n")))
        raw = [s.strip() for s in text.splitlines() if s.strip()]
        first = next(i for i, v in enumerate(raw) if v == "0-3" and raw[i + 1] == "3-6")
        last = next(
            i for i, v in enumerate(raw[first:], first) if v.startswith("Приложение 4")
        )
        nums = [
            int(D(v.replace(",", ".")) * 100)
            for v in raw[first:last]
            if re.fullmatch("[0-9]+,[0-9]{1,2}", v)
        ]
        groups = [
            ("general", f"A{i}-{level}")
            for i in range(1, 4)
            for level in ["1", "1-1", "2", "2-1", "3", "3-1", "4"]
        ]
        groups += [("general", f"B1-{i}") for i in range(1, 6)]
        groups += [
            (profile, f"B{k}-{i}")
            for profile in ["teacher", "medical", "general"]
            for k in range(2, 4 if profile == "general" else 5)
            for i in range(1, 5)
        ]
        groups += [("general", g) for g in ["C1", "C2", "C3", "D"]]
        groups += [("worker", f"W{k}") for k in range(8, 0, -1)]
        assert len(groups) == 70
        for profile, grade in groups:
            starts = (
                [0]
                if profile == "worker"
                else [0, 3, 6, 9, 12, 16, 20, 25]
                if grade.startswith("A")
                else [0, 1, 2, 3, 5, 7, 10, 13, 16, 20, 25]
            )
            for years in starts:
                result = rule(
                    "sectorRate",
                    dict(
                        profile=profile,
                        grade=grade,
                        date=year * 10000 + 1225,
                        serviceFrom=(year - years) * 10000 + 101,
                    ),
                )
                c = nums.pop(0)
                if c != result["coefficient"]:
                    raise ValueError((year, profile, grade, years, c, result))
                total += 1
        if nums:
            raise ValueError(("unmatched coefficients", year, len(nums)))
    print("Verified coefficients:", total)


if __name__ == "__main__":
    main()
