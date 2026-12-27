"""Replay a bounded set of anonymised video observations against separate facts."""

import argparse
import json
import re
from pathlib import Path
import subprocess
import sys

from cash import require
from fno import kzt
from deduction_evidence import check_evidence, observation_page
from replay import decode, invoke

SOURCES = {
    "AaLV56aZMi4": ("BK-KZ-3.0", "2026-Q1"),
    "fQey3nkIgo0": ("BK-KZ-3.0", "2025-Q4"),
    "vVX6H23zkqo": ("ZUP-KZ-3.1", "2025-04"),
}


def money(x):
    require(type(x) is int and 0 <= x < 10**15, "invalidAmount")
    return x


def slip(month, gross, basic, regime, *, sole=False, split=False):
    # Conditional calculation only: ordinary profile, no opening credits.
    require(type(basic) is bool, "invalidScenario")
    m = dict(
        month=month,
        gross=money(gross),
        regime=regime,
        status="ordinary",
        basic=basic,
        employmentChange=False,
    )
    if sole or split:
        m.update(family="sole" if sole else "split", evidence="conditional-profile")
    result = invoke(
        dict(
            mode="taxes",
            birthYear=1990,
            opening=dict(tax=0, taxable=0, basic=0, unused=0),
            months=[m],
        )
    )
    require("error" not in result, "invalidPayroll")
    return result["months"][0]["slip"]


def settlement(facts, obs, gross_by_row):
    # Posting indices in bank order, fixed before comparing the payments.
    order = (7, 6, 1, 5, 0, 2, 3, 8, 4)
    held, bank = facts["withheld"], obs["bank"]
    require(
        isinstance(held, list)
        and isinstance(bank, list)
        and len(held) == len(bank) == len(order)
        and held[0] is None,
        "incompleteSettlement",
    )
    checks = Comparisons()
    # No withholding shown in row 1. Treat as zero only for the net tie-out.
    deductions = [0, *map(money, held[1:])]
    net = sum(facts["postingGross"]) - sum(deductions)
    for i, pos in enumerate(order):
        checks.add(f"bank.{i + 1}", facts["postingGross"][pos] - deductions[i], bank[i])
    for row in ("2", "3", "4", "5"):
        checks.add(
            row + ".gross",
            gross_by_row[row],
            facts["postingGross"][order[int(row) - 1]],
        )
        taxes = obs["rows"][row]
        held_total = sum(taxes[k] for k in ("ipn", "opv", "vosms"))
        checks.add(row + ".withheld", held_total, deductions[int(row) - 1])
    checks.add("totalWithheld", sum(deductions), obs["totalWithheld"])
    for name in ("closingBefore", "bankTotal", "includedAfter"):
        checks.add(name, net, obs[name])
    return dict(
        blankWithholding=["bank.1"],
        netTiyn=net,
        unallocatedTiyn=net - sum(bank),
        bankExecutionVerified=False,
        **checks.report(),
    )


class Comparisons:
    def __init__(self):
        self.checks = {}

    def add(self, key, expected, actual, unit="tiyn"):
        require(key not in self.checks, "duplicateControl")
        self.checks[key] = dict(
            expected=expected, actual=actual, delta=money(actual) - expected, unit=unit
        )

    def report(self):
        diffs = [
            dict(cell=k, delta=x["delta"], unit=x["unit"])
            for k, x in self.checks.items()
            if x["delta"]
        ]
        return dict(
            checks=self.checks,
            differences=diffs,
            compared=len(self.checks),
            matched=len(self.checks) - len(diffs),
        )


def contributions(facts, obs):
    checks = Comparisons()
    blanks = []
    opening = current = transfers = count = 0
    sizes = dict(opvr=7, vosms=8, oosms=8, opv=8, so=9)
    for source in (
        facts["debts"],
        obs["transfers"],
        obs["statementCurrent"],
        obs["transferStatements"],
    ):
        require(
            isinstance(source, dict) and source.keys() == sizes.keys(),
            "wrongContributionSet",
        )
    for kind in sizes:
        pairs = facts["debts"][kind]
        previous = due = 0
        paid = obs["transfers"][kind]
        require(
            isinstance(pairs, list)
            and isinstance(paid, list)
            and len(pairs) == len(paid) == sizes[kind],
            "incompleteDebt",
        )
        for i, (pair, amount) in enumerate(zip(pairs, paid, strict=True), 1):
            require(isinstance(pair, list) and len(pair) == 2, "invalidDebt")
            start, accrual = pair
            blank = kind in ("opvr", "oosms", "so") and i == sizes[kind]
            require((start is None) == blank, "wrongOpeningCell")
            # The last visible rows of three reports have blank opening cells.
            if blank:
                blanks.append(f"{kind}.row.{i}")
            balance = money(start) if start is not None else 0
            previous += balance
            due += money(accrual)
            count += 1
            checks.add(f"{kind}.row.{i}", balance + accrual, amount)
        checks.add(kind + ".current", due, obs["statementCurrent"][kind])
        checks.add(kind + ".statement", previous + due, obs["transferStatements"][kind])
        opening += previous
        current += due
        transfers += sum(paid)
    order = obs["oosmsOrder"]
    require(
        order["orderDate"] == "2025-04-30"
        and order["paymentMonth"] == facts["period"]
        and order["statementDate"] == "2025-02-05",
        "wrongOrderScope",
    )
    checks.add("oosms.order", obs["transferStatements"]["oosms"], order["amount"])
    return dict(
        blankOpening=blanks,
        openingComplete=False,
        openingTiyn=opening,
        currentTiyn=current,
        transfersTiyn=transfers,
        rowCount=count,
        differentDocumentMonths=["oosms"]
        if order["statementDate"][:7] != order["paymentMonth"]
        else [],
        **checks.report(),
    )


def april_form(facts, obs, bank, contributions):
    # Amounts for review only, before form rounding. No May or June observations.
    require(
        isinstance(facts["socialTax"], list) and len(facts["socialTax"]) == 9,
        "missingSocialTax",
    )
    sn = sum(map(money, facts["socialTax"]))
    gross = sum(facts["postingGross"])
    current = {
        k: contributions["checks"][k + ".current"]["expected"] for k in facts["debts"]
    }
    ipn = gross - bank["netTiyn"] - current["opv"] - current["vosms"]
    control = Comparisons()
    control.add("statementIpn", ipn, obs["statementIpn"])
    control.add("statementSocialTax", sn, obs["statementSocialTax"])
    return dict(
        quarter="2025-Q2",
        month=facts["period"],
        missingMonths=["2025-05", "2025-06"],
        compared=0,
        sectionsWithoutEvidence=[f"200.0{i}" for i in range(7)],
        candidateTiyn={
            "200.00.005": sn,
            "200.00.008": current["so"],
            "200.00.010": current["oosms"],
            "200.00.011": current["vosms"],
            "200.00.013": current["opvr"],
            "200.01.001": gross,
            "200.01.003": ipn,
        },
        paymentDependentTiyn={"200.00.001": ipn, "200.00.002": current["opv"]},
        recognitionVerified=False,
        payrollControls=control.report(),
    )


def row_five(calc, hourly, actual):
    scenarios = dict(
        standard=calc["ipn"],
        sole2025Original=hourly["with23Tiyn"],
        sole2025Amended=hourly["with23_5Tiyn"],
        split2025Original=(max(0, calc["taxable"] - 12 * 393200) + 5) // 10,
        split2025Amended=slip(202504, calc["gross"], True, "company", split=True)[
            "ipn"
        ],
    )
    # A tax rounded to t tiyn is compatible with taxable bases [10t-5,10t+4].
    base = calc["taxable"]
    low = max(0, base - (10 * actual + 4))
    high = min(base, base - (10 * actual - 5))
    return dict(
        taxDelta=actual - calc["ipn"],
        compatibleReduction=[low, high] if low <= high else None,
        compatibleScenarios=[
            key for key, value in scenarios.items() if value == actual
        ],
        amendedDelta=scenarios["sole2025Amended"] - actual,
        scenarios=scenarios,
    )


def payroll(facts, obs, compare):
    require(set(facts["rows"]) == set(obs["rows"]) == set("2345"), "wrongPayrollRows")
    postings = facts["postingGross"]
    require(isinstance(postings, list) and len(postings) == 9, "incompletePostings")
    compare("documentGross", sum(map(money, postings)), obs["documentGross"], "tiyn")
    gross_by_row = {}
    for n in sorted(facts["rows"]):
        row = facts["rows"][n]
        if n == "5":
            require(set(row) == {"hours", "hourly", "basic"}, "invalidHourly")
            gross = money(row["hours"]) * money(row["hourly"])
        else:
            keys = {"salary", "basic"}
            if n == "4":
                keys.add("soleFamilyDeduction")
            require(set(row) == keys, "invalidSalary")
            gross = row["salary"]
        gross_by_row[n] = gross
        calc = slip(202504, gross, row["basic"], "company")
        if n == "5":
            # Competing hypotheses only. Do not infer the worker's entitlement
            # from the tax amount or reuse the family deduction from row 4.
            require(row["basic"], "missingStandardScenario")
            hourly = dict(
                deductionVerified=False,
                standardOnlyTiyn=calc["ipn"],
                with23Tiyn=(max(0, calc["taxable"] - 23 * 393200) + 5) // 10,
                with23_5Tiyn=slip(202504, gross, True, "company", sole=True)["ipn"],
            )
            audit = row_five(calc, hourly, money(obs["rows"]["5"]["ipn"]))
            audit.update(
                check_evidence(facts.get("row5Evidence", {}), gross, obs["rows"]["5"])
            )
        if n == "4":
            # April printout predates law 208-VIII. Apply only the recorded
            # reduction at 10% for this observation. Keep the amended Lean run separate.
            amended = slip(202504, gross, row["basic"], "company", sole=True)
            base = calc["taxable"] - money(row["soleFamilyDeduction"])
            require(base >= 0, "invalidRecordedDeduction")
            calc["ipn"] = (base + 5) // 10
            net = gross - calc["opv"] - calc["vosms"] - calc["ipn"]
            compare("closingRow4", net, obs["closingRow4"], "tiyn")
            restated = dict(
                ipnTiyn=amended["ipn"],
                netTiyn=amended["net"],
                ipnChangeTiyn=amended["ipn"] - calc["ipn"],
            )
        columns = "vosms ipn opv opvr oosms so sn".split()
        require(set(obs["rows"][n]) == set(columns), "incompletePayroll")
        for k in columns:
            compare(n + "." + k, calc[k], obs["rows"][n][k], "tiyn")
    bank = settlement(facts, obs, gross_by_row)
    payments = contributions(facts, obs)
    return dict(
        scenario="archivedAprilWithConditionalProfiles",
        restatedRow4=restated,
        hourlyIpn=hourly,
        row5Audit=audit,
        settlement=bank,
        contributions=payments,
        form200=april_form(facts, obs, bank, payments),
    )


def annual(facts, obs, compare):
    require(facts["month"] == 202510, "wrongMonth")
    fee = money(facts["contract"])
    calc = slip(facts["month"], fee, facts["basic"], "contract")
    compare("netMovement", calc["net"], obs["netMovement"], "tiyn")
    compare("contractK", kzt(calc["opv"]), obs["contractK"], "KZT")
    compare("contractH", kzt(fee), obs["contractH"], "KZT")
    compare(
        "200.05.H", kzt(money(facts["residentRegister"]) + fee), obs["200.05.H"], "KZT"
    )
    return {"scenario": "selectedAnnualRegisterPlusResidentContract"}


def account(facts, name, fields):
    item = facts[name]
    require(
        isinstance(item, dict) and set(item) == set(fields.split()), "wrongAccountScope"
    )
    return {k: money(v) for k, v in item.items()}


def quarter(facts, obs, compare):
    ipn = account(facts, "head3120", "3350 3387 3040")
    opv = account(facts, "head3220", "3350 3387")
    wage = account(facts, "all3350", "opening debit 7210 3120 3220")
    fee = account(facts, "all3387", "7210 3120 3211 3212 3220")
    div = money(facts["dividend"])
    close = wage["opening"] + wage["7210"] - wage["debit"]
    # In the demonstrated case all services and dividends belong to HQ.
    # Reconstruct the branch by subtraction BEFORE rounding each output.
    checks = {
        "200.00.001": sum(ipn.values()),
        "200.00.002": sum(opv.values()),
        "200.01.001": wage["7210"] + fee["7210"] + div,
        "200.01.001.A": wage["7210"],
        "200.01.001.B": div,
        "200.01.001.E": fee["7210"],
        "200.01.003": wage["3120"] + fee["3120"] + ipn["3040"],
        "200.01.004": close,
        "200.03.001": wage["3120"] - ipn["3350"],
        "200.03.002": wage["3220"] - opv["3350"],
    }
    require(
        set(obs["after"]) == set(checks) | {"200.01.007"}
        and set(obs["before"])
        == {"200.00.001", "200.01.001.B", "200.01.004", "200.01.007"},
        "wrongCellSet",
    )
    for key, amount in checks.items():
        compare(key, kzt(money(amount)), obs["after"][key], "KZT")
    require(
        facts["payment"]["date"] == "2026-02-10"
        and facts["priorRegister"]["date"] == "2025-12-31",
        "wrongMovementDate",
    )
    paid = money(facts["payment"]["amount"])
    prior = money(facts["priorRegister"]["amount"])
    calc = slip(202602, fee["7210"], facts["basic"], "contract")
    observed = {
        "ipn": fee["3120"],
        "opv": fee["3220"],
        "so": fee["3211"],
        "vosms": fee["3212"],
        "net": paid,
    }
    gaps = {k: v - calc[k] for k, v in observed.items() if v != calc[k]}
    movements = {
        "200.00.001": ipn["3040"],
        "200.01.001.B": div,
        "200.01.007": paid,
    }
    changes = {}
    errors = []
    for key, delta in movements.items():
        changes[key] = money(obs["after"][key]) - money(obs["before"][key])
        gap = changes[key] - kzt(delta)
        if gap:
            errors.append(dict(cell=key, deltaKZT=gap))
    # An operation before the quarter is not evidence of a quarterly payment.
    changes["200.01.004"] = money(obs["after"]["200.01.004"]) - money(
        obs["before"]["200.01.004"]
    )
    residual = changes["200.01.004"] + kzt(paid)
    return dict(
        unattributedDebtChangeKZT=residual,
        registerHypothesisGapKZT=residual + kzt(prior),
        scenario="accountTurnovers",
        unverifiedTotals=["200.01.007"],
        recognition="unverified",
        correctionsKZT=changes,
        movementDifferences=errors,
        closingGapTiyn=money(obs["closing3350"]) - close,
        paymentGapTiyn=paid
        - (fee["7210"] - sum(fee[k] for k in ("3120", "3220", "3211", "3212"))),
        gph=dict(
            matched=len(observed) - len(gaps),
            netTiyn=calc["net"],
            differencesTiyn=gaps,
            assumedBasic=facts["basic"],
            assumedMonth=202602,
        ),
    )


def replay_video(facts, obs):
    video = facts["video"]
    for doc in (facts, obs):
        require(
            doc["video"] == video
            and SOURCES.get(video) == (doc["product"], doc["period"]),
            "wrongVideoScope",
        )
        require(
            isinstance(doc["frames"], list)
            and doc["frames"]
            and all(
                re.fullmatch(r"[0-9]{2}:[0-5][0-9](?:[.][0-9]{1,3})?", t)
                for t in doc["frames"]
            ),
            "missingTimestamp",
        )
    checks = Comparisons()
    details = {"AaLV56aZMi4": quarter, "vVX6H23zkqo": payroll, "fQey3nkIgo0": annual}[
        video
    ](facts, obs, checks.add)
    summary = checks.report()
    return dict(
        video=video,
        factFrames=facts["frames"],
        observationFrames=obs["frames"],
        period=facts["period"],
        product=facts["product"],
        status="partialEvidence",
        filingVerified=False,
        **summary,
        hasDiscrepancies=bool(
            summary["differences"]
            or details.get("form200", {}).get("payrollControls", {}).get("differences")
            or details.get("contributions", {}).get("differences")
            or details.get("settlement", {}).get("differences")
            or details.get("gph", {}).get("differencesTiyn")
            or any(
                details.get(k)
                for k in (
                    "movementDifferences",
                    "closingGapTiyn",
                    "paymentGapTiyn",
                    "registerHypothesisGapKZT",
                )
            )
        ),
        **details,
    )


def main():
    parser = argparse.ArgumentParser()
    parser.add_argument("--facts", type=Path, required=True)
    parser.add_argument("--html", action="store_true")
    args = parser.parse_args()
    try:
        result = replay_video(
            decode(args.facts.read_bytes()), decode(sys.stdin.buffer.read())
        )
        print(observation_page(result) if args.html else json.dumps(result))
        return 1
    except (
        OSError,
        KeyError,
        TypeError,
        AttributeError,
        ValueError,
        subprocess.SubprocessError,
    ) as exc:
        print(
            json.dumps(
                dict(
                    error=str(exc) if isinstance(exc, ValueError) else "invalidInput",
                    filingVerified=False,
                )
            )
        )
        return 2


if __name__ == "__main__":
    sys.exit(main())
