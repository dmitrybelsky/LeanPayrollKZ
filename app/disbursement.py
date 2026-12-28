"""P39. Read-only payroll and payment reconciliation. No bank connection."""

import argparse
import json
import sqlite3
import subprocess
import sys

from cash import day
from dispatch_store import store, read_packet
from control_journal import fingerprint
from lean_bridge import rule
from register import payroll
from report import unique
from zup import identifier


def request(data):
    org = identifier(data["organization"])
    month = data["month"]
    label = day(month * 100 + 1)
    if ("register" in data) == ("timecard" in data):
        raise ValueError("onePayrollSource")
    if "register" in data:
        reg = data["register"]
        if reg["organization"] != org:
            raise ValueError("organizationMismatch")
        history = payroll(reg)
        rows = {r["person"]: r for r in history if r["period"] == label}
        if len(rows) != len(reg["employees"]):
            raise ValueError("registerMonth")
    else:
        from timecard import report

        card = report(data["timecard"])
        if not card["ready"] or card["month"] != month or card["organization"] != org:
            raise ValueError("timecardReview")
        history = [{**r, **r["slip"]} for r in card["payroll"]]
        rows = {r["person"]: r for r in history}
        if len(rows) != len(history) or not rows:
            raise ValueError("cardPayroll")
    inputs = {}
    for item in data["people"]:
        person = identifier(item["person"])
        if person in inputs or set(item) & {
            "gross",
            "withheld",
            "net",
            "paid",
            "collection",
            "balance",
        }:
            raise ValueError("paymentInput")
        inputs[person] = item
    people = []
    for person, r in rows.items():
        row = inputs.pop(person, dict(person=person, parts=[], events=[]))
        for k in ("gross", "withheld", "net", "paid", "collection", "warnings"):
            if k in r:
                row = {**row, k: r[k]}
        row["history"] = [
            dict(
                month=int(v["period"].replace("-", "")),
                gross=v["gross"],
                net=v["net"],
                ipn=v["ipn"],
            )
            for v in history
            if v["person"] == person
        ]
        people.append(row)
    if inputs:
        raise ValueError("invalidPaymentScope")
    q = {
        k: v
        for k, v in data.items()
        if k not in {"register", "timecard", "people", "approval"}
    }
    return dict(q, people=people)


def disbursement(data, db=None):
    q = request(data)
    if "earlyOrders" in q:
        raise ValueError("reservedField")
    if "priorAdvance" in data:
        q["earlyOrders"] = read_packet(db, data["priorAdvance"])["export"]
    result = rule("payRun", q)
    result["checksum"] = fingerprint([q, result])
    return result


def main():
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("--db")
    action = parser.add_mutually_exclusive_group()
    action.add_argument("--export", action="store_true")
    action.add_argument("--read")
    args = parser.parse_args()
    try:
        if args.read:
            print(json.dumps(read_packet(args.db, args.read), ensure_ascii=False))
            return 0
        data = json.load(sys.stdin, object_pairs_hook=unique)
        result = disbursement(data, args.db)
        if args.export:
            if not result["ready"] or not result["file"]:
                raise ValueError("noDispatch")
            packet = dict(
                cycle=result["cycle"],
                organization=result["organization"],
                month=result["month"],
                run=result["run"],
                version=result["version"],
                date=result["date"],
                payer=data.get("payer"),
                bank=[],
                cash=[],
            )
            claims = set()
            prior = (
                read_packet(args.db, data["prior"])["export"]
                if "prior" in data
                else None
            )
            for row in result["file"]:
                order = fingerprint([result["checksum"], row["person"], row["id"]])
                packet[row["channel"]].append(dict(row, order=order))
                if prior is None:
                    kind = (
                        "advance"
                        if result["cycle"] in ("advance", "interim")
                        else "pay"
                    )
                    claims.add(
                        (kind, result["organization"], result["month"], row["person"])
                    )
                else:
                    evidence = rule(
                        "payRetry",
                        dict(
                            previous=prior,
                            report=result,
                            person=row["person"],
                            part=row["id"],
                        ),
                    )
                    claims.add(("retry", evidence["order"]))
                    for receipt in evidence["receipts"]:
                        claims.add(("return", result["organization"], receipt))
            result["packet"] = store(
                args.db, "pay", data, result, packet, sorted(claims)
            )
            result["export"] = packet
        elif args.db:
            result["packet"] = store(args.db, "pay", data, result)
        print(json.dumps(result, ensure_ascii=False, allow_nan=False))
        return int(not result["ready"])
    except (
        OSError,
        sqlite3.Error,
        ValueError,
        TypeError,
        KeyError,
        IndexError,
        AttributeError,
        subprocess.SubprocessError,
    ) as exc:
        print(json.dumps(dict(error=str(exc))))
        return 2


if __name__ == "__main__":
    sys.exit(main())
