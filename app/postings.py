"""P40. Compare payroll, simulated postings and external accounting documents."""

import argparse
import json
import sqlite3
import subprocess
import sys
from pathlib import Path

from accounting import journal
from cash import day
from control_journal import fingerprint
from disbursement import disbursement
from dispatch_store import read_packet, store
from lean_bridge import rule
from register import payroll
from report import unique


def postings(data, db=None, trial=None, documents=None):
    if "trial" in data or ("trialPin" in data) != (trial is not None):
        raise ValueError("missingTrial")
    if (
        "journal" in data
        or ("journalPin" in data) != (documents is not None)
        or (documents is not None and trial is None)
    ):
        raise ValueError("missingJournal")
    control = {}
    if trial is not None:
        from assurance import pinned

        if not {"draft", "actual"} <= data.keys():
            raise ValueError("missingPostings")
        control["trial"] = pinned(trial, data["trialPin"])
        if documents is not None:
            control["journal"] = pinned(documents, data["journalPin"])
    source = data["accounting"]
    month = source["month"]
    org = source["register"]["organization"]
    scope = dict(organization=org, month=month)
    rows = [
        r for r in payroll(source["register"]) if r["period"] == day(month * 100 + 1)
    ]
    basis = rule("journalBasis", dict(month=month, people=rows))
    counts = rule("costScope", dict(balances=basis["balances"], rules=source["rules"]))
    out = dict(
        **scope,
        entries=[],
        issues=counts["issues"],
        status="review",
        reconciled=False,
        pending=[],
    )
    if not counts["ready"]:
        return out
    payments = []
    runs = []
    for q in data.get("disbursements", []):
        if q["organization"] != org or q["stage"] != "reconcile":
            raise ValueError("paymentScope")
        if q["month"] == month and q["register"] != source["register"]:
            raise ValueError("registerMismatch")
        result = disbursement(q, db)
        runs.append(result["checksum"])
        out["issues"].extend(result["issues"])
        for r in result["archive"]:
            payments.extend(
                {**e, "person": r["person"]} for e in r["audit"] + r["collections"]
            )
    report = journal(source)
    out.update(reserves=report["reserves"], warnings=report["warnings"], runs=runs)
    if report["status"] != "ready":
        out["issues"].append(dict(rule="F023", code="reserveReview"))
        return out
    entries = report["entries"]
    if "funds" in data:
        funds = rule("fundPostings", dict(data["funds"], month=month))
        out["funds"] = funds["items"]
        entries.extend(funds["entries"])
    if "periods" in data:
        out["costs"] = rule("costHistory", dict(month=month, periods=data["periods"]))
    options = {
        k: data[k]
        for k in ("mappings", "funding", "depositAccount", "supplements")
        if k in data
    }
    draft = rule(
        "postingDraft", dict(**scope, **options, entries=entries, payments=payments)
    )
    out["entries"] = draft["entries"]
    out["issues"].extend(draft["issues"])
    if "draft" in data or "actual" in data:
        check = rule(
            "postingCheck",
            dict(
                **scope,
                expected=draft["entries"],
                **control,
                draft=data["draft"],
                actual=data["actual"],
                rollforward=data.get("rollforward", []),
                temporaryAccounts=data.get("temporaryAccounts", []),
            ),
        )
        if trial is not None:
            out["trialVerified"] = check["ready"] and not out["issues"]
        if documents is not None:
            out["journalVerified"] = check["journalVerified"] and not out["issues"]
        if not out["issues"]:
            out["pending"] = check["pending"]
        out["issues"].extend(check["issues"])
        if not out["issues"]:
            out.update(status="reconciled", reconciled=True)
    elif not out["issues"]:
        out["status"] = "draft"
    return out


def checked_postings(data, db=None, trial=None, documents=None):
    result = postings(data, db, trial, documents)
    result["checksum"] = fingerprint(
        [{k: v for k, v in data.items() if k != "approval"}, result]
    )
    return result


def main():
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("--db")
    parser.add_argument("--trial", type=Path)
    parser.add_argument("--journal", type=Path)
    group = parser.add_mutually_exclusive_group()
    group.add_argument("--export", action="store_true")
    group.add_argument("--read")
    args = parser.parse_args()
    try:
        if args.read:
            print(json.dumps(read_packet(args.db, args.read), ensure_ascii=False))
            return 0
        data = json.load(sys.stdin, object_pairs_hook=unique)
        result = checked_postings(data, args.db, args.trial, args.journal)
        if args.export:
            pending = result["pending"]
            if not pending:
                raise ValueError("noNewEntries")
            result["packet"] = store(
                args.db,
                "posting",
                data,
                result,
                pending,
                [("posting", row["id"]) for row in pending],
            )
            result["export"] = pending
        elif args.db:
            result["packet"] = store(args.db, "posting", data, result)
        print(json.dumps(result, ensure_ascii=False, allow_nan=False))
        return int(result["status"] == "review" and not args.export)
    except (
        ValueError,
        TypeError,
        AttributeError,
        KeyError,
        IndexError,
        OSError,
        sqlite3.Error,
        subprocess.SubprocessError,
    ) as exc:
        print(json.dumps(dict(error=str(exc))))
        return 2


if __name__ == "__main__":
    sys.exit(main())
