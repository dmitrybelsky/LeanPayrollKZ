"""Local KGD 200.00 JSON export. No submission, signatures or remote calls."""

import argparse
import json
import sys
from decimal import Decimal, InvalidOperation
from pathlib import Path
from xml.etree.ElementTree import ParseError
from subprocess import SubprocessError

from cash import require
from money_json import encode
from replay import unique, reject_constant
from isna_layout import validate
from isna_wire import prepare, check, fill


def read(raw):
    return json.loads(
        raw, object_pairs_hook=unique, parse_float=Decimal, parse_constant=reject_constant
    )


def main():
    parser = argparse.ArgumentParser()
    parser.add_argument("--layout-only", action="store_true")
    parser.add_argument("--json", action="store_true")
    parser.add_argument("--zup", type=Path)
    for flag in ("--sono", "--zup-xml", "--previous", "--past-payroll"):
        parser.add_argument(flag, action="append", type=Path, default=[])
    parser.add_argument("--revision", type=int, choices=[141, 142])
    group = parser.add_mutually_exclusive_group()
    group.add_argument("--gph-status", choices=["2", "12"])
    group.add_argument("--gph-decision", type=Path)
    parser.add_argument("--payroll", type=Path)
    parser.add_argument("--reconcile-payroll", type=Path)
    parser.add_argument("--allocations", type=Path)
    parser.add_argument("--require-all-sections", action="store_true")
    parser.add_argument("--transitional", action="store_true")
    parser.add_argument("--advance-period", nargs=2, metavar=("ZUP_FOLDER", "SHA256"))
    args = parser.parse_args()
    try:
        require(
            not args.advance_period
            or ((args.payroll or args.reconcile_payroll) and not args.allocations),
            "advanceRequiresUnsplitPayroll",
        )
        doc = read(sys.stdin.buffer.read())
        with_history = args.sono or args.zup_xml or args.previous or args.past_payroll
        require(
            not args.require_all_sections or args.reconcile_payroll, "sectionsRequireReconciliation"
        )
        require(not args.allocations or args.reconcile_payroll, "allocationsRequireReconciliation")
        if args.gph_decision:
            require(args.reconcile_payroll or args.payroll, "gphRequiresPayroll")
            args.gph_status = read(args.gph_decision.read_bytes())
            require(isinstance(args.gph_status, dict), "gphDecisionScope")
        if args.reconcile_payroll:
            from zup200 import reconcile

            require(
                not any(
                    (
                        args.json,
                        args.layout_only,
                        args.zup,
                        args.payroll,
                        with_history,
                        args.revision,
                    )
                ),
                "independentComparisonOnly",
            )
            plan = read(args.allocations.read_bytes()) if args.allocations else None
            require(not args.allocations or isinstance(plan, dict), "allocationShape")
            result = reconcile(
                doc,
                args.reconcile_payroll,
                args.gph_status,
                args.transitional,
                plan,
                require_all=args.require_all_sections,
                advance_period=args.advance_period,
            )
            print(encode(result))
            return int(result["status"] != "matchedCells")
        if args.layout_only:
            require(
                not args.json and not args.payroll and not args.zup and not with_history,
                "layoutOnly",
            )
            from isna_layout import LAYOUT, CONTENT

            require(
                set(doc) == set(LAYOUT) and set(doc["fnoContent"]) == set(CONTENT),
                "incomplete layout",
            )
            validate(doc, negative=True)
            require(doc["fnoYear"] == 2026 and doc["fnoContent"]["type"] == "fno200", "wrongForm")
            print(encode(dict(scope="layout", filingVerified=False)))
            return 0
        quarter = prepare(doc, args.transitional)
        warnings = ["transitional2027Using2026Layout"] if doc["fnoYear"] == 2027 else []
        if args.payroll:
            warnings.extend(
                fill(doc, quarter, args.payroll, args.gph_status, args.advance_period)
            )
        check(doc)
        c = doc["fnoContent"]
        if any(row["D"] in ("2", "12") for row in c["application_05"]):
            warnings.append("statusDictionaryReview")
        if any(row["OP"] for row in c["application_05"]):
            warnings.append("opDetailReview")
        report = dict(
            quarter=quarter,
            layoutYear=2026,
            filingVerified=False,
            warnings=warnings,
            applications={
                a: 1 if a == "application_01" else len(c[a])
                for a in c["commonInfo"]["selectedApplications"]
            },
            errors=[],
        )
        if args.zup:
            from isna_compare import compare

            report["zup"] = compare(doc, read(args.zup.read_bytes()), args.transitional)
            if not report["zup"]["matched"]:
                report["errors"].append("zupDifferences")
        if with_history:
            from isna_history import history

            report["history"] = history(doc, quarter, args, read)
            if not report["history"]["checksPassed"]:
                report["errors"].append("historyDifferences")
        if report["errors"]:
            print(encode(report), file=sys.stderr if args.json else sys.stdout)
            return 1
        if args.json and warnings:
            print(encode(dict(warnings=warnings)), file=sys.stderr)
        print(encode(doc if args.json else report))
        return 0
    except (
        ParseError,
        ValueError,
        KeyError,
        IndexError,
        TypeError,
        AttributeError,
        InvalidOperation,
        RecursionError,
        OSError,
        SubprocessError,
    ) as exc:
        print(
            json.dumps(dict(errors=[str(exc)], filingVerified=False)),
            file=sys.stderr if args.json else sys.stdout,
        )
        return 2


if __name__ == "__main__":
    sys.exit(main())
