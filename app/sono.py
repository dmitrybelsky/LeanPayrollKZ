"""Local 200.00 report, never submit files or contact an external service."""

import argparse
import json
import sys
from pathlib import Path
from xml.etree import ElementTree as ET

from cash import require
from replay import decode
from sono_checks import check_header, checked, legal_form, periods
from sono_wire import COMMON, KEYS, PAGES, SCHEMA, export, prepare, read_xml


def normalize(doc, errors, strict):
    label = legal_form(doc)
    forms = doc["forms"]
    main = forms["00"][0]["fields"]
    common = dict(zip(COMMON, (label[:4], label[-1], str(main["iin"]))))
    for no in range(1, 7):
        if not strict:
            main.setdefault(f"pril_{no}", int(f"{no:02}" in forms))
    for code, blocks in forms.items():
        seen = set()
        for block in blocks:
            spec = {k: v for page in PAGES[code] for k, v in SCHEMA[page]["fields"].items()}
            fields = block["fields"] = checked(
                block["fields"], spec, str(main.get("dt_additional")) == "1"
            )
            for k, v in common.items():
                require(fields.setdefault(k, v) == v, "inconsistentIdentity")
            key = tuple(fields.get(k, "") for k in KEYS.get(code, ()))
            require(key not in seen and (code == "06" or all(key)), "duplicateOrMissingSectionKey")
            seen.add(key)
            prepare(code, block, spec, str(main.get("dt_additional")) == "1", errors, strict)
    check_header(doc)
    return doc


def main():
    parser = argparse.ArgumentParser()
    parser.add_argument("--xml", action="store_true")
    parser.add_argument("--draft", action="store_true")
    parser.add_argument("--package", type=Path)
    parser.add_argument("--zup", type=Path)
    parser.add_argument("--payroll", type=Path)
    parser.add_argument("--typenp-u", action="store_true")
    parser.add_argument("--revision", type=int, choices=[141, 142])
    parser.add_argument("--advance-period", nargs=2, metavar=("ZUP_FOLDER", "SHA256"))
    args = parser.parse_args()
    try:
        require(not args.advance_period or args.payroll, "advanceRequiresPayroll")
        raw = sys.stdin.buffer.read()
        errors = []
        strict = not raw.lstrip().startswith(b"{")
        doc = read_xml(raw, args.revision) if strict else decode(raw)
        require(
            isinstance(doc, dict) and args.revision in (None, doc["revision"]), "revisionMismatch"
        )
        warnings = []
        evidence = {}
        if args.payroll:
            from sono_payroll import fill

            require(not strict, "expectedJsonForPayroll")
            warnings = fill(doc, args.payroll, args.advance_period, evidence=evidence)
        doc = normalize(doc, errors, strict)
        warnings.extend(periods(doc, errors))
        report = dict(
            scope="package" if args.package else "structure",
            warnings=warnings,
            quarter=doc["quarter"],
            revision=doc["revision"],
            filingVerified=False,
            errors=errors,
            rows={
                k: sum(len(b["rows"]) for b in group)
                for k, group in doc["forms"].items()
                if group[0]["rows"]
            },
        )
        if args.package:
            from sono_rules import execute

            report["template"] = execute(doc, args.package, errors, args.typenp_u)
            if report["template"]["unresolved"]:
                warnings.append("unresolvedRules")
            if (
                args.payroll
                and doc["quarter"].startswith("2025-")
                and doc["revision"] == 142
            ):
                from mixed_scope import from_sono

                report["scopeControl"] = from_sono(
                    doc, evidence[doc["quarter"]], errors, report["template"]
                )
        if args.zup:
            from sono_compare import compare

            zerrors = []
            control = normalize(read_xml(args.zup.read_bytes(), args.revision), zerrors, True)
            warnings.extend("zup:" + w for w in periods(control, zerrors))
            if args.package:
                report["zupTemplate"] = execute(control, args.package, zerrors, args.typenp_u)
                if report["zupTemplate"]["unresolved"]:
                    warnings.append("zup:unresolvedRules")
            report["comparison"] = compare(doc, control)
            report["zupErrors"] = zerrors
            if zerrors:
                report["comparison"]["status"] = "invalidZup"
        if (
            errors
            or report.get("comparison", {}).get("status", "matched") != "matched"
            or (warnings and not (args.draft and args.xml))
        ):
            print(json.dumps(report), file=sys.stderr if args.xml else sys.stdout)
            return 1
        if args.xml:
            sys.stdout.buffer.write(export(doc))
        else:
            print(json.dumps(report))
        return int(bool(warnings))
    except (
        ValueError,
        TypeError,
        KeyError,
        IndexError,
        OSError,
        ET.ParseError,
        ArithmeticError,
    ) as e:
        print(json.dumps(dict(error=str(e))), file=sys.stderr if args.xml else sys.stdout)
        return 2


if __name__ == "__main__":
    sys.exit(main())
