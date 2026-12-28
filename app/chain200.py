"""Single-cutoff payroll, settlements and tax return audit. Read-only."""

import argparse
import json
import sys
from copy import deepcopy
from decimal import InvalidOperation
from hashlib import sha256
from pathlib import Path
from subprocess import SubprocessError
from xml.etree.ElementTree import ParseError

from amendments import AmendmentError
from contract_tax import ScopeError
from single_register import RegisterError
from cash import documents
from fno import span
from isna import encode, read
from isna_allocations import contract_lines, partition
from odata import ImportFault
from register import payroll as calculate_payroll
from replay import decode
from report import unique
from settlement import revised, settle
from sono_chain import legacy_report
from lean_bridge import rule
from zup import CORE, identifier
from zup200 import DuplicateDeclarationRow, MissingGphStatus, reconcile_data
from zup_adapter import convert, validate

ACCOUNT = "net paid returned due overpaid balance ipnPaid opvPaid paidIncome".split()
CASH = "paid returned paidIncome ipn opv remitted".split()
SECTIONS = [f"200.0{i}" for i in range(7)]


def balances(result, control):
    def indexed(rows):
        by_key = {(r["person"], r["period"]): r for r in rows}
        require(len(by_key) == len(rows), "duplicateBalance")
        return by_key

    differences = []
    compared = 0
    for name, a, b, fields in [
        (
            "accounts",
            indexed(result["accounts"]),
            indexed(control["accounts"]),
            ACCOUNT,
        ),
        ("cash", result["cash"], control["cash"], CASH),
    ]:
        for i, key in enumerate(sorted(a.keys() | b.keys()), 1):
            ref = dict(section=name, row=i, period=key if name == "cash" else key[1])
            for k in fields:
                expected = a.get(key, {}).get(k)
                actual = b.get(key, {}).get(k)
                if type(actual) is not int or type(expected) is not int:
                    differences.append(dict(ref, field=k, reason="missingOrInvalid"))
                else:
                    compared += 1
                    if expected != actual:
                        differences.append(
                            dict(
                                ref,
                                field=k,
                                expected=expected,
                                actual=actual,
                                delta=actual - expected,
                            )
                        )
    movement_count = 0
    if "movements" in control:

        def movements(rows):
            by_id = {identifier(x["id"]): x for x in rows}
            require(len(by_id) == len(rows), "duplicateMovement")
            return by_id

        left, right = movements(result["journal"]), movements(control["movements"])
        for i, key in enumerate(sorted(left.keys() | right.keys()), 1):
            if key not in left or key not in right:
                differences.append(
                    dict(section="movements", row=i, field="missingMovement")
                )
                continue
            movement_count += 1
            a, b = left[key], right[key]
            for field in sorted((a.keys() - {"balance"}) | b.keys()):
                if (
                    field not in a
                    or field not in b
                    or type(a[field]) is not type(b[field])
                    or a[field] != b[field]
                ):
                    differences.append(dict(section="movements", row=i, field=field))
    return dict(
        compared=compared,
        movementRows=movement_count,
        differences=differences,
        status="different" if differences else "matched",
        totals=result["totals"],
    )


class BundleError(ValueError):
    pass


def require(ok, code):
    if not ok:
        raise BundleError(code)


def load(path, pin):
    raw = path.read_bytes()
    digest = sha256(raw).hexdigest()
    require(pin is None or pin == digest, "changedManifest")
    manifest = decode(raw)
    files = manifest["files"]
    extras = {k for k in files if k.startswith("additional")}
    require(
        extras == {f"additional{i}" for i in range(1, len(extras) + 1)}
        and (not extras or "declaration" in files),
        "amendmentGap",
    )
    mandatory = {"config", "snapshot", "payments", "balances"}
    require(
        mandatory
        <= files.keys()
        <= mandatory
        | extras
        | {"declaration", "allocations", "applicability", "singleRegister"},
        "invalidRoles",
    )
    require(
        manifest["product"] == "ZUP-KZ-3.1"
        and manifest["evidence"] in ("synthetic", "export"),
        "invalidProduct",
    )
    scope = files["config"]["scope"]
    require(
        set(scope)
        == {"base", "organization", "quarter", "snapshot", "release", "asOf"},
        "invalidScope",
    )
    for field in ("base", "organization", "snapshot", "release"):
        identifier(scope[field])
    parts = {}
    if "gphStatus" in manifest:
        require(
            scope["quarter"][:4] >= "2026"
            and (
                manifest["gphStatus"] in ("2", "12")
                or isinstance(manifest["gphStatus"], dict)
            ),
            "invalidGphStatus",
        )
        parts["gphStatus"] = manifest["gphStatus"]
    digests = {}
    for name, artifact in files.items():
        require(artifact["scope"] == scope, "mixedScope")
        file = artifact["file"]
        source = path.parent / file
        require(
            file == source.name and not source.is_symlink() and source.is_file(),
            "unsafeArtifact",
        )
        content = source.read_bytes()
        h = sha256(content).hexdigest()
        require(h == artifact["sha256"], "changedArtifact")
        require(h not in digests.values(), "reusedArtifact")
        digests[name] = h
        parts[name] = (
            content
            if name == "declaration" or name in extras
            else read(content)
            if name == "allocations"
            else (
                json.loads(content, parse_float=str, object_pairs_hook=unique)
                if name == "snapshot"
                else decode(content)
            )
        )
    require(
        "singleRegister" not in parts.get("allocations", {}),
        "independentRegisterRequired",
    )
    if "singleRegister" in parts:
        require(
            "allocations" in parts and "declaration" in parts, "missingSingleContext"
        )
        parts["allocations"]["singleRegister"] = parts["singleRegister"]
    if "applicability" in parts:
        decision = parts["applicability"]
        keys = {"organization", "quarter", "asOf", "snapshot"}
        require(
            isinstance(decision, dict)
            and set(decision) == keys | {"confirmed", "exclusions"}
            and all(decision[key] == scope[key] for key in keys)
            and decision["confirmed"] is True
            and isinstance(decision["exclusions"], dict)
            and decision["exclusions"].keys() <= set(SECTIONS[2:])
            and all(
                isinstance(ref, str)
                and ref.strip()
                and ref.isprintable()
                and len(ref) <= 128
                for ref in decision["exclusions"].values()
            ),
            "invalidApplicability",
        )
    config, pay = parts["config"], parts["payments"]
    require(
        all(scope[k] == config[k] for k in ("organization", "release", "snapshot")),
        "wrongConfig",
    )
    require(
        set(pay) == {"asOf", "opening", "events", "corrections", "forms"}
        and pay["asOf"] == scope["asOf"]
        and len(pay["forms"]) == 1
        and pay["forms"][0]["quarter"] == scope["quarter"],
        "wrongCutoff",
    )
    year, q, months, last = span(pay["forms"][0], pay["asOf"])
    require(
        last == pay["asOf"]
        and config["stop"] == last // 100
        and config["start"] <= year * 100 + 3 * q - 2,
        "wrongCutoff",
    )
    parts["extras"] = [parts[f"additional{i}"] for i in range(1, len(extras) + 1)]
    return parts, scope, manifest["evidence"], digest, digests


def debts(rows):
    result = {}
    for row in rows:
        key = row["person"], row["period"]
        require(key not in result, "duplicateDebt")
        result[key] = {k: row.get(k) for k in ("net", "ipn", "opv", "incomeType")}
        status = row.get("originStatus")
        result[key]["originStatus"] = (
            (status["citizenship"], status["tax"]) if status else ()
        )
    return result


def closing(data, result):
    kinds = {(x["person"], x["period"]): x.get("incomeType") for x in data["opening"]}
    for emp in data["register"]["employees"]:
        for m in emp["ledger"]["months"]:
            kind = {"single": "single", "contract": "contract"}.get(m["regime"], "wage")
            kinds[emp["person"], f"{m['month'] // 100}-{m['month'] % 100:02}"] = kind
    return debts(
        dict(
            person=r["person"],
            period=r["period"],
            net=r["balance"],
            ipn=r["ipnPending"],
            opv=r["opvPending"],
            incomeType=(
                "nonresident"
                if r.get("originStatus", {}).get("tax") == "nonresident"
                else kinds[r["person"], r["period"]]
            ),
            originStatus=r.get("originStatus"),
        )
        for r in result["accounts"]
        if r["balance"] or r["ipnPending"] or r["opvPending"]
    )


def rollover(prior, scope, parts, evidence):
    report, old, items = prior
    y, q = int(old["quarter"][:4]), int(old["quarter"][-1])
    start = y * 100 + q * 3 + 1 if q < 4 else (y + 1) * 100 + 1
    require(
        scope["base"] == old["base"]
        and scope["organization"] == old["organization"]
        and report["evidence"] == evidence
        and parts["config"]["start"] == start
        and scope["quarter"] == f"{start // 100}-Q{q % 4 + 1}",
        "wrongPriorScope",
    )
    current = debts(parts["payments"]["opening"])
    differences = []
    for i, key in enumerate(sorted(items.keys() | current.keys()), 1):
        if key not in items or key not in current:
            differences.append(dict(row=i, period=key[1], field="missingDebt"))
            continue
        for k, v in items[key].items():
            if v is None or current[key][k] != v:
                differences.append(dict(row=i, period=key[1], field=k))
    return dict(
        status="different" if differences else "matched",
        differences=differences,
        prior=report["manifestSHA256"],
        priorStatus=report["status"],
        compared=len(items.keys() & current.keys()),
    )


def classify(declaration, request, form, exclusions):
    quarter = request["quarter"]
    coverage = declaration.get("coverage", {})
    required = set(SECTIONS[:2]) | {item["form"] for item in form["persons"]}
    outside = set()
    if not quarter.endswith("Q4") and "liquidation" not in request:
        for code, first in (("200.05", "2025"), ("200.06", "2026")):
            if quarter[:4] >= first:
                outside.add(code)
                if code in coverage and coverage[code]["status"] == "noEvidence":
                    coverage[code]["status"] = "outsidePeriod"
    required.update(
        code
        for code, row in coverage.items()
        if row["status"] not in ("noEvidence", "outsidePeriod")
    )
    required.update(declaration.get("indicatedSections", []))
    conflicts = (set(exclusions) & (required | outside)) | (required & outside)
    required -= outside
    excluded = set(exclusions) - required - outside
    return dict(
        conflicts=sorted(conflicts),
        incompleteRequired=sorted(
            code
            for code in required
            if coverage.get(code, {}).get("compared")
            and (coverage[code]["missing"] or coverage[code]["unsupported"])
        ),
        missingRequired=sorted(
            code for code in required if not coverage.get(code, {}).get("compared")
        ),
        notApplicable=sorted(excluded),
        required=sorted(required),
        outsidePeriod=sorted(outside),
        unconfirmed=sorted(set(SECTIONS) - required - outside - excluded),
    )


def audit(path, pin, prior=None, *, show_bins=False, observe=None, bridge=None):
    parts, scope, evidence, digest, digests = load(path, pin)
    warnings = []
    if not pin:
        warnings.append("unpinnedManifest")
    if evidence == "synthetic":
        warnings.append("synthetic")
    config = parts["config"]
    if any(
        not {"expectedRows", "expectedLines"} <= spec.keys()
        for spec in config["sources"]
    ):
        warnings.append("unconfirmedSourceCounts")
    validate(config)
    pay = parts["payments"]
    corrections = documents(pay["corrections"], pay["asOf"], {}, [])

    def calculate(org):
        if not corrections:
            return calculate_payroll(org)
        require(
            all(
                set(c)
                in (
                    {"id", "person", "reason", "amount", "month", "date"},
                    {"id", "person", "reason", "residence", "date"},
                )
                for c in corrections
            ),
            "invalidCorrection",
        )
        for c in corrections:
            if "residence" in c:
                require(
                    set(c["residence"])
                    == {"fromMonth", "throughMonth", "previous", "crossBorder"},
                    "invalidResidenceCorrection",
                )
        return revised(deepcopy(org), corrections, [])[2]

    payroll, register = convert(
        config, parts["snapshot"], calculate=calculate, observe=observe
    )
    if corrections:
        warnings.append("unverifiedCorrections")
    for diff in payroll["differences"]:
        for name in ("organization", "person", "department", "contract"):
            diff.pop(name, None)
    data = dict(parts["payments"], register=register)
    result = settle(data)
    require(not result["duplicates"], "duplicatePayment")
    summary = balances(result, parts["balances"])
    cells = {k: [] for k in SECTIONS} if bridge is not None else None
    if bridge is not None:
        from register import contract_rows

        bridge.update(
            contracts=list(contract_rows(payroll["rows"])),
            accounts=result["accounts"],
            request=pay["forms"][0],
            cells=cells,
            computedCells={k: [] for k in SECTIONS},
        )
    if bridge is not None:
        cells = (cells, bridge["computedCells"])
    if "movements" not in parts["balances"]:
        warnings.append("missingPaymentControls")
    if "declaration" not in parts:
        warnings.append("missingDeclaration")
        indicated = []
        if "allocations" in parts:
            plan = parts["allocations"]
            _, bins = partition(data, plan, scope["quarter"])
            if len(bins) > 1:
                indicated.append("200.03")
            if contract_lines(plan["contracts"]):
                indicated.append("200.04")
        declaration = dict(
            status="noEvidence",
            compared=0,
            sectionsWithoutEvidence=SECTIONS,
            indicatedSections=indicated,
        )
    elif scope["quarter"][:4] < "2026":
        declaration = legacy_report(
            parts["declaration"],
            data,
            result,
            parts.get("allocations"),
            parts["extras"],
            observations=cells,
        )
        warnings.extend(declaration["warnings"])
    else:
        declaration = reconcile_data(
            read(parts["declaration"]),
            data,
            parts.get("gphStatus"),
            True,
            parts.get("allocations"),
            require_all=True,
            additions=[read(raw) for raw in parts["extras"]],
            observations=cells,
        )
        warnings.extend(declaration["warnings"])
    if show_bins:
        rows = declaration.get("unitSchedule")
        require(rows, "missingUnitSchedule")
        org = scope["organization"]
        plan = parts["allocations"]["routing"]
        bins = [org, *sorted(set(plan["departments"].values()) - {org})]
        for row, key in zip(rows, bins, strict=True):
            row["bin"] = key
    request = data["forms"][0]
    scope_report = classify(
        declaration,
        request,
        result["forms"][0],
        parts.get("applicability", {}).get("exclusions", {}) if pin else {},
    )
    declaration["applicability"] = scope_report
    if scope_report["conflicts"]:
        warnings.append("applicabilityConflict")
    carry = (
        rollover(prior, scope, parts, evidence) if prior else dict(status="noEvidence")
    )
    if prior and carry["priorStatus"] != "matched":
        warnings.append("priorReview")
    if not prior and pay["opening"]:
        warnings.append("unverifiedOpening")
    warnings = sorted(set(warnings + result["warnings"]))
    decision = rule(
        "chainMatch",
        dict(
            payroll=payroll["status"],
            summary=summary["status"],
            declaration=declaration["status"],
            carry=carry["status"],
            payrollCount=payroll["compared"],
            summaryCount=summary["compared"],
            requiredMetrics=CORE + config.get("requiredMetrics", []),
            unchecked=payroll["unchecked"],
            movements="movements" in parts["balances"],
            coverage={k: v["status"] for k, v in declaration["coverage"].items()}
            if "coverage" in declaration
            else None,
            sourceIssues=bool(declaration.get("sourceIssues")),
            unsupported=bool(declaration.get("unsupported")),
            missing=bool(declaration.get("missing")),
            missingSections=bool(declaration.get("sectionsWithoutEvidence")),
            required=scope_report["required"],
            conflicts=bool(scope_report["conflicts"]),
            unconfirmed=bool(scope_report["unconfirmed"]),
            warnings=warnings,
        ),
    )
    return (
        dict(
            **decision,
            evidence=evidence,
            scope=scope,
            manifestSHA256=digest,
            artifacts=digests,
            editions=declaration_editions(parts, digests, scope),
            quarter=scope["quarter"],
            payroll={
                k: payroll[k]
                for k in (
                    "status",
                    "compared",
                    "checked",
                    "unchecked",
                    "differences",
                    "audit",
                )
            },
            settlement=summary,
            declaration=declaration,
            warnings=warnings,
            carry=carry,
        ),
        scope,
        closing(data, result),
    )


def declaration_editions(parts, digests, scope):
    from sono_wire import read_xml

    return {
        name: (
            "33." + str(read_xml(parts[name])["revision"])
            if scope["quarter"][:4] < "2026"
            else read(parts[name])["revisionUid"]
        )
        for name in digests
        if name == "declaration" or name.startswith("additional")
    }


def template_metadata(path, scope, pin=None):
    """Read metadata from the same bytes whose digest is checked in Lean."""
    from sono_schema import DIGEST
    from isna_layout import validate as validate_isna

    raw = path.read_bytes()
    digest = sha256(raw).hexdigest()
    if pin is not None and digest != pin:
        raise ValueError("pinMismatch")
    year = int(scope["quarter"][:4])
    if year < 2026:
        revisions = [rev for rev, pin in DIGEST.items() if pin == digest]
        require(len(revisions) == 1, "unknownPackage")
        return dict(
            format="sono", year=year, edition=f"33.{revisions[0]}", sha256=digest
        )
    doc = read(raw)
    validate_isna(doc)
    content = doc["fnoContent"]
    require(
        content.get("type") == "fno200"
        and all(f"application_{n:02}" in content for n in range(1, 7)),
        "incompleteTemplate",
    )
    return dict(
        format="isna", year=doc["fnoYear"], edition=doc["revisionUid"], sha256=digest
    )


def checked_chain(args, trust, bridge=None):
    require(bool(args.previous) == bool(args.previous_pin), "missingPreviousPin")
    dossier = trust.get("registry", {}).get("policy", {}).get("filingDossier")
    check = dossier is not None or getattr(args, "dossier", False)
    if check and bridge is None:
        bridge = {}
    metadata = receipt = None
    prior = audit(args.previous, args.previous_pin) if args.previous else None
    report, scope, _ = audit(
        args.manifest, args.pin, prior, show_bins=args.unit_bins, bridge=bridge
    )
    template = getattr(args, "template", None)
    if template:
        metadata = template_metadata(
            template, scope, getattr(args, "template_pin", None)
        )
        require(args.receipt and "registry" in trust, "templateTrustRequired")
    if args.receipt or args.receipt_pin or args.signature or args.public_key:
        from assurance import verify_response

        require(args.receipt and args.pin, "receiptPinRequired")
        raw = args.receipt.read_bytes()
        if args.receipt_pin:
            require(sha256(raw).hexdigest() == args.receipt_pin, "changedReceipt")
        authenticated = bool(args.signature or args.public_key)
        if authenticated:
            try:
                receipt = verify_response(raw, args.public_key, args.signature, trust)
            except ValueError as exc:
                raise BundleError("invalidSignature") from exc
        else:
            require(args.receipt_pin, "receiptPinRequired")
            receipt = decode(raw)
        report["receipt"] = rule(
            "filingReceipt",
            dict(
                manifest=args.pin,
                scope=scope,
                receipt=receipt,
                editions=report["editions"],
                **(dict(template=metadata) if template else {}),
                authenticated=authenticated,
                trust=trust,
                evidence=report["evidence"],
                artifacts={
                    k: v
                    for k, v in report["artifacts"].items()
                    if k == "declaration" or k.startswith("additional")
                },
            ),
        )
        if not report["receipt"]["accepted"]:
            report["warnings"].append("receiptReview")
    outcome = rule(
        "filingOutcome",
        dict(
            status=report["status"],
            endToEnd=report["endToEnd"],
            receipt=report.get("receipt", {}),
        ),
    )
    report.update(outcome)
    if check:
        facts = dict(
            report=report,
            receipt=receipt,
            template=metadata,
            bridge=bridge,
            dossier=dossier,
        )
        result = rule("filingDossier", json.loads(encode(facts)))
        report.update(result.pop("decision"))
        report["dossier"] = result
    return report


def main():
    p = argparse.ArgumentParser()
    p.add_argument("manifest", type=Path)
    p.add_argument("--pin")
    p.add_argument("--dossier", action="store_true")
    p.add_argument("--unit-bins", action="store_true")
    p.add_argument("--previous", type=Path)
    p.add_argument("--previous-pin")
    p.add_argument("--template", type=Path)
    p.add_argument("--receipt", type=Path)
    p.add_argument("--receipt-pin")
    p.add_argument("--signature", type=Path)
    p.add_argument("--public-key", type=Path)
    from assurance import registry, trust_options

    trust_options(p)
    args = p.parse_args()
    try:
        trust = registry(args)
        report = checked_chain(args, trust)
        if "registry" in trust and not report["filingVerified"]:
            # The authenticated-use path returns only the decision for untrusted input.
            report = dict(
                status="review",
                endToEnd=False,
                filingVerified=False,
                **{
                    k: report[k]
                    for k in (
                        "comparisonMatched",
                        "templateVerified",
                        "submissionVerified",
                        "acceptanceVerified",
                        "reconciledAndAccepted",
                    )
                },
            )
    except (
        BundleError,
        ImportFault,
        MissingGphStatus,
        DuplicateDeclarationRow,
        AmendmentError,
        ScopeError,
        RegisterError,
    ) as exc:
        print(json.dumps({"error": str(exc)}))
        return 2
    except (
        ValueError,
        TypeError,
        KeyError,
        AttributeError,
        OSError,
        ParseError,
        InvalidOperation,
        SubprocessError,
    ):
        print(json.dumps({"error": "invalidBundle"}))
        return 2
    print(encode(report))
    return 0 if report["endToEnd"] else 1


if __name__ == "__main__":
    sys.exit(main())
