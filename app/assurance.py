"""Statement archiving and read-only payroll audit. Pins must come from a separate trusted channel."""

import argparse
import os
import json
import sys
from tempfile import TemporaryDirectory
import sqlite3
from hashlib import sha256
from pathlib import Path
from subprocess import SubprocessError

from lean_bridge import rule
from register import payroll, contract_rows
from report import unique
from decimal import InvalidOperation
from xml.etree.ElementTree import ParseError


def pinned(path, pin):
    data = path.read_bytes()
    if sha256(data).hexdigest() != pin:
        raise ValueError("pinMismatch")
    return json.loads(data, object_pairs_hook=unique)


def signed(args, context=None):
    if not args.response:
        raise ValueError("missingResponse")
    return verify_response(
        args.response.read_bytes(), args.public_key, args.signature, context
    )


def trust_options(parser):
    parser.add_argument("--trust", type=Path)
    parser.add_argument("--trust-pin")
    parser.add_argument("--as-of", type=int)


def registry(args):
    if args.trust is None and args.trust_pin is None and args.as_of is None:
        return {}
    if not (args.trust and args.trust_pin and args.as_of):
        raise ValueError("missingTrustAnchor")
    return dict(registry=pinned(args.trust, args.trust_pin), asOf=args.as_of)


def verify_response(raw, public_key, signature, context=None):
    from cryptography.exceptions import InvalidSignature
    from cryptography.hazmat.primitives.asymmetric.ed25519 import Ed25519PublicKey

    if not (public_key and signature):
        raise ValueError("missingSignature")
    material = public_key.read_bytes()
    key = Ed25519PublicKey.from_public_bytes(material)
    try:
        key.verify(signature.read_bytes(), raw)
    except InvalidSignature as exc:
        raise ValueError("invalidSignature") from exc
    if context is not None:
        context.update(
            key=sha256(material).hexdigest(), payload=sha256(raw).hexdigest()
        )
    return json.loads(raw, object_pairs_hook=unique)


def replay_chain(base, data, trust, bridge):
    from chain200 import checked_chain, encode

    root = base / "chain200"
    receipt = data.get("receipt")
    prior = data.get("previous")
    args = argparse.Namespace(
        manifest=root / "manifest.json",
        pin=data["manifest"],
        unit_bins=False,
        template=root / "template" if "template" in data else None,
        template_pin=data.get("template", "") or "",
        previous=root / "previous" / "manifest.json" if prior else None,
        previous_pin=prior,
        receipt_pin=receipt,
        receipt=root / "receipt.json" if receipt else None,
        public_key=root / "key" if receipt else None,
        signature=root / "signature" if receipt else None,
    )
    if not args.pin:
        raise ValueError("missingChainPin")
    return json.loads(
        encode(checked_chain(args, trust.copy(), bridge)), object_pairs_hook=unique
    )


def report_files(root, pin, create=False, trust=None):
    from payslips import book, render

    approval = pinned(root / "approval.json", pin)
    archive = approval["archive"]
    report = book(pinned(root / "archive.json", archive))
    dispatch = rule(
        "reportRelease", dict(approval=approval, book=report, archive=archive)
    )
    if create and trust:
        rule("reportPreflight", dict(trust=trust, reportPin=pin, dispatch=dispatch))
    people = {s["person"]: s for s in report["slips"]}
    files = {}
    for idx, item in enumerate(dispatch["items"]):
        html = render(report, item["language"], people.get(item["person"]), form=item)
        raw = html.encode()
        item["digest"] = sha256(raw).hexdigest()
        files[root / f"{idx}.html"] = raw
    if create:
        manifest = json.dumps(
            dispatch, sort_keys=True, ensure_ascii=False, indent=2
        ).encode()
        files[root / "dispatch.json"] = manifest
        if any(path.exists() for path in files):
            raise ValueError("archiveExists")
        for path, content in files.items():
            with open(
                path, "xb", opener=lambda name, flags: os.open(name, flags, 0o600)
            ) as stream:
                stream.write(content)
        return dict(
            matched=True,
            draftOnly=not bool(trust),
            sha256=sha256(manifest).hexdigest(),
            count=len(dispatch["items"]),
        )
    return dict(
        expected=dispatch,
        artifacts=[sha256(path.read_bytes()).hexdigest() for path in files],
    )


def audit(args, data):
    if args.operation == "freeze-statement":
        if set(data) != {"statement", "projects"}:
            raise ValueError("invalidPaymentSources")
        archive = rule("freezeStatement", data)
        raw = (
            json.dumps(archive, ensure_ascii=False, sort_keys=True, indent=2) + "\n"
        ).encode()
        try:
            with open(
                args.source,
                "xb",
                opener=lambda path, flags: os.open(path, flags, 0o600),
            ) as output:
                output.write(raw)
        except FileExistsError as exc:
            raise ValueError("archiveExists") from exc
        return dict(matched=True, sha256=sha256(raw).hexdigest())
    if not args.pin:
        raise ValueError("missingPin")
    if args.operation == "prepare-reports":
        return report_files(args.source, args.pin, create=True, trust=registry(args))
    source = pinned(args.source, args.pin)
    if args.operation == "channels":
        from channel_journal import record

        trust = registry(args)
        response = signed(args, trust)
        return record(args.journal, source, args.pin, response, trust)
    if args.operation in ("statement", "statement-book"):
        if (
            not args.execution
            or not args.execution_pin
            or args.execution_pin == args.pin
        ):
            raise ValueError("separateExecutionRequired")
        proof = pinned(args.execution, args.execution_pin)
        if args.operation == "statement-book":
            from payment_journal import record_book

            if set(data) - {"organization", "month", "date", "policy"}:
                raise ValueError("reservedField")
            return record_book(
                args.journal, dict(data, archive=source, execution=proof)
            )
        if set(source) != {"frozen", "projects"} or set(proof) != {
            "bank",
            "cash",
            "balances",
        }:
            raise ValueError("invalidPaymentSources")
        if set(data) - {"date", "statement", "events", "policy"}:
            raise ValueError("reservedField")
        return rule("statementLedger", {**data, **source, **proof})
    if args.operation == "gate":
        from rollout import restore

        trust = registry(args)
        approval = signed(args, trust)
        acts = {}
        base = args.source.parent
        for ref, digest in source.get("proofs", {}).items():
            if (
                not isinstance(digest, str)
                or len(digest) != 64
                or not all(c in "0123456789abcdef" for c in digest)
            ):
                raise ValueError("invalidDigest")
            proof = base / "evidence" / digest
            if proof.is_symlink() or not proof.is_file():
                raise ValueError("missingEvidence")
            body = proof.read_bytes()
            if not body or sha256(body).hexdigest() != digest:
                raise ValueError("evidenceMismatch")
            try:
                acts[ref] = json.loads(body, object_pairs_hook=unique)
            except (ValueError, UnicodeError):
                acts[ref] = None  # legacy opaque files remain diagnostic only
        reports = {}
        stages = {f"P{i}" for i in range(46, 56)} | {"P57"}
        for stage, digest in source["reports"].items():
            if stage not in stages:
                raise ValueError("unknownStage")
            reports[stage] = pinned(base / (stage + ".json"), digest)
        sources = {}
        for stage, digest in source.get("inputs", {}).items():
            if stage not in reports:
                raise ValueError("orphanInput")
            request = pinned(base / "inputs" / (stage + ".json"), digest)
            material = dict(request=request)
            custodian = stage == "P47" and (base / "inputs/P47.response").exists()
            if (
                custodian
                or stage in ("P53", "P54")
                or (stage == "P55" and "staffing" in request["data"])
            ):
                root = base / "inputs"
                context = trust.copy()
                response = verify_response(
                    (root / (stage + ".response")).read_bytes(),
                    root / (stage + ".key"),
                    root / (stage + ".sig"),
                    context,
                )
                material["derived"] = dict(response=response, trust=context)
                if stage == "P54":
                    archive_pin = (
                        trust.get("registry", {})
                        .get("policy", {})
                        .get("channelArchive")
                    )
                    if archive_pin:
                        material["derived"]["prior"] = pinned(
                            root / "P54.archive", archive_pin
                        )
                if stage == "P53" and "reportPin" in request["data"]:
                    material["derived"]["proof"] = report_files(
                        base / "reports", request["data"]["reportPin"]
                    )
            if stage == "P49" and "manifest" in request["data"]:
                material["bridge"] = {}
                material["derived"] = replay_chain(
                    base, request["data"], trust, material["bridge"]
                )
            if stage == "P50" and "archive" in request["data"]:
                data50 = request["data"]
                root = base / "inputs"
                material["derived"] = dict(
                    archive=pinned(root / "P50.archive", data50["archive"]),
                    execution=pinned(root / "P50.execution", data50["execution"]),
                )
                pin = trust.get("registry", {}).get("policy", {}).get("paymentHistory")
                if pin and data50.get("book"):
                    material["derived"]["prior"] = pinned(root / "P50.history", pin)
            if stage == "P51" and "correction" in request["data"]:
                pin = trust.get("registry", {}).get("policy", {}).get("shiftArchive")
                if pin:
                    material["derived"] = pinned(base / "inputs/P51.archive", pin)
            if stage == "P52":
                from postings import checked_postings

                trial = (
                    base / "inputs" / "P52.trial"
                    if "trialPin" in request["data"]
                    else None
                )
                documents = (
                    base / "inputs" / "P52.journal"
                    if "journalPin" in request["data"]
                    else None
                )
                material["derived"] = checked_postings(
                    request["data"], trial=trial, documents=documents
                )
            if stage == "P46":
                from personnel import report

                folder = base / "inputs/P46.files"
                material["derived"] = report(
                    request["data"], folder if folder.exists() else None
                )
            if stage == "P48":
                material["derived"] = list(
                    contract_rows(payroll(request["data"]["register"]))
                )
            sources[stage] = material
        with TemporaryDirectory() as dest:
            replay = restore(
                base / "pilot.db",
                Path(dest) / "recovered.db",
                source["archive"],
                include_refs=True,
            )
        return rule(
            "acceptanceGate",
            dict(
                manifest=source,
                pin=args.pin,
                reports=reports,
                sources=sources,
                replay=replay,
                approval=approval,
                trust=trust,
                acts=acts,
            ),
        )
    if args.operation == "delivery":
        if args.reports or args.report_pin or "archive" in source:
            if not args.reports or not args.report_pin:
                raise ValueError("missingReportEvidence")
            trust = registry(args)
            response = signed(args, trust)
            proof = report_files(args.reports, args.report_pin)
            return rule(
                "reportDelivery",
                dict(
                    dispatch=source,
                    response=response,
                    proof=proof,
                    trust=trust,
                    manifest=args.pin,
                    reportPin=args.report_pin,
                ),
            )
        return rule("deliveryCheck", dict(dispatch=source, response=signed(args)))
    actual = list(contract_rows(payroll(data["register"])))
    payload = dict(source=source, actual=actual, target=data["scope"])
    if args.roster or args.roster_pin:
        if not args.roster or not args.roster_pin or args.roster_pin == args.pin:
            raise ValueError("separateRosterRequired")
        payload["control"] = pinned(args.roster, args.roster_pin)
    return rule("ledgerCheck", payload)


def main():
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument(
        "operation",
        choices=[
            "channels",
            "prepare-reports",
            "ledger",
            "delivery",
            "gate",
            "statement",
            "freeze-statement",
            "statement-book",
        ],
    )
    parser.add_argument("source", type=Path)
    parser.add_argument("--pin")
    parser.add_argument("--journal", type=Path)
    parser.add_argument("--reports", type=Path)
    parser.add_argument("--report-pin")
    parser.add_argument("--execution", type=Path)
    parser.add_argument("--execution-pin")
    parser.add_argument("--roster", type=Path)
    parser.add_argument("--roster-pin")
    parser.add_argument("--response", type=Path)
    parser.add_argument("--signature", type=Path)
    parser.add_argument("--public-key", type=Path)
    trust_options(parser)
    args = parser.parse_args()
    try:
        result = audit(
            args,
            {}
            if args.operation
            not in ("ledger", "statement", "statement-book", "freeze-statement")
            else json.load(sys.stdin, object_pairs_hook=unique),
        )
        print(json.dumps(result, ensure_ascii=False))
        return int(not result["matched"])
    except (
        InvalidOperation,
        ParseError,
        OverflowError,
        sqlite3.Error,
        ValueError,
        KeyError,
        TypeError,
        AttributeError,
        OSError,
        IndexError,
        SubprocessError,
    ) as e:
        code = str(e) if type(e) is ValueError else "invalidPackage"
        if args.operation == "gate" and code not in {
            "approvalScope",
            "archiveMismatch",
            "archiveVersion",
            "badArchive",
            "evidenceMismatch",
            "invalidDigest",
            "invalidSignature",
            "missingEvidence",
            "missingResponse",
            "missingSignature",
            "missingTrustAnchor",
            "orphanInput",
            "pinMismatch",
            "replayMismatch",
            "reportScope",
            "unknownStage",
        }:
            code = "invalidPackage"
        print(json.dumps({"error": code}))
        return 2


if __name__ == "__main__":
    sys.exit(main())
