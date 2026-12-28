"""Read-only receipts and payroll audit. Pins must come from a separate trusted channel."""

import argparse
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


def pinned(path, pin):
    data = path.read_bytes()
    if sha256(data).hexdigest() != pin:
        raise ValueError("pinMismatch")
    return json.loads(data, object_pairs_hook=unique)


def signed(args):
    if not args.response:
        raise ValueError("missingResponse")
    return verify_response(args.response.read_bytes(), args.public_key, args.signature)


def verify_response(raw, public_key, signature):
    from cryptography.exceptions import InvalidSignature
    from cryptography.hazmat.primitives.asymmetric.ed25519 import Ed25519PublicKey

    if not (public_key and signature):
        raise ValueError("missingSignature")
    key = Ed25519PublicKey.from_public_bytes(public_key.read_bytes())
    try:
        key.verify(signature.read_bytes(), raw)
    except InvalidSignature as exc:
        raise ValueError("invalidSignature") from exc
    return json.loads(raw, object_pairs_hook=unique)


def audit(args, data):
    source = pinned(args.source, args.pin)
    if args.operation == "gate":
        from rollout import restore

        approval = signed(args)
        base = args.source.parent
        for digest in source.get("proofs", {}).values():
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
        reports = {}
        stages = {f"P{i}" for i in range(46, 56)} | {"P57"}
        for stage, digest in source["reports"].items():
            if stage not in stages:
                raise ValueError("unknownStage")
            reports[stage] = pinned(base / (stage + ".json"), digest)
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
                replay=replay,
                approval=approval,
            ),
        )
    if args.operation == "delivery":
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
    parser.add_argument("operation", choices=["ledger", "delivery", "gate"])
    parser.add_argument("source", type=Path)
    parser.add_argument("--pin", required=True)
    parser.add_argument("--roster", type=Path)
    parser.add_argument("--roster-pin")
    parser.add_argument("--response", type=Path)
    parser.add_argument("--signature", type=Path)
    parser.add_argument("--public-key", type=Path)
    args = parser.parse_args()
    try:
        result = audit(
            args,
            {}
            if args.operation != "ledger"
            else json.load(sys.stdin, object_pairs_hook=unique),
        )
        print(json.dumps(result, ensure_ascii=False))
        return int(not result["matched"])
    except (
        sqlite3.Error,
        ValueError,
        KeyError,
        TypeError,
        AttributeError,
        OSError,
        IndexError,
        SubprocessError,
    ) as e:
        print(
            json.dumps({"error": str(e) if type(e) is ValueError else "invalidPackage"})
        )
        return 2


if __name__ == "__main__":
    sys.exit(main())
