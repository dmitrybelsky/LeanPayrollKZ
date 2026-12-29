"""Read a local LeanPayrollKZ EPF packet. No live 1C connection required."""

import argparse
import json
import sys
from hashlib import sha256
from pathlib import Path

from lean_bridge import rule
from report import unique
from zup_adapter import convert, validate


def load(path):
    return json.loads(path.read_text(encoding="utf-8-sig"), object_pairs_hook=unique)


def inspect_packet(data):
    report = rule("zupEpf", data)
    schema = sorted([(o["entity"], o["table"], o["fields"]) for o in data["objects"]])
    report["schemaSHA256"] = sha256(
        json.dumps(schema, sort_keys=True).encode()
    ).hexdigest()
    return report


def snapshot(data):
    """Restore 1C document envelopes from the flat EPF wire representation."""
    result = {}
    for obj in data["objects"]:
        rows = obj["rows"]
        table = obj["table"]
        if table:
            headers = {}
            for row in rows:
                key = row["Ref_Key"]
                flags = {k: row[k] for k in ("Ref_Key", "Posted", "DeletionMark")}
                header = headers.setdefault(key, {**flags, table: []})
                if any(header[k] != v for k, v in flags.items()):
                    raise ValueError("epfHeaderConflict")
                header[table].append(row)
            rows = list(headers.values())
        result[obj["entity"]] = {"value": rows}
    return result


def main():
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("packet", type=Path)
    parser.add_argument("--catalog", type=Path)
    parser.add_argument("--config", type=Path)
    args = parser.parse_args()
    try:
        data = load(args.packet)
        if "baseline" in data or "binding" in data:
            raise ValueError("epfEmbeddedBaseline")
        if args.catalog:
            data["baseline"] = load(args.catalog)
        if args.config:
            config = load(args.config)
            validate(config)
            data["binding"] = {
                k: config[k]
                for k in ("start", "stop", "release", "organizationRef", "sources")
            }
        result = inspect_packet(data)
        if args.config and result["status"] == "extracted":
            comparison, _ = convert(config, snapshot(data))
            result["comparison"] = comparison
            if comparison["status"] != "matched":
                result["status"] = "review"
            else:
                result["status"] = "matched"
        print(json.dumps(result, ensure_ascii=False))
        return int(result["status"] == "review")
    except (ValueError, KeyError, TypeError, OSError) as exc:
        print(json.dumps(dict(error=str(exc), payrollVerified=False)))
        return 2


if __name__ == "__main__":
    sys.exit(main())
