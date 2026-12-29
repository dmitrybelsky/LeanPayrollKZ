"""Read a local LeanPayrollKZ EPF packet. No live 1C connection required."""

import argparse
import json
import sqlite3
import sys
from hashlib import sha256
from pathlib import Path

from lean_bridge import rule
from report import unique
from zup_adapter import convert, validate
from zup_stream import decode, stream_report


def load(path):
    return json.loads(path.read_text(encoding="utf-8-sig"), object_pairs_hook=unique)


def schema_digest(data):
    schema = sorted([(o["entity"], o["table"], o["fields"]) for o in data["objects"]])
    return sha256(json.dumps(schema, sort_keys=True).encode()).hexdigest()


def inspect_packet(data):
    report = rule("zupEpf", data)
    report["schemaSHA256"] = schema_digest(data)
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


def report(args, file):
    stream = args.packet.suffix.lower() == ".jsonl"
    if stream:
        first = file.readline()
        data = decode(first)
    else:
        data = json.load(file, object_pairs_hook=unique)
    if not isinstance(data, dict) or "baseline" in data or "binding" in data:
        raise ValueError("epfEmbeddedBaseline")
    if args.catalog:
        data["baseline"] = load(args.catalog)
    config = load(args.config) if args.config else None
    mapping = None
    if args.config:
        if "sources" not in config:
            if "baseline" not in data:
                raise ValueError("epfCatalogRequired")
            mapped = inspect_packet(data["baseline"])
            mapping = mapped.get("mapping")
            if not mapping:
                raise ValueError("epfCatalog")
            if mapping["status"] != "ready":
                return mapped | dict(status="review")
            config["sources"] = mapping["sources"]
        validate(config)
        data["binding"] = {
            k: config[k]
            for k in ("start", "stop", "release", "organizationRef", "sources")
        }
    if stream:
        result = stream_report(file, data, first, config)
        result["schemaSHA256"] = schema_digest(data)
    else:
        result = inspect_packet(data)
        if config and result["status"] == "extracted":
            result["comparison"], _ = convert(config, snapshot(data))
    if mapping:
        result["mapping"] = mapping
    if "comparison" in result:
        result["status"] = (
            "matched" if result["comparison"]["status"] == "matched" else "review"
        )
    return result


def main():
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("packet", type=Path)
    parser.add_argument("--catalog", type=Path)
    parser.add_argument("--config", type=Path)
    args = parser.parse_args()
    try:
        with args.packet.open("rb") as file:
            result = report(args, file)
        print(json.dumps(result, ensure_ascii=False))
        return int(result["status"] == "review")
    except (
        ValueError,
        KeyError,
        TypeError,
        OSError,
        sqlite3.Error,
        OverflowError,
    ) as exc:
        print(json.dumps(dict(error=str(exc), payrollVerified=False)))
        return 2


if __name__ == "__main__":
    sys.exit(main())
