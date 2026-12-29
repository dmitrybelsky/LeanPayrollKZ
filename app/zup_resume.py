"""Plan or resume read-only EPF exports from a directory of durable parts."""

import argparse
import base64
import hashlib
import json
import sqlite3
import sys
from contextlib import closing
from pathlib import Path

from lean_bridge import rule
from report import unique
from zup import identifier
from zup_adapter import reconcile, validate
from zup_epf import inspect_packet, load, schema_digest
from zup_stream import Staging


def prepare(args, inputs=None):
    cat, config = (
        inputs if inputs is not None else (load(args.catalog), load(args.config))
    )
    catalog = inspect_packet(cat)
    if catalog["status"] != "catalog":
        raise ValueError("epfCatalog")
    if "sources" not in config:
        if catalog["mapping"]["status"] != "ready":
            raise ValueError("epfMappingReview")
        config["sources"] = catalog["mapping"]["sources"]
    validate(config)
    index = {(o["entity"], o["table"]): o for o in cat["objects"]}
    sources = [index[s["entity"], s.get("table", "")] for s in config["sources"]]
    header = cat | dict(
        format="LeanPayrollKZ.EPF/2",
        mode="batch",
        start=config["start"],
        stop=config["stop"],
        organization=config["organizationRef"],
        exportId=args.run,
        pageSize=args.page_size,
        objects=sources,
    )
    binding = {
        k: config[k] for k in ("organizationRef", "start", "stop", "sources", "release")
    }
    state = rule("zupEpfBegin", header | dict(binding=binding, baseline=cat))
    scope = {
        k: header[k]
        for k in (
            "configuration",
            "release",
            "platform",
            "start",
            "stop",
            "organization",
            "pageSize",
        )
    }
    scope.update(
        snapshot=config["snapshot"],
        selectors=[o["selector"] for o in state["sources"]],
        schemaSHA256=schema_digest(header),
    )
    identifier(scope["snapshot"])
    scope["scopeId"] = hashlib.sha256(canonical([scope, config["sources"]])).hexdigest()
    return header, config, scope


def read_part(path, header, scope):
    wrapper = load(path)
    if wrapper["format"] != "LeanPayrollKZ.EPF/3":
        raise ValueError("epfPartFormat")
    previous, raw = wrapper["previous"], wrapper["payload"]
    # Different 1C UTF-8 writers include or omit a byte-order mark.
    digest = wrapper["hash"]
    if not any(
        digest
        == base64.b64encode(
            hashlib.sha256((previous + raw).encode(enc)).digest()
        ).decode()
        for enc in ("utf-8", "utf-8-sig")
    ):
        raise ValueError("epfPartHash")
    page = json.loads(raw, object_pairs_hook=unique)
    if not isinstance(page, dict) or page.get("selector") not in scope["selectors"]:
        raise ValueError("epfPartScope")
    index = scope["selectors"].index(page["selector"])
    obj = header["objects"][index]
    if obj["fields"] != page.pop("fields"):
        raise ValueError("epfSchemaChanged")
    rows = page.pop("rows")
    obj = obj | dict(rows=rows, count=len(rows), status=page["status"])
    packet = header | dict(
        format="LeanPayrollKZ.EPF/1",
        mode="data",
        objects=[obj],
        start=page["month"],
        stop=page["month"],
    )
    check = rule("zupEpf", packet)
    if check["sources"][0]["status"] == "typeReview":
        raise ValueError("epfPageType")
    return page | dict(count=len(rows), previous=previous, hash=digest), index + 1, rows


def canonical(value):
    return json.dumps(
        value,
        sort_keys=True,
        ensure_ascii=False,
        separators=(",", ":"),
        allow_nan=False,
    ).encode()


def evidence(stage, scope, result):
    # Keep only incremental hashes in memory. The on-disk index sorts the
    # projection by immutable row identity independently of delivery order.
    stage.db.execute(
        "CREATE INDEX partition_keys ON items(source,month,ref,line,identity)"
    )
    for item in result["coverage"]:
        source = scope["selectors"].index(item["selector"]) + 1
        keys, content = hashlib.sha256(), hashlib.sha256()
        active = 0
        for ref, line, identity, live, payload in stage.db.execute(
            "SELECT ref,line,identity,active,payload FROM items WHERE source=? AND month=? ORDER BY ref,line,identity",
            (source, item["month"]),
        ):
            key = canonical([ref, line, identity])
            keys.update(key + b"\n")
            content.update(canonical(json.loads(payload)) + b"\n")
            active += live
        item.update(
            active=active,
            keysSHA256=keys.hexdigest(),
            contentSHA256=content.hexdigest(),
        )
    result["sourceSHA256"] = hashlib.sha256(
        canonical([scope, result["coverage"]])
    ).hexdigest()


def reference(args):
    if args.reference is None and args.pin is None:
        return None
    if not args.reference or not args.pin:
        raise ValueError("epfReferencePin")
    data = args.reference.read_bytes()
    if hashlib.sha256(data).hexdigest() != args.pin:
        raise ValueError("epfReferencePin")
    return json.loads(data, object_pairs_hook=unique)


def report(args, *, inputs=None, compare=reconcile):
    if not args.folder.is_dir():
        raise ValueError("epfDirectory")
    header, config, scope = prepare(args, inputs)
    with closing(sqlite3.connect("")) as db:
        stage = Staging(db, header, config)
        parts = []
        damaged = []
        seen = set()
        for path in sorted(args.folder.glob("*.part.json")):
            try:
                p, idx, rows = read_part(path, header, scope)
            except (json.JSONDecodeError, UnicodeDecodeError):
                damaged.append(path.name)
                continue
            parts.append(p)
            key = (idx, p["month"], p["number"])
            if key not in seen:
                stage.insert(dict(source=idx, month=p["month"], rows=rows))
                seen.add(key)
        stage.check_headers()
        result = rule("zupEpfResume", dict(scope=scope, run=args.run, parts=parts))
        evidence(stage, scope, result)
        result["coverageMatched"] = False
        result["damaged"] = damaged
        if damaged:
            result["status"] = "damaged"
        ref = reference(args)
        if ref is not None and result["status"] == "unverified":
            result = rule("zupEpfCoverage", dict(current=result, reference=ref))
            result["referenceSHA256"] = args.pin
            if result["coverageMatched"] and result["rowCount"]:
                digest = result["sourceSHA256"]
                if config.get("expectedSHA256", digest) != digest:
                    raise ValueError("snapshotChanged")
                comparison, _ = compare(config, digest, stage.read_rows)
                result["comparison"] = comparison
                result["status"] = comparison["status"]
        return result


def main():
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("folder", type=Path)
    parser.add_argument("--catalog", type=Path, required=True)
    parser.add_argument("--config", type=Path, required=True)
    parser.add_argument("--reference", type=Path)
    parser.add_argument("--pin")
    parser.add_argument("--run", required=True, type=str.lower)
    parser.add_argument("--page-size", type=int, default=5000)
    try:
        result = report(parser.parse_args())
        print(json.dumps(result, ensure_ascii=False))
        return 0 if result["status"] == "matched" else 1
    except (
        KeyError,
        ValueError,
        TypeError,
        OSError,
        OverflowError,
        sqlite3.Error,
    ) as exc:
        print(json.dumps(dict(error=str(exc), payrollVerified=False)))
        return 2


if __name__ == "__main__":
    sys.exit(main())
