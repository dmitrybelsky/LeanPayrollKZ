"""Build a synthetic EPF/1 quarter from the public P32 examples. No live data."""

import argparse
import json
import shutil
from hashlib import sha256
from pathlib import Path
from uuid import UUID

ROOT = Path(__file__).resolve().parents[1]
EX = ROOT / "examples"
EPF = EX / "zup-epf"
CAT = EPF / "catalog.json"


def read(path):
    return json.loads(path.read_bytes())


def write(path, data):
    path.write_text(json.dumps(data, ensure_ascii=False))


def digest(path):
    return sha256(path.read_bytes()).hexdigest()


def fixture(folder, year):
    """Repackage independent P32 controls as a flat EPF/1 with UUIDs."""
    origin = EX / "chain200" / str(year)
    shutil.copytree(origin, folder, dirs_exist_ok=True)
    flatten(folder, year)


def flatten(folder, year):
    config = read(folder / "config.json")
    spec = read(EPF / f"config-{year}.json")
    packet = read(EPF / f"data-{year}.json")
    packet.update(start=config["start"], stop=config["stop"])
    for key in ("organizationRef", "release", "requiredMetrics"):
        config[key] = spec[key]
    config["sources"] = [
        s | a for s, a in zip(config["sources"], spec["sources"], strict=True)
    ]
    refs = {}
    for n, emp in enumerate(config["employees"], 10):
        (old,) = emp["refs"]
        refs[old] = str(UUID(int=n))
        emp["refs"] = {refs[old]: emp["refs"][old]}
    doc, reg = read(folder / "snapshot.json").values()
    (folder / "snapshot.json").unlink()
    ids = {r["Ref_Key"]: str(UUID(int=n)) for n, r in enumerate(doc["value"], 100)}
    for obj, src in zip(packet["objects"], [doc, reg], strict=True):
        rows = []
        for item in src["value"]:
            for line in item.get("Начисления", [{}]):
                record = item | line
                record.update(
                    Организация=config["organizationRef"],
                    Сотрудник=refs[record["Сотрудник_Key"]],
                )
                record["МесяцНачисления"] += "T00:00:00"
                row = {}
                for k, kind in obj["fields"].items():
                    val = record[k]
                    if kind == "UUID":
                        val = ids[val]
                    if kind == "Число" and k != "LineNumber":
                        val = str(val)
                    row[k] = val
                rows.append(row)
        obj.update(rows=rows, count=len(rows))
    write(folder / "packet.json", packet)
    write(folder / "config.json", config)
    manifest = read(folder / "manifest.json")
    files = manifest["files"]
    files["epf"] = files.pop("snapshot") | dict(file="epf.json")
    for entry in files.values():
        entry["scope"]["release"] = config["release"]
    write(
        folder / "epf.json",
        dict(
            format=packet["format"],
            sourceSHA256=digest(folder / "packet.json"),
            catalogSHA256=digest(CAT),
        ),
    )
    write(folder / "manifest.json", manifest)
    seal(folder)


def seal(folder):
    path = folder / "manifest.json"
    manifest = read(path)
    for entry in manifest["files"].values():
        entry["sha256"] = digest(folder / entry["file"])
    write(path, manifest)


if __name__ == "__main__":
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("year", type=int, choices=(2025, 2026))
    parser.add_argument("folder", type=Path)
    args = parser.parse_args()
    args.folder.mkdir(parents=True, exist_ok=False)
    fixture(args.folder, args.year)
    print(digest(args.folder / "manifest.json"))
