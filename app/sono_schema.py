"""Extract wire field facts from a locally supplied SONO 200.00 distribution."""

import bz2
import hashlib
import io
import json
import tarfile
from pathlib import Path
from xml.etree import ElementTree as ET

from cash import require

DIGEST = {
    141: "6e0507514829d922472fc39966351688af3ceba081cf8f05eb20f8d80931328b",
    142: "41bec613764e2c72d0882f4d8a0500f7e6692f3bac6642d1cdca884ea54362ea",
}
CATALOG = Path(__file__).with_name("sono33.json")


def package(path, revision):
    payload = path.read_bytes()
    require(hashlib.sha256(payload).hexdigest() == DIGEST[revision], "unknownPackage")
    # SONO stores the bzip stream starting at h1.
    data = bz2.decompress(b"BZ" + payload)
    with tarfile.open(fileobj=io.BytesIO(data)) as archive:
        root = ET.fromstring(archive.extractfile(f"form_200_00_v33_r{revision}.xml").read())
    require(
        root.get("version") == "33"
        and root.get("revisionNumber") == str(revision)
        and root.get("code") == "200.00",
        "packageMismatch",
    )
    return root


def fields(nodes):
    return {
        a.get("fieldName"): [
            a.get("fieldType"),
            int(a.get("length", "0")),
            int(a.get("fractionalPart", "0")),
            int(a.get("isLengthFixed") == "true"),
        ]
        for a in nodes
        if a.get("fieldName")
    }


def schema(root):
    result = {}
    for group in root.iter("sheetGroup"):
        for sheet in group.findall("sheet"):
            lines = sheet.findall("rows/row")
            row = fields(lines[0].findall("fields/*")) if lines else {}
            require(all(fields(x.findall("fields/*")) == row for x in lines), "inconsistentTable")
            result[sheet.get("pageName")] = dict(
                fields=fields(sheet.findall("fields/*")), row=row, capacity=len(lines)
            )
    return result


if __name__ == "__main__":
    import sys

    spec = schema(package(Path(sys.argv[1]), int(sys.argv[2])))
    print(json.dumps(spec, sort_keys=True, separators=(",", ":")))
