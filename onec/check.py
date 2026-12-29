"""Build locally, disassemble and check actual form bindings and BSL syntax."""

import json
import subprocess
import sys
from hashlib import sha256
from pathlib import Path
from shutil import copyfile
from tempfile import TemporaryDirectory

import tree_sitter_bsl
from tree_sitter import Language, Parser

SRC = Path(__file__).resolve().parent / "LeanPayrollKZ"
FORM = Path("Form/ExportForm")
COMMANDS = [
    "Настроить",
    "СохранитьКаталог",
    "СохранитьДанные",
    "ПродолжитьВыгрузку",
    "ВыгрузитьКонтроль",
]


def read_json(path):
    return json.loads(path.read_text(encoding="utf-8-sig"))


def verify(folder):
    for file in SRC.rglob("*.json"):
        path = file.relative_to(SRC)
        if read_json(folder / path) != read_json(file):
            raise ValueError(f"EPF round trip changed {path}")
    md = read_json(folder / "ExternalDataProcessor.json")
    form = read_json(folder / FORM / "Form.id.json")["uuid"]
    attrs = md["header"][0][3][1]
    if attrs[1][4] != form or attrs[5][1:] != ["1", form]:
        raise ValueError("wrong default form")
    parser = Parser(Language(tree_sitter_bsl.language()))
    for path in [Path("ExternalDataProcessor.obj.bsl"), FORM / "Form.obj.bsl"]:
        code = (folder / path).read_text(encoding="utf-8-sig")
        if code != (SRC / path).read_text(encoding="utf-8-sig"):
            raise ValueError(f"changed {path}")
        tree = parser.parse(code.encode())
        if tree.root_node.has_error:
            todo = [tree.root_node]
            while todo:
                node = todo.pop()
                if node.is_error or node.is_missing:
                    print(
                        path,
                        node.start_point,
                        node.type,
                        node.text[:80].decode(errors="replace"),
                    )
                todo.extend(c for c in node.children if c.has_error)
            raise ValueError(f"BSL syntax {path}")
    items = read_json(folder / FORM / "Form.elem.json")
    buttons = [items["data"][x["name"]]["ИмяКоманды"] for x in items["tree"]]
    if buttons != COMMANDS or [x["name"] for x in items["commands"]] != COMMANDS:
        raise ValueError("wrong form command")
    for command in items["commands"]:
        name = command["name"]
        if command["raw"][8] != f'"{name}"' or f"Процедура {name}(Команда)" not in code:
            raise ValueError(name)


def build(dest):
    with TemporaryDirectory() as tmp:
        epf = Path(tmp) / "LeanPayrollKZ.epf"
        unpack = Path(tmp) / "unpacked"
        verify(SRC)
        for args in [("-B", SRC, epf), ("-E", epf, unpack)]:
            subprocess.run(
                [sys.executable, "-m", "v8unpack", *args], cwd=tmp, check=True
            )
        if {p.relative_to(unpack) for p in unpack.rglob("*") if p.is_file()} != {
            p.relative_to(SRC) for p in SRC.rglob("*") if p.is_file()
        }:
            raise ValueError("Unexpected files in EPF")
        verify(unpack)
        copyfile(epf, dest)
        print(sha256(dest.read_bytes()).hexdigest(), dest)


if __name__ == "__main__":
    build(Path(sys.argv[1]))
