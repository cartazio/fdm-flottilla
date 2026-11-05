"""Inventory a pinned Klipper checkout without importing or executing its code.

Author: Carter Schonwald
Syntax coverage is not semantic review, design coverage, or approval.
"""

from __future__ import annotations

import argparse
import ast
import hashlib
import json
import re
import subprocess
from collections import Counter
from datetime import datetime
from pathlib import Path
from typing import Any
from zoneinfo import ZoneInfo

INTERESTING_CALLS = {
    "register_command", "register_mux_command", "register_event_handler",
    "send_event", "lookup_object", "load_object", "register_endpoint",
    "register_timer", "register_callback", "register_async_callback",
    "register_response", "lookup_command", "lookup_query_command",
    "setup_pin", "register_flush_callback", "get_ffi",
}


def git(root: Path, *args: str) -> str:
    return subprocess.check_output(
        ["git", "-C", str(root), *args], text=True, encoding="utf-8"
    ).strip()


class SyntaxInventory(ast.NodeVisitor):
    def __init__(self) -> None:
        self.scope: list[str] = []
        self.definitions: list[dict[str, Any]] = []
        self.calls: list[dict[str, Any]] = []
        self.attributes: list[dict[str, Any]] = []
        self.imports: list[str] = []

    def definition(self, node: ast.ClassDef | ast.FunctionDef | ast.AsyncFunctionDef) -> None:
        name = ".".join([*self.scope, node.name])
        entry: dict[str, Any] = {
            "name": name, "kind": type(node).__name__, "line": node.lineno,
            "end_line": node.end_lineno, "review": "unreviewed", "approval": None,
        }
        if isinstance(node, ast.ClassDef):
            entry["bases"] = [ast.unparse(base) for base in node.bases]
        else:
            entry["arguments"] = ast.unparse(node.args)
        self.definitions.append(entry)
        self.scope.append(node.name)
        self.generic_visit(node)
        self.scope.pop()

    visit_ClassDef = definition
    visit_FunctionDef = definition
    visit_AsyncFunctionDef = definition

    def visit_Attribute(self, node: ast.Attribute) -> None:
        if (isinstance(node.ctx, ast.Store) and isinstance(node.value, ast.Name)
                and node.value.id == "self"):
            self.attributes.append({
                "scope": ".".join(self.scope), "field": node.attr,
                "line": node.lineno,
            })
        self.generic_visit(node)

    def visit_Call(self, node: ast.Call) -> None:
        if isinstance(node.func, ast.Attribute) and node.func.attr in INTERESTING_CALLS:
            self.calls.append({
                "scope": ".".join(self.scope), "line": node.lineno,
                "operation": node.func.attr, "expression": ast.unparse(node),
                "literal_arguments": [
                    arg.value if isinstance(arg, ast.Constant)
                    and isinstance(arg.value, (str, int, float, bool, type(None)))
                    else None for arg in node.args
                ],
            })
        self.generic_visit(node)

    def visit_Import(self, node: ast.Import) -> None:
        self.imports.extend(alias.name for alias in node.names)

    def visit_ImportFrom(self, node: ast.ImportFrom) -> None:
        self.imports.append("." * node.level + (node.module or ""))


def inspect_file(root: Path, path: Path) -> dict[str, Any]:
    data = path.read_bytes()
    relative = path.relative_to(root).as_posix()
    entry: dict[str, Any] = {
        "path": relative, "sha3_256": hashlib.sha3_256(data).hexdigest(),
        "bytes": len(data), "lines": len(data.splitlines()),
        "review": "unreviewed", "approval": None,
    }
    if path.suffix == ".py":
        tree = ast.parse(data, filename=relative)
        visitor = SyntaxInventory()
        visitor.visit(tree)
        entry.update({
            "definitions": visitor.definitions, "calls": visitor.calls,
            "attribute_writes": visitor.attributes, "imports": visitor.imports,
            "module_bindings": [
                {"line": node.lineno, "source": ast.unparse(node)}
                for node in tree.body if isinstance(node, (ast.Assign, ast.AnnAssign))
            ],
            "extraction": "python-ast; dynamic resolution not performed",
        })
    elif path.suffix in {".c", ".h"}:
        source = data.decode("utf-8")
        entry["lexical_declarations"] = [
            {"line": number, "source": line.strip()}
            for number, line in enumerate(source.splitlines(), 1)
            if re.match(r"^(?:struct|enum|typedef)\b|^[a-zA-Z_]\w*\s*\(", line)
        ]
        entry["extraction"] = "lexical markers only; C AST and ABI review pending"
    else:
        entry["extraction"] = "file digest only"
    return entry


def write_artifact(output: Path, stem: str, extension: str, data: bytes) -> Path:
    output.mkdir(parents=True, exist_ok=True)
    timestamp = datetime.now(ZoneInfo("America/New_York")).strftime("%Y%m%dT%H%M%S")
    digest = hashlib.sha3_256(data).hexdigest()[:12]
    path = output / "{}_v1_{}NYC_{}.{}".format(stem, timestamp, digest, extension)
    with path.open("xb") as stream:
        stream.write(data)
    return path


def main() -> None:
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("upstream", type=Path)
    parser.add_argument("--output", type=Path, default=Path("research/generated"))
    args = parser.parse_args()
    root = Path(args.upstream).resolve(strict=True)
    if git(root, "status", "--porcelain", "--untracked-files=no"):
        raise SystemExit("Reference checkout has tracked modifications; refusing ambiguous baseline")
    revision = git(root, "rev-parse", "HEAD")
    tracked = git(root, "ls-files", "klippy", "scripts", "test/klippy").splitlines()
    files = [inspect_file(root, root / name) for name in tracked if name.startswith("klippy/")]
    support = [
        {"path": name, "scope": "supporting artifact; inclusion requires review",
         "sha3_256": hashlib.sha3_256((root / name).read_bytes()).hexdigest()}
        for name in tracked if not name.startswith("klippy/")
    ]
    counts = Counter(Path(item["path"]).suffix for item in files)
    report = {
        "author": "Carter Schonwald", "upstream_revision": revision,
        "upstream_origin": git(root, "remote", "get-url", "origin"),
        "scope": "all tracked klippy files; supporting scripts and test fixtures listed separately",
        "limitations": [
            "Syntactic inventory is not a semantic inventory or proof of analogue coverage.",
            "Dynamic module names, generated commands, callbacks and FFI symbols require review.",
            "C entries are lexical markers, not parsed declarations or verified ABI layouts.",
            "No design is approved by generation of this artifact.",
        ],
        "counts": dict(sorted(counts.items())), "files": files, "support": support,
    }
    payload = (json.dumps(report, indent=2, ensure_ascii=False) + "\n").encode("utf-8")
    output = Path(args.output)
    artifact = write_artifact(output, "klipper_host_inventory", "json", payload)
    definitions = sum(len(item.get("definitions", [])) for item in files)
    rows = [
        "# Klipper host source inventory", "", "Author: Carter Schonwald", "",
        "Reference revision: `{}`.".format(revision), "",
        "Machine-extracted source coverage. All semantic reviews and approvals remain open.", "",
        "{} host files; {} Python definitions; {} supporting artifacts.".format(
            len(files), definitions, len(support)), "",
        "Full syntax inventory: [{}]({}).".format(artifact.name, artifact.name), "",
        "| File | Lines | Python definitions |", "| --- | ---: | ---: |",
    ]
    rows.extend("| `{}` | {} | {} |".format(
        item["path"], item["lines"], len(item.get("definitions", []))) for item in files)
    index = write_artifact(output, "klipper_host_index", "md", ("\n".join(rows) + "\n").encode())
    print(json.dumps({"inventory": str(artifact), "index": str(index),
                      "host_files": len(files), "python_definitions": definitions,
                      "supporting_artifacts": len(support), "extensions": dict(counts)}, indent=2))


if __name__ == "__main__":
    main()
