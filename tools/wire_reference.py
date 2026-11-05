"""Capture native/Python wire differences without importing a host application.

Author: Carter Schonwald
Native output is checked by the actual native parser/checksum validator.
"""
from __future__ import annotations

import argparse
import ast
import hashlib
import json
import subprocess
import time
from pathlib import Path
from typing import Any

from inventory import git, write_artifact

REVISION = "0cee841e31d701595b3e509a0b502f6e320f52a8"


def digest(path: Path) -> str:
    return hashlib.sha3_256(path.read_bytes()).hexdigest()


def main() -> None:
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("upstream", type=Path)
    parser.add_argument("compiler", type=Path)
    args = parser.parse_args()
    root = args.upstream.resolve(strict=True)
    compiler = args.compiler.resolve(strict=True)
    if git(root, "rev-parse", "HEAD") != REVISION or git(root, "status", "--porcelain", "--untracked-files=no"):
        raise SystemExit("A clean pinned upstream checkout is required")
    support = root / "klippy/chelper"
    harness = Path("tools/wire_oracle.c").resolve(strict=True)
    flags = ["-std=gnu11", "-Wall", "-Wextra", "-Wno-unused-parameter", "-Wno-unknown-attributes", "-Werror", "-I", str(support)]
    subprocess.run([str(compiler), *flags, "-fsyntax-only", str(harness)], check=True)
    build = Path("dist-newstyle/wire-reference").resolve()
    build.mkdir(parents=True, exist_ok=True)
    executable = build / ("wire_oracle_" + str(time.time_ns()) + ".exe")
    subprocess.run([str(compiler), *flags, "-O2", str(harness), "-o", str(executable)], check=True)
    source = root / "klippy/msgproto.py"
    tree = ast.parse(source.read_bytes(), filename=str(source))
    names = {"PT_uint32", "PT_int32", "crc16_ccitt"}
    selected = [node for node in tree.body if isinstance(node, (ast.FunctionDef, ast.ClassDef)) and node.name in names]
    if {node.name for node in selected} != names:
        raise ValueError("Python codec definitions changed")
    namespace: dict[str, Any] = {}
    exec(compile(ast.Module(body=list(selected), type_ignores=[]), str(source), "exec"), namespace)
    unsigned = namespace["PT_uint32"]()
    signed = namespace["PT_int32"]()
    values = {-2147483648, -1, 0, 1, 2147483647, 2147483648, 4294967295}
    for power in [5, 12, 19, 26]:
        for edge in [-(1 << power), 3 << power]:
            values.update(edge+offset for offset in range(-2, 3))
    state = 1
    for _ in range(128):
        state = (1664525*state+1013904223) & 0xffffffff
        values.add(state)
        values.add(state if state < 0x80000000 else state-0x100000000)
    ordered = sorted(values)
    frames = [(seq, [(i*37+count*11+seq) % 256 for i in range(count)]) for seq in range(16) for count in range(60)]
    stdin = ["I {}".format(value) for value in ordered]
    stdin.extend("F {} {} {}".format(seq, len(data), " ".join(map(str, data))) for seq, data in frames)
    result = subprocess.run([str(executable)], input="\n".join(stdin)+"\n", text=True, capture_output=True, check=True)
    if result.stderr:
        raise RuntimeError(result.stderr)
    rows = [row.split() for row in result.stdout.splitlines()]
    if len(rows) != len(ordered)+len(frames):
        raise ValueError("Native observation count mismatch")
    scalars = []
    for value, row in zip(ordered, rows[:len(ordered)], strict=True):
        if row[0] != "I":
            raise ValueError("Expected native integer observation")
        decoded, count, *native = map(int, row[1:])
        python: list[int] = []
        unsigned.encode(python, value)
        if count != len(native) or decoded != value & 0xffffffff:
            raise ValueError("Native scalar mismatch")
        for encoded in [native, python]:
            observed, consumed = unsigned.parse(encoded, 0)
            if observed != decoded or consumed != len(encoded):
                raise ValueError("Python unsigned parser mismatch")
        signed_native, consumed = signed.parse(native, 0)
        if consumed != len(native):
            raise ValueError("Python signed parser consumption mismatch")
        scalars.append((value, native, python, signed_native))
    frame_records = []
    for (seq, data), row in zip(frames, rows[len(ordered):], strict=True):
        if row[0] != "F":
            raise ValueError("Expected native frame observation")
        count, *encoded = map(int, row[1:])
        if count != len(encoded) or namespace["crc16_ccitt"](encoded[:-3]) != encoded[-3:-1]:
            raise ValueError("Frame CRC disagrees with actual Python function")
        frame_records.append((seq, data, encoded))
    output = Path("research/generated")
    scalar_fixture = write_artifact(output, "wire_integer_reference", "txt",
        ("# Author: Carter Schonwald\n"+"\n".join(map(repr, scalars))+"\n").encode())
    frame_fixture = write_artifact(output, "wire_frame_reference", "txt",
        ("# Author: Carter Schonwald\n"+"\n".join(map(repr, frame_records))+"\n").encode())
    sources = sorted(support.glob("*.h")) + [support / "msgblock.c", source]
    report = {
        "author": "Carter Schonwald", "upstream_revision": REVISION,
        "source_sha3_256": {str(path.relative_to(root)): digest(path) for path in sources},
        "harness_sha3_256": digest(harness), "generator_sha3_256": digest(Path(__file__)),
        "compiler": str(compiler), "compiler_version": subprocess.check_output([str(compiler), "--version"], text=True),
        "compiler_sha3_256": digest(compiler), "flags": flags+["-O2"],
        "executable": str(executable), "executable_sha3_256": digest(executable),
        "extracted_definitions": sorted(names), "scalar_fixture": str(scalar_fixture), "frame_fixture": str(frame_fixture),
        "scope": "actual native/Python scalar encoding, unsigned decoding, signed parser differences, CRC and valid frame checking",
        "excluded": ["malformed native parser inputs", "resynchronization", "retransmission", "device dictionary", "hardware"],
        "scalar_records": scalars, "frame_records": frame_records,
    }
    evidence = write_artifact(output, "wire_reference", "json", (json.dumps(report, indent=2)+"\n").encode())
    print(json.dumps({"scalars": len(scalars), "frames": len(frame_records), "scalar_fixture": str(scalar_fixture),
                      "frame_fixture": str(frame_fixture), "report": str(evidence)}, indent=2))


if __name__ == "__main__":
    main()
