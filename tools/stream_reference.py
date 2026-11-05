"""Capture actual native frame recovery under varied transport chunking.

Author: Carter Schonwald
Only msgblock_check handles malformed bytes; no unsafe scalar parser is invoked.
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
    harness = Path("tools/stream_oracle.c").resolve(strict=True)
    flags = ["-std=gnu11", "-Wall", "-Wextra", "-Wno-unused-parameter", "-Wno-unknown-attributes", "-Werror", "-I", str(support)]
    subprocess.run([str(compiler), *flags, "-fsyntax-only", str(harness)], check=True)
    build = Path("dist-newstyle/stream-reference").resolve()
    build.mkdir(parents=True, exist_ok=True)
    executable = build / ("stream_oracle_"+str(time.time_ns())+".exe")
    subprocess.run([str(compiler), *flags, "-O2", str(harness), "-o", str(executable)], check=True)
    source = root / "klippy/msgproto.py"
    definitions = [node for node in ast.parse(source.read_bytes()).body
                   if isinstance(node, ast.FunctionDef) and node.name == "crc16_ccitt"]
    if len(definitions) != 1:
        raise ValueError("CRC definition changed")
    namespace: dict[str, Any] = {}
    exec(compile(ast.Module(body=list(definitions), type_ignores=[]), str(source), "exec"), namespace)

    def packet(sequence: int, payload: list[int]) -> list[int]:
        prefix = [len(payload)+5, sequence | 16, *payload]
        return prefix + namespace["crc16_ccitt"](prefix) + [126]

    empty = packet(0, [])
    embedded = packet(3, [126, 5, 16, 126])
    largest = packet(15, list(range(59)))
    chain = empty+embedded+largest
    nested = packet(6, empty+embedded)
    bad_crc = embedded.copy()
    bad_crc[-2] ^= 1
    bad_end = embedded.copy()
    bad_end[-1] = 0
    bad_nested = nested.copy()
    bad_nested[-2] ^= 1
    noise = []
    state = 1
    for _ in range(200):
        state = (1664525*state+1013904223) & 0xffffffff
        noise.append((state >> 16) & 255)
    cases = [
        ("empty-input", []), ("empty-frame", empty), ("embedded-sync", embedded),
        ("largest-frame", largest), ("clean-chain", chain), ("sync-padding", [126]*3+chain),
        ("garbage-sync", [0,255,3,126]+chain), ("garbage-eof", [0]*8),
        ("short-garbage", [0,1,2]), ("bad-crc", bad_crc+empty+[126]+largest),
        ("bad-trailer", bad_end+empty+largest), ("bad-destination", [64,0,126]+chain),
        ("incomplete-long", [64,16]+[0]*20+empty), ("nested-valid", nested+empty),
        ("nested-corrupt", bad_nested+largest), ("noise", noise+[0]*64+[126]+chain),
    ]
    for index in [0,1,2,61,62,63]:
        for bit in [0,7]:
            damaged = largest.copy()
            damaged[index] ^= 1 << bit
            cases.append(("single-bit-{}-{}".format(index, bit), damaged+[126]+empty))
    cases.extend(("prefix-{}".format(count), largest[:count]) for count in range(64))
    variants = []
    stdin = []
    for case_id, (_,data) in enumerate(cases):
        splits = [[data], [[value] for value in data]]
        splits.extend([data[i:i+size] for i in range(0,len(data),size)] for size in [2,3,5,7,16,64])
        splits.append([data[:5],data[5:]])
        if len(data) <= 16:
            splits.extend([data[:cut],data[cut:]] for cut in range(len(data)+1))
        unique: list[list[list[int]]] = []
        for chunks in splits:
            if chunks not in unique:
                unique.append(chunks)
        for chunks in unique:
            variants.append((case_id,chunks))
            stdin.append(str(len(chunks)))
            stdin.extend("{} {}".format(len(chunk), " ".join(map(str, chunk))) for chunk in chunks)
    result = subprocess.run([str(executable)], input="\n".join(stdin)+"\n", text=True, capture_output=True, check=True)
    if result.stderr:
        raise RuntimeError(result.stderr)
    records = []
    frames = []
    for row in result.stdout.splitlines():
        tag, *fields = row.split()
        values = list(map(int, fields))
        if tag == "F":
            offset, count, *data = values
            if len(data) != count:
                raise ValueError("Native frame length mismatch")
            frames.append((offset,data))
        elif tag == "E":
            need_sync, count, *data = values
            if len(data) != count:
                raise ValueError("Native residual length mismatch")
            case_id, chunks = variants[len(records)]
            records.append((case_id,chunks,frames,need_sync,data))
            frames = []
        else:
            raise ValueError("Unknown native output")
    if len(records) != len(variants) or frames:
        raise ValueError("Native variant count mismatch")
    output = Path("research/generated")
    fixture = write_artifact(output, "stream_reference", "txt",
        ("# Author: Carter Schonwald\n"+"\n".join(map(repr, records))+"\n").encode())
    sources = sorted(support.glob("*.h")) + [support / "msgblock.c", source]
    report = {
        "author": "Carter Schonwald", "upstream_revision": REVISION,
        "source_sha3_256": {str(p.relative_to(root)): digest(p) for p in sources},
        "harness_sha3_256": digest(harness), "generator_sha3_256": digest(Path(__file__)),
        "compiler": str(compiler), "compiler_version": subprocess.check_output([str(compiler), "--version"], text=True),
        "compiler_sha3_256": digest(compiler), "flags": flags+["-O2"],
        "executable": str(executable), "executable_sha3_256": digest(executable),
        "fixture": str(fixture), "cases": cases, "records": records,
        "scope": "actual native msgblock_check under transport chunk partitions; actual Python CRC for input construction",
        "excluded": ["scalar decoding", "ACK handling", "OS reads", "device traffic"],
    }
    metadata = write_artifact(output, "stream_reference", "json", (json.dumps(report, indent=2)+"\n").encode())
    print(json.dumps({"fixture": str(fixture), "metadata": str(metadata), "cases": len(cases), "variants": len(records)}, indent=2))


if __name__ == "__main__":
    main()
