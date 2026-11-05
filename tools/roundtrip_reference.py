"""Capture pinned native RTT arithmetic separately from sample attribution.

Author: Carter Schonwald
The actual source spans are extracted and retained with their hashes. The harness
supplies duration observations directly; it does not claim to run the event loop.
"""
from __future__ import annotations

import argparse
import hashlib
import itertools
import json
import subprocess
import time
from pathlib import Path

from inventory import git, write_artifact

REVISION = "0cee841e31d701595b3e509a0b502f6e320f52a8"


def digest(path: Path) -> str:
    return hashlib.sha3_256(path.read_bytes()).hexdigest()


def span(source: str, begin: str, end: str) -> str:
    if source.count(begin) != 1 or source.count(end) != 1:
        raise ValueError("Native extraction markers changed")
    return source[source.index(begin):source.index(end)]


def main() -> None:
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("upstream", type=Path)
    parser.add_argument("compiler", type=Path)
    args = parser.parse_args()
    root = args.upstream.resolve(strict=True)
    compiler = args.compiler.resolve(strict=True)
    if git(root, "rev-parse", "HEAD") != REVISION or git(root, "status", "--porcelain", "--untracked-files=no"):
        raise SystemExit("A clean pinned upstream checkout is required")
    source = root / "klippy/chelper/serialqueue.c"
    original = source.read_text()
    extracted = {
        "roundtrip_constants.h": "\n".join(line for line in original.splitlines()
            if line.startswith(("#define MIN_RTO ", "#define MAX_RTO ")))+"\n",
        "roundtrip_sample.h": span(original, "        double delta = eventtime", "        sq->rtt_sample_seq = 0;"),
        "roundtrip_backoff.h": span(original, "        sq->rto *= 2.0;", "        sq->ignore_nak_seq = sq->send_seq;"),
    }
    if len(extracted["roundtrip_constants.h"].splitlines()) != 2:
        raise ValueError("Native timeout constants changed")
    build = Path("dist-newstyle/roundtrip-reference") / str(time.time_ns())
    build.mkdir(parents=True)
    for name, content in extracted.items():
        (build / name).write_text(content)
    harness = Path("tools/roundtrip_oracle.c").resolve(strict=True)
    flags = ["-std=c11", "-Wall", "-Wextra", "-Werror", "-I", str(build.resolve())]
    subprocess.run([str(compiler), *flags, "-fsyntax-only", str(harness)], check=True)
    executable = (build / "roundtrip_oracle.exe").resolve()
    subprocess.run([str(compiler), *flags, "-O2", str(harness), "-o", str(executable)], check=True)
    alphabet = [(0,100), (0,1000), (0,5000), (0,20000), (0,100000), (1,0)]
    cases = [(False,list(operations)) for operations in itertools.product(alphabet, repeat=3)]
    cases.extend([
        (False,[(0,2000)]*80),
        (False,[(0,1000),(0,10000),(0,3000),(0,20000)]*20),
        (False,[(0,500000),(1,0),(1,0),(0,1000),(1,0)]*12),
        (False,[(1,0)]*12+[(0,1000)]*10),
        (True,[(0,0),(0,8000),(0,0),(0,1000)]),
        (True,[(0,0),(1,0),(0,0),(0,8000)]),
    ])
    stdin = []
    for _, operations in cases:
        stdin.append(str(len(operations)))
        stdin.extend("{} {}".format(*operation) for operation in operations)
    result = subprocess.run([str(executable)], input="\n".join(stdin)+"\n", text=True, capture_output=True, check=True)
    if result.stderr:
        raise RuntimeError(result.stderr)
    blocks = result.stdout.split("E\n")
    if blocks[-1] or len(blocks)-1 != len(cases):
        raise ValueError("Native scenario count mismatch")
    records = []
    for (zero_case, operations), block in zip(cases, blocks[:-1], strict=True):
        results = [tuple(map(float, row.split())) for row in block.splitlines()]
        if len(results) != len(operations) or any(len(values) != 3 for values in results):
            raise ValueError("Native observation shape mismatch")
        records.append((int(zero_case),[(operation,microseconds,*values)
            for (operation,microseconds), values in zip(operations, results, strict=True)]))
    output = Path("research/generated")
    fixture = write_artifact(output, "roundtrip_reference", "txt",
        ("# Author: Carter Schonwald\n"+"\n".join(map(repr, records))+"\n").encode())
    report = {
        "author": "Carter Schonwald", "upstream_revision": REVISION,
        "source": str(source.relative_to(root)), "source_sha3_256": digest(source),
        "extracted_spans": extracted,
        "extracted_sha3_256": {name:digest(build/name) for name in extracted},
        "harness_sha3_256": digest(harness), "generator_sha3_256": digest(Path(__file__)),
        "compiler": str(compiler), "compiler_sha3_256": digest(compiler),
        "compiler_version": subprocess.check_output([str(compiler), "--version"], text=True),
        "flags": flags+["-O2"], "executable_sha3_256": digest(executable),
        "fixture": str(fixture), "cases": len(cases), "observations": sum(len(r[1]) for r in records),
        "scope": "actual extracted native estimator and timeout-backoff arithmetic",
        "excluded": ["sample selection", "ACK correlation", "event loop", "timer scheduling", "device traffic"],
        "zero_cases": "explicit witnesses for native zero-as-uninitialized behavior",
    }
    metadata = write_artifact(output, "roundtrip_reference", "json", (json.dumps(report, indent=2)+"\n").encode())
    print(json.dumps({"fixture": str(fixture), "metadata": str(metadata),
        "cases": len(cases), "observations": report["observations"]}, indent=2))


if __name__ == "__main__":
    main()
