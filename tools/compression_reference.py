"""Capture the actual pinned native step-command compression heuristic.

Author: Carter Schonwald
Inputs are integer pulse times; pulse filtering and floating conversion are
outside this observation boundary. Native check_line validates every result.
"""
from __future__ import annotations

import argparse
import hashlib
import itertools
import json
import math
import subprocess
import time
from pathlib import Path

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
    harness = Path("tools/compression_oracle.c").resolve(strict=True)
    flags = ["-std=gnu11", "-Wall", "-Wextra", "-Wno-unused-parameter", "-Wno-unknown-attributes", "-Werror", "-I", str(support)]
    subprocess.run([str(compiler), *flags, "-fsyntax-only", str(harness)], check=True)
    build = Path("dist-newstyle/compression-reference").resolve()
    build.mkdir(parents=True, exist_ok=True)
    executable = build / ("compression_oracle_" + str(time.time_ns()) + ".exe")
    subprocess.run([str(compiler), *flags, "-O2", str(harness), "-o", str(executable)], check=True)
    lines = ["# Author: Carter Schonwald", "# Actual native integer compression heuristic and check_line validation"]
    records = []
    total = 0
    for frequency, microseconds, recipe in itertools.product([12000000, 16000000, 72000000], [0, 2, 25], range(5)):
        error = frequency*microseconds//1000000
        gap = frequency//20000
        count = 160
        if recipe == 0:
            offsets = [gap*i for i in range(1, count+1)]
        elif recipe == 1:
            offsets = [4*gap*i-i*(i-1)//2 for i in range(1, count+1)]
        elif recipe == 2:
            offsets = [4*gap*i+i*(i-1)//2 for i in range(1, count+1)]
        elif recipe == 3:
            # Acceleration from rest: 80 steps/mm and 1000 mm/s^2.
            # Integer sqrt gives floor tick values without a floating root.
            offsets = [math.isqrt(frequency*frequency*i//40000) for i in range(1, count+1)]
        else:
            offsets = [gap*i + (i % 7 - 3)*3 for i in range(1, count+1)]
        ticks = [frequency+offset for offset in offsets]
        stdin = ["{} {} {}".format(frequency, error, len(ticks)), " ".join(map(str, ticks))]
        result = subprocess.run([str(executable)], input="\n".join(stdin)+"\n", text=True,
                                capture_output=True, check=True, timeout=10)
        if result.stderr:
            raise RuntimeError(result.stderr)
        runs = [tuple(map(int, row.split())) for row in result.stdout.splitlines()]
        if any(len(run) != 4 for run in runs) or sum(run[2] for run in runs) != count:
            raise ValueError("Unexpected native compression output")
        encoded = (frequency, error, ticks, runs)
        lines.append(repr(encoded))
        records.append({"frequency": frequency, "error_microseconds": microseconds, "recipe": recipe, "record": encoded})
        total += len(runs)
    output = Path("research/generated")
    fixture = write_artifact(output, "compression_reference", "txt", ("\n".join(lines)+"\n").encode())
    sources = sorted(support.glob("*.h")) + [support / name for name in ["msgblock.c", "stepcompress.c"]]
    report = {
        "author": "Carter Schonwald", "upstream_revision": REVISION,
        "source_sha3_256": {str(path.relative_to(root)): digest(path) for path in sources},
        "harness_sha3_256": digest(harness), "generator_sha3_256": digest(Path(__file__)),
        "compiler": str(compiler), "compiler_version": subprocess.check_output([str(compiler), "--version"], text=True),
        "compiler_sha3_256": digest(compiler), "flags": flags+["-O2"],
        "executable": str(executable), "executable_sha3_256": digest(executable),
        "scope": "actual compress_bisect_add and check_line on supplied integer queues",
        "excluded": ["pulse filtering", "clock conversion", "direction commands", "transport", "hardware", "performance comparison"],
        "fixture": str(fixture), "records": records,
    }
    evidence = write_artifact(output, "compression_reference", "json", (json.dumps(report, indent=2)+"\n").encode())
    print(json.dumps({"fixture": str(fixture), "report": str(evidence), "scenarios": len(records), "native_runs": total}, indent=2))


if __name__ == "__main__":
    main()
