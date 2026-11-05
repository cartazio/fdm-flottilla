"""Capture raw native iterative-solver crossing requests, before pulse filtering.

Author: Carter Schonwald
No firmware, serial output, live queue, or pulse cancellation is exercised.
"""
from __future__ import annotations

import argparse
import hashlib
import itertools
import json
import subprocess
import time
from fractions import Fraction
from pathlib import Path

from inventory import git, write_artifact

REVISION = "0cee841e31d701595b3e509a0b502f6e320f52a8"


def digest(path: Path) -> str:
    return hashlib.sha3_256(path.read_bytes()).hexdigest()


def pair(value: Fraction) -> tuple[int, int]:
    return value.numerator, value.denominator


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
    harness = Path("tools/steps_oracle.c").resolve(strict=True)
    flags = ["-std=gnu11", "-Wall", "-Wextra", "-Wno-unused-parameter", "-Wno-unknown-attributes", "-Werror", "-I", str(support)]
    subprocess.run([str(compiler), *flags, "-fsyntax-only", str(harness)], check=True)
    build = Path("dist-newstyle/steps-reference").resolve()
    build.mkdir(parents=True, exist_ok=True)
    executable = build / ("steps_oracle_" + str(time.time_ns()) + ".exe")
    subprocess.run([str(compiler), *flags, "-O2", str(harness), "-o", str(executable)], check=True)
    recipes = [
        [(".02", "25", "0")],
        [(".02", "0", "1000"), (".02", "20", "0"), (".02", "20", "-1000")],
        [(".04", "20", "-1000")],
        [(".02", "-25", "0"), (".01", "0", "0"), (".02", "25", "0")],
        [(".04", "-20", "1000")],
    ]
    lines = ["# Author: Carter Schonwald", "# Raw actual itersolve append requests; recording sink excludes pulse filtering"]
    records = []
    total = 0
    for pitch, origin, initial_direction, (recipe_id, recipe) in itertools.product(
            [Fraction(1, 80), Fraction(1, 160)], [Fraction(0), Fraction(100)], [0, 1], enumerate(recipes)):
        pieces = [tuple(map(Fraction, phase)) for phase in recipe]
        stdin = ["{} {} {} {} {}".format(len(pieces), float(pitch), float(origin), float(origin), initial_direction)]
        stdin.extend("{} {} {}".format(*map(float, phase)) for phase in pieces)
        result = subprocess.run([str(executable)], input="\n".join(stdin)+"\n", text=True,
                                capture_output=True, check=True, timeout=10)
        rows = [row.split() for row in result.stdout.splitlines()]
        if result.stderr or not rows or rows[-1][0] != "F" or any(row[0] != "E" for row in rows[:-1]):
            raise ValueError("Unexpected native crossing observation")
        events = [(int(row[1]), float(row[2])) for row in rows[:-1]]
        final = float(rows[-1][1])
        encoded = (pair(pitch), pair(origin), [tuple(map(pair, phase)) for phase in pieces], events, final)
        lines.append(repr(encoded))
        records.append({"recipe": recipe_id, "initial_direction": initial_direction,
                        "commit_calls": int(rows[-1][2]), "record": encoded})
        total += len(events)
    output = Path("research/generated")
    fixture = write_artifact(output, "steps_reference", "txt", ("\n".join(lines)+"\n").encode())
    boundary_recipes = [
        [(".000625", "10", "0")],
        [(".01", "2.5", "-500")],
        [(".000625", "10", "0"), (".01", "0", "0"), (".001", "1", "0")],
    ]
    boundary_lines = ["# Author: Carter Schonwald", "# Endpoint, tangency and plateau-departure raw native observations"]
    boundary_records = []
    for recipe in boundary_recipes:
        pieces = [tuple(map(Fraction, phase)) for phase in recipe]
        stdin = ["{} .0125 0 0 1".format(len(pieces))]
        stdin.extend("{} {} {}".format(*map(float, phase)) for phase in pieces)
        result = subprocess.run([str(executable)], input="\n".join(stdin)+"\n", text=True,
                                capture_output=True, check=True, timeout=10)
        rows = [row.split() for row in result.stdout.splitlines()]
        if result.stderr or not rows or rows[-1][0] != "F" or any(row[0] != "E" for row in rows[:-1]):
            raise ValueError("Unexpected native boundary observation")
        events = [(int(row[1]), float(row[2])) for row in rows[:-1]]
        encoded = (pair(Fraction(1, 80)), pair(Fraction(0)), [tuple(map(pair, phase)) for phase in pieces], events, float(rows[-1][1]))
        boundary_lines.append(repr(encoded))
        boundary_records.append(encoded)
    boundaries = write_artifact(output, "steps_boundary_reference", "txt", ("\n".join(boundary_lines)+"\n").encode())
    sources = sorted(support.glob("*.h")) + [support / name for name in ["trapq.c", "itersolve.c", "kin_cartesian.c"]]
    report = {
        "author": "Carter Schonwald", "upstream_revision": REVISION,
        "source_sha3_256": {str(path.relative_to(root)): digest(path) for path in sources},
        "harness_sha3_256": digest(harness), "generator_sha3_256": digest(Path(__file__)),
        "compiler": str(compiler), "compiler_version": subprocess.check_output([str(compiler), "--version"], text=True),
        "compiler_sha3_256": digest(compiler), "flags": flags+["-O2"],
        "executable": str(executable), "executable_sha3_256": digest(executable),
        "scope": "actual itersolve_gen_steps_range and Cartesian position with a recording stepcompress sink",
        "excluded": ["pulse filter", "compression", "clock rounding", "MCU", "hardware", "live flush lifecycle"],
        "fixture": str(fixture), "records": records,
        "boundary_fixture": str(boundaries), "boundary_records": boundary_records,
    }
    evidence = write_artifact(output, "steps_reference", "json", (json.dumps(report, indent=2)+"\n").encode())
    print(json.dumps({"fixture": str(fixture), "report": str(evidence), "scenarios": len(records), "crossings": total,
                      "boundary_fixture": str(boundaries), "boundary_records": boundary_records}, indent=2))


if __name__ == "__main__":
    main()
