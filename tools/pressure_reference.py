"""Build a native oracle from the pinned host C pressure-advance implementation.

Author: Carter Schonwald
Inputs are exact rational polynomial recipes. The C oracle receives their
floating encodings; Haskell replays the original ratios against its observations.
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
    harness = Path("tools/pressure_oracle.c").resolve(strict=True)
    flags = ["-std=gnu11", "-Wall", "-Wextra", "-Wno-unused-parameter", "-Wno-unknown-attributes", "-Werror", "-I", str(support)]
    # Static-check the complete translation unit before building or executing it.
    subprocess.run([str(compiler), *flags, "-fsyntax-only", str(harness)], check=True)
    build = Path("dist-newstyle/pressure-reference").resolve()
    build.mkdir(parents=True, exist_ok=True)
    executable = build / ("pressure_oracle_" + str(time.time_ns()) + ".exe")
    subprocess.run([str(compiler), *flags, "-O2", str(harness), "-o", str(executable)], check=True)
    recipes = [
        [(".2", "0", "0", ".05", True)],
        [(".1", "0", "100", ".05", True), (".1", "10", "-100", ".05", True)],
        [(".05", "0", "200", ".05", True), (".1", "10", "0", ".05", True), (".05", "10", "-200", ".05", True)],
        [(".05", "0", "-100", ".05", False), (".05", "-5", "100", ".05", False)],
        [(".02", "10", "0", ".05", flag) for flag in [True, False, True, False]],
        [(".05", "0", "200", ".01", True), (".1", "10", "0", ".05", True), (".05", "10", "-200", ".02", True)],
        [(".02", "10", "0", ".05", True), (".03", "0", "0", ".05", False), (".02", "10", "0", ".05", True)],
    ]
    lines = ["# Author: Carter Schonwald", "# Exact recipes and actual native kin_extruder.c observations"]
    records = []
    sample_count = 0
    for origin, width, recipe in itertools.product(map(Fraction, [0, 100]), map(Fraction, ["0", ".02", ".04", ".1", ".2"]), recipes):
        pieces = [(Fraction(d), Fraction(v), Fraction(a), Fraction(k), eligible) for d, v, a, k, eligible in recipe]
        end = sum((p[0] for p in pieces), Fraction(0))
        half = width/2
        times = {-half/2, Fraction(0), end, end+half/2}
        cursor = Fraction(0)
        for duration, *_ in pieces:
            times.update([cursor-half, cursor-half/2, cursor, cursor+half/2, cursor+half, cursor+duration/2])
            cursor += duration
        times = sorted(times)
        stdin = ["{} {} {} {}".format(len(pieces), float(width), float(origin), len(times))]
        stdin.extend("{} {} {} {} {}".format(float(d), float(v), float(a), float(k), int(eligible)) for d, v, a, k, eligible in pieces)
        stdin.extend(str(float(t)) for t in times)
        result = subprocess.run([str(executable)], input="\n".join(stdin)+"\n", text=True, capture_output=True, check=True)
        if result.stderr:
            raise RuntimeError(result.stderr)
        expected = [float(x) for x in result.stdout.splitlines()]
        if len(expected) != len(times):
            raise ValueError("Oracle sample count mismatch")
        encoded = [(pair(d), pair(v), pair(a), pair(k), flag) for d, v, a, k, flag in pieces]
        observations = list(zip(map(pair, times), expected, strict=True))
        lines.append(repr((pair(origin), pair(width), encoded, observations)))
        records.append({"origin": pair(origin), "width": pair(width), "pieces": encoded, "observations": observations})
        sample_count += len(times)
    output = Path("research/generated")
    fixture = write_artifact(output, "pressure_reference", "txt", ("\n".join(lines)+"\n").encode())
    report = {
        "author": "Carter Schonwald", "upstream_revision": REVISION,
        "source_sha3_256": {str(p.relative_to(root)): hashlib.sha3_256(p.read_bytes()).hexdigest()
                            for p in sorted(support.glob("*.h")) + [support / "trapq.c", support / "kin_extruder.c"]},
        "harness_sha3_256": hashlib.sha3_256(harness.read_bytes()).hexdigest(),
        "generator_sha3_256": hashlib.sha3_256(Path(__file__).read_bytes()).hexdigest(),
        "compiler": str(compiler), "compiler_version": subprocess.check_output([str(compiler), "--version"], text=True),
        "compiler_sha3_256": hashlib.sha3_256(compiler.read_bytes()).hexdigest(), "flags": flags + ["-O2"],
        "executable": str(executable), "executable_sha3_256": hashlib.sha3_256(executable.read_bytes()).hexdigest(),
        "fixture": str(fixture), "records": records,
        "scope": "actual native extruder_calc_position on supplied consecutive polynomial moves and per-piece parameter changes",
        "excluded": ["Python activation policy", "live queue retention", "step generation", "MCU", "hardware"],
    }
    evidence = write_artifact(output, "pressure_reference", "json", (json.dumps(report, indent=2)+"\n").encode())
    print(json.dumps({"fixture": str(fixture), "report": str(evidence), "scenarios": len(records), "samples": sample_count}, indent=2))


if __name__ == "__main__":
    main()
