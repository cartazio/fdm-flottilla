"""Capture actual native stepcompress selection and pending-state transitions.

Author: Carter Schonwald
The native compression error is zero, making decoded history an exact observer
of released pulses. This does not select a production compression error policy.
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
Action = tuple[int, int, int]
Snapshot = tuple[int, int, list[tuple[int, int]]]


def digest(path: Path) -> str:
    return hashlib.sha3_256(path.read_bytes()).hexdigest()


def capture(executable: Path, frequency: int, actions: list[Action]) -> list[Snapshot]:
    stdin = ["{} {}".format(frequency, len(actions))]
    stdin.extend("{} {} {}".format(*action) for action in actions)
    result = subprocess.run([str(executable)], input="\n".join(stdin)+"\n", text=True,
                            capture_output=True, check=True, timeout=10)
    if result.stderr:
        raise RuntimeError(result.stderr)
    snapshots = []
    for line in result.stdout.splitlines():
        pending, direction, count, *values = map(int, line.split())
        if len(values) != count*2:
            raise ValueError("Native pulse snapshot shape mismatch")
        snapshots.append((pending, direction, list(zip(values[::2], values[1::2], strict=True))))
    if len(snapshots) != len(actions):
        raise ValueError("Native pulse action count mismatch")
    return snapshots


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
    harness = Path("tools/pulse_oracle.c").resolve(strict=True)
    flags = ["-std=gnu11", "-Wall", "-Wextra", "-Wno-unused-parameter", "-Wno-unknown-attributes", "-Werror", "-I", str(support)]
    subprocess.run([str(compiler), *flags, "-fsyntax-only", str(harness)], check=True)
    build = Path("dist-newstyle/pulse-reference").resolve()
    build.mkdir(parents=True, exist_ok=True)
    executable = build / ("pulse_oracle_" + str(time.time_ns()) + ".exe")
    subprocess.run([str(compiler), *flags, "-O2", str(harness), "-o", str(executable)], check=True)
    cases: list[tuple[int, list[Action]]] = []
    for frequency, directions, offset, commits in itertools.product(
            [12000000, 16000000, 72000000], itertools.product([0, 1], repeat=4), [-1, 0, 1], [0, 1, 2]):
        gap = frequency*3//4000 + offset
        actions = []
        for i, direction in enumerate(directions):
            actions.append((0, frequency+i*gap, direction))
            if commits == 1 or commits == 2 and i == 1:
                actions.append((1, 0, 0))
        actions.append((2, 2*frequency, 0))
        cases.append((frequency, actions))
    for frequency, due in itertools.product([12000000, 16000000, 72000000], [-1, 0, 1]):
        cases.append((frequency, [(0, frequency, 1), (2, frequency+due, 0),
                                 (0, frequency+frequency//2000, 0), (2, 2*frequency, 0)]))
    lines = ["# Author: Carter Schonwald", "# Actual native pulse selection; zero-error compressed history plus queued pulses"]
    records = []
    transitions = 0
    for frequency, actions in cases:
        snapshots = capture(executable, frequency, actions)
        encoded = (frequency, list(zip(actions, snapshots, strict=True)))
        lines.append(repr(encoded))
        records.append(encoded)
        transitions += len(actions)
    output = Path("research/generated")
    fixture = write_artifact(output, "pulse_reference", "txt", ("\n".join(lines)+"\n").encode())
    sources = sorted(support.glob("*.h")) + [support / name for name in ["msgblock.c", "stepcompress.c"]]
    report = {
        "author": "Carter Schonwald", "upstream_revision": REVISION,
        "source_sha3_256": {str(path.relative_to(root)): digest(path) for path in sources},
        "harness_sha3_256": digest(harness), "generator_sha3_256": digest(Path(__file__)),
        "compiler": str(compiler), "compiler_version": subprocess.check_output([str(compiler), "--version"], text=True),
        "compiler_sha3_256": digest(compiler), "flags": flags+["-O2"],
        "executable": str(executable), "executable_sha3_256": digest(executable),
        "scope": "actual append, commit, flush, pending state and released pulses decoded from zero-error history and queue",
        "excluded": ["nonzero compression error", "general clock-rounding equivalence", "itersolve commit policy", "wire transport", "hardware"],
        "fixture": str(fixture), "records": records,
    }
    evidence = write_artifact(output, "pulse_reference", "json", (json.dumps(report, indent=2)+"\n").encode())
    print(json.dumps({"fixture": str(fixture), "report": str(evidence), "scenarios": len(records), "transitions": transitions}, indent=2))


if __name__ == "__main__":
    main()
