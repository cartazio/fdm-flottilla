"""Capture the pinned host's actual Move.set_junction timing calculations.

Author: Carter Schonwald
Only the selected method is compiled from its AST; imports and printer startup
are not executed. Peak selection is the stated scalar test construction, not
an upstream lookahead/minimum-cruise-ratio compatibility claim.
"""

from __future__ import annotations

import argparse
import ast
import hashlib
import itertools
import json
import math
from collections.abc import Callable
from fractions import Fraction
from pathlib import Path
from types import SimpleNamespace
from typing import Any

from inventory import git, write_artifact

REVISION = "0cee841e31d701595b3e509a0b502f6e320f52a8"


def timing_method(source: Path) -> Callable[..., None]:
    tree = ast.parse(source.read_bytes(), filename=str(source))
    move = next(node for node in tree.body if isinstance(node, ast.ClassDef) and node.name == "Move")
    method = next(
        node for node in move.body if isinstance(node, ast.FunctionDef) and node.name == "set_junction"
    )
    if method.decorator_list:
        raise ValueError("Unexpected decorated reference method")
    module = ast.Module(body=[method], type_ignores=[])
    namespace: dict[str, Any] = {"math": math}
    exec(compile(module, str(source), "exec"), namespace)
    return namespace["set_junction"]


def fixtures() -> list[tuple[Fraction, ...]]:
    cases: set[tuple[Fraction, ...]] = set()
    for d, u, w, cap, a in itertools.product(
        map(Fraction, ["0.001", "0.1", "1", "10", "235"]),
        map(Fraction, [0, 5, 25, 100]), map(Fraction, [0, 5, 25, 100]),
        map(Fraction, [25, 100, 300]), map(Fraction, [100, 3000]),
    ):
        if max(u, w) <= cap and abs(u*u-w*w) <= 2*a*d:
            cases.add((d, u, w, cap, a))
    # Exactly absent ramps/cruise, including one-sided ramps and pure cruise.
    for u, w, cap, a, coast in itertools.product(
        map(Fraction, [0, 5, 25]), map(Fraction, [0, 5, 25]),
        map(Fraction, [25, 100, 300]), map(Fraction, [100, 3000]),
        map(Fraction, ["0", "0.1", "10"]),
    ):
        d = (2*cap*cap-u*u-w*w) / (2*a) + coast
        if 0 < d <= 235:
            cases.add((d, u, w, cap, a))
    return sorted(cases)


def main() -> None:
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("upstream", type=Path)
    args = parser.parse_args()
    root = args.upstream.resolve(strict=True)
    if git(root, "rev-parse", "HEAD") != REVISION or git(root, "status", "--porcelain", "--untracked-files=no"):
        raise SystemExit("A clean pinned upstream checkout is required")
    source = root / "klippy/toolhead.py"
    method = timing_method(source)
    records: list[dict[str, Any]] = []
    lines = ["# Author: Carter Schonwald", "# Exact input ratios and actual upstream Move.set_junction observations"]
    for d, u, w, cap, a in fixtures():
        peak2 = min(cap*cap, a*d + (u*u+w*w)/2)
        target = SimpleNamespace(accel=float(a), move_d=float(d))
        method(target, float(u*u), float(peak2), float(w*w))
        expected = [target.accel_t, target.cruise_t, target.decel_t,
                    target.start_v, target.cruise_v, target.end_v]
        if not all(math.isfinite(x) for x in expected):
            raise ValueError("Nonfinite upstream observation")
        ratios = [(x.numerator, x.denominator) for x in (d, u, w, cap, a)]
        lines.append("(" + repr(ratios) + "," + repr(expected) + ")")
        records.append({"inputs": ratios, "peak_squared": [peak2.numerator, peak2.denominator],
                        "expected": expected})
    output = Path("research/generated")
    fixture = write_artifact(output, "trajectory_reference", "txt", ("\n".join(lines) + "\n").encode())
    report = {
        "author": "Carter Schonwald", "upstream_revision": REVISION,
        "upstream_source_sha3_256": hashlib.sha3_256(source.read_bytes()).hexdigest(),
        "generator_sha3_256": hashlib.sha3_256(Path(__file__).read_bytes()).hexdigest(),
        "method": "Move.set_junction", "fixture": str(fixture),
        "input_columns": ["distance_mm", "entry_mm_s", "exit_mm_s", "cap_mm_s", "acceleration_mm_s2"],
        "expected_columns": ["accel_seconds", "cruise_seconds", "decel_seconds",
                             "entry_mm_s", "peak_mm_s", "exit_mm_s"],
        "scope": "actual upstream timing method with analytically selected squared peak speed",
        "excluded": ["junction geometry", "lookahead selection", "minimum cruise ratio",
                     "MCU timing", "C queue lifecycle", "hardware"],
        "records": records,
    }
    evidence = write_artifact(output, "trajectory_reference", "json", (json.dumps(report, indent=2) + "\n").encode())
    print(json.dumps({"fixture": str(fixture), "report": str(evidence), "cases": len(records)}, indent=2))


if __name__ == "__main__":
    main()
