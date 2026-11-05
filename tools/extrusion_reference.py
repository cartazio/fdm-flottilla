"""Capture actual pinned host extrusion admission and junction methods.

Author: Carter Schonwald
Only selected AST methods execute; no printer startup or heater/device IO.
The supplied path classification is explicit; sub-nanometre XYZ fallback and
multi-extruder path normalization are outside this fixture's scope.
"""

from __future__ import annotations

import argparse
import ast
import hashlib
import itertools
import json
import logging
import math
from pathlib import Path
from types import SimpleNamespace
from typing import Any

from inventory import git, write_artifact

REVISION = "0cee841e31d701595b3e509a0b502f6e320f52a8"


def main() -> None:
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("upstream", type=Path)
    args = parser.parse_args()
    root = args.upstream.resolve(strict=True)
    if git(root, "rev-parse", "HEAD") != REVISION or git(root, "status", "--porcelain", "--untracked-files=no"):
        raise SystemExit("A clean pinned upstream checkout is required")
    source = root / "klippy/kinematics/extruder.py"
    tree = ast.parse(source.read_bytes(), filename=str(source))
    cls = next(n for n in tree.body if isinstance(n, ast.ClassDef) and n.name == "PrinterExtruder")
    methods = [n for n in cls.body if isinstance(n, ast.FunctionDef)
               and n.name in {"check_move", "calc_junction"}]
    if len(methods) != 2 or any(n.decorator_list for n in methods):
        raise ValueError("Unexpected reference method structure")
    namespace: dict[str, Any] = {"logging": logging}
    exec(compile(ast.Module(body=list[ast.stmt](methods), type_ignores=[]), str(source), "exec"), namespace)
    check_move, junction = namespace["check_move"], namespace["calc_junction"]
    paths = [(0., 0., 0.), (.01, 0., 0.), (.4, 0., 0.), (10., 0., 0.),
             (0., 0., 10.), (6., 8., 0.), (0., 6., 8.)]
    amounts = [-51., -50., -2., -.1, 0., .05, .1, .100001, .25, 1., 2.5, 2.500001, 3., 50., 51.]
    records = []
    lines = ["# Author: Carter Schonwald", "# Actual PrinterExtruder.check_move and calc_junction"]
    for (x, y, z), amount, ready, corner in itertools.product(paths, amounts, [0, 1], [0., 1., 5.]):
        distance = math.sqrt(x*x+y*y+z*z) or abs(amount)
        rate = amount*(1/distance) if distance else 0.
        limits = [0., 0.]

        def limit_speed(v: float, a: float) -> None:
            limits[:] = [v, a]

        target = SimpleNamespace(
            heater=SimpleNamespace(can_extrude=bool(ready)),
            printer=SimpleNamespace(command_error=ValueError),
            max_e_dist=50., max_e_velocity=20., max_e_accel=200.,
            max_extrude_ratio=.25, nozzle_diameter=.4, filament_area=2.4,
            instant_corner_v=corner,
        )
        move = SimpleNamespace(axes_d=[x, y, z, amount], axes_r=[0., 0., 0., rate],
                               move_d=distance, max_cruise_v2=10000., limit_speed=limit_speed)
        error = 0
        message = ""
        try:
            # The toolhead only invokes check_move for nonzero E displacement.
            if amount:
                check_move(target, move, 3)
        except ValueError as exc:
            message = str(exc)
            if message.startswith("Extrude below"):
                error = 1
            elif message.startswith("Extrude only move too long"):
                error = 2
            elif message.startswith("Move exceeds maximum extrusion"):
                error = 3
            else:
                raise
        bound = min(10000., junction(target, SimpleNamespace(axes_r=[0., 0., 0., .1]), move, 3))
        inputs = [x, y, z, amount, float(ready), corner]
        expected = [float(error), *limits, bound]
        lines.append("(" + repr(inputs) + "," + repr(expected) + ")")
        records.append({"inputs": inputs, "expected": expected, "upstream_error": message})
    output = Path("research/generated")
    fixture = write_artifact(output, "extrusion_reference", "txt", ("\n".join(lines) + "\n").encode())
    report = {
        "author": "Carter Schonwald", "upstream_revision": REVISION,
        "source_sha3_256": hashlib.sha3_256(source.read_bytes()).hexdigest(),
        "generator_sha3_256": hashlib.sha3_256(Path(__file__).read_bytes()).hexdigest(),
        "fixture": str(fixture), "records": records,
        "inputs": ["dx_mm", "dy_mm", "dz_mm", "filament_mm", "ready", "corner_mm_s"],
        "expected": ["first_error_code", "path_speed_cap_mm_s", "path_acceleration_cap_mm_s2", "junction_cap_mm2_s2"],
        "scope": "actual admission and junction methods with explicit path normalization and mocked policy/heater",
        "excluded": ["heater ownership", "pressure advance", "MCU", "multi-extruder path normalization", "hardware"],
    }
    evidence = write_artifact(output, "extrusion_reference", "json", (json.dumps(report, indent=2) + "\n").encode())
    print(json.dumps({"fixture": str(fixture), "report": str(evidence), "cases": len(records)}, indent=2))


if __name__ == "__main__":
    main()
