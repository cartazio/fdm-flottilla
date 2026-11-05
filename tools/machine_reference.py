"""Capture Cartesian/CoreXY host admission and inverse actuator-coordinate maps.

Author: Carter Schonwald
Selected class definitions execute without imports or constructors. Rails and
move-side limit application are mocked; no homing, step generation or device IO.
"""

from __future__ import annotations

import argparse
import ast
import hashlib
import itertools
import json
import math
from pathlib import Path
from types import SimpleNamespace
from typing import Any

from inventory import git, write_artifact

REVISION = "0cee841e31d701595b3e509a0b502f6e320f52a8"


def main() -> None:
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("upstream", type=Path)
    root = parser.parse_args().upstream.resolve(strict=True)
    if git(root, "rev-parse", "HEAD") != REVISION or git(root, "status", "--porcelain", "--untracked-files=no"):
        raise SystemExit("A clean pinned upstream checkout is required")
    paths = [
        ([0., 0., 0.], end) for end in [[0., 0., 0.], [1., 2., 0.], [0., 0., 10.],
            [3., 4., 12.], [235., 235., 250.], [236., 0., 0.], [0., -1., 0.],
            [0., 0., 251.], [236., -1., 251.]]
    ] + [([236., 0., 0.], [235., 0., 0.]), ([236., 0., 0.], [236., 1., 0.]),
         ([0., 0., 270.], [1., 2., 270.])]
    sources: dict[str, str] = {}
    records = []
    lines = ["# Author: Carter Schonwald", "# Actual Cartesian/CoreXY admission and inverse-coordinate observations"]
    for model, (filename, name) in enumerate([("cartesian.py", "CartKinematics"), ("corexy.py", "CoreXYKinematics")]):
        source = root / "klippy/kinematics" / filename
        sources[str(source.relative_to(root))] = hashlib.sha3_256(source.read_bytes()).hexdigest()
        tree = ast.parse(source.read_bytes(), filename=str(source))
        cls = next(n for n in tree.body if isinstance(n, ast.ClassDef) and n.name == name)
        if cls.decorator_list:
            raise ValueError("Unexpected decorated reference class")
        namespace: dict[str, Any] = {}
        exec(compile(ast.Module(body=[cls], type_ignores=[]), str(source), "exec"), namespace)
        model_type = namespace[name]
        target = model_type.__new__(model_type)
        target.max_z_velocity, target.max_z_accel = 5., 100.
        target.dc_module = None
        target.rails = [SimpleNamespace(get_name=lambda n=n: n) for n in "xyz"]
        for mask, (start, end) in itertools.product(range(8), paths):
            target.limits = [(0., limit) if mask & (1 << i) else (1., -1.)
                             for i, limit in enumerate([235., 235., 250.])]
            delta = [b-a for a, b in zip(start, end, strict=True)]
            limits = [0., 0.]

            def limit_speed(v: float, a: float) -> None:
                limits[:] = [v, a]

            move = SimpleNamespace(end_pos=end, axes_d=delta, move_d=math.sqrt(sum(d*d for d in delta)),
                                   limit_speed=limit_speed, move_error=lambda msg="Move out of range": ValueError(msg))
            error = 0
            message = ""
            try:
                target.check_move(move)
            except ValueError as exc:
                message = str(exc)
                if message == "Must home axis first":
                    error = 1
                elif message == "Move out of range":
                    error = 2
                else:
                    raise
            expected = [float(error), *limits]
            inputs = start + end
            lines.append("Admission " + str(model) + " " + str(mask) + " " + repr(inputs) + " " + repr(expected))
            records.append({"kind": "admission", "model": name, "mask": mask, "input": inputs,
                            "expected": expected, "upstream_error": message})
        for a, b, z in itertools.product([-235., 0., 235.], [-235., 0., 235.], [0., 1., 250.]):
            inputs = [a, b, z]
            expected = target.calc_position(dict(zip("xyz", inputs, strict=True)))
            lines.append("Inverse " + str(model) + " " + repr(inputs) + " " + repr(expected))
            records.append({"kind": "inverse", "model": name, "input": inputs, "expected": expected})
    output = Path("research/generated")
    fixture = write_artifact(output, "machine_reference", "txt", ("\n".join(lines) + "\n").encode())
    report = {
        "author": "Carter Schonwald", "upstream_revision": REVISION, "source_sha3_256": sources,
        "generator_sha3_256": hashlib.sha3_256(Path(__file__).read_bytes()).hexdigest(),
        "fixture": str(fixture), "records": records,
        "admission_inputs": ["start_x", "start_y", "start_z", "end_x", "end_y", "end_z"],
        "admission_expected": ["first_error_code", "path_speed_ceiling", "path_acceleration_ceiling"],
        "scope": "actual check_move/_check_endstops and calc_position methods, mocked rails/move",
        "excluded": ["homing procedure", "dual carriage", "step-count calibration", "C iteration", "MCU", "hardware"],
    }
    evidence = write_artifact(output, "machine_reference", "json", (json.dumps(report, indent=2) + "\n").encode())
    print(json.dumps({"fixture": str(fixture), "report": str(evidence), "admission_cases": 192, "inverse_cases": 54}, indent=2))


if __name__ == "__main__":
    main()
