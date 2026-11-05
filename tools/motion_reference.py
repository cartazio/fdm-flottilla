"""Capture mixed XYZE admission, junction and lazy-lookahead observations.

Author: Carter Schonwald
Execute selected pinned host classes/methods with explicit policy and mocked
thermal permission. No printer startup, MCU, C helper, or heater IO.
"""

from __future__ import annotations

import argparse
import ast
import hashlib
import itertools
import json
import logging
from pathlib import Path
from types import SimpleNamespace
from typing import Any

from inventory import git, write_artifact
from lookahead_reference import REVISION, reference_classes


def main() -> None:
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("upstream", type=Path)
    root = parser.parse_args().upstream.resolve(strict=True)
    if git(root, "rev-parse", "HEAD") != REVISION or git(root, "status", "--porcelain", "--untracked-files=no"):
        raise SystemExit("A clean pinned upstream checkout is required")
    source = root / "klippy/toolhead.py"
    extruder_source = root / "klippy/kinematics/extruder.py"
    move_type, queue_type = reference_classes(source)
    tree = ast.parse(extruder_source.read_bytes(), filename=str(extruder_source))
    cls = next(n for n in tree.body if isinstance(n, ast.ClassDef) and n.name == "PrinterExtruder")
    methods = [n for n in cls.body if isinstance(n, ast.FunctionDef)
               and n.name in {"check_move", "calc_junction"}]
    if len(methods) != 2 or any(n.decorator_list for n in methods):
        raise ValueError("Unexpected upstream method structure")
    namespace: dict[str, Any] = {"logging": logging}
    exec(compile(ast.Module(body=list[ast.stmt](methods), type_ignores=[]), str(extruder_source), "exec"), namespace)
    extruder = SimpleNamespace(
        heater=SimpleNamespace(can_extrude=True), printer=SimpleNamespace(command_error=ValueError),
        max_e_dist=50., max_e_velocity=20., max_e_accel=200.,
        max_extrude_ratio=.25, nozzle_diameter=.4, filament_area=2.4, instant_corner_v=1.,
    )
    extruder.calc_junction = lambda prev, move, index: namespace["calc_junction"](extruder, prev, move, index)
    path = [(10., 0., 0., 1., 100.), (10., 0., 0., 2., 100.),
            (0., 10., 0., 1., 100.), (0., 0., 1., .1, 20.),
            (0., 0., 0., -2., 30.), (0., 0., 0., 2., 30.),
            (1., 0., 0., -3., 100.), (10., 0., 0., 0., 100.),
            (.01, 0., 0., .05, 100.), (6., 8., 0., 1., 100.)] * 3
    records = []
    lines = ["# Author: Carter Schonwald", "# Raw XYZE/policy inputs and actual upstream mixed-motion observations"]
    scenarios = list(itertools.product([100., 1000., 3000.], [0., .5, .9], [1, 3]))
    for scenario, (acceleration, mcr, interval) in enumerate(scenarios):
        toolhead = SimpleNamespace(max_accel=acceleration, max_velocity=300.,
                                   junction_deviation=.1, mcr_pseudo_accel=acceleration*(1-mcr),
                                   extra_axes=[extruder])
        queue = queue_type()
        origin = (0., 0., 0., 0.)
        event = 0

        def capture(lazy: bool) -> None:
            nonlocal event
            before = [[m.tag, m.move_d, m.accel, m.max_start_v2, m.max_cruise_v2,
                       m.delta_v2, m.max_mcr_start_v2, m.mcr_delta_v2, *m.raw_input] for m in queue.queue]
            chosen = queue.flush(lazy=lazy)
            expected = [[m.tag, *m.selected_squared] for m in chosen]
            retained = [m.tag for m in queue.queue]
            lines.append(repr((scenario, event, lazy, before, expected, retained)))
            records.append({"scenario": scenario, "event": event, "lazy": lazy,
                            "before": before, "selected": expected, "retained": retained})
            event += 1

        for tag, (dx, dy, dz, de, speed) in enumerate(path):
            endpoint = tuple(p+d for p, d in zip(origin, (dx, dy, dz, de), strict=True))
            move = move_type(toolhead, origin, endpoint, speed)
            move.tag = tag
            move.raw_input = [*move.axes_d, speed, acceleration, .1, mcr]
            if move.axes_d[3]:
                namespace["check_move"](extruder, move, 3)
            original = move.set_junction

            def record_junction(start: float, cruise: float, end: float,
                                current: Any = move, method: Any = original) -> None:
                current.selected_squared = [start, cruise, end]
                method(start, cruise, end)

            move.set_junction = record_junction
            queue.add_move(move)
            origin = endpoint
            if (tag+1) % interval == 0:
                capture(True)
        capture(False)
        capture(False)
    output = Path("research/generated")
    fixture = write_artifact(output, "motion_reference", "txt", ("\n".join(lines) + "\n").encode())
    report = {
        "author": "Carter Schonwald", "upstream_revision": REVISION,
        "source_sha3_256": {str(p.relative_to(root)): hashlib.sha3_256(p.read_bytes()).hexdigest()
                            for p in [source, extruder_source]},
        "generator_sha3_256": hashlib.sha3_256(Path(__file__).read_bytes()).hexdigest(),
        "helper_sha3_256": hashlib.sha3_256(Path("tools/lookahead_reference.py").read_bytes()).hexdigest(),
        "fixture": str(fixture), "scenarios": len(scenarios), "records": records,
        "input_columns": ["tag", "distance", "acceleration", "entry2", "peak2", "budget", "cruise_entry2", "cruise_budget",
                          "dx", "dy", "dz", "de", "requested_speed", "original_acceleration", "junction_deviation", "mcr"],
        "scope": "actual extrusion admission, Move junctions and LookAheadQueue selection; raw input independently reconstructed by Haskell",
        "excluded": ["kinematic admission", "heater ownership", "pressure advance", "time lowering", "MCU", "hardware"],
    }
    evidence = write_artifact(output, "motion_reference", "json", (json.dumps(report, indent=2) + "\n").encode())
    print(json.dumps({"fixture": str(fixture), "report": str(evidence), "scenarios": len(scenarios), "events": len(records)}, indent=2))


if __name__ == "__main__":
    main()
