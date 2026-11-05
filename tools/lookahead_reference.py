"""Record actual pinned lookahead decisions during append/lazy-release/drain.

Author: Carter Schonwald
Execute the selected upstream Move and LookAheadQueue classes only. Geometry
and junction constraints are upstream inputs to the Haskell analysis candidate;
no printer, reactor, C helper, MCU or extra-axis implementation is started.
"""

from __future__ import annotations

import argparse
import ast
import hashlib
import json
import math
from pathlib import Path
from types import SimpleNamespace
from typing import Any

from inventory import git, write_artifact

REVISION = "0cee841e31d701595b3e509a0b502f6e320f52a8"


def reference_classes(path: Path) -> tuple[Any, Any]:
    tree = ast.parse(path.read_bytes(), filename=str(path))
    nodes: list[ast.stmt] = [
        node for node in tree.body
        if isinstance(node, ast.ClassDef) and node.name in {"Move", "LookAheadQueue"}
        or isinstance(node, ast.Assign)
        and any(isinstance(target, ast.Name) and target.id == "LOOKAHEAD_FLUSH_TIME" for target in node.targets)
    ]
    if len(nodes) != 3:
        raise ValueError("Unexpected upstream class/constant structure")
    namespace: dict[str, Any] = {"math": math}
    exec(compile(ast.Module(body=nodes, type_ignores=[]), str(path), "exec"), namespace)
    return namespace["Move"], namespace["LookAheadQueue"]


def paths() -> list[list[tuple[float, float, float]]]:
    corners = [(10., 0.), (10., 10.), (0., 10.), (0., 0.)]
    result = [
        [(float(i+1), 0., 300.) for i in range(n)] for n in [1, 2, 8, 64]
    ]
    result += [
        [((i+1)*0.001, 0., 300.) for i in range(64)],
        [(float(i+1), 0.2 if i % 2 else 0., 300.) for i in range(48)],
        [(float(i+1), 0., [10., 300., 25., 100.][i % 4]) for i in range(48)],
        [(10. if i % 2 == 0 else 0., 0., 300.) for i in range(32)],
        [(*corners[i % 4], 300.) for i in range(32)],
        [(x, 0., 300.) for x in [100., 100.001, 100.101, 100.102, 200., 199.999, 199.9, 199.899, 100., 0.]],
    ]
    return result


def main() -> None:
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("upstream", type=Path)
    parser.add_argument("--geometry", action="store_true",
                        help="Include raw displacement/policy inputs for independent junction reconstruction")
    args = parser.parse_args()
    root = args.upstream.resolve(strict=True)
    if git(root, "rev-parse", "HEAD") != REVISION or git(root, "status", "--porcelain", "--untracked-files=no"):
        raise SystemExit("A clean pinned upstream checkout is required")
    source = root / "klippy/toolhead.py"
    move_type, queue_type = reference_classes(source)
    records: list[dict[str, Any]] = []
    lines = ["# Author: Carter Schonwald", "# Actual upstream queue decisions; geometry constraints are fixture inputs"]
    scenario = 0
    motion_paths = [[(x, y, 0., speed) for x, y, speed in path] for path in paths()]
    if args.geometry:
        motion_paths += [
            [(0.5*(i+1), float(i % 2), 0.25*(i+1), 25.) for i in range(48)],
            [(0., 0., 1. if i % 2 == 0 else 0., 5.) for i in range(24)],
        ]
    for path_index, path in enumerate(motion_paths):
        for acceleration in [100., 3000.]:
            for mcr in [0., 0.5, 0.9]:
                for interval in [1, 3]:
                    toolhead = SimpleNamespace(
                        max_accel=acceleration, max_velocity=300.,
                        junction_deviation=25. * (math.sqrt(2.)-1.) / acceleration,
                        mcr_pseudo_accel=acceleration * (1.-mcr), extra_axes=[],
                    )
                    queue = queue_type()
                    origin = (0., 0., 0., 0.)
                    event = 0

                    def capture(lazy: bool) -> None:
                        nonlocal event
                        before = [
                            [m.tag, m.move_d, m.accel, m.max_start_v2, m.max_cruise_v2,
                             m.delta_v2, m.max_mcr_start_v2, m.mcr_delta_v2]
                            + (m.geometry_input if args.geometry else [])
                            for m in queue.queue
                        ]
                        chosen = queue.flush(lazy=lazy)
                        expected = [
                            [m.tag, *m.selected_squared, m.accel_t, m.cruise_t, m.decel_t]
                            for m in chosen
                        ]
                        retained = [m.tag for m in queue.queue]
                        lines.append(repr((scenario, event, lazy, before, expected, retained)))
                        records.append({
                            "scenario": scenario, "event": event, "path": path_index,
                            "acceleration": acceleration, "minimum_cruise_ratio": mcr,
                            "flush_interval": interval, "lazy": lazy, "input": before,
                            "selected": expected, "retained": retained,
                        })
                        event += 1

                    for tag, (x, y, z, speed) in enumerate(path):
                        endpoint = (x, y, z, 0.)
                        move = move_type(toolhead, origin, endpoint, speed)
                        move.tag = tag
                        move.geometry_input = [*move.axes_d[:3], min(speed, toolhead.max_velocity),
                                               acceleration, toolhead.junction_deviation, mcr]
                        original = move.set_junction

                        def record_junction(start: float, cruise: float, end: float,
                                            current: Any = move, method: Any = original) -> None:
                            current.selected_squared = [start, cruise, end]
                            method(start, cruise, end)

                        move.set_junction = record_junction
                        queue.add_move(move)
                        origin = endpoint
                        if (tag + 1) % interval == 0:
                            capture(True)
                    capture(False)
                    capture(False)  # empty drain is observable, too
                    scenario += 1
    output = Path("research/generated")
    artifact_name = "lookahead_geometry" if args.geometry else "lookahead_reference"
    fixture = write_artifact(output, artifact_name, "txt", ("\n".join(lines) + "\n").encode())
    report = {
        "author": "Carter Schonwald", "upstream_revision": REVISION,
        "upstream_source_sha3_256": hashlib.sha3_256(source.read_bytes()).hexdigest(),
        "generator_sha3_256": hashlib.sha3_256(Path(__file__).read_bytes()).hexdigest(),
        "fixture": str(fixture), "scenarios": scenario, "events": len(records),
        "input_columns": ["tag", "distance_mm", "acceleration_mm_s2", "max_start_v2", "max_cruise_v2",
                          "delta_v2", "max_mcr_start_v2", "mcr_delta_v2"]
                         + (["dx_mm", "dy_mm", "dz_mm", "speed_limit_mm_s", "acceleration_limit_mm_s2",
                             "junction_deviation_mm", "minimum_cruise_ratio"] if args.geometry else []),
        "selected_columns": ["tag", "start_v2", "cruise_v2", "end_v2", "accel_seconds", "cruise_seconds", "decel_seconds"],
        "scope": ("raw geometry and policy inputs, actual Move junction constraints and LookAheadQueue.flush decisions"
                  if args.geometry else "actual Move junction constraints and actual LookAheadQueue.flush decisions; constraint snapshots feed candidate"),
        "excluded": ["extra axes", "reactor scheduling", "MCU", "hardware"],
        "records": records,
    }
    evidence = write_artifact(output, artifact_name, "json", (json.dumps(report, indent=2) + "\n").encode())
    print(json.dumps({"fixture": str(fixture), "report": str(evidence),
                      "scenarios": scenario, "events": len(records)}, indent=2))


if __name__ == "__main__":
    main()
