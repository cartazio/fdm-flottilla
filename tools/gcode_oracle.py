"""Compare Fleetholm's frontend with pinned upstream Klipper command handlers.

Author: Carter Schonwald
Only the printer/runtime surroundings are mocked. Parsing, modal state and
G-code handlers are executed from upstream source, not copied into the oracle.
Motion is captured before kinematics, look-ahead, transforms and device IO.
"""

from __future__ import annotations

import argparse
import hashlib
import importlib.util
import json
import math
import random
import shlex
import subprocess
import sys
import threading
from collections.abc import Callable
from pathlib import Path
from types import ModuleType
from typing import Any

from inventory import git, write_artifact

REVISION = "0cee841e31d701595b3e509a0b502f6e320f52a8"


def load(name: str, path: Path) -> ModuleType:
    spec = importlib.util.spec_from_file_location(name, path)
    if spec is None or spec.loader is None:
        raise RuntimeError("Cannot load reference module")
    module = importlib.util.module_from_spec(spec)
    spec.loader.exec_module(module)
    return module


class Reactor:
    @staticmethod
    def mutex() -> Any:
        return threading.RLock()


class MotionSink:
    def __init__(self) -> None:
        self.position = [0.0, 0.0, 0.0, 0.0]
        self.moves: list[dict[str, Any]] = []

    def get_position(self) -> list[float]:
        return list(self.position)

    def move(self, position: list[float], speed: float) -> None:
        self.position = list(position)
        self.moves.append({"kind": "move", "target": list(position), "speed": speed})


class Printer:
    def __init__(self, error: type[Exception]) -> None:
        self.command_error = self.config_error = error
        self.objects: dict[str, Any] = {}
        self.events: dict[str, list[Callable[..., Any]]] = {}

    @staticmethod
    def get_start_args() -> dict[str, Any]:
        return {}

    @staticmethod
    def get_reactor() -> Reactor:
        return Reactor()

    @staticmethod
    def get_state_message() -> tuple[str, str]:
        return ("Printer is ready", "ready")

    def register_event_handler(self, name: str, callback: Callable[..., Any]) -> None:
        self.events.setdefault(name, []).append(callback)

    def send_event(self, name: str, *args: Any) -> None:
        for callback in self.events.get(name, []):
            callback(*args)

    def lookup_object(self, name: str, default: Any = None) -> Any:
        return self.objects.get(name, default)

    @staticmethod
    def invoke_shutdown(message: str) -> None:
        raise RuntimeError(message)


class Config:
    def __init__(self, printer: Printer) -> None:
        self.printer = printer

    def get_printer(self) -> Printer:
        return self.printer


def reference(gcode: ModuleType, move_module: ModuleType, source: str) -> list[dict[str, Any]]:
    printer = Printer(gcode.CommandError)
    dispatch = gcode.GCodeDispatch(printer)
    sink = MotionSink()
    printer.objects.update(gcode=dispatch, toolhead=sink)
    frontend = move_module.GCodeMove(Config(printer))
    dispatch._handle_ready()
    frontend._handle_ready()
    dispatch.run_script(source)
    state = {
        "kind": "state", "machine": frontend.last_position,
        "logical": frontend._get_gcode_position(), "base": frontend.base_position,
        "homing": frontend.homing_position,
        "absolute": frontend.absolute_coord,
        "absolute_extrusion": frontend.allow_absolute_extrude,
        "speed": frontend.speed, "feed_override": frontend.speed_factor * 60.0,
        "extrusion_override": frontend.extrude_factor,
    }
    return [*sink.moves, state]


def close(actual: Any, expected: Any) -> bool:
    if isinstance(actual, dict) and isinstance(expected, dict):
        return actual.keys() == expected.keys() and all(close(actual[k], expected[k]) for k in actual)
    if isinstance(actual, list) and isinstance(expected, list):
        return len(actual) == len(expected) and all(close(a, b) for a, b in zip(actual, expected))
    if isinstance(actual, bool) or isinstance(expected, bool):
        return type(actual) is type(expected) and actual == expected
    if isinstance(actual, (int, float)) and isinstance(expected, (int, float)):
        return math.isclose(actual, expected, rel_tol=1e-12, abs_tol=1e-10)
    return actual == expected


def fixtures() -> list[str]:
    fixed = [
        "", "G1X10Y20F600\nG91\nG1X-2E1\nG90\nG1X0E2",
        "G91\nM82\nG1E1\nG1E1\nG90\nM83\nG1E1\nG1E1",
        "G1X10E5\nG92X0E0\nG1X2E2\nG92\nG1X1E1",
        "G1X10E10F600\nM220S50\nM221S200\nG1X20E11",
        "N7 G1X+.5Y1.Z-0.25F60*42\r\n",
        "G1X1X2\nG1Q3\nG1F1200\nG21 ; no-op",
        "g0 x-10 y.5 f60\ng92x100\ng1x101",
        "G1X10E5F600\nSAVE_GCODE_STATE NAME=\"Two words\"\nG91\nG1X2E1\nRESTORE_GCODE_STATE NAME='Two words'\nG1X20E7",
        "G1X10E5F600\nSAVE_GCODE_STATE\nG91\nG1X2E1\nRESTORE_GCODE_STATE MOVE=1 MOVE_SPEED=5\nG1X11E6",
        "G1X10E5\nSET_GCODE_OFFSET X=2 E=1\nG1X0E0\nSET_GCODE_OFFSET X_ADJUST=3 E_ADJUST=-1 MOVE=1 MOVE_SPEED=7",
        "SET_GCODE_OFFSET X=4 X_ADJUST=ignored\nG1X0",
        "SAVE_GCODE_STATE NAME=pre\" two \"post # comment\nG1X5\nRESTORE_GCODE_STATE NAME='pre two post' MOVE=1",
        "N1 SAVE_GCODE_STATE NAME=Case*42\nN2 RESTORE_GCODE_STATE NAME=Case*43",
        "SAVE_GCODE_STATE NAME=First NAME=Second\nRESTORE_GCODE_STATE NAME=Second",
        "SET_GCODE_OFFSET X=1e-3\nG1X0",
        "SAVE_GCODE_STATE\nRESTORE_GCODE_STATE MOVE=0 MOVE_SPEED=ignored",
    ]
    for name in ["", "Two words", "semi;hash#inside", "slash\\q", "single'quote", 'double"quote', "a=b=c", "Case"]:
        quoted = shlex.quote(name)
        fixed.append("SAVE_GCODE_STATE NAME={}\nG1X5\nRESTORE_GCODE_STATE NAME={} MOVE=1".format(quoted, quoted))
    rng = random.Random(20261104)
    for _ in range(160):
        lines: list[str] = []
        for _ in range(24):
            choice = rng.randrange(9)
            if choice == 0:
                line = rng.choice(["G90", "G91", "M82", "M83", "G21"])
            elif choice == 1:
                line = "G92"
            elif choice == 2:
                line = "G92X{}E{}".format(rng.randrange(-20, 21), rng.randrange(-5, 6))
            elif choice == 3:
                line = "M220S{}".format(rng.choice([25, 50, 100, 150, 200]))
            elif choice == 4:
                line = "M221S{}".format(rng.choice([50, 100, 200]))
            else:
                line = "G{}X{}Y{}Z{}E{}F{}".format(
                    rng.randrange(2), rng.randrange(-50, 51), rng.randrange(-50, 51),
                    rng.randrange(-5, 6), rng.randrange(-10, 11), rng.choice([60, 300, 600, 1200]))
            lines.append(line)
        fixed.append("\n".join(lines))
    for _ in range(120):
        lines = ["SAVE_GCODE_STATE NAME=s{}".format(i) for i in range(3)]
        for _ in range(30):
            choice = rng.randrange(8)
            if choice == 0:
                line = "SAVE_GCODE_STATE NAME=s{}".format(rng.randrange(3))
            elif choice == 1:
                line = "RESTORE_GCODE_STATE NAME=s{} MOVE={} MOVE_SPEED={}".format(
                    rng.randrange(3), rng.randrange(2), rng.choice([5, 10, 25]))
            elif choice == 2:
                line = "SET_GCODE_OFFSET X={} E={} MOVE={}".format(
                    rng.randrange(-5, 6), rng.randrange(-3, 4), rng.randrange(2))
            elif choice == 3:
                line = "SET_GCODE_OFFSET X_ADJUST={} Z_ADJUST={} MOVE={} MOVE_SPEED=3".format(
                    rng.randrange(-3, 4), rng.randrange(-2, 3), rng.randrange(2))
            elif choice == 4:
                line = rng.choice(["G90", "G91", "M82", "M83", "M220S50", "M221S200"])
            elif choice == 5:
                line = "G92X{}E{}".format(rng.randrange(-10, 11), rng.randrange(-5, 6))
            else:
                line = "G1X{}E{}F{}".format(rng.randrange(-30, 31), rng.randrange(-5, 6), rng.choice([60, 300, 600]))
            lines.append(line)
        fixed.append("\n".join(lines))
    return fixed


def client_checks(executable: str) -> list[dict[str, Any]]:
    cases = [
        ("accumulated-errors", "G1X--1Y1.2.3F0", [], 3, [0, 0, 0, 0]),
        ("stop-at-error", "G1X10\nG1X20F-1\nG1X30", [], 1, [10, 0, 0, 0]),
        ("recover-from-error", "G1X10\nG1X20F-1\nG1X30", ["--keep-going"], 1, [30, 0, 0, 0]),
        ("warning-and-error", "G1X--1Q3", [], 1, [0, 0, 0, 0]),
        ("explicit-dialect", "G20", [], 0, [0, 0, 0, 0]),
    ]
    records: list[dict[str, Any]] = []
    for name, source, arguments, numeric_errors, final_position in cases:
        process = subprocess.run([executable, "klipper", *arguments], input=source,
                                 capture_output=True, text=True, check=False)
        output = [json.loads(line) for line in process.stdout.splitlines()]
        passed = (process.returncode == 1 and output[-1]["machine"] == final_position
                  and process.stderr.count("[invalid-number]") == numeric_errors)
        if name == "warning-and-error":
            passed = passed and "[unused-word]" in process.stderr
        if name == "explicit-dialect":
            passed = passed and "[unsupported-units]" in process.stderr
        records.append({"name": name, "input": source, "arguments": arguments,
                        "passed": passed, "output": output, "stderr": process.stderr})
    return records


def main() -> None:
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("upstream", type=Path)
    parser.add_argument("--output", type=Path, default=Path("research/generated"))
    args = parser.parse_args()
    root = Path(args.upstream).resolve(strict=True)
    if git(root, "rev-parse", "HEAD") != REVISION or git(root, "status", "--porcelain", "--untracked-files=no"):
        raise SystemExit("Oracle requires the clean pinned reference revision")
    sys.dont_write_bytecode = True
    gcode = load("fleetholm_reference_gcode", root / "klippy/gcode.py")
    moves = load("fleetholm_reference_moves", root / "klippy/extras/gcode_move.py")
    executable = subprocess.check_output(["cabal", "list-bin", "exe:fleetholm", "--offline"], text=True).strip()
    records: list[dict[str, Any]] = []
    for number, source in enumerate(fixtures()):
        expected = reference(gcode, moves, source)
        process = subprocess.run(
            [executable, "klipper"], input=source, capture_output=True, text=True, check=False)
        actual = [json.loads(line) for line in process.stdout.splitlines()]
        passed = process.returncode == 0 and close(actual, expected)
        records.append({"case": number, "input": source, "passed": passed,
                        "expected": expected, "actual": actual, "stderr": process.stderr})
    failures = [record["case"] for record in records if not record["passed"]]
    checks = client_checks(executable)
    client_failures = [record["name"] for record in checks if not record["passed"]]
    report = {
        "author": "Carter Schonwald", "upstream_revision": REVISION,
        "executable": executable, "cases": len(records), "failures": failures,
        "executable_sha3_256": hashlib.sha3_256(Path(executable).read_bytes()).hexdigest(),
        "candidate_source_sha3_256": {
            str(path.as_posix()): hashlib.sha3_256(path.read_bytes()).hexdigest()
            for path in sorted([
                *Path("src").rglob("*.hs"), *Path("app").rglob("*.hs"),
                *Path("test/frontend").rglob("*.hs"), Path(__file__).relative_to(Path.cwd()),
                Path("functional-print-controller-fleetholm.cabal"),
            ])
        },
        "comparison": {"relative_tolerance": 1e-12, "absolute_tolerance": 1e-10},
        "scope": "accepted traditional and extended modal command sequences; motion requests and final frontend state including homing offset",
        "excluded": ["planner", "kinematics", "device execution", "macros", "failure-state compatibility"],
        "records": records,
        "candidate_behavior_checks": checks,
        "candidate_behavior_failures": client_failures,
    }
    artifact = write_artifact(Path(args.output), "gcode_differential", "json",
                              (json.dumps(report, indent=2) + "\n").encode())
    print(json.dumps({"cases": len(records), "failures": failures,
                      "client_checks": len(checks), "client_failures": client_failures,
                      "artifact": str(artifact)}, indent=2))
    if failures or client_failures:
        raise SystemExit(1)


if __name__ == "__main__":
    main()
