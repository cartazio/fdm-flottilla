"""Capture pinned Klipper control-law and PWM-gate traces for Haskell witnesses.

Author: Carter Schonwald
This is upstream test tooling, not a dependency of the Haskell controller.
No hardware, printer runtime, or reactor is instantiated.
"""

from __future__ import annotations

import argparse
import hashlib
import importlib.util
import json
import random
from pathlib import Path
from typing import Any

from inventory import git, write_artifact

REVISION = "0cee841e31d701595b3e509a0b502f6e320f52a8"


class Settings:
    def __init__(self, values: dict[str, float]) -> None:
        self.values = values

    def getfloat(self, key: str, default: float = 0.0, **_bounds: float) -> float:
        return self.values.get(key, default)


class Sink:
    def __init__(self) -> None:
        self.values: list[tuple[float, float]] = []

    def set_pwm(self, time: float, value: float) -> None:
        self.values.append((time, value))


class ControlSink(Sink):
    def __init__(self, power: float, smooth: float) -> None:
        super().__init__()
        self.power, self.smooth = power, smooth

    def get_max_power(self) -> float:
        return self.power

    def get_smooth_time(self) -> float:
        return self.smooth


def cases() -> list[tuple[list[float], list[list[float]]]]:
    # Configuration: algorithm (0 PID, 1 relay), raw Kp/Ki/Kd, power,
    # derivative smoothing time, relay band, PWM scheduling delay.
    configurations = [
        [0., 25.5, 25.5, 25.5, 1., 1., 2., 0.3],
        [0., 10., 0., 100., 0.6, 2., 2., 0.2],
        [0., 0., 255., 0., 0.8, 0.5, 2., 0.3],
        [1., 0., 0., 0., 0.7, 1., 2., 0.3],
    ]
    fixed = [
        [0.25, 25., 30., 100.], [0.5, 26., 30., 100.],
        [1.5, 29., 30., 100.], [2., 31., 30., 100.],
        [3., 33., 30., 100.], [4., 28., 30., 100.],
        [4.25, 28., 0., 100.], [5., 27., 30., -1.],
        [6., 26., 30., 6.], [6.25, 26., 30., 6.],
        [10., 26., 30., 100.],
    ]
    result = [(cfg, fixed) for cfg in configurations]
    # A forced zero can itself be suppressed by the upstream change threshold.
    result.append(([0., 25.5, 0., 0., 1., 1., 2., 0.3], [
        [1., 29., 30., 100.], [2., 29.7, 30., 100.], [2.125, 29.7, 0., 100.],
    ]))
    rng = random.Random(20261104)
    for cfg in configurations:
        for _ in range(12):
            time = 0.
            samples: list[list[float]] = []
            temperature = 25.
            for _ in range(80):
                time += rng.choice([0.125, 0.25, 0.5, 1., 2.])
                temperature = max(5., min(100., temperature + rng.choice([-2., -0.25, 0., 0.5, 3.])))
                target = rng.choice([0., 25., 30., 50.])
                lease = rng.choice([-1., time, time - 0.125, time + 5.])
                samples.append([time, temperature, target, lease])
            result.append((cfg, samples))
    return result


def capture(module: Any, configuration: list[float], samples: list[list[float]]) -> list[list[float]]:
    algorithm, kp, ki, kd, power, smooth, band, delay = configuration
    control_sink = ControlSink(power, smooth)
    config = Settings({"pid_Kp": kp, "pid_Ki": ki, "pid_Kd": kd, "max_delta": band})
    control = (module.ControlPID if algorithm == 0 else module.ControlBangBang)(control_sink, config)
    # Execute the actual gate method, bypassing only hardware setup in __init__.
    gate = object.__new__(module.Heater)
    gate.next_pwm_time = gate.last_pwm_value = 0.
    gate.min_pwm_change = power * module.MIN_PWM_CHANGE_RATIO
    gate.pwm_delay = delay
    gate.mcu_pwm = Sink()
    rows: list[list[float]] = []
    for time, temperature, target, lease in samples:
        control.temperature_update(time, temperature, target)
        _, demand = control_sink.values[-1]
        gate.target_temp, gate.verify_mainthread_time = target, lease
        previous_count = len(gate.mcu_pwm.values)
        gate.set_pwm(time, demand)
        scheduled = (gate.mcu_pwm.values[-1] if len(gate.mcu_pwm.values) != previous_count else (-1., -1.))
        rows.append([time, temperature, target, lease, demand,
                     getattr(control, "prev_temp_deriv", 0.),
                     getattr(control, "prev_temp_integ", 0.),
                     float(getattr(control, "heating", False)),
                     gate.last_pwm_value, gate.next_pwm_time, *scheduled])
    return rows


def main() -> None:
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("upstream", type=Path)
    parser.add_argument("--output", type=Path, default=Path("research/generated"))
    args = parser.parse_args()
    root = args.upstream.resolve(strict=True)
    if git(root, "rev-parse", "HEAD") != REVISION or git(root, "status", "--porcelain", "--untracked-files=no"):
        raise SystemExit("A clean pinned upstream checkout is required")
    source = root / "klippy/extras/heaters.py"
    spec = importlib.util.spec_from_file_location("fleetholm_thermal_reference", source)
    if spec is None or spec.loader is None:
        raise SystemExit("Unable to load reference module")
    module = importlib.util.module_from_spec(spec)
    # Execute source without import cache writes in the reference checkout.
    exec(compile(source.read_bytes(), str(source), "exec"), module.__dict__)
    records = [{"configuration": cfg, "rows": capture(module, cfg, samples)} for cfg, samples in cases()]
    lines = ["# Author: Carter Schonwald", "# Pinned Klipper thermal observations; see accompanying JSON report."]
    for record in records:
        lines.append("case " + json.dumps(record["configuration"]))
        lines.extend(json.dumps(row) for row in record["rows"])
    fixture = write_artifact(args.output, "thermal_reference", "txt", ("\n".join(lines) + "\n").encode())
    report = {
        "author": "Carter Schonwald", "upstream_revision": REVISION,
        "upstream_source_sha3_256": hashlib.sha3_256(source.read_bytes()).hexdigest(),
        "generator_sha3_256": hashlib.sha3_256(Path(__file__).read_bytes()).hexdigest(),
        "fixture": str(fixture), "configuration_columns": ["algorithm_0_pid_1_relay", "raw_kp", "raw_ki", "raw_kd", "max_power", "smooth_time", "relay_band", "pwm_delay"],
        "row_columns": ["sample_time", "temperature", "target", "lease", "demand", "derivative", "integral", "heating", "last_pwm", "next_pwm", "emitted_time_or_minus_one", "emitted_pwm_or_minus_one"],
        "scope": "actual ControlPID/ControlBangBang transitions and Heater.set_pwm; mocked settings and output sink",
        "excluded": ["sensor conversion", "temperature smoothing", "heater verification", "reactor", "MCU behavior", "thermal plant dynamics"],
        "records": records,
    }
    artifact = write_artifact(args.output, "thermal_reference", "json", (json.dumps(report, indent=2) + "\n").encode())
    print(json.dumps({"fixture": str(fixture), "report": str(artifact), "cases": len(records),
                      "samples": sum(len(record["rows"]) for record in records)}, indent=2))


if __name__ == "__main__":
    main()
