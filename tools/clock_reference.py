"""Capture pinned host clock conversions and both counter-lifting paths.

Author: Carter Schonwald
Clock estimates are supplied inputs. This does not run polling, regression,
secondary recalibration or device traffic.
"""

from __future__ import annotations

import argparse
import ast
import hashlib
import itertools
import json
import logging
import math
from fractions import Fraction
from pathlib import Path
from typing import Any

from inventory import git, write_artifact

REVISION = "0cee841e31d701595b3e509a0b502f6e320f52a8"


def pair(value: float) -> tuple[int, int]:
    return Fraction(value).as_integer_ratio()


def main() -> None:
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("upstream", type=Path)
    args = parser.parse_args()
    root = args.upstream.resolve(strict=True)
    if git(root, "rev-parse", "HEAD") != REVISION or git(root, "status", "--porcelain", "--untracked-files=no"):
        raise SystemExit("A clean pinned upstream checkout is required")
    source = root / "klippy/clocksync.py"
    tree = ast.parse(source.read_bytes(), filename=str(source))
    body: list[ast.stmt] = [node for node in tree.body if isinstance(node, ast.ClassDef)
                            and node.name in {"ClockSync", "SecondarySync"}]
    if len(body) != 2:
        raise ValueError("Clock class inventory changed")
    namespace: dict[str, Any] = {"math": math, "logging": logging}
    exec(compile(ast.Module(body=body, type_ignores=[]), str(source), "exec"), namespace)
    base = namespace["ClockSync"]
    secondary = namespace["SecondarySync"]
    lines = ["# Author: Carter Schonwald", "# Actual pinned conversion methods; supplied clock estimates, no regression"]
    records = []
    counts = {"Wrap": 0, "Host": 0, "Primary": 0, "Secondary": 0}

    def emit(kind: str, record: object) -> None:
        lines.append(kind + " " + repr(record))
        records.append({"kind": kind, "record": record})
        counts[kind] += 1

    modulus = 1 << 32
    for reference, delta in itertools.product(
            [modulus-5, modulus+7, 2*modulus+100, 50*modulus+1000],
            [-modulus//2-1, -modulus//2, -100, -1, 0, 1, 100, modulus//2-1, modulus//2, modulus-1]):
        low = (reference+delta) % modulus
        obj = object.__new__(base)
        obj.last_clock = reference
        near = obj.clock32_to_clock64(low)
        # Unknown send time follows the actual method's early return *after*
        # ordered extension, without invoking regression or serialqueue effects.
        obj._handle_clock({"clock": low, "#sent_time": 0., "#receive_time": 0.})
        emit("Wrap", (reference, low, obj.last_clock, near))
    for nominal, uptime, drift, delta in itertools.product(
            [12000000., 16000000., 72000000., 168000000.], [60., 3600., 21600.],
            [-.00005, 0., .00005], [-.2, 0., .001, .4, 1.5]):
        obj = object.__new__(base)
        obj.mcu_freq = nominal
        sample = uptime+123.25
        anchor = nominal*uptime
        frequency = nominal*(1.+drift)
        obj.clock_est = (sample, anchor, frequency)
        event = sample+delta
        request = int(anchor+frequency*.125)+7
        emit("Host", ((pair(sample), pair(anchor), pair(frequency)), pair(event), obj.get_clock(event),
                      request, obj.estimate_clock_systime(request)))
    for nominal, uptime, delta in itertools.product(
            [12000000., 16000000., 72000000., 168000000.], [60., 3600., 21600.], [-.2, 0., .001, .4, 1.5]):
        obj = object.__new__(base)
        obj.mcu_freq = nominal
        print_time = uptime+delta
        request = int(nominal*uptime)+7
        emit("Primary", (pair(0.), pair(nominal), pair(print_time), obj.print_time_to_clock(print_time),
                         request, obj.clock_to_print_time(request)))
        other = object.__new__(secondary)
        offset = 17.125
        adjusted_frequency = nominal*1.00003
        other.clock_adj = (offset, adjusted_frequency)
        emit("Secondary", (pair(offset), pair(adjusted_frequency), pair(print_time),
                           other.print_time_to_clock(print_time), request, other.clock_to_print_time(request)))
    output = Path("research/generated")
    fixture = write_artifact(output, "clock_reference", "txt", ("\n".join(lines)+"\n").encode())
    report = {
        "author": "Carter Schonwald", "upstream_revision": REVISION,
        "source": str(source.relative_to(root)), "source_sha3_256": hashlib.sha3_256(source.read_bytes()).hexdigest(),
        "generator_sha3_256": hashlib.sha3_256(Path(__file__).read_bytes()).hexdigest(),
        "scope": ["ordered _handle_clock extension before unknown-send-time return", "clock32_to_clock64",
                  "get_clock", "estimate_clock_systime", "primary/secondary print_time_to_clock and clock_to_print_time"],
        "excluded": ["clock estimator", "outlier filter", "RTT policy", "secondary recalibration", "clock queries", "transport", "devices"],
        "counts": counts, "fixture": str(fixture), "records": records,
    }
    evidence = write_artifact(output, "clock_reference", "json", (json.dumps(report, indent=2)+"\n").encode())
    print(json.dumps({"fixture": str(fixture), "report": str(evidence), "counts": counts}, indent=2))


if __name__ == "__main__":
    main()
