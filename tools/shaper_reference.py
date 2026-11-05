"""Capture actual native input-shaper/Cartesian/CoreXY calculations.

Author: Carter Schonwald
Preset impulses come from selected actual upstream Python definitions. The
Haskell candidate is tested on those inputs, not claimed to implement tuning.
"""

from __future__ import annotations

import argparse
import ast
import hashlib
import itertools
import json
import math
import operator
import subprocess
import time
from fractions import Fraction
from pathlib import Path
from types import SimpleNamespace
from typing import Any

from inventory import git, write_artifact

REVISION = "0cee841e31d701595b3e509a0b502f6e320f52a8"


def definitions(path: Path, names: set[str], namespace: dict[str, Any]) -> dict[str, Any]:
    tree = ast.parse(path.read_bytes(), filename=str(path))
    selected = [node for node in tree.body if isinstance(node, (ast.FunctionDef, ast.ClassDef)) and node.name in names]
    if {node.name for node in selected} != names:
        raise ValueError("Upstream definition inventory changed")
    body: list[ast.stmt] = [node for node in selected]
    exec(compile(ast.Module(body=body, type_ignores=[]), str(path), "exec"), namespace)
    return namespace


def pair(value: Fraction) -> tuple[int, int]:
    return value.numerator, value.denominator


def digest(path: Path) -> str:
    return hashlib.sha3_256(path.read_bytes()).hexdigest()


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
    harness = Path("tools/shaper_oracle.c").resolve(strict=True)
    flags = ["-std=gnu11", "-Wall", "-Wextra", "-Wno-unused-parameter", "-Wno-unknown-attributes", "-Werror", "-I", str(support)]
    subprocess.run([str(compiler), *flags, "-fsyntax-only", str(harness)], check=True)
    build = Path("dist-newstyle/shaper-reference").resolve()
    build.mkdir(parents=True, exist_ok=True)
    executable = build / ("shaper_oracle_" + str(time.time_ns()) + ".exe")
    subprocess.run([str(compiler), *flags, "-O2", str(harness), "-o", str(executable)], check=True)
    math_names = {"mat_transp", "mat_mat_mul", "mat_mul_transp", "gaussian_solve", "pseudo_inverse"}
    math_namespace = definitions(root / "klippy/mathutil.py", math_names, {"operator": operator})
    shaper_names = {"get_zv_shaper", "get_zvd_shaper", "get_mzv_coeffs", "get_mzv_shaper", "get_ei_shaper",
                    "_get_shaper_from_expansion_coeffs", "get_2hump_ei_shaper", "get_3hump_ei_shaper", "ShaperError"}
    namespace = definitions(root / "klippy/extras/shaper_defs.py", shaper_names,
                            {"math": math, "SHAPER_VIBRATION_REDUCTION": 20.,
                             "mathutil": SimpleNamespace(**{name: math_namespace[name] for name in math_names})})
    presets: list[tuple[str, list[tuple[Fraction, Fraction]]]] = [("disabled", []),
        ("asymmetric", [(Fraction(0), Fraction(1)), (Fraction(".02"), Fraction(2))]),
        ("signed", [(Fraction(0), Fraction(1)), (Fraction(".01"), Fraction("-.25")), (Fraction(".02"), Fraction(1))])]
    for name, (frequency, damping) in itertools.product(
            ["zv", "zvd", "mzv", "ei", "2hump_ei", "3hump_ei"], [(60., 0.), (60., .1), (100., .2)]):
        weights, delays = namespace["get_" + name + "_shaper"](frequency, damping)
        presets.append(("{}-{}-{}".format(name, frequency, damping),
                        [(Fraction(t), Fraction(a)) for t, a in zip(delays, weights, strict=True)]))
    # Exact trajectory recipes; the second deliberately changes direction at a
    # phase boundary to exercise the kernel, not machine/planner admissibility.
    recipes = [
        [(".05", "0", "1000", (".6", ".8", "0")), (".1", "50", "0", (".6", ".8", "0")),
         (".05", "50", "-1000", (".6", ".8", "0"))],
        [(".04", "0", "500", ("1", "0", "0")), (".03", "20", "0", ("0", "1", "0")),
         (".02", "0", "0", ("0", "0", "0")), (".04", "20", "-500", ("0", "0", "1"))],
    ]
    lines = ["# Author: Carter Schonwald", "# Actual native shaper wrapper + Cartesian/CoreXY position/support observations"]
    records = []
    positions = 0
    support_values = 0
    for (label, pulses), layout, (recipe_index, recipe) in itertools.product(presets, range(3), enumerate(recipes)):
        axes = [pulses, pulses, pulses] if layout == 0 else [pulses, [], pulses] if layout == 1 else [[], pulses, presets[1][1]]
        origin = tuple(map(Fraction, [0, 0, 0] if recipe_index == 0 else [100, 70, 3]))
        pieces = [(Fraction(d), Fraction(v), Fraction(a), tuple(map(Fraction, xyz))) for d, v, a, xyz in recipe]
        end = sum((p[0] for p in pieces), Fraction(0))
        times = {Fraction("-.05"), Fraction("-.01"), Fraction(0), end, end+Fraction(".01"), end+Fraction(".05")}
        cursor = Fraction(0)
        for duration, *_ in pieces:
            times.update([cursor-Fraction(".003"), cursor, cursor+Fraction(".003"), cursor+duration/2])
            cursor += duration
        times = sorted(times)
        stdin = ["{} {} {} {} {}".format(len(pieces), len(times), *map(float, origin))]
        for axis in axes:
            stdin.append(str(len(axis)))
            stdin.extend("{} {}".format(float(t), float(a)) for t, a in axis)
        stdin.extend("{} {} {} {} {} {}".format(float(d), float(v), float(a), *map(float, xyz)) for d, v, a, xyz in pieces)
        stdin.extend(str(float(t)) for t in times)
        result = subprocess.run([str(executable)], input="\n".join(stdin)+"\n", text=True, capture_output=True, check=True)
        if result.stderr:
            raise RuntimeError(result.stderr)
        rows = [[float(x) for x in line.split()] for line in result.stdout.splitlines()]
        if len(rows) != 5+len(times) or any(len(row) != 2 for row in rows[:5]) or any(len(row) != 5 for row in rows[5:]):
            raise ValueError("Unexpected native observation shape")
        support_rows = [tuple(row) for row in rows[:5]]
        observations = list(zip(map(pair, times), rows[5:], strict=True))
        encoded_axes = [[(pair(t), pair(a)) for t, a in axis] for axis in axes]
        encoded_pieces = [(pair(d), pair(v), pair(a), tuple(map(pair, xyz))) for d, v, a, xyz in pieces]
        record = (encoded_axes, tuple(map(pair, origin)), encoded_pieces, support_rows, observations)
        lines.append(repr(record))
        records.append({"preset": label, "layout": layout, "recipe": recipe_index, "record": record})
        positions += 5*len(times)
        support_values += 10
    output = Path("research/generated")
    fixture = write_artifact(output, "shaper_reference", "txt", ("\n".join(lines)+"\n").encode())
    sources = sorted(support.glob("*.h")) + [support / name for name in ["trapq.c", "kin_shaper.c", "kin_cartesian.c", "kin_corexy.c"]]
    sources += [root / "klippy/mathutil.py", root / "klippy/extras/shaper_defs.py"]
    report = {
        "author": "Carter Schonwald", "upstream_revision": REVISION,
        "source_sha3_256": {str(p.relative_to(root)): digest(p) for p in sources},
        "harness_sha3_256": digest(harness), "generator_sha3_256": digest(Path(__file__)),
        "compiler": str(compiler), "compiler_version": subprocess.check_output([str(compiler), "--version"], text=True),
        "compiler_sha3_256": digest(compiler), "flags": flags+["-O2"],
        "executable": str(executable), "executable_sha3_256": digest(executable),
        "extracted_definitions": {"mathutil": sorted(math_names), "shaper_defs": sorted(shaper_names)},
        "scope": "native shaper initialization, axis selection, Cartesian/CoreXY callbacks and declared support",
        "excluded": ["Haskell preset synthesis", "calibration", "live changes", "queue ownership", "step generation", "MCU", "hardware"],
        "fixture": str(fixture), "records": records,
    }
    evidence = write_artifact(output, "shaper_reference", "json", (json.dumps(report, indent=2)+"\n").encode())
    print(json.dumps({"fixture": str(fixture), "report": str(evidence), "scenarios": len(records),
                      "positions": positions, "support_values": support_values}, indent=2))


if __name__ == "__main__":
    main()
