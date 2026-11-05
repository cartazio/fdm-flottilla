"""One-time, checked migration from the candidate catch-all to Cabal sublibraries.

Author: Carter Schonwald
Historical generated evidence is never rewritten. Run without --apply to inspect.
"""

from __future__ import annotations

import argparse
import re
import subprocess
from pathlib import Path

GROUPS: dict[str, dict[str, str]] = {
    "core": {name: name for name in ["Mechanics", "Clock", "Vector", "Polynomial"]},
    "motion": {
        **{name: "Motion." + name for name in [
            "Compile", "Envelope", "Extrusion", "Junction", "Machine", "Path", "Steps",
            "Pulse", "Compression", "Trajectory", "Window", "InputShaper", "ShapedPath",
        ]},
        "Motion": "Motion.Prepare", "MotionAudit": "Motion.Audit", "MotionPolicy": "Motion.Policy",
        "PressureAdvance": "Motion.Pressure.Advance", "PressurePath": "Motion.Pressure.Path",
        "PressureAudit": "Motion.Pressure.Audit",
    },
    "backend": {name: "Backend.Klipper." + name for name in ["Wire", "StepperCommand"]},
    "runtime": {name: "Runtime." + name for name in [
        "ClockBounds", "History", "Delivery", "Dispatch", "Transmission", "Reliable", "Stream",
        "RoundTrip", "Replay", "Retry", "Link", "Internal.SlotPool", "Thermal.Types",
        "Thermal.Control", "Thermal.Output",
    ]},
    "reference": {name: "Reference." + name for name in [
        "Braking", "Lookahead", "Command", "Diagnostic", "Retaining", "Transactional", "Composition",
    ]},
}


def package(groups: dict[str, list[str]], frontend: list[str]) -> str:
    name = "functional-print-controller-fleetholm"
    deps = {
        "core": ["text >=2.1 && <2.2", "containers >=0.8 && <0.9"],
        "frontend": [name, "text >=2.1 && <2.2", "containers >=0.8 && <0.9", "transformers >=0.6 && <0.7"],
        "motion": [name, "containers >=0.8 && <0.9", "transformers >=0.6 && <0.7"],
        "backend": [name, name + ":motion", "bytestring >=0.12 && <0.13"],
        "runtime": [name, name + ":backend", "containers >=0.8 && <0.9", "bytestring >=0.12 && <0.13", "transformers >=0.6 && <0.7"],
        "reference": [name, "array >=0.5 && <0.6", "containers >=0.8 && <0.9", "transformers >=0.6 && <0.7"],
    }
    header = '''cabal-version: 3.0
name: functional-print-controller-fleetholm
version: 0.1.0.0
synopsis: Haskell host controller for 3D printing
description: Experimental embeddable host compiler and runtime libraries.
license: NONE
author: Carter Schonwald
maintainer: carter.schonwald@gmail.com
category: Hardware
build-type: Simple
extra-doc-files: README.md CHANGELOG.md docs/*.md
extra-source-files: examples/*.gcode tools/*.py tools/*.c pyproject.toml
                    research/generated/*.txt research/proofs/*.smt2 test/compile-fail/*.hs

common defaults
    default-language: GHC2024
    ghc-options: -Wall
    build-depends: base >=4.22 && <4.23
'''
    blocks = [header]
    for group in ["core", "frontend", "motion", "backend", "runtime", "reference"]:
        modules = frontend if group == "frontend" else groups[group]
        private = [m for m in modules if ".Internal." in m or m.endswith(("GCode.Syntax", "GCode.Decode", "GCode.Interpret"))]
        public = [m for m in modules if m not in private]
        root = "reference" if group == "reference" else "src/" + group
        blocks.append("\n".join([
            "\nlibrary" + ("" if group == "core" else " " + group),
            "    import: defaults", "    hs-source-dirs: " + root,
            "    exposed-modules: " + "\n                     ".join(sorted(public)),
            *( ["    other-modules: " + " ".join(sorted(private))] if private else []),
            "    build-depends: " + ",\n                   ".join(deps[group]),
        ]))
    blocks.append("\n".join([
        "\nexecutable fleetholm", "    import: defaults", "    hs-source-dirs: app/fleetholm",
        "    main-is: Main.hs", "    build-depends: " + name + ", " + name + ":frontend, text >=2.1 && <2.2",
    ]))
    tests = {
        "gcode": ("frontend", ["Extended", "Prepared"], [name, name + ":frontend", "text >=2.1 && <2.2"]),
        "laws": ("unit", sorted(p.stem for p in Path("tests").glob("*.hs") if p.stem != "Main"),
                 [name] + [name + ":" + g for g in ["frontend", "motion", "backend", "runtime", "reference"]]
                 + ["process >=1.6 && <1.7", "text >=2.1 && <2.2", "bytestring >=0.12 && <0.13"]),
        "numerics": ("numerics", ["BrakingProbe"], [name, name + ":reference"]),
    }
    for component, (directory, modules, dependencies) in tests.items():
        blocks.append("\n".join([
            "\ntest-suite " + component, "    import: defaults", "    type: exitcode-stdio-1.0",
            "    hs-source-dirs: test/" + directory, "    main-is: Main.hs",
            "    other-modules: " + " ".join(modules),
            "    build-depends: " + ",\n                   ".join(dependencies),
        ]))
    return "\n".join(blocks) + "\n"


def main() -> None:
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("--apply", action="store_true")
    args = parser.parse_args()
    root = Path.cwd().resolve()
    tracked = subprocess.check_output(["git", "ls-files"], text=True).splitlines()
    moves: dict[str, str] = {}
    modules: dict[str, str] = {}
    grouped: dict[str, list[str]] = {}
    for group, names in GROUPS.items():
        grouped[group] = []
        for old, new in names.items():
            old_name, new_name = "Candidate." + old, "Fleetholm." + new
            origin = "experiments/" + old_name.replace(".", "/") + ".hs"
            destination = ("reference/" if group == "reference" else "src/" + group + "/") + new_name.replace(".", "/") + ".hs"
            moves[origin] = destination
            modules[old_name] = new_name
            grouped[group].append(new_name)
    expected = {p for p in tracked if p.startswith("experiments/") and p.endswith(".hs")}
    if expected != set(moves):
        raise SystemExit("Module inventory differs from the reviewed migration")
    frontend: list[str] = []
    for path in tracked:
        if path.startswith("src/") and path.endswith(".hs"):
            group = "frontend" if "/GCode/" in path else "core"
            moves[path] = "src/" + group + "/" + path.removeprefix("src/")
            module = path.removeprefix("src/").removesuffix(".hs").replace("/", ".")
            (frontend if group == "frontend" else grouped["core"]).append(module)
        for old, new in [("tests/compile-fail/", "test/compile-fail/"), ("tests/", "test/unit/"),
                         ("tests-gcode/", "test/frontend/"), ("tests-numerics/", "test/numerics/"), ("app/", "app/fleetholm/")]:
            if path.startswith(old):
                moves[path] = new + path.removeprefix(old)
                break
    moves["README.md"] = "docs/reference-notes.md"
    if len(set(moves.values())) != len(moves):
        raise SystemExit("Duplicate destination")
    for old, new in moves.items():
        source, target = (root / old).resolve(), (root / new).resolve()
        if not source.is_relative_to(root) or not target.is_relative_to(root):
            raise SystemExit("Path leaves repository")
        if not source.is_file() or target.exists():
            raise SystemExit("Missing source or occupied destination: " + str(source) + " -> " + str(target))
    print("Verified " + str(len(moves)) + " source/destination pairs within " + str(root))
    if not args.apply:
        return
    cabal = package(grouped, frontend)
    pattern = re.compile(r"\b(?:" + "|".join(re.escape(m) for m in sorted(modules, key=len, reverse=True)) + r")\b")
    for name in tracked:
        path = root / name
        if name.startswith(("research/generated/", "artifacts/")) or path.suffix not in {".hs", ".py", ".md"}:
            continue
        text = path.read_text(encoding="utf-8")
        text = pattern.sub(lambda match: modules[match.group()], text)
        for old, new in sorted(moves.items(), key=lambda entry: len(entry[0]), reverse=True):
            if old != "README.md":
                text = text.replace(old, new)
        text = text.replace('"-iexperiments","-isrc"', '"-isrc/core","-isrc/frontend","-isrc/motion","-isrc/backend","-isrc/runtime","-ireference"')
        text = text.replace('"-iexperiments"', '"-isrc/core","-isrc/frontend","-isrc/motion","-isrc/backend","-isrc/runtime","-ireference"')
        text = text.replace('"tests/compile-fail/"', '"test/compile-fail/"')
        text = text.replace('Path("tests-numerics")', 'Path("test/numerics")').replace('Path("tests-gcode")', 'Path("test/frontend")')
        text = text.replace('["src", "experiments", "tests", "tests-gcode", "tests-numerics"]', '["src", "reference", "test"]')
        if text != path.read_text(encoding="utf-8"):
            path.write_text(text, encoding="utf-8", newline="\n")
    for old, new in moves.items():
        target = root / new
        target.parent.mkdir(parents=True, exist_ok=True)
        (root / old).rename(target)
    (root / "functional-print-controller-fleetholm.cabal").write_text(cabal, encoding="utf-8", newline="\n")
    print("Moved " + str(len(moves)) + " files; historical evidence unchanged")


if __name__ == "__main__":
    main()
