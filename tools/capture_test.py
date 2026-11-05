"""Archive a built native Cabal test component with current source provenance.

Author: Carter Schonwald
Build the selected component before capture. The archive records what the test
actually reports; a successful exit does not broaden its claims.
"""

from __future__ import annotations

import argparse
import hashlib
import json
import re
import subprocess
from pathlib import Path

from inventory import git, write_artifact


def digest(path: Path) -> str:
    return hashlib.sha3_256(path.read_bytes()).hexdigest()


def main() -> None:
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("component")
    args = parser.parse_args()
    if not re.fullmatch(r"[a-z][a-z0-9-]*", args.component):
        raise SystemExit("Expected a Cabal test component name")
    root = Path.cwd().resolve()
    executable = Path(subprocess.check_output(
        ["cabal", "list-bin", "test:" + args.component, "--offline"], text=True
    ).strip()).resolve(strict=True)
    if not executable.is_relative_to(root / "dist-newstyle"):
        raise SystemExit("Test executable is outside this checkout's build directory")
    result = subprocess.run([str(executable)], capture_output=True, text=True, check=False)
    output = write_artifact(
        Path("research/generated"), args.component + "_test", "txt", result.stdout.encode()
    )
    sources = [Path("functional-print-controller-fleetholm.cabal"), Path(__file__).relative_to(root)]
    for directory in ["src", "experiments", "tests", "tests-gcode", "tests-numerics"]:
        sources.extend(Path(directory).rglob("*.hs"))
    fixtures = sorted({
        path for pattern in ["*_reference_*.txt", "lookahead_geometry_*.txt"]
        for path in Path("research/generated").glob(pattern)
    })
    record = {
        "author": "Carter Schonwald", "component": args.component,
        "base_commit": git(root, "rev-parse", "HEAD"),
        "source_sha3_256": {str(path.as_posix()): digest(path) for path in sorted(sources)},
        "reference_fixture_sha3_256": {str(path.as_posix()): digest(path) for path in fixtures},
        "example_input_sha3_256": {str(path.as_posix()): digest(path) for path in sorted(Path("examples").glob("*.gcode"))},
        "compiler": subprocess.check_output(["ghc", "--numeric-version"], text=True).strip(),
        "executable": str(executable), "executable_sha3_256": digest(executable),
        "returncode": result.returncode, "stderr": result.stderr,
        "output": str(output), "output_sha3_256": digest(output),
    }
    evidence = write_artifact(
        Path("research/generated"), args.component + "_test", "json",
        (json.dumps(record, indent=2) + "\n").encode(),
    )
    print(json.dumps({"returncode": result.returncode, "output": str(output), "evidence": str(evidence)}, indent=2))
    if result.returncode:
        raise SystemExit(result.returncode)


if __name__ == "__main__":
    main()
