"""Archive the Haskell braking probe and solver result with source provenance.

Author: Carter Schonwald
This runner captures native executables; all numerical calculations are Haskell.
"""

from __future__ import annotations

import argparse
import hashlib
import json
import subprocess
from pathlib import Path

from inventory import git, write_artifact

REVISION = "0cee841e31d701595b3e509a0b502f6e320f52a8"


def digest(path: Path) -> str:
    return hashlib.sha3_256(path.read_bytes()).hexdigest()


def main() -> None:
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("upstream", type=Path)
    parser.add_argument("--solver", type=Path, required=True)
    args = parser.parse_args()
    upstream = args.upstream.resolve(strict=True)
    solver = args.solver.resolve(strict=True)
    root = Path.cwd().resolve()
    if git(upstream, "rev-parse", "HEAD") != REVISION or git(
        upstream, "status", "--porcelain", "--untracked-files=no"
    ):
        raise SystemExit("Physical reference requires the clean pinned upstream checkout")
    executable = Path(subprocess.check_output(
        ["cabal", "list-bin", "test:numerics", "--offline"], text=True
    ).strip()).resolve(strict=True)
    if not executable.is_relative_to(root / "dist-newstyle"):
        raise SystemExit("Numerical executable is outside this checkout's build directory")
    probe = subprocess.run([str(executable)], capture_output=True, text=True, check=False)
    proof = Path("research/proofs/speed-error-bound.smt2")
    verification = subprocess.run(
        [str(solver), str(proof)], capture_output=True, text=True, check=False
    )
    sources = [
        *Path("test/numerics").glob("*.hs"),
        Path("reference/Fleetholm/Reference/Braking.hs"),
        Path("reference/Fleetholm/Reference/Lookahead.hs"),
        Path("src/core/Fleetholm/Mechanics.hs"),
        Path("functional-print-controller-fleetholm.cabal"),
        Path(__file__).relative_to(root), proof,
    ]
    references = [
        "config/printer-creality-ender3-v2-2020.cfg",
        "klippy/stepper.py",
    ]
    output = write_artifact(
        Path("research/generated"), "braking_numerics", "txt", probe.stdout.encode()
    )
    passed = probe.returncode == 0 and verification.returncode == 0 and verification.stdout.strip() == "unsat"
    record = {
        "author": "Carter Schonwald",
        "status": "sampled numerical evidence, not design approval or device equivalence",
        "passed": passed,
        "upstream_revision": REVISION,
        "upstream_files_sha3_256": {name: digest(upstream / name) for name in references},
        "sources_sha3_256": {str(path.as_posix()): digest(path) for path in sorted(sources)},
        "ghc": subprocess.check_output(["ghc", "--numeric-version"], text=True).strip(),
        "executable": str(executable),
        "executable_sha3_256": digest(executable),
        "probe_returncode": probe.returncode,
        "probe_stderr": probe.stderr,
        "output": str(output),
        "output_sha3_256": digest(output),
        "solver": str(solver),
        "solver_sha3_256": digest(solver),
        "solver_version": subprocess.check_output([str(solver), "-version"], text=True).strip(),
        "solver_returncode": verification.returncode,
        "solver_stdout": verification.stdout,
        "solver_stderr": verification.stderr,
    }
    evidence = write_artifact(
        Path("research/generated"), "braking_numerics", "json",
        (json.dumps(record, indent=2) + "\n").encode(),
    )
    print(json.dumps({"passed": passed, "output": str(output), "evidence": str(evidence)}, indent=2))
    if not passed:
        raise SystemExit(1)


if __name__ == "__main__":
    main()
