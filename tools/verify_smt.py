"""Archive a native Z3 run with expected UNSAT query count and provenance.

Author: Carter Schonwald
The expected result count is explicit. Parser errors, stderr and nonzero exits
fail verification even when the solver also prints some successful results.
"""

from __future__ import annotations

import argparse
import hashlib
import json
import subprocess
from pathlib import Path

from inventory import git, write_artifact


def digest(path: Path) -> str:
    return hashlib.sha3_256(path.read_bytes()).hexdigest()


def main() -> None:
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("solver", type=Path)
    parser.add_argument("query", type=Path)
    parser.add_argument("--count", type=int, required=True)
    args = parser.parse_args()
    if args.count <= 0:
        raise SystemExit("Expected positive query count")
    root = Path.cwd().resolve()
    solver = args.solver.resolve(strict=True)
    query = args.query.resolve(strict=True)
    if not query.is_relative_to(root):
        raise SystemExit("Expected query within the current repository")
    version = subprocess.check_output([str(solver), "-version"], text=True).strip()
    result = subprocess.run([str(solver), str(query)], capture_output=True, text=True,
                            check=False, timeout=60)
    passed = result.returncode == 0 and not result.stderr and result.stdout.split() == ["unsat"]*args.count
    record = {
        "author": "Carter Schonwald", "base_commit": git(root, "rev-parse", "HEAD"),
        "solver": str(solver), "version": version, "solver_sha3_256": digest(solver),
        "query": str(query.relative_to(root)), "query_sha3_256": digest(query),
        "verifier_sha3_256": digest(Path(__file__)), "expected_unsat_count": args.count,
        "returncode": result.returncode, "stdout": result.stdout, "stderr": result.stderr,
        "passed": passed,
        "scope": "the supplied SMT queries; no claim of implementation refinement or floating-point equivalence",
    }
    evidence = write_artifact(Path("research/generated"), "solver_verification", "json",
                              (json.dumps(record, indent=2) + "\n").encode())
    print(json.dumps({"passed": passed, "evidence": str(evidence), "stdout": result.stdout}, indent=2))
    if not passed:
        raise SystemExit("Solver verification failed; evidence retained")


if __name__ == "__main__":
    main()
