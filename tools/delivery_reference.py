"""Capture the actual native move-slot/merge boundary before serial transport.

Author: Carter Schonwald
Only the two named functions are extracted; structural stubs and the output
observer are explicit in the harness. No native worker thread or device runs.
"""
from __future__ import annotations

import argparse
import hashlib
import json
import subprocess
import time
from pathlib import Path

from inventory import git, write_artifact

REVISION = "0cee841e31d701595b3e509a0b502f6e320f52a8"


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
    source = support / "steppersync.c"
    original = source.read_text()
    definitions = []
    for name in ["heap_replace", "steppersync_flush"]:
        marker = "static void\n" + name + "("
        if original.count(marker) != 1:
            raise ValueError("Native function marker changed: " + name)
        begin = original.index(marker)
        end = original.index("\n}\n", begin) + 3
        definitions.append(original[begin:end])
    build = Path("dist-newstyle/delivery-reference") / str(time.time_ns())
    build.mkdir(parents=True)
    extracted = build / "delivery_reference_functions.h"
    extracted.write_text("\n".join(definitions))
    harness = Path("tools/delivery_oracle.c").resolve(strict=True)
    flags = ["-std=gnu11", "-Wall", "-Wextra", "-Werror", "-I", str(support), "-I", str(build.resolve())]
    subprocess.run([str(compiler), *flags, "-fsyntax-only", str(harness)], check=True)
    executable = (build / "delivery_oracle.exe").resolve()
    subprocess.run([str(compiler), *flags, "-O2", str(harness), "-o", str(executable)], check=True)
    scenarios = []
    stdin = []
    for capacity in [1, 2, 4]:
        for recipe in range(3):
            for flush in [0, 48000, 10000000000]:
                jobs = []
                for lane in range(3):
                    for j in range(6):
                        required = (j*3+lane+1)*12000
                        release = required
                        if recipe == 1 and j % 2:
                            release = 0
                        if recipe == 2 and j >= 2:
                            required += 4800000000
                            release = 12000 if j == 2 else required
                        jobs.append((lane, len(jobs), required, release))
                scenarios.append((capacity, flush, jobs))
                stdin.append("{} 3 {} {}".format(capacity, flush, len(jobs)))
                stdin.extend("{} {} {} {}".format(*job) for job in jobs)
    result = subprocess.run([str(executable)], input="\n".join(stdin)+"\n", text=True, capture_output=True, check=True)
    if result.stderr:
        raise RuntimeError(result.stderr)
    blocks = result.stdout.split("E\n")
    if blocks[-1] or len(blocks)-1 != len(scenarios):
        raise ValueError("Native scenario count mismatch")
    records = []
    for (capacity, flush, jobs), block in zip(scenarios, blocks[:-1], strict=True):
        observations = []
        for row in block.splitlines():
            tag, *fields = row.split()
            if tag != "M" or len(fields) != 3:
                raise ValueError("Unexpected native observation")
            observations.append(tuple(map(int, fields)))
        records.append((capacity, flush, jobs, observations))
    output = Path("research/generated")
    fixture = write_artifact(output, "delivery_reference", "txt",
        ("# Author: Carter Schonwald\n"+"\n".join(map(repr, records))+"\n").encode())
    sources = [source, support / "serialqueue.h", support / "msgblock.h", support / "list.h"]
    report = {
        "author": "Carter Schonwald", "upstream_revision": REVISION,
        "source_sha3_256": {str(p.relative_to(root)): digest(p) for p in sources},
        "extracted_functions": definitions, "extracted_sha3_256": digest(extracted),
        "harness_sha3_256": digest(harness), "generator_sha3_256": digest(Path(__file__)),
        "compiler": str(compiler), "compiler_sha3_256": digest(compiler),
        "compiler_version": subprocess.check_output([str(compiler), "--version"], text=True),
        "flags": flags+["-O2"], "executable": str(executable), "executable_sha3_256": digest(executable),
        "fixture": str(fixture), "scenarios": records,
        "scope": "actual heap_replace and steppersync_flush with explicit structural stubs and output observer",
        "excluded": ["serial horizon clamp", "transmission", "workers", "firmware execution"],
        "units": "12 MHz device ticks; ordinary events spaced in milliseconds, far case shifted 400 seconds",
    }
    metadata = write_artifact(output, "delivery_reference", "json", (json.dumps(report, indent=2)+"\n").encode())
    print(json.dumps({"fixture": str(fixture), "metadata": str(metadata), "scenarios": len(records),
                      "observations": sum(len(r[3]) for r in records)}, indent=2))


if __name__ == "__main__":
    main()
