"""Capture native suppression branches over valid abstract ledger traces.

Author: Carter Schonwald
Sequence lifting, queues and timer deadlines are modeled explicitly by the
harness. Only NAK selection and attempted-retry policy are extracted upstream.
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


def span(source: str, begin: str, end: str) -> str:
    if source.count(begin) != 1 or source.count(end) != 1:
        raise ValueError("Native extraction markers changed")
    return source[source.index(begin):source.index(end)]


def main() -> None:
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("upstream", type=Path)
    parser.add_argument("compiler", type=Path)
    args = parser.parse_args()
    root = args.upstream.resolve(strict=True)
    compiler = args.compiler.resolve(strict=True)
    if git(root, "rev-parse", "HEAD") != REVISION or git(root, "status", "--porcelain", "--untracked-files=no"):
        raise SystemExit("A clean pinned upstream checkout is required")
    source = root / "klippy/chelper/serialqueue.c"
    original = source.read_text()
    extracted = {
        "retry_constants.h": "\n".join(line for line in original.splitlines()
            if line.startswith(("#define MIN_RTO ", "#define MAX_RTO ")))+"\n",
        "retry_ack.h": span(original, "        if (sq->last_ack_seq < rseq)", "    } else {\n        // Data message"),
        "retry_attempt.h": span(original, "    if (pollreactor_get_timer(sq->pr, SQPT_RETRANSMIT) == PR_NOW)", "\n    sq->rtt_sample_seq = 0;"),
    }
    if len(extracted["retry_constants.h"].splitlines()) != 2:
        raise ValueError("Native timeout constants changed")
    build = Path("dist-newstyle/retry-reference") / str(time.time_ns())
    build.mkdir(parents=True)
    for name, contents in extracted.items():
        (build/name).write_text(contents)
    harness = Path("tools/retry_oracle.c").resolve(strict=True)
    flags = ["-std=c11", "-Wall", "-Wextra", "-Werror", "-I", str(build.resolve())]
    subprocess.run([str(compiler), *flags, "-fsyntax-only", str(harness)], check=True)
    executable = (build/"retry_oracle.exe").resolve()
    subprocess.run([str(compiler), *flags, "-O2", str(harness), "-o", str(executable)], check=True)
    cases = []
    for initial in [1,14,15]:
        for seed in range(1,17):
            seen = issued = initial
            random = seed
            actions = []
            for _ in range(80):
                random = (1664525*random+1013904223) & 0xffffffff
                choice = (random >> 16) % 5
                pending = issued-seen
                if pending == 0 or choice == 0 and pending < 12:
                    count = min(1+(random >> 8)%3,12-pending)
                    actions.append((0,count))
                    issued += count
                elif choice in [1,2]:
                    seen += (random >> 8) % (pending+1)
                    actions.append((1,seen))
                elif choice == 3:
                    actions.append((1,seen))
                else:
                    actions.append((2,0))
            cases.append((initial,actions))
    stdin = []
    for initial,actions in cases:
        stdin.append("{} {}".format(initial,len(actions)))
        stdin.extend("{} {}".format(*action) for action in actions)
    result = subprocess.run([str(executable)], input="\n".join(stdin)+"\n", text=True, capture_output=True, check=True)
    if result.stderr:
        raise RuntimeError(result.stderr)
    blocks = result.stdout.split("E\n")
    if blocks[-1] or len(blocks)-1 != len(cases):
        raise ValueError("Native case count mismatch")
    records = []
    for (initial,actions),block in zip(cases,blocks[:-1],strict=True):
        observations = [row.split() for row in block.splitlines()]
        if len(observations) != len(actions) or any(len(row)!=4 for row in observations):
            raise ValueError("Native observation shape mismatch")
        rows = [(op,arg,int(kind),int(ignored),int(replayed),float(rto))
            for (op,arg),(kind,ignored,replayed,rto) in zip(actions,observations,strict=True)]
        records.append((initial,rows))
    output = Path("research/generated")
    fixture = write_artifact(output,"retry_reference","txt",
        ("# Author: Carter Schonwald\n"+"\n".join(map(repr,records))+"\n").encode())
    report = {
        "author": "Carter Schonwald", "upstream_revision": REVISION,
        "source": str(source.relative_to(root)), "source_sha3_256": digest(source),
        "extracted_spans": extracted, "extracted_sha3_256": {name:digest(build/name) for name in extracted},
        "harness_sha3_256": digest(harness), "generator_sha3_256": digest(Path(__file__)),
        "compiler": str(compiler), "compiler_sha3_256": digest(compiler),
        "compiler_version": subprocess.check_output([str(compiler),"--version"],text=True),
        "flags": flags+["-O2"], "executable_sha3_256": digest(executable),
        "fixture": str(fixture), "scenarios": len(records), "transitions": sum(len(r[1]) for r in records),
        "scope": "actual native empty-ACK selection and retry suppression/backoff branches",
        "modeled": ["ledger counters", "pending count", "progress rearms/cancels timeout", "timer kind"],
        "excluded": ["timestamp arithmetic", "RTT sampling", "wire sequence lifting", "OS writes", "event loop", "devices"],
    }
    metadata = write_artifact(output,"retry_reference","json",(json.dumps(report,indent=2)+"\n").encode())
    print(json.dumps({"fixture":str(fixture),"metadata":str(metadata),"scenarios":len(records),
        "transitions":report["transitions"]},indent=2))


if __name__ == "__main__":
    main()
