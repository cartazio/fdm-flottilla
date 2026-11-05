"""Package committed sources, generated evidence, test logs and the built client.

Author: Carter Schonwald
Creates a fresh content-addressed archive; never overwrites an earlier artifact.
"""

from __future__ import annotations

import hashlib
import io
import json
import subprocess
import zipfile
from pathlib import Path

from inventory import git, write_artifact


def main() -> None:
    root = Path.cwd().resolve()
    if git(root, "status", "--porcelain"):
        raise SystemExit("Commit the reviewable work before packaging")
    entries: list[tuple[str, bytes]] = []
    for name in git(root, "ls-files").splitlines():
        path = root / name
        prefix = "outputs" if name.startswith("research/generated/") else "sources"
        data = path.read_bytes()
        if prefix == "outputs" and path.stem.rsplit("_", 1)[-1] != hashlib.sha3_256(data).hexdigest()[:12]:
            raise SystemExit("Evidence filename does not match content hash: " + name)
        entries.append((prefix + "/" + name, data))
    executable = Path(subprocess.check_output(
        ["cabal", "list-bin", "exe:fleetholm", "--offline"], text=True).strip()).resolve(strict=True)
    if not executable.is_relative_to(root / "dist-newstyle"):
        raise SystemExit("Built executable is outside this checkout's build directory")
    entries.append(("outputs/fleetholm.exe", executable.read_bytes()))
    for log in sorted((root / "dist-newstyle").glob("**/test/*.log")):
        entries.append(("outputs/test-logs/" + log.parent.parent.name + "/" + log.name, log.read_bytes()))
    names = [name for name, _ in entries]
    if len(names) != len(set(names)):
        raise SystemExit("Archive member name collision")
    manifest = {
        "author": "Carter Schonwald", "git_commit": git(root, "rev-parse", "HEAD"),
        "status": "experimental, awaiting design approval",
        "members": [{"path": name, "bytes": len(data),
                     "sha3_256": hashlib.sha3_256(data).hexdigest()} for name, data in entries],
    }
    manifest_bytes = (json.dumps(manifest, indent=2) + "\n").encode()
    manifest_path = write_artifact(root / "artifacts", "fleetholm_review_manifest", "json", manifest_bytes)
    entries.append(("manifest.json", manifest_bytes))
    buffer = io.BytesIO()
    with zipfile.ZipFile(buffer, "w", compression=zipfile.ZIP_DEFLATED) as archive:
        for name, data in entries:
            archive.writestr(name, data)
    payload = buffer.getvalue()
    with zipfile.ZipFile(io.BytesIO(payload)) as archive:
        if archive.testzip() is not None:
            raise SystemExit("ZIP integrity check failed")
        for name, data in entries:
            if archive.read(name) != data:
                raise SystemExit("Archive content mismatch")
    archive_path = write_artifact(root / "artifacts", "fleetholm_review", "zip", payload)
    print(json.dumps({"archive": str(archive_path), "manifest": str(manifest_path),
                      "entries": len(entries), "bytes": len(payload)}, indent=2))


if __name__ == "__main__":
    main()
