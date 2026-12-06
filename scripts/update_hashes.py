#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
from __future__ import annotations

import hashlib
import json
import subprocess
from pathlib import Path

ROOT = Path(__file__).resolve().parents[1]
# `state/leases.json` is TRANSIENT COORDINATION STATE, not evidence. Agents
# mutate it whenever they acquire or release a lease, which is normal operation
# and can happen at any moment -- including while a gate is validating. Pinning
# it in the integrity manifest therefore GUARANTEES the manifest goes stale
# during ordinary multi-agent work: it red-gated the supervisor twice on
# 2026-09-05, once mid-Goal-0001-completion and once mid-Goal-0002, in both
# cases for a file the change under test could not reach.
#
# It stays TRACKED, so the lease history remains auditable in git. It is only
# excluded from the hash manifest, whose job is detecting UNEXPECTED change to
# evidence and source. A file expected to change constantly cannot serve that
# job and only produces false reds.
#
# This exclusion is exactly one path. Nothing else may be added without the
# same argument.
EXCLUDE = {"SHA256SUMS", "MANIFEST.json", "state/leases.json"}
SKIP_DIR_NAMES = {
    ".git",
    ".worktrees",
    ".agent-runs",
    # Agent-tool state, including isolated agents' worktrees under
    # .claude/worktrees/; ignored by git and never tracked. Mirrors
    # scripts/validate_handoff.py.
    ".claude",
    ".direnv",
    ".cache",
    ".idea",
    ".vscode",
    "__pycache__",
    "agent-scratch",
}
SUFFIXES = (".zip", ".hi", ".o")


def sha256(path: Path) -> str:
    h = hashlib.sha256()
    with path.open("rb") as f:
        for chunk in iter(lambda: f.read(1024 * 1024), b""):
            h.update(chunk)
    return h.hexdigest()


# Note [B3 single relative path]
# ``Path.relative_to`` walks the ancestor chain; the fallback walk below
# used to compute it twice per file (once for ``.parts``, once for
# ``.as_posix()``). One binding serves the skip-dir test, the exclude
# test, and the appended string, so the walk stays a single pass with
# O(1) set/tuple membership throughout.
def iter_handoff_paths() -> list[str]:
    proc = subprocess.run(
        ["git", "ls-files"],
        cwd=ROOT,
        capture_output=True,
        text=True,
    )
    if proc.returncode != 0:
        rels = []
        for path in sorted(ROOT.rglob("*")):
            if not path.is_file():
                continue
            rel_path = path.relative_to(ROOT)
            if any(part in SKIP_DIR_NAMES for part in rel_path.parts):
                continue
            rel = rel_path.as_posix()
            if rel in EXCLUDE or rel.endswith(SUFFIXES):
                continue
            rels.append(rel)
        return rels
    rels = []
    for rel in sorted(proc.stdout.splitlines()):
        if not rel or rel in EXCLUDE or rel.endswith(SUFFIXES):
            continue
        if (ROOT / rel).is_file():
            rels.append(rel)
    return rels


files = []
for rel in iter_handoff_paths():
    path = ROOT / rel
    files.append({"path": rel, "bytes": path.stat().st_size, "sha256": sha256(path)})

manifest = {
    "schema_version": 1,
    "name": "ghc-jvm-grok-handoff",
    "created": "2026-08-20",
    "file_count": len(files),
    "files": files,
}
(ROOT / "MANIFEST.json").write_text(json.dumps(manifest, indent=2) + "\n", encoding="utf-8")
(ROOT / "SHA256SUMS").write_text("".join(f"{x['sha256']}  {x['path']}\n" for x in files), encoding="utf-8")
print(f"wrote manifest for {len(files)} files")
