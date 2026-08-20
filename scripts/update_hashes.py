#!/usr/bin/env python3
from __future__ import annotations

import hashlib
import json
from pathlib import Path

ROOT = Path(__file__).resolve().parents[1]
EXCLUDE = {"SHA256SUMS", "MANIFEST.json"}
SKIP_DIR_NAMES = {
    ".git",
    ".worktrees",
    ".agent-runs",
    ".direnv",
    ".cache",
    ".idea",
    ".vscode",
    "__pycache__",
    "agent-scratch",
}


def sha256(path: Path) -> str:
    h = hashlib.sha256()
    with path.open("rb") as f:
        for chunk in iter(lambda: f.read(1024 * 1024), b""):
            h.update(chunk)
    return h.hexdigest()

files = []
for path in sorted(ROOT.rglob("*")):
    if not path.is_file():
        continue
    rel_parts = path.relative_to(ROOT).parts
    if any(part in SKIP_DIR_NAMES for part in rel_parts):
        continue
    rel = path.relative_to(ROOT).as_posix()
    if rel in EXCLUDE or rel.endswith((".zip", ".hi", ".o")):
        continue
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
