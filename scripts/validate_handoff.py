#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
from __future__ import annotations

import hashlib
import json
import re
import os
import subprocess
import time
import sys
from pathlib import Path

ROOT = Path(__file__).resolve().parents[1]
errors = []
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


MANIFEST_EXCLUDE = {"SHA256SUMS", "MANIFEST.json", "state/leases.json"}


# 2026-09-06. This script dominates `make check`: three gate runs were killed
# waiting on it. Per-phase wall time, default OFF, enabled with
# VALIDATE_HANDOFF_TIMING=1. Instrument first, measure second, hypothesise
# third -- a code read is not a profile.
_TIMING = os.environ.get("VALIDATE_HANDOFF_TIMING") == "1"
_T_LAST = time.perf_counter()


def _phase(name):
    global _T_LAST
    if not _TIMING:
        return
    now = time.perf_counter()
    print(f"[timing] {name}: {now - _T_LAST:.3f}s", file=sys.stderr)
    _T_LAST = now


def iter_repo_files():
    for path in ROOT.rglob("*"):
        if not path.is_file():
            continue
        rel_parts = path.relative_to(ROOT).parts
        if any(part in SKIP_DIR_NAMES for part in rel_parts):
            continue
        # Must mirror scripts/update_hashes.py EXCLUDE exactly, or the manifest
        # and the validator disagree about which files are covered. See the
        # rationale there.
        if path.relative_to(ROOT).as_posix() in MANIFEST_EXCLUDE:
            continue
        yield path

required = [
    "README.md", "GROK_HANDOFF.md", "AGENTS.md", "LICENSE", "Makefile",
    "docs/architecture/GHC-JVM-Architecture-and-Implementation-Plan.md",
    "docs/architecture/INVARIANTS.md", "docs/architecture/COMPATIBILITY-CONTRACT.md",
    "docs/operations/MULTI-AGENT-ORCHESTRATION.md",
    "docs/testing/CONFORMANCE-PLAN.md", "goals/TEMPLATE.md", "goals/INDEX.md",
    "goal-prompts/ORCHESTRATOR.goal", "state/goal-state.json",
    "schemas/subagent-task.schema.json", "schemas/subagent-report.schema.json",
    "inputs/01-source-cross-review.md", "MANIFEST.json", "SHA256SUMS"
]
for rel in required:
    if not (ROOT / rel).is_file():
        errors.append(f"missing required file: {rel}")

# Parse all JSON.
for path in iter_repo_files():
    if path.suffix != ".json":
        continue
    try:
        json.loads(path.read_text(encoding="utf-8"))
    except Exception as e:
        errors.append(f"invalid JSON {path.relative_to(ROOT)}: {e}")

state_path = ROOT / "state/goal-state.json"
if state_path.exists():
    state = json.loads(state_path.read_text(encoding="utf-8"))
    goals = state.get("goals", [])
    ids = [g.get("id") for g in goals]
    if len(ids) != len(set(ids)):
        errors.append("duplicate goal IDs")
    if ids != sorted(ids):
        errors.append("goal IDs are not sorted")
    by_id = {g["id"]: g for g in goals}
    try:
        max_id = int(ids[-1]) if ids else -1
    except (TypeError, ValueError):
        max_id = -1
    expected_ids = [f"{i:04d}" for i in range(max_id + 1)]
    if ids != expected_ids:
        errors.append(f"expected consecutive goals 0000-{max_id:04d}, got {ids}")
    active = [g for g in goals if g.get("status") == "active"]
    if len(active) > 1:
        errors.append("more than one active goal")
    # 2026-09-04: dependency-order gate for active goals. Previously the only
    # thing preventing a goal being activated ahead of its dependencies was an
    # `assertIsNone(state["active_goal"])` in tests/foundation/test_goal_graph.py,
    # which was a snapshot that held only while no goal after 0020 had started.
    # Generalising it there would have left NOTHING checking dependency order,
    # so the invariant moves here, where it guards the whole graph rather than
    # one goal: active_goal must name the active goal, and an active goal's
    # dependencies must all be complete.
    expected_active = active[0]["id"] if active else None
    if state.get("active_goal") != expected_active:
        errors.append(
            f"active_goal {state.get('active_goal')!r} does not name the "
            f"active goal {expected_active!r}"
        )
    for g in active:
        for dep in g.get("depends_on", []):
            if by_id.get(dep, {}).get("status") != "complete":
                errors.append(
                    f"active goal {g['id']} depends on incomplete {dep}"
                )
    for g in goals:
        for dep in g.get("depends_on", []):
            if dep not in by_id:
                errors.append(f"goal {g['id']} has unknown dependency {dep}")
        for key in ("goal_file", "prompt_file"):
            rel = g.get(key)
            if not rel or not (ROOT / rel).is_file():
                errors.append(f"goal {g['id']} missing {key}: {rel}")
    # DAG cycle check.
    visiting, visited = set(), set()
    def visit(gid):
        if gid in visiting:
            errors.append(f"goal dependency cycle at {gid}")
            return
        if gid in visited:
            return
        visiting.add(gid)
        for d in by_id[gid].get("depends_on", []):
            visit(d)
        visiting.remove(gid)
        visited.add(gid)
    for gid in ids:
        visit(gid)

# Required goal headings and prompt alignment.
headings = [
    "## Context", "## Objective", "## Pre-execution reconciliation gate",
    "## Non-goals", "## Protected surfaces", "## Deliverables",
    "## Implementation sequence", "## Multi-agent decomposition",
    "## Acceptance criteria", "## Test and evidence matrix",
    "## Resource budget", "## Escalation and stop conditions",
    "## Commit plan", "## Completion record"
]
for path in sorted((ROOT / "goals").glob("[0-9][0-9][0-9][0-9]-*.md")):
    text = path.read_text(encoding="utf-8")
    for h in headings:
        if h not in text:
            errors.append(f"{path.relative_to(ROOT)} missing heading {h}")
    gid = path.name[:4]
    if not text.startswith(f"# Goal {gid}"):
        errors.append(f"{path.relative_to(ROOT)} title ID mismatch")

# Validate local Markdown links.
link_re = re.compile(r"\[[^\]]*\]\(([^)]+)\)")
for path in iter_repo_files():
    if path.suffix != ".md":
        continue
    text = path.read_text(encoding="utf-8")
    for raw in link_re.findall(text):
        target = raw.strip().split()[0]
        if target.startswith(("http://", "https://", "mailto:", "#")):
            continue
        target = target.split("#", 1)[0]
        if not target:
            continue
        resolved = (path.parent / target).resolve()
        try:
            resolved.relative_to(ROOT.resolve())
        except ValueError:
            errors.append(f"link escapes root in {path.relative_to(ROOT)}: {raw}")
            continue
        if not resolved.exists():
            errors.append(f"broken local link in {path.relative_to(ROOT)}: {raw}")

def iter_handoff_paths():
    """Paths in MANIFEST.json: git-tracked files when in a repository."""
    # Must mirror scripts/update_hashes.py EXCLUDE exactly, or the manifest and
    # the validator disagree about which files are covered. state/leases.json is
    # transient coordination state that agents mutate during normal operation;
    # see the rationale in update_hashes.py.
    exclude = {"MANIFEST.json", "SHA256SUMS", "state/leases.json"}
    suffixes = (".zip", ".hi", ".o")
    proc = subprocess.run(
        ["git", "ls-files"],
        cwd=ROOT,
        capture_output=True,
        text=True,
    )
    if proc.returncode != 0:
        rels = []
        for path in sorted(iter_repo_files()):
            rel = path.relative_to(ROOT).as_posix()
            if rel in exclude or rel.endswith(suffixes):
                continue
            rels.append(rel)
        return rels
    rels = []
    for rel in sorted(proc.stdout.splitlines()):
        if not rel or rel in exclude or rel.endswith(suffixes):
            continue
        if (ROOT / rel).is_file():
            rels.append(rel)
    return rels


# Manifest/hash validation.
def sha256(path):
    h = hashlib.sha256()
    with path.open("rb") as f:
        for chunk in iter(lambda: f.read(1024 * 1024), b""):
            h.update(chunk)
    return h.hexdigest()

_phase("goal-and-doc-checks")
manifest_path = ROOT / "MANIFEST.json"
if manifest_path.exists():
    manifest = json.loads(manifest_path.read_text(encoding="utf-8"))
    entries = {x["path"]: x for x in manifest.get("files", [])}
    _phase("manifest-load")
    actual_paths = iter_handoff_paths()
    _phase("git-ls-files")
    for rel in actual_paths:
        path = ROOT / rel
        e = entries.get(rel)
        if e is None:
            errors.append(f"manifest missing file {rel}")
        else:
            if e.get("bytes") != path.stat().st_size:
                errors.append(f"manifest size mismatch {rel}")
            if e.get("sha256") != sha256(path):
                errors.append(f"manifest hash mismatch {rel}")
    _phase("per-file-stat-and-sha256")
    extra = sorted(set(entries) - set(actual_paths))
    for rel in extra:
        errors.append(f"manifest contains absent file {rel}")
    if manifest.get("file_count") != len(actual_paths):
        errors.append("manifest file_count mismatch")

# Source preservation marker.
_phase("manifest-extras")
source = ROOT / "inputs/01-source-cross-review.md"
if source.exists():
    text = source.read_text(encoding="utf-8")
    if "Post-unarise STG is the right seam" not in text or "The evaluation stack" not in text:
        errors.append("preserved source review appears incomplete or changed unexpectedly")

if errors:
    print("handoff validation FAILED", file=sys.stderr)
    for e in errors:
        print(f"- {e}", file=sys.stderr)
    raise SystemExit(1)
print("handoff validation passed")
print(f"goals: {len(json.loads(state_path.read_text())['goals']) if state_path.exists() else 0}")
print(f"files: {sum(1 for _ in iter_repo_files())}")
