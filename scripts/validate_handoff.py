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

# VALIDATE_HANDOFF_ROOT is a measurement aid only (unset in every gate).
ROOT = Path(os.environ["VALIDATE_HANDOFF_ROOT"]) if os.environ.get("VALIDATE_HANDOFF_ROOT") else Path(__file__).resolve().parents[1]
errors = []
# Periodic review 928, M8. Review 871 asked for two things: a foundation
# test asserting no Makefile recipe sets VALIDATE_HANDOFF_ROOT, AND a
# banner when the override is honoured. The test landed; the banner did
# not, so the fail-open it named was unchanged. That test can only see
# tracked Makefiles -- not .envrc, a wrapper script, a CI file, or the
# command line -- and there are more than ten worktrees one cd away.
# Printed unconditionally and BEFORE any verdict, so it is visible on a
# failure too, which is when knowing the tree matters most.
print(f"validating {ROOT}", file=sys.stderr)
SKIP_DIR_NAMES = {
    ".git",
    ".worktrees",
    ".agent-runs",
    # Agent-tool state, including isolated agents' worktrees under
    # .claude/worktrees/; ignored by git and never tracked. Mirrors
    # scripts/update_hashes.py.
    ".claude",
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


def _note(name, dt, extra=""):
    """Sub-phase sample. Does not move the main _phase cursor."""
    if not _TIMING:
        return
    print(f"[timing] {name}: {dt:.3f}s{extra}", file=sys.stderr)


def iter_repo_files():
    """Yield files under ROOT, skipping named administrative directories.

    2026-09-06, measured before changed. `ROOT.rglob("*")` cannot prune: it
    yielded 1.16 MILLION entries and SKIP_DIR_NAMES was applied after each
    stat, so `.cache`, `.worktrees` and `.agent-runs` were fully descended to
    keep ~8.5k files. That was the whole cost of this script -- two such walks
    in the first phase plus a third afterwards at 200.7s, roughly 600s per
    invocation, run TWICE per `make check`. Hashing 7277 files, the obvious
    suspect, is 2.8s.

    os.walk lets the skip names be deleted from `dirnames` BEFORE descending,
    so those trees are never entered. The set of yielded files is unchanged --
    identical membership is asserted by
    tests/foundation/test_validate_handoff_walk.py.

    With VALIDATE_HANDOFF_TIMING=1 the walk reports its own time and counts.
    """
    n_seen = n_notfile = n_skip = n_yield = 0
    skip_by: dict[str, int] = {}
    t_enum = 0.0
    t_resume = time.perf_counter() if _TIMING else 0.0
    for dirpath, dirnames, filenames in os.walk(ROOT):
        # PRUNE before descending. This is the whole fix: rglob had to stat
        # every descendant of .cache and .worktrees to then discard it.
        pruned = [d for d in dirnames if d in SKIP_DIR_NAMES]
        if pruned:
            dirnames[:] = [d for d in dirnames if d not in SKIP_DIR_NAMES]
            if _TIMING:
                for d in pruned:
                    skip_by[d] = skip_by.get(d, 0) + 1
        here = Path(dirpath)
        for name in filenames:
            path = here / name
            if _TIMING:
                n_seen += 1
            if not path.is_file():
                if _TIMING:
                    n_notfile += 1
                continue
            # Must mirror scripts/update_hashes.py EXCLUDE exactly, or the
            # manifest and the validator disagree about which files are
            # covered. See the rationale there.
            if path.relative_to(ROOT).as_posix() in MANIFEST_EXCLUDE:
                if _TIMING:
                    n_skip += 1
                    skip_by["MANIFEST_EXCLUDE"] = skip_by.get("MANIFEST_EXCLUDE", 0) + 1
                continue
            if _TIMING:
                n_yield += 1
                t_enum += time.perf_counter() - t_resume
            yield path
            if _TIMING:
                t_resume = time.perf_counter()
    if _TIMING:
        t_enum += time.perf_counter() - t_resume
        skip_s = " " + " ".join(f"{k}={v}" for k, v in sorted(skip_by.items()))
        _note(
            "iter_repo_files-walk",
            t_enum,
            f" seen={n_seen} notfile={n_notfile} skipped={n_skip} yielded={n_yield}{skip_s}",
        )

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
_t = time.perf_counter()
for rel in required:
    if not (ROOT / rel).is_file():
        errors.append(f"missing required file: {rel}")
_note("required-files", time.perf_counter() - _t)

# JSON gate carve-outs live in scripts/handoff_json_gate.py (unit-tested by
# tests/foundation/test_handoff_json_gate_triad.py): intentionally-invalid
# negative fixtures are excused only when parsing actually fails, and
# valid-but-deep corpus gets one raised-limit retry. A corrupt file outside
# a marked fixture still fails closed here, and every skipped file is still
# hashed by MANIFEST.json.
sys.path.insert(0, os.path.dirname(os.path.abspath(__file__)))
from handoff_json_gate import (  # noqa: E402
    is_known_invalid_json_fixture,
    loads_json_relaxed,
)

# Parse all JSON.
_t = time.perf_counter()
_n_json = 0
_t_json_load = 0.0
for path in iter_repo_files():
    if path.suffix != ".json":
        continue
    if _TIMING:
        _n_json += 1
        _t_load = time.perf_counter()
    try:
        loads_json_relaxed(path.read_text(encoding="utf-8"))
    except Exception as e:
        if is_known_invalid_json_fixture(ROOT, path):
            if _TIMING:
                _t_json_load += time.perf_counter() - _t_load
            continue
        errors.append(f"invalid JSON {path.relative_to(ROOT)}: {e}")
    if _TIMING:
        _t_json_load += time.perf_counter() - _t_load
_note("json-parse-total", time.perf_counter() - _t, f" n_json={_n_json}")
_note("json-loads", _t_json_load, f" n_json={_n_json}")

_t = time.perf_counter()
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
    active_ids = {g["id"] for g in active}
    # ADR 0014 / operator D9: several goals may be active at once. When
    # state["active_goals"] is present it must match the active set exactly.
    # Otherwise keep the historical single-active rule.
    declared = state.get("active_goals")
    if declared is not None:
        declared_ids = set(declared)
        if declared_ids != active_ids:
            errors.append(
                f"active_goals {sorted(declared_ids)} does not match "
                f"active statuses {sorted(active_ids)}"
            )
        preferred = state.get("active_goal")
        if preferred is not None and preferred not in active_ids:
            errors.append(
                f"active_goal {preferred!r} is not among active goals "
                f"{sorted(active_ids)}"
            )
    else:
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
    # Dependencies of an active goal must be complete, or themselves active
    # with an explicit parallel_with + interface_freeze_ref (ADR 0014 / D9:
    # never across an unfrozen interface — not "any active may depend on any
    # active"). Tip 4292b9b0 was red under the old single-active validate rule;
    # 9c3bda62 relaxed multi-active; this correcting commit tightens the
    # parallel case (W0.1 G1-2).
    for g in active:
        for dep in g.get("depends_on", []):
            st = by_id.get(dep, {}).get("status")
            if st == "complete":
                continue
            if dep in active_ids:
                parallel = set(g.get("parallel_with") or [])
                freeze = g.get("interface_freeze_ref")
                if dep not in parallel:
                    errors.append(
                        f"active goal {g['id']} depends on active {dep} "
                        f"without parallel_with entry"
                    )
                if not freeze:
                    errors.append(
                        f"active goal {g['id']} depends on active {dep} "
                        f"without interface_freeze_ref"
                    )
                continue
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
_note("goal-state-checks", time.perf_counter() - _t)

# Required goal headings and prompt alignment.
#
# Review 983, H8. This list was 14 entries against a `goals/TEMPLATE.md` that
# has 15, and nothing read the template. The missing one was
# "## Hypotheses or required outcomes" -- the section that makes a goal
# falsifiable, so a goal file could drop the part stating what would refute it
# and validate clean. All 21 goal files carry it; nothing required them to.
#
# The list is now DERIVED from the template and the template is asserted
# non-trivial, so the two cannot drift again. A deliberate divergence has to be
# an edit to TEMPLATE.md, which is a conscious line in a diff.
_template = (ROOT / "goals" / "TEMPLATE.md").read_text(encoding="utf-8")
headings = [ln.rstrip() for ln in _template.splitlines() if ln.startswith("## ")]
if len(headings) < 14:
    errors.append(
        f"goals/TEMPLATE.md yields only {len(headings)} headings; the goal "
        "heading check would be vacuous")
_t = time.perf_counter()
_n_goals = 0
for path in sorted((ROOT / "goals").glob("[0-9][0-9][0-9][0-9]-*.md")):
    _n_goals += 1
    text = path.read_text(encoding="utf-8")
    for h in headings:
        if h not in text:
            errors.append(f"{path.relative_to(ROOT)} missing heading {h}")
    gid = path.name[:4]
    if not text.startswith(f"# Goal {gid}"):
        errors.append(f"{path.relative_to(ROOT)} title ID mismatch")
_note("goals-heading-parse", time.perf_counter() - _t, f" n_goals={_n_goals}")

# Validate local Markdown links.
link_re = re.compile(r"\[[^\]]*\]\(([^)]+)\)")


def _without_fenced_code(text: str) -> str:
    """Drop fenced code blocks so Python/regex samples are not false links.

    A character class like ``['\"]([^'\"]+)`` inside a `` ```python `` fence
    matches ``link_re`` as a markdown link with target ``[^'\"]+``. Oracle
    reviews ship such samples; ignoring fences keeps validate about real
    handoff links.
    """
    out: list[str] = []
    in_fence = False
    for line in text.splitlines(keepends=True):
        if line.lstrip().startswith("```"):
            in_fence = not in_fence
            continue
        if not in_fence:
            out.append(line)
    return "".join(out)


# Note [B3 shared link-target resolution]
# Many links in one file share the same parent directory, and the same
# `target` often recurs across files. `(parent / target).resolve()` is pure
# within a run (the tree is not mutated while validating), so resolved
# targets are memoized by (parent, target) instead of being recomputed per
# link. The verdict for each link is unchanged.
_resolved_cache: dict[tuple[str, str], Path] = {}

_t = time.perf_counter()
_n_md = 0
_n_links = 0
_t_md_read = 0.0
_t_link_resolve = 0.0
_resolve_cached = _resolved_cache.get
for path in iter_repo_files():
    if path.suffix != ".md":
        continue
    if _TIMING:
        _n_md += 1
        _t_read = time.perf_counter()
    text = _without_fenced_code(path.read_text(encoding="utf-8"))
    if _TIMING:
        _t_md_read += time.perf_counter() - _t_read
    for raw in link_re.findall(text):
        target = raw.strip().split()[0]
        if target.startswith(("http://", "https://", "mailto:", "#")):
            continue
        target = target.split("#", 1)[0]
        if not target:
            continue
        if _TIMING:
            _n_links += 1
            _t_res = time.perf_counter()
        # See Note [B3 shared link-target resolution].
        cache_key = (str(path.parent), target)
        resolved = _resolve_cached(cache_key)
        if resolved is None:
            resolved = (path.parent / target).resolve()
            _resolved_cache[cache_key] = resolved
        try:
            resolved.relative_to(ROOT.resolve())
        except ValueError:
            errors.append(f"link escapes root in {path.relative_to(ROOT)}: {raw}")
            if _TIMING:
                _t_link_resolve += time.perf_counter() - _t_res
            continue
        if not resolved.exists():
            errors.append(f"broken local link in {path.relative_to(ROOT)}: {raw}")
        if _TIMING:
            _t_link_resolve += time.perf_counter() - _t_res
_note("markdown-links-total", time.perf_counter() - _t, f" n_md={_n_md} n_links={_n_links}")
_note("markdown-read", _t_md_read, f" n_md={_n_md}")
_note("markdown-link-resolve", _t_link_resolve, f" n_links={_n_links}")

def iter_handoff_paths(*, use_git: bool = True):
    """Paths in MANIFEST.json: git-tracked files when in a repository.

    Periodic review 928, M6. The git branch lists tracked files, including
    six under `agent-scratch/`. The fallback walked `iter_repo_files()`,
    which prunes `agent-scratch` as an administrative directory, so a
    `git archive` extraction -- every tracked file present on disk, no
    `.git` -- reported those six as "absent" and failed `make validate`.
    `agent-scratch` is the only skip name that contains tracked files.

    The fallback therefore walks the tree itself: it still prunes the
    expensive untracked trees (`.cache`, `.worktrees`, …) but it visits
    `agent-scratch`, and it skips a *file* named `.git` (a gitfile in a
    worktree, which `os.walk` yields because skip names only pruned
    directories).
    """
    # Must mirror scripts/update_hashes.py EXCLUDE exactly, or the manifest and
    # the validator disagree about which files are covered. state/leases.json is
    # transient coordination state that agents mutate during normal operation;
    # see the rationale in update_hashes.py.
    exclude = {"MANIFEST.json", "SHA256SUMS", "state/leases.json"}
    suffixes = (".zip", ".hi", ".o")
    if use_git:
        proc = subprocess.run(
            ["git", "ls-files"],
            cwd=ROOT,
            capture_output=True,
            text=True,
        )
        if proc.returncode == 0:
            rels = []
            for rel in sorted(proc.stdout.splitlines()):
                if not rel or rel in exclude or rel.endswith(suffixes):
                    continue
                if (ROOT / rel).is_file():
                    rels.append(rel)
            return rels
    rels = []
    skip_dirs = SKIP_DIR_NAMES - {"agent-scratch"}
    for dirpath, dirnames, filenames in os.walk(ROOT):
        dirnames[:] = [d for d in dirnames if d not in skip_dirs]
        here = Path(dirpath)
        for name in filenames:
            if name in SKIP_DIR_NAMES:
                continue
            path = here / name
            if not path.is_file():
                continue
            rel = path.relative_to(ROOT).as_posix()
            if rel in exclude or rel.endswith(suffixes):
                continue
            rels.append(rel)
    return sorted(rels)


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
    # Note [B3 manifest loop locals]
    # One attribute lookup per file instead of per check: `entries.get` and
    # `errors.append` are bound once for the whole per-file pass. The checks
    # and messages are unchanged.
    entries_get = entries.get
    append_error = errors.append
    for rel in actual_paths:
        path = ROOT / rel
        e = entries_get(rel)
        if e is None:
            append_error(f"manifest missing file {rel}")
        else:
            if e.get("bytes") != path.stat().st_size:
                append_error(f"manifest size mismatch {rel}")
            if e.get("sha256") != sha256(path):
                append_error(f"manifest hash mismatch {rel}")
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
