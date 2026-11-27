# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""Additive-first GHC upstream rebase patch-surface auditor.

Inspects every GHC-touching customisation in this repository and classifies
each item into exactly one bucket:

* ``ADDITIVE_NEW_MODULE`` -- a new file in our own namespaces (``GhcJvm.*``,
  ``GHC.*`` additive hierarchies, ``patches/ghc`` plugin/adapter sources).
  Zero merge-conflict risk on an upstream GHC rebase: upstream owns no file
  at that path.
* ``THIN_HOOK_SEAM`` -- a tiny, isolated upstream hook call: either a hook
  seam module (``*PhaseHooks*``, ``*Hook*``, ``*Plugin*`` sources that only
  register callbacks) or a patched upstream file whose every hunk is a pure
  addition of at most ``THIN_MAX_ADDED`` lines, spread over at most
  ``THIN_MAX_HUNKS`` hunks, mentioning a hook entry point.
* ``INVASIVE_PATCH`` -- a patched upstream file that edits existing upstream
  content beyond the thin-hook shape. Tracked with exact file count and
  hunk/added/removed line budgets.

Only the Python standard library is used. All output is deterministic:
files are walked in sorted order, patch hunks are parsed top-down, and the
report contains no timestamps.

Usage::

    python3 scripts/audit_upstream_rebase_surface.py --check   # verify report in sync + within budget
    python3 scripts/audit_upstream_rebase_surface.py --write   # regenerate docs/reports/upstream-rebase-surface.json
"""

from __future__ import annotations

import argparse
import json
import re
import sys
from dataclasses import dataclass, field
from pathlib import Path

REPO = Path(__file__).resolve().parents[1]

REPORT_REL = Path("docs/reports/upstream-rebase-surface.json")

# Invasive-patch budgets: the rebase surface stays bounded and never grows
# silently. --check fails when any cap is exceeded OR when a rescan differs
# from the committed report (drift requires an explicit --write + review).
MAX_INVASIVE_FILES = 24
MAX_INVASIVE_HUNKS = 48
MAX_INVASIVE_ADDED = 300
MAX_INVASIVE_REMOVED = 40

# Thin-hook shape for a patched upstream file: pure additions only, small,
# and visibly a hook call rather than a rewrite.
THIN_MAX_HUNKS = 2
THIN_MAX_ADDED = 15
HOOK_MENTION_RE = re.compile(r"[Hh]ook")

SUBSYSTEMS = ("CAS", "PureTH", "PkgCas", "Ghcd", "Mstg", "CCS", "Frontend")

# (keyword-substring, subsystem) in priority order; first hit wins.
# PkgCas precedes CAS because "pkgcas" contains "cas"; "prof" is excluded
# because it false-matches "profile" (S0Profile). Unrecognised
# platform/backend paths fall through to Frontend, the upstream-integration
# owner.
SUBSYSTEM_KEYWORDS = (
    (("pkgcas", "pkg-cas", "pkg_cas", "package"), "PkgCas"),
    (("cas", "semhash", "declscc", "scc"), "CAS"),
    (("pureth", "pure-th", "pure_th"), "PureTH"),
    (("ghcd",), "Ghcd"),
    (("mstg", "jstg"), "Mstg"),
    (("ccs", "cost"), "CCS"),
)

HOOK_BASENAME_RE = re.compile(r"(Hook|Hooks|HookAdapter|Plugin)\.(hs|java)$")

ADDITIVE_MODULE_RE = re.compile(r"^module\s+(GhcJvm|GHC)\.", re.MULTILINE)

EXCLUDE_DIR_NAMES = frozenset(
    {
        ".git",
        ".worktrees",
        ".build",
        "target",
        "oracle",
        "agent-scratch",
        "__pycache__",
        ".gradle",
        "node_modules",
        "fixtures",
        "observed",
        "corpus",
        "fakes",
    }
)


@dataclass
class SurfaceItem:
    path: str  # repo-relative posix path, or upstream path for patched files
    klass: str  # ADDITIVE_NEW_MODULE | THIN_HOOK_SEAM | INVASIVE_PATCH
    subsystem: str
    source: str | None = None  # patch file that touches this path, if any
    hunks: int = 0
    added: int = 0
    removed: int = 0


@dataclass
class PatchFileStat:
    path: str  # repo-relative posix path of the .patch file
    files: dict = field(default_factory=dict)  # upstream path -> [hunks, added, removed, hook_mention]


def subsystem_of(text: str) -> str:
    lowered = text.lower()
    for keywords, subsystem in SUBSYSTEM_KEYWORDS:
        if any(k in lowered for k in keywords):
            return subsystem
    return "Frontend"


def _excluded(rel: Path) -> bool:
    return any(part in EXCLUDE_DIR_NAMES for part in rel.parts)


def iter_repo_files(root: Path):
    """Yield repo-relative posix paths of candidate source files, sorted."""
    out: list[str] = []
    for base in ("frontend", "native-hs", "jvm", "patches"):
        top = root / base
        if not top.is_dir():
            continue
        for path in sorted(top.rglob("*")):
            if not path.is_file():
                continue
            rel = path.relative_to(root)
            if _excluded(rel):
                continue
            out.append(rel.as_posix())
    return sorted(set(out))


def parse_patch_file(path: Path) -> PatchFileStat | None:
    """Parse one unified-diff .patch; None when it holds no diff (fail closed upstream)."""
    try:
        raw = path.read_bytes()
    except OSError:
        return None
    if b"\x00" in raw:
        return None
    stat = PatchFileStat(path="<unset>")
    current: str | None = None
    in_diff = False
    for line in raw.decode("utf-8", errors="replace").splitlines():
        if line.startswith("diff --git"):
            in_diff = True
            m = re.search(r" b/(.+)$", line)
            if not m:
                return None  # malformed header: refuse to guess
            current = m.group(1)
            stat.files[current] = [0, 0, 0, False]
        elif not in_diff:
            continue
        elif line.startswith("@@ "):
            stat.files[current][0] += 1
        elif line.startswith("+++ ") or line.startswith("--- "):
            pass
        elif line.startswith("+"):
            stat.files[current][1] += 1
            if HOOK_MENTION_RE.search(line):
                stat.files[current][3] = True
        elif line.startswith("-"):
            stat.files[current][2] += 1
    if not stat.files:
        return None
    return stat


def scan_root(root: Path) -> tuple[list[SurfaceItem], list[str]]:
    """Scan *root*; return (items, unparsed_patch_files). Deterministic."""
    items: list[SurfaceItem] = []
    unparsed: list[str] = []
    rels = iter_repo_files(root)

    # 1. Patches: every touched upstream file is invasive unless it has the
    # exact thin-hook shape (pure small addition mentioning a hook).
    patch_paths = sorted(r for r in rels if r.endswith(".patch"))
    for rel in patch_paths:
        stat = parse_patch_file(root / rel)
        if stat is None:
            unparsed.append(rel)
            continue
        stat.path = rel
        for upstream in sorted(stat.files):
            hunks, added, removed, hook = stat.files[upstream]
            thin = (
                removed == 0
                and hunks <= THIN_MAX_HUNKS
                and added <= THIN_MAX_ADDED
                and hook
            )
            klass = "THIN_HOOK_SEAM" if thin else "INVASIVE_PATCH"
            items.append(
                SurfaceItem(
                    path=upstream,
                    klass=klass,
                    subsystem=subsystem_of(rel + "\n" + upstream),
                    source=rel,
                    hunks=hunks,
                    added=added,
                    removed=removed,
                )
            )

    # 2. Hook seam modules (name shape, production sources only).
    hook_rels: set[str] = set()
    for rel in rels:
        if rel.endswith(".patch"):
            continue
        name = rel.rsplit("/", 1)[-1]
        if not HOOK_BASENAME_RE.search(name):
            continue
        if not (rel.endswith(".hs") or rel.endswith(".java")):
            continue
        if "/test/" in rel or "/tests/" in rel:
            continue
        if name.startswith("test_") or name.startswith("Test"):
            continue
        hook_rels.add(rel)
        items.append(
            SurfaceItem(path=rel, klass="THIN_HOOK_SEAM", subsystem=subsystem_of(rel))
        )

    # 3. Additive modules: our own namespaces, never an upstream path.
    for rel in rels:
        if rel in hook_rels or rel.endswith(".patch"):
            continue
        is_additive = False
        if rel.endswith(".hs"):
            if rel.startswith("patches/ghc/plugin/"):
                # Standalone adapter/plugin sources: new files, no upstream
                # file edited, whether or not they carry a module header.
                is_additive = True
            else:
                try:
                    head = (root / rel).read_bytes()[:4096].decode(
                        "utf-8", errors="replace"
                    )
                except OSError:
                    continue
                if ADDITIVE_MODULE_RE.search(head):
                    is_additive = True
        elif rel.endswith(".py"):
            if re.match(r"patches/ghc/(adapter|sentinel|identity)/[^/]+\.py$", rel):
                base = rel.rsplit("/", 1)[-1]
                if not base.startswith("test_"):
                    is_additive = True
        if rel == "patches/ghc/sentinel/Sentinel.hs":
            is_additive = True
        if is_additive:
            items.append(
                SurfaceItem(
                    path=rel, klass="ADDITIVE_NEW_MODULE", subsystem=subsystem_of(rel)
                )
            )

    items.sort(key=lambda it: (it.path, it.source or "", it.klass))
    return items, sorted(unparsed)


def build_report(root: Path) -> dict:
    items, unparsed = scan_root(root)
    by_sub: dict[str, dict] = {
        s: {
            "additive_new_module": 0,
            "thin_hook_seam": 0,
            "invasive_files": 0,
            "invasive_hunks": 0,
            "invasive_added": 0,
            "invasive_removed": 0,
        }
        for s in SUBSYSTEMS
    }
    summary = {
        "additive_new_module": 0,
        "thin_hook_seam": 0,
        "invasive_patch_files": 0,
        "invasive_hunks": 0,
        "invasive_added": 0,
        "invasive_removed": 0,
    }
    doc_items = []
    for it in items:
        bucket = by_sub[it.subsystem]
        if it.klass == "ADDITIVE_NEW_MODULE":
            summary["additive_new_module"] += 1
            bucket["additive_new_module"] += 1
        elif it.klass == "THIN_HOOK_SEAM":
            summary["thin_hook_seam"] += 1
            bucket["thin_hook_seam"] += 1
        else:
            summary["invasive_patch_files"] += 1
            summary["invasive_hunks"] += it.hunks
            summary["invasive_added"] += it.added
            summary["invasive_removed"] += it.removed
            bucket["invasive_files"] += 1
            bucket["invasive_hunks"] += it.hunks
            bucket["invasive_added"] += it.added
            bucket["invasive_removed"] += it.removed
        doc_items.append(
            {
                "path": it.path,
                "class": it.klass,
                "subsystem": it.subsystem,
                "source": it.source,
                "hunks": it.hunks,
                "added": it.added,
                "removed": it.removed,
            }
        )
    summary["total_items"] = len(items)
    return {
        "version": 1,
        "spec": "Additive-First GHC Customisations & Low-Friction Upstream Rebase Discipline",
        "scope": {
            "scan_dirs": ["frontend", "native-hs", "jvm", "patches"],
            "patch_glob": "patches/**/*.patch",
            "additive_namespaces": ["GhcJvm.*", "GHC.*"],
            "hook_name_shape": "(Hook|Hooks|HookAdapter|Plugin).(hs|java), production sources only",
            "thin_hook_shape": {
                "removed_must_be_zero": True,
                "max_hunks": THIN_MAX_HUNKS,
                "max_added": THIN_MAX_ADDED,
                "requires_hook_mention": True,
            },
            "excluded_dir_names": sorted(EXCLUDE_DIR_NAMES),
        },
        "budgets": {
            "max_invasive_files": MAX_INVASIVE_FILES,
            "max_invasive_hunks": MAX_INVASIVE_HUNKS,
            "max_invasive_added": MAX_INVASIVE_ADDED,
            "max_invasive_removed": MAX_INVASIVE_REMOVED,
        },
        "summary": summary,
        "subsystems": by_sub,
        "unparsed_patch_files": unparsed,
        "items": doc_items,
    }


def check_budgets(report: dict) -> list[str]:
    problems = []
    s = report["summary"]
    b = report["budgets"]
    if s["invasive_patch_files"] > b["max_invasive_files"]:
        problems.append(
            f"invasive files {s['invasive_patch_files']} > budget {b['max_invasive_files']}"
        )
    if s["invasive_hunks"] > b["max_invasive_hunks"]:
        problems.append(
            f"invasive hunks {s['invasive_hunks']} > budget {b['max_invasive_hunks']}"
        )
    if s["invasive_added"] > b["max_invasive_added"]:
        problems.append(
            f"invasive added lines {s['invasive_added']} > budget {b['max_invasive_added']}"
        )
    if s["invasive_removed"] > b["max_invasive_removed"]:
        problems.append(
            f"invasive removed lines {s['invasive_removed']} > budget {b['max_invasive_removed']}"
        )
    for rel in report.get("unparsed_patch_files", []):
        problems.append(f"unparsed patch (refusing to guess surface): {rel}")
    return problems


def render_canonical(report: dict) -> str:
    return json.dumps(report, indent=2, sort_keys=False) + "\n"


def main(argv: list[str] | None = None) -> int:
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("--root", default=str(REPO), help="repository root to scan")
    parser.add_argument("--report", default=None, help="report path override")
    parser.add_argument("--write", action="store_true", help="regenerate the report")
    parser.add_argument("--check", action="store_true", help="verify report in sync + within budget")
    args = parser.parse_args(argv)
    root = Path(args.root)
    report_path = Path(args.report) if args.report else root / REPORT_REL

    if args.write:
        report = build_report(root)
        report_path.parent.mkdir(parents=True, exist_ok=True)
        report_path.write_text(render_canonical(report), encoding="utf-8")
        print(f"wrote {report_path}")
        print(json.dumps(report["summary"], indent=2))
        return 0

    if args.check:
        if not report_path.is_file():
            print(f"missing report: {report_path} (run --write)", file=sys.stderr)
            return 1
        committed = json.loads(report_path.read_text(encoding="utf-8"))
        fresh = build_report(root)
        if fresh != committed:
            print("report drift: rescan differs from committed report", file=sys.stderr)
            print("run --write and review the diff before committing", file=sys.stderr)
            return 1
        problems = check_budgets(fresh)
        if problems:
            for p in problems:
                print(f"budget violated: {p}", file=sys.stderr)
            return 1
        print(f"rebase surface OK: {json.dumps(fresh['summary'])}")
        return 0

    report = build_report(root)
    print(json.dumps(report["summary"], indent=2))
    return 0


if __name__ == "__main__":
    raise SystemExit(main())
