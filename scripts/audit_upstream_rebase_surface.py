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

    python3 scripts/audit_upstream_rebase_surface.py --check        # verify report in sync + within budget
    python3 scripts/audit_upstream_rebase_surface.py --write        # regenerate docs/reports/upstream-rebase-surface.json
    python3 scripts/audit_upstream_rebase_surface.py --drill        # canned 9.14 -> 9.16 dry-run table
    python3 scripts/audit_upstream_rebase_surface.py --drill-json delta.json
    python3 scripts/audit_upstream_rebase_surface.py --patch-audit  # Slice 3: live patch-queue & hunk risk scan
    python3 scripts/audit_upstream_rebase_surface.py --api-tier-audit  # Slice 4: GHC import tier scan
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

# Note [Batch 139 single-pass hot paths]: ``parse_patch_file`` evaluated
# one ``re.search`` per ``diff --git`` line (recompiled each time) and
# ``subsystem_of`` ran one substring scan per keyword per item. Both are
# precompiled once here: the diff-header extractor and one alternation
# per subsystem keyword group (existence per group is all the priority
# loop needs, so the alternation result is identical to the ``any(...)``
# scan). Outputs are byte-identical.
_DIFF_GIT_B_RE = re.compile(r" b/(.+)$")

_ADDITIVE_PY_RE = re.compile(r"patches/ghc/(adapter|sentinel|identity)/[^/]+\.py$")

_SUBSYSTEM_RES: tuple[tuple[re.Pattern[str], str], ...] = tuple(
    (re.compile("|".join(re.escape(k) for k in keywords)), subsystem)
    for keywords, subsystem in SUBSYSTEM_KEYWORDS
)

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
    for rx, subsystem in _SUBSYSTEM_RES:
        if rx.search(lowered):
            return subsystem
    return "Frontend"


def _excluded(rel: Path) -> bool:
    return any(part in EXCLUDE_DIR_NAMES for part in rel.parts)


def iter_repo_files(root: Path):
    """Yield repo-relative posix paths of candidate source files, sorted."""
    # Note [Batch 139 single trailing sort]: the per-base ``sorted`` of
    # raw ``rglob`` order was pure waste (the final ``sorted(set(...))``
    # governs output order); one trailing sort covers all bases.
    out: list[str] = []
    for base in ("frontend", "native-hs", "jvm", "patches"):
        top = root / base
        if not top.is_dir():
            continue
        for path in top.rglob("*"):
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
            m = _DIFF_GIT_B_RE.search(line)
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
    # Note [Batch 139 single dispatch pass]: the three previous passes
    # over ``rels`` (patches, hook seams, additive modules) are one
    # dispatch loop now; per-path classification is unchanged and the
    # final sort governs item order, so the report is byte-identical.
    items: list[SurfaceItem] = []
    unparsed: list[str] = []
    rels = iter_repo_files(root)

    for rel in rels:
        # 1. Patches: every touched upstream file is invasive unless it
        # has the exact thin-hook shape (pure small addition mentioning
        # a hook).
        if rel.endswith(".patch"):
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
            continue

        # 2. Hook seam modules (name shape, production sources only).
        name = rel.rsplit("/", 1)[-1]
        if (
            HOOK_BASENAME_RE.search(name)
            and (rel.endswith(".hs") or rel.endswith(".java"))
            and "/test/" not in rel
            and "/tests/" not in rel
            and not name.startswith("test_")
            and not name.startswith("Test")
        ):
            items.append(
                SurfaceItem(
                    path=rel, klass="THIN_HOOK_SEAM", subsystem=subsystem_of(rel)
                )
            )
            continue

        # 3. Additive modules: our own namespaces, never an upstream path.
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
            if _ADDITIVE_PY_RE.match(rel):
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
        "version": 4,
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
        "adapter_boundary": build_adapter_boundary(root),
        "rebase_drill": build_rebase_drill(),
        "patch_queue_audit": build_patch_queue_audit(root),
        "api_tier_audit": build_api_tier_audit(root),
    }


# ---------------------------------------------------------------------------
# Slice 2: version-adapter boundary (INV-COMP-001 / INV-COMP-002) and the
# 9.14 -> 9.16 synthetic rebase drill.
#
# INV-COMP-001: the normative handoff is normalized, versioned JSTG after STG
# transformations/unarisation and before Cmm. The only modules that may touch
# GHC codegen internals are the hook-boundary owners below:
# GhcCompatAdapter.hs (the single-responsibility 9.14 compat shim owning the
# Stg/StgToCmm surface), Export.hs (the normalizing JSTG serializer, reaching
# codegen-input STG only through the adapter), MstgPlugin.hs (installs the
# post-unarise stgToCmmHook and calls the adapter's compatStgLFInfos), and
# Driver.hs (the extracted frontend driver, delegating to the codeGen
# fallback inside the installed hook; app/Main.hs is a thin entry point).
# Every other module under frontend/ and patches/ghc/ must go through
# these adapters and never import codegen internals directly.
#
# INV-COMP-002: JSTG is not a serialized dump of unstable GHC datatypes.
# Rendering whole GHC ASTs with dump entry points (showSDocUnsafe, pprStg,
# pprCore, interface-binary reads, --show-iface driving) is forbidden in every
# in-scope module, adapter owners included: diagnostics use stable refusal
# codes, never rendered AST. Bare `ppr`/`text` in internal assert messages
# (e.g. MstgPlugin's assertPpr) is diagnostics, not serialization, and stays
# allowed; only the dump tokens below are refused.
# ---------------------------------------------------------------------------

#: Scope of the adapter-boundary scan: the version-adapter side of the tree.
ADAPTER_SCOPE_DIRS = ("frontend", "patches/ghc")

#: Hook-boundary owners (INV-COMP-001): the only in-scope files that may
#: import GHC codegen internals. Explicit paths on purpose: a new owner needs
#: an explicit, reviewed edit here.
ADAPTER_OWNER_MODULES = frozenset(
    {
        "frontend/src/GhcJvm/Frontend/Export.hs",
        "frontend/src/GhcJvm/Frontend/MstgPlugin.hs",
        "frontend/src/GhcJvm/Frontend/GhcCompatAdapter.hs",
        "frontend/app/GhcJvm/Frontend/Driver.hs",
    }
)

#: GHC codegen-internal module prefixes. An *import* of one of these outside
#: ADAPTER_OWNER_MODULES is a version-adapter boundary violation.
CODEGEN_INTERNAL_PREFIXES = (
    "GHC.StgToCmm",
    "GHC.Cmm",
    "GHC.CmmToAsm",
    "GHC.StgToJS",
)

#: Raw unstable-AST dump tokens (INV-COMP-002). Forbidden in every in-scope
#: module, adapter owners included. Matched as line substrings (the boundary.py
#: precedent): in-scope code must not even name these entry points.
AST_DUMP_NEEDLES = (
    "showSDocUnsafe",
    "showSDocDump",
    "pprStg",
    "pprCore",
    "dumpStg",
    "readIface",
    "show-iface",
    "Iface.Binary",
)

#: Upstream core-GHC files that must never gain an invasive patch on rebase:
#: they are consumed only through the version adapter. A synthetic rebase
#: delta touching one of these is forbidden patch creep: HIGH, fail closed.
FORBIDDEN_CORE_PATCH_FILES = frozenset(
    {
        "compiler/GHC/Stg/Syntax.hs",
        "compiler/GHC/CoreToStg.hs",
        "compiler/GHC/Stg/Unarise.hs",
        "compiler/GHC/StgToCmm/Prim.hs",
        "compiler/GHC/Builtin/PrimOps.hs",
    }
)

#: JSTG schema version the adapter normalizes to (see Export.hs / JSTG-V2).
SUPPORTED_JSTG_SCHEMA = 2

_CODEGEN_ALT = "(%s)" % "|".join(
    p.split("GHC.", 1)[1] for p in CODEGEN_INTERNAL_PREFIXES
)
HS_CODEGEN_IMPORT_RE = re.compile(
    r"^\s*import\s+(?:qualified\s+)?GHC\.%s\b" % _CODEGEN_ALT
)
PY_CODEGEN_IMPORT_RE = re.compile(
    r"^\s*(?:import|from)\s+GHC\.%s\b" % _CODEGEN_ALT
)

DRILL_FROM_GHC = "9.14"
DRILL_TO_GHC = "9.16"


class DrillSchemaError(ValueError):
    """A synthetic rebase delta failed closed on schema validation."""


def iter_adapter_files(root: Path) -> list[str]:
    """Repo-relative posix paths of .hs/.py files under the adapter scope."""
    # Note [Batch 139 single trailing sort]: see ``iter_repo_files``.
    out: list[str] = []
    for base in ADAPTER_SCOPE_DIRS:
        top = root / base
        if not top.is_dir():
            continue
        for path in top.rglob("*"):
            if not path.is_file():
                continue
            if path.suffix not in {".hs", ".py"}:
                continue
            rel = path.relative_to(root)
            if _excluded(rel):
                continue
            out.append(rel.as_posix())
    return sorted(set(out))


def scan_adapter_boundary(root: Path) -> tuple[list[dict], int]:
    """Scan the adapter scope; return (violations, scanned_files).

    Deterministic: files in sorted order, violations in (path, line) order.
    Each violation is {"path", "line", "needle", "kind"} with kind one of
    "codegen-import" (outside an adapter owner) or "ast-dump" (anywhere).
    """
    violations: list[dict] = []
    rels = iter_adapter_files(root)
    for rel in rels:
        try:
            text = (root / rel).read_text(encoding="utf-8", errors="replace")
        except OSError:
            continue
        is_hs = rel.endswith(".hs")
        for lineno, line in enumerate(text.splitlines(), 1):
            if is_hs:
                m = HS_CODEGEN_IMPORT_RE.match(line)
                if m and rel not in ADAPTER_OWNER_MODULES:
                    violations.append(
                        {
                            "path": rel,
                            "line": lineno,
                            "needle": "GHC." + m.group(1),
                            "kind": "codegen-import",
                        }
                    )
                    continue
            else:
                m = PY_CODEGEN_IMPORT_RE.match(line)
                if m and rel not in ADAPTER_OWNER_MODULES:
                    violations.append(
                        {
                            "path": rel,
                            "line": lineno,
                            "needle": "GHC." + m.group(1),
                            "kind": "codegen-import",
                        }
                    )
                    continue
            for needle in AST_DUMP_NEEDLES:
                if needle in line:
                    violations.append(
                        {
                            "path": rel,
                            "line": lineno,
                            "needle": needle,
                            "kind": "ast-dump",
                        }
                    )
                    break
    violations.sort(key=lambda v: (v["path"], v["line"], v["needle"]))
    return violations, len(rels)


def build_adapter_boundary(root: Path) -> dict:
    violations, scanned = scan_adapter_boundary(root)
    return {
        "scope": list(ADAPTER_SCOPE_DIRS),
        "suffixes": [".hs", ".py"],
        "adapter_owners": sorted(ADAPTER_OWNER_MODULES),
        "scanned_files": scanned,
        "violations": violations,
    }


def check_adapter_boundary(section: dict) -> list[str]:
    problems = []
    for v in section.get("violations", []):
        problems.append(
            "adapter-boundary violation: %s line %d uses %s (%s)"
            % (v["path"], v["line"], v["needle"], v["kind"])
        )
    if section.get("scanned_files", 0) < 1:
        problems.append("adapter-boundary scan empty (fail closed: nothing scanned)")
    return problems


def _as_str_list(value: object, field: str) -> list[str]:
    if not isinstance(value, list) or any(
        not isinstance(item, str) for item in value
    ):
        raise DrillSchemaError("delta field %r must be a list of strings" % field)
    return sorted(set(value))


def parse_delta(obj: object) -> dict:
    """Validate a synthetic rebase delta; fail closed on schema mismatch."""
    if not isinstance(obj, dict):
        raise DrillSchemaError("delta must be a JSON object")
    known = {
        "from_ghc",
        "to_ghc",
        "added_primops",
        "removed_primops",
        "new_stg_constructors",
        "changed_stg_constructors",
        "patched_core_files",
        "jstg_schema",
    }
    unknown = sorted(set(obj) - known)
    if unknown:
        raise DrillSchemaError("unknown delta field(s): %s" % ", ".join(unknown))
    delta: dict = {
        "from_ghc": obj.get("from_ghc", DRILL_FROM_GHC),
        "to_ghc": obj.get("to_ghc", DRILL_TO_GHC),
        "jstg_schema": obj.get("jstg_schema", SUPPORTED_JSTG_SCHEMA),
    }
    if not isinstance(delta["from_ghc"], str) or not isinstance(
        delta["to_ghc"], str
    ):
        raise DrillSchemaError("delta field 'from_ghc'/'to_ghc' must be strings")
    if not isinstance(delta["jstg_schema"], int):
        raise DrillSchemaError("delta field 'jstg_schema' must be an integer")
    for field in (
        "added_primops",
        "removed_primops",
        "new_stg_constructors",
        "changed_stg_constructors",
        "patched_core_files",
    ):
        delta[field] = _as_str_list(obj.get(field, []), field)
    return delta


def score_rebase_delta(delta: dict) -> dict:
    """Score a validated synthetic delta: LOW / MED / HIGH, fail_closed bool.

    Pure function of the delta; reasons are sorted for determinism.
    HIGH always fails closed: schema mismatch, forbidden core-GHC patch
    creep, removed PrimOps, or changed STG constructor shapes. Additive-only
    changes (new PrimOps / new STG constructors) score MED: adapter isolation
    holds, with an adapter-extension work item. Anything else is LOW.
    """
    reasons: list[str] = []
    risk = "LOW"
    if delta["jstg_schema"] != SUPPORTED_JSTG_SCHEMA:
        risk = "HIGH"
        reasons.append(
            "schema mismatch: delta speaks JSTG schema %d, adapter supports %d"
            % (delta["jstg_schema"], SUPPORTED_JSTG_SCHEMA)
        )
    creep = sorted(set(delta["patched_core_files"]) & FORBIDDEN_CORE_PATCH_FILES)
    if creep:
        risk = "HIGH"
        reasons.append(
            "forbidden core-GHC patch creep: %s (consume via the version adapter)"
            % ", ".join(creep)
        )
    removed = delta["removed_primops"]
    changed = delta["changed_stg_constructors"]
    if removed or changed:
        risk = "HIGH"
        if removed:
            reasons.append(
                "breaking PrimOp removal: %s (adapter PrimOp table needs surgery)"
                % ", ".join(removed)
            )
        if changed:
            reasons.append(
                "breaking STG shape change: %s (normalizer shape change)"
                % ", ".join(changed)
            )
    if risk == "LOW" and (
        delta["added_primops"] or delta["new_stg_constructors"]
    ):
        risk = "MED"
        parts = []
        if delta["added_primops"]:
            parts.append("new PrimOps: %s" % ", ".join(delta["added_primops"]))
        if delta["new_stg_constructors"]:
            parts.append(
                "new STG constructors: %s" % ", ".join(delta["new_stg_constructors"])
            )
        reasons.append(
            "additive delta (%s): adapter isolation holds, extension work item"
            % "; ".join(parts)
        )
    if risk == "LOW":
        reasons.append("no AST/PrimOp/schema/core-patch delta: clean rebase")
    return {"risk": risk, "reasons": reasons, "fail_closed": risk == "HIGH"}


#: Canned 9.14 -> 9.16 dry-run deltas: (name, raw delta, expected risk,
#: expected fail_closed). Synthetic PrimOp/constructor names carry a Synth
#: prefix so they can never be mistaken for real upstream identifiers.
CANNED_DRILLS: tuple = (
    ("clean-9.14-9.16", {}, "LOW", False),
    (
        "additive-9.14-9.16",
        {
            "added_primops": ["SynthPrimAddWordC"],
            "new_stg_constructors": ["SynthStgConSccTick"],
        },
        "MED",
        False,
    ),
    (
        "breaking-primop-9.14-9.16",
        {"removed_primops": ["SynthPrimOldNarrow"]},
        "HIGH",
        True,
    ),
    (
        "breaking-ast-9.14-9.16",
        {"changed_stg_constructors": ["SynthStgRhsChanged"]},
        "HIGH",
        True,
    ),
    (
        "core-creep-9.14-9.16",
        {"patched_core_files": ["compiler/GHC/Stg/Syntax.hs"]},
        "HIGH",
        True,
    ),
    ("schema-mismatch-9.14-9.16", {"jstg_schema": 3}, "HIGH", True),
)


def build_rebase_drill() -> dict:
    canned = []
    for name, raw, _expected_risk, _expected_closed in CANNED_DRILLS:
        scored = score_rebase_delta(parse_delta(dict(raw)))
        canned.append(
            {
                "name": name,
                "risk": scored["risk"],
                "fail_closed": scored["fail_closed"],
                "reasons": scored["reasons"],
            }
        )
    return {
        "from_ghc": DRILL_FROM_GHC,
        "to_ghc": DRILL_TO_GHC,
        "supported_jstg_schema": SUPPORTED_JSTG_SCHEMA,
        "risk_scale": ["LOW", "MED", "HIGH"],
        "forbidden_core_patch_files": sorted(FORBIDDEN_CORE_PATCH_FILES),
        "canned": canned,
    }


def verify_canned_drills() -> list[str]:
    """Self-test: every canned drill must score its pinned risk."""
    problems = []
    for name, raw, expected_risk, expected_closed in CANNED_DRILLS:
        try:
            scored = score_rebase_delta(parse_delta(dict(raw)))
        except DrillSchemaError as exc:
            problems.append("canned drill %s malformed: %s" % (name, exc))
            continue
        if scored["risk"] != expected_risk or scored["fail_closed"] != expected_closed:
            problems.append(
                "canned drill %s scored %s/%s, expected %s/%s"
                % (
                    name,
                    scored["risk"],
                    scored["fail_closed"],
                    expected_risk,
                    expected_closed,
                )
            )
    return problems


# ---------------------------------------------------------------------------
# Slice 3: patch-queue & hunk risk scanner (INV-COMP-001..004, additive-first).
#
# Scope is exactly the pinned overlay queue ``patches/ghc/`` (recursive
# ``*.patch`` in sorted order): the quilt series that would be rebased onto
# the next GHC. Every unified diff is parsed deterministically: all
# ``---``/``+++``/``@@`` hunks with old-file line ranges, per-file net
# added/deleted lines, and touched GHC subsystems. Each touched upstream file
# is classified as an isolated ``hook`` touch (path names a hook/plugin
# seam) or a ``core-edit`` (any other upstream file).
#
# Detections (all fail closed via --check):
# * overlapping old-file line ranges from different patch files on the same
#   upstream file, plus any multi-patch contention on one upstream file;
# * forbidden core GHC patch creep (FORBIDDEN_CORE_PATCH_FILES, shared with
#   the Slice 2 drill): version-adapter territory, never patched directly;
# * undocumented patches whose leading header (text before the first
#   ``diff --git``) carries no rationale keyword (Subject/rationale/purpose/
#   motivation/background/reason/why/because);
# * malformed patches (no diff, bad ``diff --git``/``@@`` headers, illegal
#   hunk-body lines, NUL bytes): recorded, never guessed.
#
# Note [mbox trailer]: a line that is exactly ``--`` or starts with ``-- ``
# followed by a digit ends patch content (git-format-patch signature). It is
# skipped, not counted as a removed line and not flagged as malformed.
# ---------------------------------------------------------------------------

#: The pinned overlay queue this slice owns. Other ``patches/*`` trees
#: (arch ports, driver cutovers, test fixtures) belong to their own slices.
PATCH_QUEUE_DIR = "patches/ghc"

RATIONALE_RE = re.compile(
    r"(?i)\b(subject|rationale|purpose|motivation|background|reason|because|why)\b"
)

HUNK_RE = re.compile(r"^@@ -(\d+)(?:,(\d+))? \+(\d+)(?:,(\d+))? @@")

DIFF_GIT_RE = re.compile(r"^diff --git a/(.+) b/(.+)$")

HOOK_PATH_RE = re.compile(r"(?i)(hook|plugin)")

MBOX_TRAILER_RE = re.compile(r"^--( |$)")


def _hunk_interval(start: int, count: int | None) -> tuple[int, int]:
    """Half-open old-file interval for a hunk; a zero-count hunk is a point."""
    count = 1 if not count else count
    return (start, start + count)


def _intervals_overlap(a_start: int, a_end: int, b_start: int, b_end: int) -> bool:
    """Half-open overlap predicate (single evaluation point for the sweep)."""
    return a_start < b_end and b_start < a_end


def parse_queue_patch(raw: bytes) -> dict:
    """Parse one queue patch; fail closed on bytes/structure, never guess.

    Returns {"documented", "files": {upstream: {"hunks": [...], "added",
    "removed"}}, "errors": [...]}. ``hunks`` entries carry old/new
    start/count integers for contention analysis.
    """
    errors: list[str] = []
    files: dict[str, dict] = {}
    if b"\x00" in raw:
        return {"documented": False, "files": files, "errors": ["NUL bytes: not a text diff"]}
    text = raw.decode("utf-8", errors="replace")
    lines = text.splitlines()
    first_diff = next(
        (i for i, line in enumerate(lines) if line.startswith("diff --git")), None
    )
    if first_diff is None:
        return {
            "documented": bool(RATIONALE_RE.search(text)),
            "files": files,
            "errors": ["no unified-diff hunks (missing diff --git header)"],
        }
    documented = bool(RATIONALE_RE.search("\n".join(lines[:first_diff])))
    current: str | None = None
    in_hunk = False
    ended = False
    for lineno, line in enumerate(lines[first_diff:], first_diff + 1):
        if ended:
            continue
        if MBOX_TRAILER_RE.match(line):
            ended = True
            in_hunk = False
            continue
        if line.startswith("diff --git"):
            m = DIFF_GIT_RE.match(line)
            if not m:
                errors.append("line %d: malformed diff --git header" % lineno)
                current = None
                in_hunk = False
                continue
            current = m.group(2)
            files.setdefault(current, {"hunks": [], "added": 0, "removed": 0})
            in_hunk = False
            continue
        if current is None:
            continue
        if line.startswith("@@ "):
            m = HUNK_RE.match(line)
            if not m:
                errors.append("line %d: malformed hunk header" % lineno)
                in_hunk = False
                continue
            old_start, old_count, new_start, new_count = (
                int(m.group(1)),
                int(m.group(2)) if m.group(2) is not None else 1,
                int(m.group(3)),
                int(m.group(4)) if m.group(4) is not None else 1,
            )
            files[current]["hunks"].append(
                {
                    "old_start": old_start,
                    "old_count": old_count,
                    "new_start": new_start,
                    "new_count": new_count,
                }
            )
            in_hunk = True
            continue
        if line.startswith("--- ") or line.startswith("+++ "):
            continue
        if in_hunk:
            if line[:1] in (" ", "+", "-", "\\"):
                if line.startswith("+"):
                    files[current]["added"] += 1
                elif line.startswith("-"):
                    files[current]["removed"] += 1
            else:
                errors.append("line %d: illegal hunk-body line" % lineno)
                in_hunk = False
        # Outside a hunk, metadata (index/mode lines) is ignored, not refused.
    return {"documented": documented, "files": files, "errors": sorted(set(errors))}


def queue_file_kind(upstream: str) -> str:
    """Isolated ``hook`` seam touch vs any other ``core-edit`` upstream file."""
    return "hook" if HOOK_PATH_RE.search(upstream) else "core-edit"


def build_patch_queue_audit(root: Path) -> dict:
    """Scan PATCH_QUEUE_DIR; return the deterministic ``patch_queue_audit`` section."""
    base = root / PATCH_QUEUE_DIR
    rels = (
        sorted(p.relative_to(root).as_posix() for p in base.rglob("*.patch") if p.is_file())
        if base.is_dir()
        else []
    )
    per_patch: list[dict] = []
    by_file: dict[str, dict] = {}  # upstream -> {"patches": set, "hunks": [(rel, start, end)]}
    undocumented: list[str] = []
    malformed: list[dict] = []
    for rel in rels:
        try:
            raw = (root / rel).read_bytes()
        except OSError:
            malformed.append({"patch": rel, "errors": ["unreadable patch file"]})
            continue
        parsed = parse_queue_patch(raw)
        if parsed["errors"]:
            malformed.append({"patch": rel, "errors": parsed["errors"]})
        if not parsed["documented"]:
            undocumented.append(rel)
        entry: dict = {
            "patch": rel,
            "documented": parsed["documented"],
            "files": sorted(parsed["files"]),
            "hunks": 0,
            "added": 0,
            "removed": 0,
            "core_edits": [],
            "hook_only": [],
        }
        for upstream in sorted(parsed["files"]):
            info = parsed["files"][upstream]
            entry["hunks"] += len(info["hunks"])
            entry["added"] += info["added"]
            entry["removed"] += info["removed"]
            kind = queue_file_kind(upstream)
            if kind == "hook":
                entry["hook_only"].append(upstream)
            else:
                entry["core_edits"].append(upstream)
            slot = by_file.setdefault(upstream, {"patches": set(), "hunks": []})
            slot["patches"].add(rel)
            for hunk in info["hunks"]:
                interval = _hunk_interval(hunk["old_start"], hunk["old_count"])
                slot["hunks"].append((rel,) + interval)
        entry["core_edits"].sort()
        entry["hook_only"].sort()
        per_patch.append(entry)
    core_edit_files: list[str] = []
    hook_only_files: list[str] = []
    multi_patch_files: list[dict] = []
    overlapping: list[dict] = []
    forbidden: list[dict] = []
    total_hunks = total_added = total_removed = 0
    for upstream in sorted(by_file):
        slot = by_file[upstream]
        patches = sorted(slot["patches"])
        if queue_file_kind(upstream) == "hook":
            hook_only_files.append(upstream)
        else:
            core_edit_files.append(upstream)
        if len(patches) > 1:
            multi_patch_files.append({"file": upstream, "patches": patches})
        # Note [Batch 139 sweep-line contention]: hunks arrive sorted
        # by (start, end, patch), so only predecessors whose end extends
        # past the current start can overlap it — the inner scan touches
        # the active window instead of all later hunks. The emitted pair
        # set is identical to the previous O(H^2) double loop (a pruned
        # predecessor provably cannot overlap the current hunk), and the
        # trailing sort governs output order.
        ordered = sorted(slot["hunks"], key=lambda h: (h[1], h[2], h[0]))
        active: list[tuple[str, int, int]] = []
        for rel0, a_start, a_end in ordered:
            active = [a for a in active if a[2] > a_start]
            for rel_a, b_start, b_end in active:
                if rel_a == rel0:
                    continue
                if _intervals_overlap(b_start, b_end, a_start, a_end):
                    overlapping.append(
                        {
                            "file": upstream,
                            "patch_a": rel_a,
                            "patch_b": rel0,
                            "range_a": [b_start, b_end],
                            "range_b": [a_start, a_end],
                        }
                    )
            active.append((rel0, a_start, a_end))
        if upstream in FORBIDDEN_CORE_PATCH_FILES:
            forbidden.append({"file": upstream, "patches": patches})
    for entry in per_patch:
        total_hunks += entry["hunks"]
        total_added += entry["added"]
        total_removed += entry["removed"]
    overlapping.sort(
        key=lambda o: (o["file"], o["patch_a"], o["patch_b"], o["range_a"], o["range_b"])
    )
    malformed.sort(key=lambda m: m["patch"])
    undocumented.sort()
    status = (
        "clean"
        if not (overlapping or multi_patch_files or forbidden or undocumented or malformed)
        else "attention"
    )
    return {
        "patch_dir": PATCH_QUEUE_DIR,
        "patch_files": rels,
        "files_touched": len(by_file),
        "total_hunks": total_hunks,
        "total_added": total_added,
        "total_removed": total_removed,
        "core_edit_files": sorted(core_edit_files),
        "hook_only_files": sorted(hook_only_files),
        "multi_patch_files": multi_patch_files,
        "overlapping_contentions": overlapping,
        "forbidden_core_hits": sorted(forbidden, key=lambda f: f["file"]),
        "undocumented_patches": undocumented,
        "malformed_patches": malformed,
        "per_patch": per_patch,
        "status": status,
    }


def check_patch_queue_audit(section: dict) -> list[str]:
    """Fail-closed --check gate for the Slice 3 patch-queue audit."""
    problems = []
    for entry in section.get("overlapping_contentions", []):
        problems.append(
            "patch-queue overlap: %s hunks overlap between %s %s and %s %s"
            % (
                entry["file"],
                entry["patch_a"],
                entry["range_a"],
                entry["patch_b"],
                entry["range_b"],
            )
        )
    for entry in section.get("multi_patch_files", []):
        problems.append(
            "patch-queue contention: %s touched by %s"
            % (entry["file"], ", ".join(entry["patches"]))
        )
    for entry in section.get("forbidden_core_hits", []):
        problems.append(
            "patch-queue forbidden core edit: %s by %s (consume via the version adapter)"
            % (entry["file"], ", ".join(entry["patches"]))
        )
    for rel in section.get("undocumented_patches", []):
        problems.append(
            "patch-queue undocumented patch (missing rationale header): %s" % rel
        )
    for entry in section.get("malformed_patches", []):
        problems.append(
            "patch-queue malformed patch: %s: %s" % (entry["patch"], "; ".join(entry["errors"]))
        )
    return problems


# ---------------------------------------------------------------------------
# Slice 4: GHC module import tier classifier (INV-COMP-001..004).
#
# Scope is every `import ... GHC.*` line in every `.hs`/`.hs-boot` file
# under `frontend/src/` and `patches/ghc/` (repository fixture, corpus,
# observed, and fakes directories excluded, as in every other slice: they
# are test-data inputs, not adapter code). Parsing is line-based, like the
# Slice 2 boundary scan: one `import [qualified] GHC[.Sub...]` per line;
# a module name split across lines is not recognised (fail closed: such a
# file would need review, and GHC import lists never require wrapping the
# module name itself).
#
# Each imported GHC module classifies deterministically into exactly one
# tier (INV-COMP-003: compatibility claims name the GHC source profile, so
# the surface we touch must be enumerated, not guessed):
# * Tier 1 (Public Plugin/Driver API) -- stable upstream plugin/driver
#   surface plus stable base/utility families. Importable from any
#   in-scope file.
# * Tier 2 (Sanctioned Adapter Boundary) -- deep compiler internals that
#   only the version-adapter owners may name. TIER_2_OWNERS is a strict
#   per-module owner allowlist: admitting a new (module, file) pair needs
#   an explicit, reviewed edit here.
# * Tier 3 (Disallowed Private Internal) -- every other GHC.* module.
#   Never importable from an in-scope file: always a violation.
#
# --check fails closed on any violation, on tier-2 record growth above
# MAX_TIER2_IMPORTS, and on any tier-3 record (budget zero).
# ---------------------------------------------------------------------------

#: Scope of the import-tier scan: the version-adapter side of the tree that
#: may name GHC compiler modules at all.
API_TIER_SCOPE_DIRS = ("frontend/src", "patches/ghc")

API_TIER_SUFFIXES = (".hs", ".hs-boot")

#: Tier display names, in classification order.
API_TIER_NAMES = {
    "tier1": "Tier 1 (Public Plugin/Driver API)",
    "tier2": "Tier 2 (Sanctioned Adapter Boundary)",
    "tier3": "Tier 3 (Disallowed Private Internal)",
}

#: Tier 1: stable public plugin/driver API modules, importable from any
#: in-scope file. New membership needs an explicit, reviewed edit here.
TIER_1_MODULES = frozenset(
    {
        "GHC",
        "GHC.Plugins",
        "GHC.Driver.Plugins",
        "GHC.Driver.Monad",
        "GHC.Driver.Env",
        "GHC.Driver.Session",
        "GHC.Driver.Hooks",
        "GHC.Tc.Plugin",
        "GHC.Tc.Types",
        "GHC.Core.Opt.Monad",
        "GHC.Core.Opt.Pipeline.Types",
        "GHC.Exts",
        "GHC.TypeLits",
        "GHC.TypeNats",
        "GHC.Float",
        "GHC.Platform",
        "GHC.Version",
        "GHC.Unit.Finder",
    }
)

#: Tier 1 by family prefix: stable base/utility surface (types, units,
#: data, diagnostics, builtin names) that upstream renames only with a
#: major, announced break.
TIER_1_PREFIXES = (
    "GHC.Builtin.",
    "GHC.Data.",
    "GHC.Types.",
    "GHC.Unit.",
    "GHC.Utils.",
)

#: Version-adapter hook-boundary owners (INV-COMP-001): the normalizing
#: JSTG serializer and the hook installer.
API_TIER_ADAPTER_OWNERS = (
    "frontend/src/GhcJvm/Frontend/Export.hs",
    "frontend/src/GhcJvm/Frontend/MstgPlugin.hs",
)

#: Typechecker-plugin owner: the sanctioned Tc plugin source.
API_TIER_TC_PLUGIN = "patches/ghc/plugin/Ac8TcPlugin.hs"

#: Version-adapter owner: the single-responsibility GHC 9.14 compat shim
#: that owns the volatile codegen-input surface (Stg + StgToCmm families).
#: Export.hs and MstgPlugin.hs reach that surface only through this module.
API_TIER_GHC_COMPAT_ADAPTER = "frontend/src/GhcJvm/Frontend/GhcCompatAdapter.hs"

#: Tier 2: sanctioned adapter-boundary internals with a strict per-module
#: owner allowlist. An explicit, reviewed edit here admits a new pair.
TIER_2_OWNERS: dict[str, tuple[str, ...]] = {
    "GHC.Core": (
        "frontend/src/GhcJvm/Frontend/Export.hs",
        API_TIER_GHC_COMPAT_ADAPTER,
    ),
    "GHC.Core.Coercion": (API_TIER_TC_PLUGIN,),
    "GHC.Core.DataCon": ("frontend/src/GhcJvm/Frontend/Export.hs",),
    "GHC.Core.Reduction": (API_TIER_TC_PLUGIN,),
    "GHC.Core.TyCon": (
        "frontend/src/GhcJvm/Frontend/Export.hs",
        API_TIER_TC_PLUGIN,
        API_TIER_GHC_COMPAT_ADAPTER,
    ),
    "GHC.Core.Type": (
        "frontend/src/GhcJvm/Frontend/Export.hs",
        API_TIER_TC_PLUGIN,
    ),
    "GHC.Core.TyCo.FVs": ("frontend/src/GhcJvm/Frontend/Export.hs",),
    "GHC.Core.TyCo.Rep": (
        "frontend/src/GhcJvm/Frontend/Export.hs",
        API_TIER_TC_PLUGIN,
    ),
    "GHC.Stg.Syntax": (API_TIER_GHC_COMPAT_ADAPTER,),
    "GHC.StgToCmm.Config": (API_TIER_GHC_COMPAT_ADAPTER,),
    "GHC.StgToCmm.Closure": (API_TIER_GHC_COMPAT_ADAPTER,),
    "GHC.StgToCmm.Layout": (API_TIER_GHC_COMPAT_ADAPTER,),
    "GHC.StgToCmm.Types": (API_TIER_GHC_COMPAT_ADAPTER,),
}

#: Import-tier budgets: the sanctioned surface never grows silently.
#: Tier 3 is disallowed everywhere, so its budget is zero.
MAX_TIER2_IMPORTS = 20
MAX_TIER3_IMPORTS = 0

HS_TIER_IMPORT_RE = re.compile(
    r"^\s*import\s+(?:qualified\s+)?(GHC(?:\.[A-Za-z0-9_']+)*)(?![\w.'])"
)


def classify_ghc_module(module: str) -> str:
    """Classify one GHC module name into "tier1" | "tier2" | "tier3"."""
    if module in TIER_1_MODULES or module.startswith(TIER_1_PREFIXES):
        return "tier1"
    if module in TIER_2_OWNERS:
        return "tier2"
    return "tier3"


def iter_api_tier_files(root: Path) -> list[str]:
    """Repo-relative posix paths of .hs/.hs-boot files in the tier scope."""
    # Note [Batch 139 single trailing sort]: see ``iter_repo_files``.
    out: list[str] = []
    for base in API_TIER_SCOPE_DIRS:
        top = root / base
        if not top.is_dir():
            continue
        for path in top.rglob("*"):
            if not path.is_file():
                continue
            if path.suffix not in API_TIER_SUFFIXES:
                continue
            rel = path.relative_to(root)
            if _excluded(rel):
                continue
            out.append(rel.as_posix())
    return sorted(set(out))


def build_api_tier_audit(root: Path) -> dict:
    """Scan the tier scope; return the deterministic ``api_tier_audit`` section."""
    rels = iter_api_tier_files(root)
    imports: list[dict] = []
    violations: list[dict] = []
    counts = {"tier1": 0, "tier2": 0, "tier3": 0}
    for rel in rels:
        try:
            text = (root / rel).read_text(encoding="utf-8", errors="replace")
        except OSError:
            continue
        for lineno, line in enumerate(text.splitlines(), 1):
            m = HS_TIER_IMPORT_RE.match(line)
            if not m:
                continue
            module = m.group(1)
            tier = classify_ghc_module(module)
            counts[tier] += 1
            imports.append(
                {
                    "path": rel,
                    "line": lineno,
                    "module": module,
                    "tier": API_TIER_NAMES[tier],
                }
            )
            if tier == "tier2" and rel not in TIER_2_OWNERS[module]:
                violations.append(
                    {
                        "path": rel,
                        "line": lineno,
                        "module": module,
                        "tier": API_TIER_NAMES[tier],
                        "reason": "tier-2 module imported outside owner allowlist (%s)"
                        % ", ".join(TIER_2_OWNERS[module]),
                    }
                )
            elif tier == "tier3":
                violations.append(
                    {
                        "path": rel,
                        "line": lineno,
                        "module": module,
                        "tier": API_TIER_NAMES[tier],
                        "reason": "tier-3 disallowed private internal: no in-scope importer",
                    }
                )
    imports.sort(key=lambda e: (e["path"], e["line"], e["module"]))
    violations.sort(key=lambda v: (v["path"], v["line"], v["module"]))
    status = (
        "clean"
        if rels
        and not violations
        and counts["tier2"] <= MAX_TIER2_IMPORTS
        and counts["tier3"] <= MAX_TIER3_IMPORTS
        else "attention"
    )
    return {
        "scope": list(API_TIER_SCOPE_DIRS),
        "suffixes": list(API_TIER_SUFFIXES),
        "excluded_dir_names": sorted(EXCLUDE_DIR_NAMES),
        "scanned_files": len(rels),
        "tier_names": dict(API_TIER_NAMES),
        "tier1_modules": sorted(TIER_1_MODULES),
        "tier1_prefixes": list(TIER_1_PREFIXES),
        "tier2_owners": {
            module: list(TIER_2_OWNERS[module]) for module in sorted(TIER_2_OWNERS)
        },
        "imports": imports,
        "tier_counts": dict(counts),
        "violations": violations,
        "budgets": {
            "max_tier2_imports": MAX_TIER2_IMPORTS,
            "max_tier3_imports": MAX_TIER3_IMPORTS,
        },
        "status": status,
    }


def check_api_tier_audit(section: dict) -> list[str]:
    """Fail-closed --check gate for the Slice 4 import-tier audit."""
    problems = []
    for entry in section.get("violations", []):
        problems.append(
            "api-tier violation: %s line %d imports %s %s (%s)"
            % (
                entry["path"],
                entry["line"],
                entry["module"],
                entry["tier"],
                entry["reason"],
            )
        )
    counts = section.get("tier_counts", {})
    budgets = section.get("budgets", {})
    if counts.get("tier2", 0) > budgets.get("max_tier2_imports", MAX_TIER2_IMPORTS):
        problems.append(
            "api-tier budget exceeded: tier-2 imports %d > budget %d"
            % (counts.get("tier2", 0), budgets.get("max_tier2_imports", MAX_TIER2_IMPORTS))
        )
    if counts.get("tier3", 0) > budgets.get("max_tier3_imports", MAX_TIER3_IMPORTS):
        problems.append(
            "api-tier budget exceeded: tier-3 imports %d > budget %d (disallowed)"
            % (counts.get("tier3", 0), budgets.get("max_tier3_imports", MAX_TIER3_IMPORTS))
        )
    if section.get("scanned_files", 0) < 1:
        problems.append("api-tier scan empty (fail closed: nothing scanned)")
    return problems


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
    parser.add_argument(
        "--drill",
        action="store_true",
        help="print the canned 9.14 -> 9.16 rebase dry-run table",
    )
    parser.add_argument(
        "--drill-json",
        default=None,
        metavar="DELTA_JSON",
        help="score one synthetic rebase delta file (exit 2 when HIGH or malformed)",
    )
    parser.add_argument(
        "--patch-audit",
        action="store_true",
        help="print the Slice 3 patches/ghc patch-queue audit (exit 1 on contention/creep/undocumented/malformed)",
    )
    parser.add_argument(
        "--api-tier-audit",
        action="store_true",
        help="print the Slice 4 GHC import tier audit (exit 1 on unallowlisted tier-2/tier-3 imports or budget growth)",
    )
    args = parser.parse_args(argv)
    root = Path(args.root)
    report_path = Path(args.report) if args.report else root / REPORT_REL

    if args.drill_json is not None:
        try:
            raw = json.loads(Path(args.drill_json).read_text(encoding="utf-8"))
        except (OSError, json.JSONDecodeError) as exc:
            print("FAIL-CLOSED: cannot read delta %s: %s" % (args.drill_json, exc), file=sys.stderr)
            return 2
        try:
            delta = parse_delta(raw)
        except DrillSchemaError as exc:
            print("FAIL-CLOSED: malformed delta: %s" % exc, file=sys.stderr)
            return 2
        scored = score_rebase_delta(delta)
        print(json.dumps({"delta": delta, **scored}, indent=2))
        if scored["fail_closed"]:
            print(
                "FAIL-CLOSED: HIGH rebase risk (%s)" % "; ".join(scored["reasons"]),
                file=sys.stderr,
            )
            return 2
        return 0

    if args.drill:
        drill = build_rebase_drill()
        for entry in drill["canned"]:
            flag = "FAIL-CLOSED" if entry["fail_closed"] else "proceed"
            print("%s %s: %s" % (entry["risk"], entry["name"], flag))
            for reason in entry["reasons"]:
                print("    - %s" % reason)
        return 0

    if args.patch_audit:
        section = build_patch_queue_audit(root)
        print(json.dumps(section, indent=2))
        problems = check_patch_queue_audit(section)
        if problems:
            for p in problems:
                print("patch-queue attention: %s" % p, file=sys.stderr)
            return 1
        print(
            "patch queue clean: %d patches, %d files (%d hook-only, %d core edits)"
            % (
                len(section["patch_files"]),
                section["files_touched"],
                len(section["hook_only_files"]),
                len(section["core_edit_files"]),
            )
        )
        return 0

    if args.api_tier_audit:
        section = build_api_tier_audit(root)
        print(json.dumps(section, indent=2))
        problems = check_api_tier_audit(section)
        if problems:
            for p in problems:
                print(f"api-tier attention: {p}", file=sys.stderr)
            return 1
        print(
            "api tiers clean: %d files, %d imports (%d tier-1, %d tier-2, %d tier-3)"
            % (
                section["scanned_files"],
                len(section["imports"]),
                section["tier_counts"]["tier1"],
                section["tier_counts"]["tier2"],
                section["tier_counts"]["tier3"],
            )
        )
        return 0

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
        for p in check_adapter_boundary(fresh["adapter_boundary"]):
            print(f"boundary violated: {p}", file=sys.stderr)
            problems.append(p)
        for p in verify_canned_drills():
            print(f"drill invariant broken: {p}", file=sys.stderr)
            problems.append(p)
        for p in check_patch_queue_audit(fresh["patch_queue_audit"]):
            print(f"patch-queue violated: {p}", file=sys.stderr)
            problems.append(p)
        for p in check_api_tier_audit(fresh["api_tier_audit"]):
            print(f"api-tier violated: {p}", file=sys.stderr)
            problems.append(p)
        if problems:
            return 1
        print(f"rebase surface OK: {json.dumps(fresh['summary'])}")
        pq = fresh["patch_queue_audit"]
        print(
            "patch queue OK: %d patches, %d files, status %s"
            % (len(pq["patch_files"]), pq["files_touched"], pq["status"])
        )
        print(
            "adapter boundary OK: %d files, 0 violations; drill table pinned (%s)"
            % (
                fresh["adapter_boundary"]["scanned_files"],
                ", ".join(
                    "%s=%s" % (c["name"], c["risk"])
                    for c in fresh["rebase_drill"]["canned"]
                ),
            )
        )
        tier = fresh["api_tier_audit"]
        print(
            "api tiers OK: %d files, %d imports (%d tier-1, %d tier-2, %d tier-3), status %s"
            % (
                tier["scanned_files"],
                len(tier["imports"]),
                tier["tier_counts"]["tier1"],
                tier["tier_counts"]["tier2"],
                tier["tier_counts"]["tier3"],
                tier["status"],
            )
        )
        return 0

    report = build_report(root)
    print(json.dumps(report["summary"], indent=2))
    return 0


if __name__ == "__main__":
    raise SystemExit(main())
