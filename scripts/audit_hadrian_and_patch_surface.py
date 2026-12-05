# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""Delete-Hadrian prep and upstream patch-surface auditor (INV-COMP-002).

Scans ``docs/architecture/``, ``scripts/`` and the compiler/driver build
orchestration (``frontend/``, ``native-hs/``, ``patches/``, ``Makefile``)
for two defect classes:

* hardcoded ``hadrian`` build-system assumptions that would block clean
  Hadrian removal (invocations, build-rule inputs, prescriptive docs);
* upstream GHC rebase patch-surface isolation failures (INV-COMP-002):
  invasive edits to version-adapter-owned core files, patches that
  strengthen ``hadrian/`` build rules, and unparseable patch files.

Narrative mentions (doc prose, code comments, docstrings including the
line that opens a docstring region, zero-Hadrian refusal guards,
abolish-transition records, process-supervision markers), UI
redaction-token data (a 'hadrian' token inside a *REDACT* string-literal
collection, e.g. dashboard blur regexes), and string-literal token data
(a 'hadrian' mention glued into a longer identifier token such as a Nix
store derivation regex, never a standalone tool token) are reported
as non-blocking informational findings. Only code that *uses* Hadrian
as a build system, and only patches that widen the invasive surface,
block.

Standard library only. Reads files, never executes anything: no child
processes are spawned. Output is deterministic: files and findings are
sorted, keys are sorted, and the report carries no timestamps.

Usage::

    python3 scripts/audit_hadrian_and_patch_surface.py        # JSON to stdout
    python3 scripts/audit_hadrian_and_patch_surface.py --check # exit 1 on blockers
    python3 scripts/audit_hadrian_and_patch_surface.py --root PATH
"""

from __future__ import annotations

import argparse
import json
import re
import sys
from dataclasses import dataclass
from pathlib import Path

REPO = Path(__file__).resolve().parents[1]
SELF_NAME = Path(__file__).name

VERSION = 1

SCOPE_DIRS = ("docs/architecture", "scripts", "frontend", "native-hs", "patches")
SCOPE_FILES = ("Makefile",)

SCAN_SUFFIXES = frozenset(
    {
        ".py",
        ".hs",
        ".java",
        ".c",
        ".h",
        ".md",
        ".rst",
        ".txt",
        ".nix",
        ".m4",
        ".cabal",
        ".in",
        ".sh",
        ".yaml",
        ".yml",
    }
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

HADRIAN_RE = re.compile(r"hadrian", re.IGNORECASE)
HOOK_MENTION_RE = re.compile(r"[Hh]ook")
DIFF_GIT_RE = re.compile(r" b/(.+)$")

INVOCATION_RE = re.compile(
    r"hadrian/build|hadrian\s+(build|run|compile)|runhadrian"
    r"|\$\(?\{?HADRIAN|hadrian\s+-{1,2}\S|hadrian.*\.shake",
    re.IGNORECASE,
)

REFUSAL_RE = re.compile(r"""["']hadrian["']\s+in\b|zero[-_ ]hadrian""", re.IGNORECASE)

SUPERVISION_RE = re.compile(
    r'''"hadrian"\s*,|==\s*["']hadrian["']|\bcomm\b.*hadrian''', re.IGNORECASE
)

# A UI redaction-token collection: an assignment to a *REDACT* name whose
# value is a parenthesized/bracketed sequence of string literals (regex
# alternations for screenshot blur, e.g. dashboard_chrome._REDACT_TERMS).
# Data only: a 'hadrian' token inside such strings names no build, so it
# reports as non-blocking REDACT_TERM_ONLY, while any executable
# reference on the same line (matched by INVOCATION_RE first, or sitting
# in code position) keeps its normal blocking classification.
REDACT_ASSIGN_RE = re.compile(r"^\s*([A-Za-z_][A-Za-z0-9_]*)\s*=\s*[\(\[]")


def _is_redact_collection_open(line: str) -> bool:
    """True when the line opens a *REDACT* = (...)/[...] collection."""
    match = REDACT_ASSIGN_RE.search(line)
    return bool(match) and "REDACT" in match.group(1).upper()

_PY_SINGLE_STRING_RE = re.compile(r"'(?:[^'\\\n]|\\.)*'|\"(?:[^\"\\\n]|\\.)*\"")

_TRIPLE_QUOTE_RE = re.compile(r'"""|\'\'\'')

_TOKEN_CHAR_RE = re.compile(r"[A-Za-z0-9_-]")


def _hadrian_only_after_docstring_open(line: str) -> bool:
    """True when *line* opens a docstring region and 'hadrian' occurs only
    in the docstring text after the opening delimiter.

    The opening ``\"\"\"``/``'''`` line is docstring content, not code: a
    zero-Hadrian refusal guard described there (e.g. a ``def`` docstring
    naming the refused tool) is narrative, never build coupling. A
    'hadrian' in the code prefix before the delimiter keeps the normal
    code classification, so executable references cannot launder through
    this check.
    """
    match = _TRIPLE_QUOTE_RE.search(line)
    if match is None:
        return False
    prefix, opened_text = line[: match.start()], line[match.end():]
    return not HADRIAN_RE.search(prefix) and bool(HADRIAN_RE.search(opened_text))


def _hadrian_only_embedded_token_data(line: str) -> bool:
    """True when every 'hadrian' on the line is string-literal token data
    glued into a longer identifier (e.g. a Nix store derivation regex
    such as ``[a-z0-9]{32}-hadrian-source``), never a standalone tool
    token.

    A longer word is not a tool token (mirroring the zero-Hadrian argv
    guard's own per-token semantics: a tool token cannot hide inside a
    longer word, and a longer word never names a tool invocation). Only
    single-line '...'/"..." spans count as string position, and only
    ``[A-Za-z0-9_-]`` adjacency counts as glued, so code-position
    mentions and ``hadrian/build``-style path references never launder
    through this check.
    """
    spans = [(m.start(), m.end()) for m in _PY_SINGLE_STRING_RE.finditer(line)]
    if not spans:
        return False
    for match in HADRIAN_RE.finditer(line):
        start, end = match.start(), match.end()
        if not any(open_ <= start and end <= close for open_, close in spans):
            return False
        before = line[start - 1] if start > 0 else ""
        after = line[end] if end < len(line) else ""
        if not (_TOKEN_CHAR_RE.match(before) or _TOKEN_CHAR_RE.match(after)):
            return False
    return True


def _strip_py_single_line_strings(line: str) -> str:
    """Remove single-line '...' and "..." spans from one .py line."""
    return _PY_SINGLE_STRING_RE.sub("", line)


def _track_redact_block(
    line: str, in_block: bool, depth: int
) -> tuple[bool, bool, int]:
    """Track a REDACT* = (...)/[...] token-collection block (.py only).

    Returns (applies_to_this_line, in_block_for_next_line, depth).
    Comment lines never open, extend, or close the block; the opening
    line itself already applies. Depth counts brackets outside
    single-line string spans, so '|' alternations and brackets inside
    UI token data cannot unbalance it.
    """
    if _is_comment_line(line.strip(), ".py"):
        return in_block, in_block, depth
    if not in_block:
        if _is_redact_collection_open(line):
            code = _strip_py_single_line_strings(line)
            opened = (
                code.count("(") + code.count("[")
                - code.count(")") - code.count("]")
            )
            if opened > 0:
                return True, True, opened
            return True, False, 0
        return False, False, 0
    code = _strip_py_single_line_strings(line)
    depth += code.count("(") + code.count("[") - code.count(")") - code.count("]")
    if depth <= 0:
        return True, False, 0
    return True, True, depth


def _hadrian_only_in_strings(line: str) -> bool:
    """True when 'hadrian' occurs only inside single-line string spans.

    Code-position occurrences (imports, child-process argv, shell
    commands, attribute names) keep their normal classification, so an
    executable Hadrian reference is never laundered through this check.
    """
    return not HADRIAN_RE.search(_strip_py_single_line_strings(line))

FLAG_PARITY_RE = re.compile(
    r"hadrian.{0,60}-(O\d|f[A-Za-z])|-(O\d|f[A-Za-z]).{0,60}hadrian",
    re.IGNORECASE,
)

NARRATIVE_RE = re.compile(
    r"zero|refus|never|no[ _/]|not |without|legacy|abolish|upstream"
    r"|plumbing|recipe|guard|instead|describe|consulted|free\b|documents that"
    r"|equivalent",
    re.IGNORECASE,
)

PRESCRIPTION_RE = re.compile(
    r"\b(build|compile|run|invoke)\b.{0,50}\bhadrian/build\b", re.IGNORECASE
)
PRESCRIPTION_EXEMPT_RE = re.compile(
    r"legacy|not this|abolish|instead|never|not how|no longer|still say",
    re.IGNORECASE,
)

COMMENT_PREFIXES = ("#", "--", "//", "*", "/*", "dnl", ";")

# Exact (repo-relative path, line needle) records that name a transitional
# Hadrian reference which is NOT build coupling. Named individually with a
# reason; never a prefix or directory skip.
ACKNOWLEDGED: dict[tuple[str, str], str] = {
    (
        "Makefile",
        "hadrian/src/Rules/Generate.hs",
    ): "abolish pre-image existence check (check-alpha1-toolchain): skipped "
       "unless GHC_JVM_SRC is set; verifies the pinned-tree file the abolish "
       "patch deletes, never invokes Hadrian",
}

# O(1) path-indexed view of ACKNOWLEDGED (was a linear scan per mention).
_ACK_BY_PATH: dict[str, list[tuple[str, str]]] = {}
for (_ack_path, _ack_needle), _ack_reason in ACKNOWLEDGED.items():
    _ACK_BY_PATH.setdefault(_ack_path, []).append((_ack_needle, _ack_reason))

THIN_MAX_HUNKS = 2
THIN_MAX_ADDED = 15

FORBIDDEN_CORE = frozenset(
    {
        "compiler/GHC/Stg/Syntax.hs",
        "compiler/GHC/CoreToStg.hs",
        "compiler/GHC/Stg/Unarise.hs",
        "compiler/GHC/StgToCmm/Prim.hs",
        "compiler/GHC/Builtin/PrimOps.hs",
    }
)

ABOLISH_PATCH_PREFIX = "patches/stable-ghc-alpha1/"


@dataclass
class Finding:
    path: str
    line: int
    code: str
    severity: str  # "error" (blocking) | "info" (advisory)
    blocking: bool
    detail: str

    def as_dict(self) -> dict:
        return {
            "path": self.path,
            "line": self.line,
            "code": self.code,
            "severity": self.severity,
            "blocking": self.blocking,
            "detail": self.detail,
        }


def _excluded(rel: Path) -> bool:
    return any(part in EXCLUDE_DIR_NAMES for part in rel.parts)


def iter_scan_files(root: Path) -> list[str]:
    # Single-pass walk: collect candidates unsorted, sort once at the end
    # (was a full sort of every filesystem entry plus a second sort).
    out: list[str] = []
    for base in SCOPE_DIRS:
        top = root / base
        if not top.is_dir():
            continue
        for path in top.rglob("*"):
            if not path.is_file():
                continue
            rel = path.relative_to(root)
            if _excluded(rel):
                continue
            if rel.suffix in SCAN_SUFFIXES:
                out.append(rel.as_posix())
    for name in SCOPE_FILES:
        if (root / name).is_file():
            out.append(name)
    return sorted(set(out))


def _is_comment_line(stripped: str, suffix: str) -> bool:
    if suffix == ".md" or suffix in {".rst", ".txt"}:
        return True
    for prefix in COMMENT_PREFIXES:
        if stripped.startswith(prefix):
            return True
    return False


def scan_hadrian_mentions(root: Path) -> list[Finding]:
    findings: list[Finding] = []
    for rel in iter_scan_files(root):
        if rel.endswith(".patch"):
            continue
        if Path(rel).name == SELF_NAME:
            continue
        try:
            raw = (root / rel).read_bytes()
        except OSError:
            continue
        if b"\x00" in raw:
            continue
        suffix = Path(rel).suffix
        in_docstring = False
        in_redact_block = False
        redact_depth = 0
        for lineno, line in enumerate(
            raw.decode("utf-8", errors="replace").splitlines(), 1
        ):
            if suffix == ".py":
                applies_redact, in_redact_block, redact_depth = (
                    _track_redact_block(line, in_redact_block, redact_depth)
                )
            else:
                applies_redact = False
            if not HADRIAN_RE.search(line):
                if suffix == ".py":
                    quotes = line.count('"""') + line.count("'''")
                    if quotes % 2 == 1:
                        in_docstring = not in_docstring
                continue
            stripped = line.strip()
            if suffix == ".py":
                was_in_docstring = in_docstring
                quotes = line.count('"""') + line.count("'''")
                if quotes % 2 == 1:
                    in_docstring = not in_docstring
                if was_in_docstring:
                    docstring_line = True
                elif quotes % 2 == 1:
                    # False -> True: this line opens a docstring region;
                    # its tail is docstring content, not code.
                    docstring_line = _hadrian_only_after_docstring_open(line)
                else:
                    docstring_line = False
            else:
                docstring_line = False
            if rel.startswith(ABOLISH_PATCH_PREFIX) or (
                "ALPHA1-ABOLISH" in rel and rel.endswith(".md")
            ):
                findings.append(
                    Finding(rel, lineno, "ABOLISH_TRANSITION", "info", False,
                            "abolish-transition record: deletes Hadrian rules, "
                            "does not invoke them")
                )
            elif _is_comment_line(stripped, suffix) or docstring_line:
                if PRESCRIPTION_RE.search(line) and not PRESCRIPTION_EXEMPT_RE.search(
                    line
                ):
                    findings.append(
                        Finding(rel, lineno, "FORBIDDEN_DOC_PRESCRIPTION",
                                "error", True,
                                "narrative prescribes hadrian/build for this "
                                "compiler")
                    )
                else:
                    findings.append(
                        Finding(rel, lineno, "NARRATIVE_MENTION", "info", False,
                                "prose/comment/docstring mention; no build coupling")
                    )
            elif SUPERVISION_RE.search(line):
                findings.append(
                    Finding(rel, lineno, "PROCESS_SUPERVISION", "info", False,
                            "process-supervision marker, not a build dependency")
                )
            else:
                # O(1) dict lookup by path (was O(A) scan over ACKNOWLEDGED).
                key = None
                for needle, _reason in _ACK_BY_PATH.get(rel, ()):
                    if needle in line:
                        key = (rel, needle)
                        break
                if key is not None:
                    findings.append(
                        Finding(rel, lineno, "ACKNOWLEDGED_TRANSITIONAL",
                                "info", False, ACKNOWLEDGED[key])
                    )
                elif INVOCATION_RE.search(line):
                    findings.append(
                        Finding(rel, lineno, "HADRIAN_INVOCATION", "error", True,
                                "hardcoded Hadrian build invocation blocks "
                                "Hadrian removal")
                    )
                elif applies_redact and _hadrian_only_in_strings(line):
                    findings.append(
                        Finding(rel, lineno, "REDACT_TERM_ONLY", "info", False,
                                "redaction-token data (UI blur alternation), "
                                "not build coupling; executable references "
                                "still block")
                    )
                elif _hadrian_only_embedded_token_data(line):
                    findings.append(
                        Finding(rel, lineno, "TOKEN_DATA", "info", False,
                                "hadrian glued into a longer string token "
                                "(derivation/regex datum), not a standalone "
                                "tool reference; executable references "
                                "still block")
                    )
                elif (
                    REFUSAL_RE.search(line)
                    or NARRATIVE_RE.search(line)
                    or FLAG_PARITY_RE.search(line)
                ):
                    findings.append(
                        Finding(rel, lineno, "REFUSAL_GUARD", "info", False,
                                "zero-Hadrian refusal guard, flag-parity label, "
                                "or narrative code mention")
                    )
                else:
                    findings.append(
                        Finding(rel, lineno, "HADRIAN_COUPLING", "error", True,
                                "hardcoded Hadrian build-system reference blocks "
                                "Hadrian removal")
                    )
    findings.sort(key=lambda f: (f.path, f.line, f.code))
    return findings


@dataclass
class PatchTouch:
    upstream: str
    hunks: int
    added: int
    removed: int
    hook: bool


def parse_patch_file(root: Path, rel: str) -> tuple[list[PatchTouch], str | None]:
    """Parse one unified-diff patch; second element is an error tag or None."""
    try:
        raw = (root / rel).read_bytes()
    except OSError:
        return [], "unreadable"
    if b"\x00" in raw:
        return [], "binary"
    files: dict[str, list] = {}
    current: str | None = None
    in_diff = False
    for line in raw.decode("utf-8", errors="replace").splitlines():
        if line.startswith("diff --git"):
            in_diff = True
            m = DIFF_GIT_RE.search(line)
            if not m:
                return [], "malformed-header"
            current = m.group(1)
            files[current] = [0, 0, 0, False]
        elif not in_diff:
            continue
        elif line.startswith("@@ "):
            assert current is not None
            files[current][0] += 1
        elif line.startswith("+++ ") or line.startswith("--- "):
            pass
        elif line.startswith("+"):
            assert current is not None
            files[current][1] += 1
            if HOOK_MENTION_RE.search(line):
                files[current][3] = True
        elif line.startswith("-"):
            assert current is not None
            files[current][2] += 1
    if not files:
        return [], "no-diffs"
    touches = [
        PatchTouch(up, h, a, r, k) for up, (h, a, r, k) in sorted(files.items())
    ]
    return touches, None


def scan_patch_surface(root: Path) -> tuple[list[Finding], list[str]]:
    findings: list[Finding] = []
    unparsed: list[str] = []
    patch_paths: list[str] = []
    top = root / "patches"
    if top.is_dir():
        for path in sorted(top.rglob("*.patch")):
            if not path.is_file():
                continue
            rel = path.relative_to(root)
            if _excluded(rel):
                continue
            patch_paths.append(rel.as_posix())
    patch_paths.sort()
    for rel in patch_paths:
        touches, error = parse_patch_file(root, rel)
        if error is not None:
            unparsed.append(rel)
            findings.append(
                Finding(rel, 0, "UNPARSED_PATCH", "error", True,
                        f"patch fails closed: {error}; cannot prove the "
                        "rebase surface")
            )
            continue
        for touch in touches:
            if touch.upstream.startswith("hadrian/"):
                if touch.removed >= touch.added and rel.startswith(
                    ABOLISH_PATCH_PREFIX
                ):
                    findings.append(
                        Finding(rel, 0, "ABOLISH_PATCH", "info", False,
                                f"deletes Hadrian rule ({touch.upstream}): "
                                f"-{touch.removed}/+{touch.added}; "
                                "removal-enabling, not coupling")
                    )
                else:
                    findings.append(
                        Finding(rel, 0, "HADRIAN_COUPLING_PATCH", "error", True,
                                f"patch strengthens hadrian/ build rules "
                                f"({touch.upstream}): -{touch.removed}/"
                                f"+{touch.added}")
                    )
            elif touch.upstream in FORBIDDEN_CORE:
                findings.append(
                    Finding(rel, 0, "INVASIVE_CORE_PATCH", "error", True,
                            f"patch touches version-adapter-owned core file "
                            f"{touch.upstream}: {touch.hunks} hunks, "
                            f"-{touch.removed}/+{touch.added}")
                )
            elif (
                touch.removed == 0
                and touch.hunks <= THIN_MAX_HUNKS
                and touch.added <= THIN_MAX_ADDED
                and touch.hook
            ):
                findings.append(
                    Finding(rel, 0, "THIN_HOOK_SEAM", "info", False,
                            f"thin hook addition in {touch.upstream}: "
                            f"{touch.hunks} hunks, +{touch.added}")
                )
            else:
                findings.append(
                    Finding(rel, 0, "TRACKED_UPSTREAM_EDIT", "info", False,
                            f"upstream edit tracked under rebase budgets "
                            f"({touch.upstream}): {touch.hunks} hunks, "
                            f"-{touch.removed}/+{touch.added}; enforced by "
                            f"audit_upstream_rebase_surface.py")
                )
    findings.sort(key=lambda f: (f.path, f.line, f.code, f.detail))
    return findings, sorted(unparsed)


def build_report(root: Path) -> dict:
    hadrian_findings = scan_hadrian_mentions(root)
    patch_findings, unparsed = scan_patch_surface(root)
    findings = sorted(
        hadrian_findings + patch_findings,
        key=lambda f: (f.path, f.line, f.code, f.detail),
    )
    blockers = [f for f in findings if f.blocking]
    hadrian_blockers = [
        f for f in blockers if f.code in {
            "HADRIAN_INVOCATION", "HADRIAN_COUPLING",
            "FORBIDDEN_DOC_PRESCRIPTION", "HADRIAN_COUPLING_PATCH"}
    ]
    patch_blockers = [
        f for f in blockers if f.code in {"INVASIVE_CORE_PATCH", "UNPARSED_PATCH"}
    ]
    return {
        "version": VERSION,
        "spec": "Delete-Hadrian prep & upstream GHC patch-surface isolation "
                "(INV-COMP-002)",
        "scope": {
            "scan_dirs": list(SCOPE_DIRS),
            "scan_files": list(SCOPE_FILES),
            "scan_suffixes": sorted(SCAN_SUFFIXES),
            "excluded_dir_names": sorted(EXCLUDE_DIR_NAMES),
            "forbidden_core_files": sorted(FORBIDDEN_CORE),
            "thin_hook_shape": {
                "removed_must_be_zero": True,
                "max_hunks": THIN_MAX_HUNKS,
                "max_added": THIN_MAX_ADDED,
                "requires_hook_mention": True,
            },
        },
        "summary": {
            "total_findings": len(findings),
            "blocking_findings": len(blockers),
            "hadrian_blockers": len(hadrian_blockers),
            "patch_blockers": len(patch_blockers),
            "unparsed_patch_files": unparsed,
            "status": "BLOCKED" if blockers else "CLEAN",
        },
        "findings": [f.as_dict() for f in findings],
    }


def main(argv: list[str] | None = None) -> int:
    parser = argparse.ArgumentParser(
        description="Audit Delete-Hadrian prep and INV-COMP-002 patch surface."
    )
    parser.add_argument("--root", default=str(REPO),
                        help="repository root to scan")
    parser.add_argument("--check", action="store_true",
                        help="exit 1 when any blocking finding exists")
    parser.add_argument("--report", default=None,
                        help="write the JSON report to PATH")
    args = parser.parse_args(argv)
    report = build_report(Path(args.root))
    text = json.dumps(report, indent=2, sort_keys=True) + "\n"
    if args.report:
        Path(args.report).write_text(text, encoding="utf-8")
    else:
        sys.stdout.write(text)
    if args.check:
        summary = report["summary"]
        if summary["status"] == "BLOCKED":
            sys.stderr.write(
                f"BLOCKED: {summary['blocking_findings']} blocking findings "
                f"({summary['hadrian_blockers']} hadrian, "
                f"{summary['patch_blockers']} patch)\n"
            )
            return 1
        sys.stderr.write(
            f"CLEAN: {summary['total_findings']} advisory findings, "
            "0 blockers\n"
        )
    return 0


if __name__ == "__main__":
    raise SystemExit(main())
