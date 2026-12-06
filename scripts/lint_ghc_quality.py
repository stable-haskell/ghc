#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""Repository-wide GHC industrial-quality linter (INV-QUAL-004).

Fast, zero-dependency (stdlib only) checks over Haskell (``.hs``), Java
(``.java``), ``.cabal`` and ``Makefile`` sources:

1. Partial Prelude function ban (``head``, ``tail``, ``init``, ``last``,
   ``fromJust``, ``!!``, ``read``) across ``.hs`` files. Only unqualified
   (Prelude) uses are flagged: qualified uses such as ``T.head`` are
   ignored. Comments and string/char literals never count. A line carrying
   an inline ``lint:allow-partial(...)`` pragma is suppressed (either for
   the names listed in the parens, or for every partial on that line when
   no known name is listed), and a JSON ``--baseline`` file allowlists
   legacy violations so new code stays strictly zero-tolerance.
2. Silent catch-all ``_ ->`` audit on ``case`` expressions in ``.hs`` files
   (count plus exact ``file:line``). ``--strict-paths`` scopes the
   ``--check`` gate to newly added modules.
3. Strict warning-flags audit across ``.cabal`` ``ghc-options`` stanzas and
   ``Makefile`` GHC compile commands (``-Wall -Werror -Wcompat
   -Wincomplete-uni-patterns -Wincomplete-record-updates -Widentities
   -Wredundant-constraints -Wmissing-export-lists``).
4. Bidirectional ``Note [Title]`` <-> ``See Note [Title]`` cross-reference
   audit across ``.hs`` (``-- Note [Title]``), ``.java`` (``//`` or
   ``* Note [Title]``) and ``.py`` (``# Note [Title]``) files, including
   ``See Note [Title] in Module`` references. Dangling references and
   same-file duplicate definitions are flagged. Python string literals
   never count as comments. Vendored ``oracle/`` evidence excerpts are
   excluded from the note audit: they quote upstream GHC sources whose
   ``Note`` targets live outside this repository and are protected from
   edits by INV-TEST-001.

Exit status is 0 unless ``--check`` is given and an in-scope violation
exists. ``--report``/``--json`` always write their artifacts; the exit
status is still decided by ``--check`` alone, so report generation on a
dirty tree exits 0.

5. ``INV-QUAL-007`` defect-fix test-triad gate (``--check-fix-triad REV``,
   ``--staged``, ``--require-triad``): a defect-fix/remediation commit
   touching production sources under ``jvm/``, ``native-hs/`` or
   ``scripts/`` must add tests covering all three triad legs
   (regression, positive ``+``, negative ``-``). The gate exits non-zero
   naming the exact commit SHA and the missing leg(s).
6. ``INV-TEST-004`` hand-built benchmark emitter ban: ``.hs`` modules
   under ``native-hs/`` whose basename matches ``*LiveWasiEmitter*``,
   ``*LiveKernels*``, ``*ExpandedCorpus*`` or ``*LiveBenchCorpus*`` are
   flagged (``synthetic-kernel-emitter``) so bespoke AST/kernel
   emitters can never back head-to-head ``.hs``-compiler ratios.
"""

from __future__ import annotations

import argparse
import json
import os
import re
import subprocess
import sys
import tempfile
from pathlib import Path

REPO_ROOT = Path(__file__).resolve().parents[1]

PARTIAL_NAMES = ("head", "tail", "init", "last", "fromJust", "read")

REQUIRED_FLAGS = (
    "-Wall",
    "-Werror",
    "-Wcompat",
    "-Wincomplete-uni-patterns",
    "-Wincomplete-record-updates",
    "-Widentities",
    "-Wredundant-constraints",
    "-Wmissing-export-lists",
)

PRAGMA_MARK = "lint:allow-partial"

_PARTIAL_RE = re.compile(
    r"(?<![\w'.])(?:head|tail|init|last|fromJust|read)(?![\w'])"
)
_BANG_RE = re.compile(r"!!")
_CATCHALL_RE = re.compile(r"(?<![\w'])_\s*->")
_PRAGMA_NAMES_RE = re.compile(
    re.escape(PRAGMA_MARK) + r"\s*\(([^)]*)\)"
)
_SEE_NOTE_RE = re.compile(
    r"See\s+Note\s*\[([^\]\n]+)\](?:\s+in\s+(\S+))?"
)
_NOTE_DEF_RE = re.compile(r"Note\s*\[([^\]\n]+)\]")

# Note [B3 hoisted hot-path patterns]: the ``ghc-options`` header test used
# to run ``re.match`` with an inline pattern on every ``.cabal`` line, and
# ``pragma_allows`` rebuilt ``set(PARTIAL_NAMES + ("!!",))`` on every
# partial hit. Both now live at module scope; the compiled
# ``_GHC_OPTIONS_RE.match`` is byte-identical to the inline ``re.match``
# (start-anchored, ``(?i)`` == ``re.IGNORECASE``).
_GHC_OPTIONS_RE = re.compile(r"ghc-options\s*:", re.IGNORECASE)
_PARTIAL_OR_BANG = frozenset(PARTIAL_NAMES + ("!!",))

_HS_OPERATOR_CHARS = set("!$%&*+./<=>?@\\^|:-~#")
# Note [B3 char-class sets]: the per-character scanners below test single
# characters against tiny string/tuple literals on every position of every
# line. Frozensets make those membership tests O(1) without changing any
# accepted/rejected character.
_HS_NAME_TAIL = frozenset("_')]}")
_HS_QUOTE_TAIL = frozenset("_'")


def split_haskell_line(line, depth):
    """Split one Haskell line into (code, comment) honoring strings.

    ``depth`` is the incoming ``{- -}`` nesting depth; the returned depth
    is the outgoing one. String literals, char literals and nested block
    comments are honored so their content never counts as code.
    """
    code_chars: list = []
    comment_chars: list = []
    i = 0
    n = len(line)
    while i < n:
        c = line[i]
        two = line[i : i + 2]
        if depth > 0:
            if two == "{-":
                depth += 1
                comment_chars.append(two)
                i += 2
            elif two == "-}":
                depth -= 1
                comment_chars.append(two)
                i += 2
            else:
                comment_chars.append(c)
                i += 1
            continue
        if two == "{-":
            depth += 1
            comment_chars.append(two)
            i += 2
            continue
        if two == "--" and (i + 2 >= n or line[i + 2] not in _HS_OPERATOR_CHARS):
            comment_chars.append(line[i:])
            break
        if c == '"':
            j = i + 1
            buf = ['"']
            while j < n:
                if line[j] == "\\" and j + 1 < n:
                    buf.append(line[j : j + 2])
                    j += 2
                    continue
                buf.append(line[j])
                if line[j] == '"':
                    j += 1
                    break
                j += 1
            i = j
            continue
        if c == "'" and _is_char_literal_start(line, i):
            j = i + 1
            if j < n and line[j] == "\\":
                j += 2
                while j < n and line[j] not in ("'", "\n"):
                    j += 1
            else:
                j += 1
            if j < n and line[j] == "'":
                j += 1
            i = j
            continue
        code_chars.append(c)
        i += 1
    return "".join(code_chars), "".join(comment_chars), depth


def _is_char_literal_start(line, i):
    """Heuristic: ``'`` opens a char literal unless it extends a name."""
    if i > 0 and (line[i - 1].isalnum() or line[i - 1] in _HS_NAME_TAIL):
        return False
    j = i + 1
    if j < len(line) and line[j] == "\\":
        k = j + 1
        while k < len(line) and line[k] not in ("'", "\n"):
            k += 1
        if k < len(line) and line[k] == "'":
            return not (k + 1 < len(line) and (line[k + 1].isalnum() or line[k + 1] in _HS_QUOTE_TAIL))
        return False
    if j < len(line) and line[j] not in ("'", "\n"):
        k = j + 1
        if k < len(line) and line[k] == "'":
            return not (k + 1 < len(line) and (line[k + 1].isalnum() or line[k + 1] in _HS_QUOTE_TAIL))
    return False


def split_java_line(line, depth):
    """Split one Java line into (code, comment) honoring strings/blocks."""
    code_chars: list = []
    comment_chars: list = []
    i = 0
    n = len(line)
    while i < n:
        c = line[i]
        two = line[i : i + 2]
        if depth:
            end = line.find("*/", i)
            if end == -1:
                comment_chars.append(line[i:])
                break
            comment_chars.append(line[i : end + 2])
            i = end + 2
            depth = False
            continue
        if two == "//":
            comment_chars.append(line[i:])
            break
        if two == "/*":
            comment_chars.append(two)
            i += 2
            depth = True
            continue
        if c in ("'", '"'):
            quote = c
            j = i + 1
            while j < n:
                if line[j] == "\\" and j + 1 < n:
                    j += 2
                    continue
                if line[j] == quote:
                    j += 1
                    break
                if quote == "'" and j > i + 2:
                    break
                j += 1
            i = j
            continue
        code_chars.append(c)
        i += 1
    return "".join(code_chars), "".join(comment_chars), depth


def python_comments(text):
    """Yield the ``#`` comment of every line, honoring string literals.

    Single-, double- and triple-quoted strings are skipped so ``#`` and
    ``Note [...]`` text inside them never counts as a comment. A ``#``
    outside a string starts a comment running to the end of the line,
    so quotes inside a comment never toggle string state.
    """
    comments = []
    i = 0
    n = len(text)
    state = None
    lineno = 1
    while i < n:
        c = text[i]
        if state is None:
            if c in ("'", '"'):
                if text.startswith(c * 3, i):
                    state = c * 3
                    i += 3
                    continue
                state = c
                i += 1
                continue
            if c == "#":
                end = text.find("\n", i)
                if end == -1:
                    end = n
                comments.append((lineno, text[i:end]))
                i = end
                continue
            if c == "\n":
                comments.append((lineno, ""))
                lineno += 1
                i += 1
                continue
            i += 1
            continue
        if c == "\\" and len(state) == 1:
            i += 2
            continue
        if text.startswith(state, i):
            i += len(state)
            state = None
            continue
        if c == "\n":
            comments.append((lineno, ""))
            lineno += 1
        i += 1
    return comments


def pragma_allows(raw_line, name):
    """True when a ``lint:allow-partial`` pragma covers ``name`` here."""
    if PRAGMA_MARK not in raw_line:
        return False
    match = _PRAGMA_NAMES_RE.search(raw_line)
    if not match:
        return True
    listed = {tok.strip() for tok in match.group(1).split(",")}
    if listed & _PARTIAL_OR_BANG:
        return name in listed
    return True


def scan_haskell_partials(path, rel):
    """Flag unqualified partial Prelude uses in one ``.hs`` file."""
    findings = []
    try:
        text = path.read_text(encoding="utf-8", errors="replace")
    except OSError:
        return findings
    depth = 0
    for lineno, raw in enumerate(text.splitlines(), 1):
        code, _, depth = split_haskell_line(raw, depth)
        for match in _PARTIAL_RE.finditer(code):
            name = match.group(0)
            if pragma_allows(raw, name):
                continue
            findings.append(
                {
                    "path": rel,
                    "line": lineno,
                    "rule": "partial",
                    "name": name,
                    "message": "partial Prelude function %r" % name,
                }
            )
        if _BANG_RE.search(code) and not pragma_allows(raw, "!!"):
            findings.append(
                {
                    "path": rel,
                    "line": lineno,
                    "rule": "partial",
                    "name": "!!",
                    "message": "partial list index operator (BangBang)",
                }
            )
    return findings


def scan_haskell_catchalls(path, rel):
    """Report silent ``_ ->`` catch-all branches in one ``.hs`` file."""
    findings = []
    try:
        text = path.read_text(encoding="utf-8", errors="replace")
    except OSError:
        return findings
    depth = 0
    for lineno, raw in enumerate(text.splitlines(), 1):
        code, _, depth = split_haskell_line(raw, depth)
        if _CATCHALL_RE.search(code):
            findings.append(
                {
                    "path": rel,
                    "line": lineno,
                    "rule": "catchall",
                    "name": "_ ->",
                    "message": "silent catch-all branch",
                }
            )
    return findings


# ---------------------------------------------------------------------------
# INV-TEST-004: hand-built benchmark AST/kernel emitter module ban.
#
# Modules that hand-emit benchmark ASTs/kernels (fingerprints below) must
# never be added under ``native-hs/``: every head-to-head ``.hs`` ratio
# must come from compiling the exact canonical ``.hs`` sources, never
# from a bespoke emitter paired with an "adapted" native denominator.
# ---------------------------------------------------------------------------

SYNTHETIC_KERNEL_EMITTER_RES = tuple(
    re.compile(pattern)
    for pattern in (
        r"LiveWasiEmitter",
        r"LiveKernels",
        r"ExpandedCorpus",
        r"LiveBenchCorpus",
    )
)

SYNTHETIC_KERNEL_EMITTER_ROOT = "native-hs/"


def is_synthetic_kernel_emitter(rel_path):
    """Return the matched emitter fingerprint for banned module paths.

    Matches only ``.hs`` basenames under ``native-hs/`` carrying a
    synthetic-corpus fingerprint; anything else returns None.
    """
    text = str(rel_path).replace(os.sep, "/")
    if SYNTHETIC_KERNEL_EMITTER_ROOT not in text:
        return None
    base = text.rsplit("/", 1)[-1]
    if not base.endswith(".hs"):
        return None
    for rx in SYNTHETIC_KERNEL_EMITTER_RES:
        if rx.search(base):
            return rx.pattern
    return None


def scan_synthetic_kernel_emitters(full, rel):
    """Flag hand-built benchmark emitter modules (one finding or none)."""
    matched = is_synthetic_kernel_emitter(rel)
    if matched is None:
        return []
    return [
        {
            "path": rel,
            "line": 1,
            "rule": "synthetic-kernel-emitter",
            "name": matched,
            "message": (
                "hand-built benchmark emitter module banned by "
                f"INV-TEST-004 (matched {matched!r}); compile the "
                "canonical .hs sources instead"
            ),
        }
    ]


def _cabal_option_blocks(text):
    """Yield (lineno, option-text) for every ``ghc-options:`` stanza."""
    blocks = []
    current = None
    for lineno, raw in enumerate(text.splitlines(), 1):
        stripped = raw.strip()
        if _GHC_OPTIONS_RE.match(stripped):
            value = stripped.split(":", 1)[1]
            current = [lineno, [value]]
            blocks.append(current)
            continue
        if current is not None:
            if raw[:1] in (" ", "\t") and stripped:
                current[1].append(stripped)
            else:
                current = None
    return [(lineno, " ".join(parts)) for lineno, parts in blocks]


def scan_cabal_flags(path, rel):
    """Flag ``ghc-options`` stanzas missing required strict flags."""
    findings = []
    try:
        text = path.read_text(encoding="utf-8", errors="replace")
    except OSError:
        return findings
    blocks = _cabal_option_blocks(text)
    if not blocks:
        return [
            {
                "path": rel,
                "line": 1,
                "rule": "flags",
                "name": "no-ghc-options",
                "message": "no ghc-options stanza found",
            }
        ]
    for lineno, options in blocks:
        tokens = set(options.split())
        for flag in REQUIRED_FLAGS:
            if flag not in tokens:
                findings.append(
                    {
                        "path": rel,
                        "line": lineno,
                        "rule": "flags",
                        "name": flag,
                        "message": "ghc-options missing %s" % flag,
                    }
                )
    return findings


def _make_logical_lines(text):
    """Join backslash continuations; yield (start-lineno, logical-line)."""
    logical = []
    buf: list = []
    start = 0
    for lineno, raw in enumerate(text.splitlines(), 1):
        stripped = raw.rstrip("\n")
        if stripped.endswith("\\"):
            if not buf:
                start = lineno
            buf.append(stripped[:-1])
            continue
        if buf:
            buf.append(stripped)
            logical.append((start, " ".join(buf)))
            buf = []
        else:
            logical.append((lineno, stripped))
    if buf:
        logical.append((start, " ".join(buf)))
    return logical


_GHC_CMD_RE = re.compile(r"(?i)(?:^|[\s\"'`(=])[^:\n]*?ghc[^:\s]*")


def scan_makefile_flags(path, rel):
    """Flag GHC compile commands in ``Makefile`` missing strict flags."""
    findings = []
    try:
        text = path.read_text(encoding="utf-8", errors="replace")
    except OSError:
        return findings
    for lineno, logical in _make_logical_lines(text):
        if not _GHC_CMD_RE.search(logical):
            continue
        if "-Wall" not in logical and "--make" not in logical:
            continue
        tokens = set(logical.split())
        for flag in REQUIRED_FLAGS:
            if flag not in tokens:
                findings.append(
                    {
                        "path": rel,
                        "line": lineno,
                        "rule": "flags",
                        "name": flag,
                        "message": "GHC command missing %s" % flag,
                    }
                )
    return findings


def scan_notes(path, rel, suffix):
    """Extract Note definitions and See-Note references from comments."""
    definitions = []
    references = []
    try:
        text = path.read_text(encoding="utf-8", errors="replace")
    except OSError:
        return definitions, references
    if suffix == ".hs":
        depth = 0
        comments = []
        for raw in text.splitlines():
            _, comment, depth = split_haskell_line(raw, depth)
            comments.append(comment)
        numbered = list(enumerate(comments, 1))
    elif suffix == ".py":
        numbered = python_comments(text)
    else:
        in_block = False
        comments = []
        for raw in text.splitlines():
            _, comment, in_block = split_java_line(raw, in_block)
            comments.append(comment)
        numbered = list(enumerate(comments, 1))
    for lineno, comment in numbered:
        for match in _SEE_NOTE_RE.finditer(comment):
            title = match.group(1).strip()
            target = match.group(2)
            references.append(
                {
                    "path": rel,
                    "line": lineno,
                    "title": title,
                    "target": target.strip() if target else None,
                }
            )
        redacted = _SEE_NOTE_RE.sub("", comment)
        for match in _NOTE_DEF_RE.finditer(redacted):
            definitions.append(
                {"path": rel, "line": lineno, "title": match.group(1).strip()}
            )
    return definitions, references


def collect_files(roots):
    """Gather (path, rel, suffix) tuples under ``roots`` in stable order."""
    wanted = {".hs": "hs", ".java": "java", ".py": "py",
              ".cabal": "cabal", "Makefile": "make"}
    found = []
    for root in roots:
        root = Path(root)
        if root.is_file():
            suffix = root.name if root.name == "Makefile" else root.suffix
            if suffix in wanted:
                found.append((root, root.name, suffix))
            continue
        for dirpath, dirnames, filenames in os.walk(root):
            dirnames[:] = sorted(
                d for d in dirnames if d != ".git" and d != "__pycache__"
            )
            for name in sorted(filenames):
                suffix = name if name == "Makefile" else Path(name).suffix
                if suffix in wanted:
                    full = Path(dirpath) / name
                    found.append((full, name, suffix))
    return found


def files_since(root, ref):
    """Return repo-relative paths changed since ``ref`` (None on failure)."""
    try:
        proc = subprocess.run(
            ["git", "diff", "--name-only", ref],
            cwd=str(root),
            capture_output=True,
            text=True,
            timeout=60,
        )
    except (OSError, subprocess.SubprocessError):
        return None
    if proc.returncode != 0:
        return None
    changed = {
        line.strip() for line in proc.stdout.splitlines() if line.strip()
    }
    try:
        proc = subprocess.run(
            ["git", "status", "--porcelain"],
            cwd=str(root),
            capture_output=True,
            text=True,
            timeout=60,
        )
    except (OSError, subprocess.SubprocessError):
        proc = None
    if proc is not None and proc.returncode == 0:
        for line in proc.stdout.splitlines():
            entry = line.strip().split(None, 1)
            if len(entry) == 2 and entry[0] in ("??", "A", "AM", "M", "MM"):
                changed.add(entry[1].strip('"'))
    return changed


# ---------------------------------------------------------------------------
# INV-QUAL-007: mandatory + / - / regression test triad for defect fixes.
# ---------------------------------------------------------------------------

TRIAD_PROD_PREFIXES = ("jvm/", "native-hs/", "scripts/")

_TRIAD_DOC_SUFFIXES = (".md", ".markdown", ".rst", ".txt")

# Note [B3 single-pass triad-leg scan]: ``check_triad_legs`` used to run
# 6 + 5 + 9 = 20 regex searches over the full added-test text per commit
# (three ``any()`` sweeps). Each leg now compiles to one alternation that
# a single ``search`` decides: ``any(rx.search(t))`` is true exactly when
# the ``(?:a|b|...)`` alternation matches, and every pattern here is
# backreference-free, so the boolean outcome is byte-identical while the
# text is scanned once per leg instead of once per pattern. The per-leg
# tuples stay for fine-grained use; the combined forms drive the gate.
_REGRESSION_PATTERNS = (
    r"regression",
    r"repro",
    r"P\d+-\d+",
    r"bug",
    r"issue",
    r"INV-QUAL-007",
)
_REGRESSION_RES = tuple(
    re.compile(pattern, re.IGNORECASE) for pattern in _REGRESSION_PATTERNS
)
_REGRESSION_RE = re.compile(
    "|".join("(?:%s)" % pattern for pattern in _REGRESSION_PATTERNS),
    re.IGNORECASE,
)
# NOTE: "valid" uses a lookbehind so the negative marker "invalid" never
# counts as positive evidence.
_POSITIVE_PATTERNS = (
    r"positive",
    r"(?<!in)valid",
    r"boundary",
    r"corpus",
    r"\(\+\)",
)
_POSITIVE_RES = tuple(
    re.compile(pattern, re.IGNORECASE) for pattern in _POSITIVE_PATTERNS
)
_POSITIVE_RE = re.compile(
    "|".join("(?:%s)" % pattern for pattern in _POSITIVE_PATTERNS),
    re.IGNORECASE,
)
_NEGATIVE_PATTERNS = (
    r"negative",
    r"reject",
    r"refus",
    r"corrupt",
    r"invalid",
    r"adversarial",
    r"malformed",
    r"race",
    r"\(-\)",
)
_NEGATIVE_RES = tuple(
    re.compile(pattern, re.IGNORECASE) for pattern in _NEGATIVE_PATTERNS
)
_NEGATIVE_RE = re.compile(
    "|".join("(?:%s)" % pattern for pattern in _NEGATIVE_PATTERNS),
    re.IGNORECASE,
)

TRIAD_LEGS = ("regression", "positive", "negative")


class TriadGitError(RuntimeError):
    """Raised when the triad gate cannot resolve its git inputs."""


def is_test_path(path):
    """True when a repo-relative path is an in-scope triad test file."""
    if path.startswith("tests/"):
        return True
    base = path.rsplit("/", 1)[-1]
    return (
        base.endswith("Check.hs")
        or base.endswith("Check.java")
        or base.endswith("Test.java")
        or (base.startswith("test_") and base.endswith(".py"))
    )


def is_triad_production_path(path):
    """True for non-doc production sources under the triad prefixes."""
    if not path.startswith(TRIAD_PROD_PREFIXES):
        return False
    lowered = path.lower()
    if lowered.endswith(_TRIAD_DOC_SUFFIXES):
        return False
    if lowered.startswith("docs/") or "/docs/" in lowered:
        return False
    return True


def subject_requests_fix(subject):
    """True when a commit subject reads as a defect-fix/remediation."""
    text = subject.strip().lower()
    if (
        text.startswith("fix")
        or text.startswith("bugfix")
        or text.startswith("hotfix")
        or text.startswith("perf(fix")
    ):
        return True
    if "remediat" in text:
        return True
    return "audit" in text and "fix" in text


def is_fix_commit(subject, files, require_triad=False):
    """Classify whether a commit must satisfy the test triad.

    Without ``require_triad`` a commit is a defect-fix commit when its
    subject reads as a fix/remediation AND it touches non-doc production
    sources. With ``require_triad`` every commit is in scope.
    """
    if require_triad:
        return True
    if not subject_requests_fix(subject):
        return False
    return any(is_triad_production_path(item) for item in files)


def check_triad_legs(added_text):
    """Map each triad leg to whether ``added_text`` shows evidence of it."""
    return {
        "regression": _REGRESSION_RE.search(added_text) is not None,
        "positive": _POSITIVE_RE.search(added_text) is not None,
        "negative": _NEGATIVE_RE.search(added_text) is not None,
    }


def _run_git(repo, *args, timeout=60):
    try:
        proc = subprocess.run(
            ["git", "-C", str(repo)] + list(args),
            capture_output=True,
            text=True,
            timeout=timeout,
        )
    except (OSError, subprocess.SubprocessError) as exc:
        raise TriadGitError("git %s failed: %s" % (" ".join(args), exc))
    return proc


def git_toplevel(start):
    """Return the enclosing git work-tree root, or None outside git."""
    try:
        proc = subprocess.run(
            ["git", "rev-parse", "--show-toplevel"],
            cwd=str(start),
            capture_output=True,
            text=True,
            timeout=60,
        )
    except (OSError, subprocess.SubprocessError):
        return None
    if proc.returncode != 0:
        return None
    root = proc.stdout.strip()
    return Path(root) if root else None


def resolve_triad_shas(repo, rev):
    """Resolve ``rev`` (single SHA/HEAD or ``A..B`` range) to commit SHAs."""
    if ".." in rev:
        proc = _run_git(repo, "rev-list", "--reverse", "--topo-order", rev)
        if proc.returncode != 0:
            raise TriadGitError(
                "cannot resolve range %r: %s" % (rev, proc.stderr.strip())
            )
        return [line.strip() for line in proc.stdout.splitlines() if line.strip()]
    proc = _run_git(repo, "rev-parse", "--verify", "%s^{commit}" % rev)
    if proc.returncode != 0:
        raise TriadGitError(
            "cannot resolve commit %r: %s" % (rev, proc.stderr.strip())
        )
    return [proc.stdout.strip()]


def commit_subject(repo, sha):
    """Return the subject line of ``sha``."""
    proc = _run_git(repo, "log", "--format=%s", "-n", "1", sha)
    if proc.returncode != 0:
        raise TriadGitError(
            "cannot read subject of %r: %s" % (sha, proc.stderr.strip())
        )
    return proc.stdout.strip().splitlines()[0] if proc.stdout.strip() else ""


def commit_files(repo, sha):
    """Return repo-relative paths touched by ``sha`` (incl. root commits)."""
    proc = _run_git(
        repo, "diff-tree", "--no-commit-id", "--name-only", "-r", "--root", sha
    )
    if proc.returncode != 0:
        raise TriadGitError(
            "cannot list files of %r: %s" % (sha, proc.stderr.strip())
        )
    return [line.strip() for line in proc.stdout.splitlines() if line.strip()]


def staged_files(repo):
    """Return repo-relative paths with staged changes."""
    proc = _run_git(repo, "diff", "--cached", "--name-only")
    if proc.returncode != 0:
        raise TriadGitError("cannot list staged files: %s" % proc.stderr.strip())
    return [line.strip() for line in proc.stdout.splitlines() if line.strip()]


def _added_test_text(diff_text):
    """Extract added test lines and test files from a unified diff."""
    current_is_test = False
    chunks = []
    test_files = set()
    for line in diff_text.splitlines():
        if line.startswith("+++ "):
            path = line[4:].strip()
            if path.startswith("b/"):
                path = path[2:]
            current_is_test = is_test_path(path) and path != "/dev/null"
            if current_is_test:
                test_files.add(path)
        elif line.startswith("+") and not line.startswith("+++"):
            if current_is_test:
                chunks.append(line[1:])
    return "\n".join(chunks), sorted(test_files)


def commit_test_added(repo, sha):
    """Return (added-test-text, test-files) for commit ``sha``."""
    proc = _run_git(
        repo, "show", sha, "--format=", "--unified=0", "--no-ext-diff", "--no-color"
    )
    if proc.returncode != 0:
        raise TriadGitError(
            "cannot read diff of %r: %s" % (sha, proc.stderr.strip())
        )
    return _added_test_text(proc.stdout)


def staged_test_added(repo):
    """Return (added-test-text, test-files) for staged changes."""
    proc = _run_git(
        repo, "diff", "--cached", "--unified=0", "--no-ext-diff", "--no-color"
    )
    if proc.returncode != 0:
        raise TriadGitError("cannot read staged diff: %s" % proc.stderr.strip())
    return _added_test_text(proc.stdout)


def check_one_commit_triad(repo, sha, subject, files, added_text, test_files,
                           require_triad=False):
    """Evaluate one commit; return its triad result dict."""
    required = is_fix_commit(subject, files, require_triad=require_triad)
    if not required:
        return {
            "sha": sha,
            "commit": sha,
            "subject": subject,
            "is_fix": False,
            "required": False,
            "test_files": list(test_files),
            "legs": {"regression": False, "positive": False, "negative": False},
            "missing": [],
            "passed": True,
        }
    legs = check_triad_legs(added_text)
    missing = [leg for leg in TRIAD_LEGS if not legs[leg]]
    return {
        "sha": sha,
        "commit": sha,
        "subject": subject,
        "is_fix": True,
        "required": True,
        "test_files": list(test_files),
        "legs": dict(legs),
        "missing": missing,
        "passed": not missing,
    }


def check_fix_triad(repo, rev="HEAD", staged=False, require_triad=False):
    """Evaluate every in-scope commit; return a list of result dicts."""
    repo = Path(repo)
    if staged:
        # Staged changes carry no commit subject, so production touches
        # are treated as in-scope defect-fix material by default.
        subject = "(staged changes)"
        files = staged_files(repo)
        added_text, test_files = staged_test_added(repo)
        forced = require_triad or any(
            is_triad_production_path(item) for item in files
        )
        return [
            check_one_commit_triad(
                repo,
                "STAGED",
                subject,
                files,
                added_text,
                test_files,
                require_triad=forced,
            )
        ]
    results = []
    for sha in resolve_triad_shas(repo, rev):
        subject = commit_subject(repo, sha)
        files = commit_files(repo, sha)
        added_text, test_files = commit_test_added(repo, sha)
        results.append(
            check_one_commit_triad(
                repo,
                sha,
                subject,
                files,
                added_text,
                test_files,
                require_triad=require_triad,
            )
        )
    return results


def render_triad_text(results):
    """Render human-readable triad gate diagnostics."""
    # Note [B3 single summary fold]: the checked/failed totals used to cost
    # two extra full passes over ``results`` after the render loop. They
    # are tallied in the same pass now; the rendered text is unchanged.
    lines = []
    checked = 0
    failed = 0
    for item in results:
        if not item["required"]:
            lines.append(
                "fix-triad SKIP %s %s (not a defect-fix commit)"
                % (item["sha"], item["subject"])
            )
        elif item["passed"]:
            lines.append(
                "fix-triad PASS %s %s "
                "(regression+positive+negative triad complete)"
                % (item["sha"], item["subject"])
            )
        else:
            lines.append(
                "fix-triad FAIL %s %s missing leg(s): %s"
                % (item["sha"], item["subject"], ", ".join(item["missing"]))
            )
        if item["required"]:
            checked += 1
            if not item["passed"]:
                failed += 1
    lines.append(
        "fix-triad: %d defect-fix commit(s) checked, %d passed, %d failed"
        % (checked, checked - failed, failed)
    )
    return "\n".join(lines)


def triad_payload(results, rev="HEAD", staged=False, require_triad=False):
    """Build the machine-readable triad gate payload."""
    failures = [item for item in results if item["required"] and not item["passed"]]
    return {
        "mode": "fix-triad",
        "rev": rev,
        "staged": bool(staged),
        "require_triad": bool(require_triad),
        "ok": not failures,
        "failures": [
            {"sha": item["sha"], "subject": item["subject"],
             "missing": list(item["missing"])}
            for item in failures
        ],
        "commits": [
            {
                "sha": item["sha"],
                "commit": item["sha"],
                "subject": item["subject"],
                "is_fix": item["is_fix"],
                "required": item["required"],
                "test_files": list(item["test_files"]),
                "legs": dict(item["legs"]),
                "missing": list(item["missing"]),
                "passed": item["passed"],
            }
            for item in results
        ],
    }


def load_baseline(path):
    """Load baseline suppressions; return list of entry dicts."""
    try:
        with open(path, encoding="utf-8") as handle:
            data = json.load(handle)
    except (OSError, ValueError):
        return []
    if isinstance(data, dict):
        return data.get("suppress", [])
    return []


class BaselineError(ValueError):
    """Raised when an explicit ``--baseline`` file cannot be loaded."""


def load_baseline_strict(path):
    """Load baseline suppressions, failing closed on unreadable input.

    Returns the suppression list.  Raises :exc:`BaselineError` when the
    file is missing, undecodable, or not valid JSON: silently ignoring a
    corrupt baseline would either hide legacy violations or surprise the
    caller with unsuppressed findings, so the CLI refuses to run instead.
    """
    try:
        with open(path, encoding="utf-8") as handle:
            data = json.load(handle)
    except (OSError, ValueError) as exc:
        raise BaselineError(
            "cannot load baseline %r: %s" % (str(path), exc)) from exc
    if isinstance(data, dict):
        entries = data.get("suppress", [])
    else:
        entries = []
    if not isinstance(entries, list):
        raise BaselineError(
            "cannot load baseline %r: 'suppress' is not a list" % str(path))
    return entries


def _atomic_write_text(path: Path, text: str) -> None:
    """Write *text* to *path* atomically (temp file + rename, both fsynced).

    The destination is never truncated in place, so a crash mid-write
    leaves the previous artifact (or nothing) rather than a torn file.
    """
    out = Path(path)
    out.parent.mkdir(parents=True, exist_ok=True)
    directory = str(out.parent) or "."
    fd, tmp = tempfile.mkstemp(dir=directory, prefix=".lint-",
                               suffix=".tmp")
    try:
        with os.fdopen(fd, "w", encoding="utf-8") as handle:
            handle.write(text)
            handle.flush()
            os.fsync(handle.fileno())
        os.replace(tmp, out)
        try:
            dir_fd = os.open(directory, os.O_RDONLY)
        except OSError:
            return
        try:
            os.fsync(dir_fd)
        except OSError:
            pass
        finally:
            os.close(dir_fd)
    except Exception:
        try:
            os.unlink(tmp)
        except OSError:
            pass
        raise


def baseline_covers(entry, finding):
    """True when a baseline entry suppresses ``finding``."""
    want_path = entry.get("path", "")
    if want_path and want_path not in finding["path"]:
        return False
    if "line" in entry and entry["line"] not in (None, finding["line"]):
        return False
    if "rule" in entry and entry["rule"] not in (None, finding["rule"]):
        return False
    if "name" in entry and entry["name"] not in (None, finding["name"]):
        return False
    return True


def lint_roots(roots, strict_paths=(), baseline=(), only_paths=None):
    """Run every audit; return (findings, note_stats) dicts."""
    findings = []
    definitions = []
    references = []
    strict = [str(p) for p in strict_paths]
    only = set(only_paths) if only_paths is not None else None
    for full, name, suffix in collect_files(roots):
        rel = str(full.relative_to(REPO_ROOT)) if _is_relative(full) else str(full)
        if only is not None and rel not in only and name not in only:
            continue
        if suffix == ".hs":
            findings.extend(scan_haskell_partials(full, rel))
            findings.extend(scan_haskell_catchalls(full, rel))
            findings.extend(scan_synthetic_kernel_emitters(full, rel))
            if not _is_vendored_oracle(rel):
                defs, refs = scan_notes(full, rel, suffix)
                definitions.extend(defs)
                references.extend(refs)
        elif suffix == ".java":
            if not _is_vendored_oracle(rel):
                defs, refs = scan_notes(full, rel, suffix)
                definitions.extend(defs)
                references.extend(refs)
        elif suffix == ".py":
            if not _is_vendored_oracle(rel):
                defs, refs = scan_notes(full, rel, suffix)
                definitions.extend(defs)
                references.extend(refs)
        elif suffix == ".cabal":
            findings.extend(scan_cabal_flags(full, rel))
        elif suffix == "Makefile":
            findings.extend(scan_makefile_flags(full, rel))
    defined_titles = {d["title"] for d in definitions}
    seen_in_file = {}
    for item in definitions:
        key = (item["path"], item["title"])
        if key in seen_in_file:
            findings.append(
                {
                    "path": item["path"],
                    "line": item["line"],
                    "rule": "note-duplicate",
                    "name": item["title"],
                    "message": "duplicate Note [%s] in same file" % item["title"],
                }
            )
        else:
            seen_in_file[key] = item["line"]
    for item in references:
        if item["title"] not in defined_titles:
            findings.append(
                {
                    "path": item["path"],
                    "line": item["line"],
                    "rule": "note-dangling",
                    "name": item["title"],
                    "message": "dangling See Note [%s]" % item["title"],
                }
            )
    if strict:
        normalized = [str(p).strip("/") for p in strict]
        findings = [
            item
            for item in findings
            if item["rule"] != "catchall"
            or any(_path_in_scope(item["path"], p) for p in normalized)
        ]
    if baseline:
        findings = [
            item
            for item in findings
            if not any(baseline_covers(entry, item) for entry in baseline)
        ]
    findings.sort(key=lambda item: (item["path"], item["line"], item["rule"]))
    note_stats = build_note_stats(definitions, references)
    return findings, note_stats


def _path_in_scope(rel, prefix):
    """True when ``rel`` falls under a ``--strict-paths`` prefix."""
    if not prefix:
        return True
    if rel == prefix or rel.startswith(prefix + "/"):
        return True
    padded = "/" + rel.strip("/") + "/"
    return ("/" + prefix + "/") in padded or padded.endswith("/" + prefix + "/")


def _is_relative(full):
    try:
        full.relative_to(REPO_ROOT)
        return True
    except ValueError:
        return False


def _is_vendored_oracle(rel):
    """True for vendored ``oracle/`` evidence (never note-audited).

    Those files quote upstream GHC sources whose ``Note`` targets live
    outside this repository, and INV-TEST-001 protects oracle evidence
    from implementation-slice edits, so their references can never be
    repaired in-tree.

    Note [B3 component-boundary match]: ``Path(rel).parts`` rebuilt a
    ``Path`` per scanned file just to test one path component. The
    disjunction below matches exactly the component-equality semantics
    (leading, middle, trailing, absolute, or trailing-slash ``oracle``)
    with plain prefix/substring tests and no per-file ``Path`` build.
    """
    s = str(rel)
    return (
        s == "oracle"
        or s.startswith("oracle/")
        or s.startswith("/oracle/")
        or "/oracle/" in s
        or s.endswith("/oracle")
    )


def build_note_stats(definitions, references):
    """Aggregate note-graph statistics for definitions/references."""
    defined = {d["title"] for d in definitions}
    dangling = [r for r in references if r["title"] not in defined]
    per_title: dict = {}
    for item in definitions:
        per_title.setdefault(item["title"], {"defs": [], "refs": []})["defs"].append(
            "%s:%d" % (item["path"], item["line"])
        )
    for item in references:
        per_title.setdefault(item["title"], {"defs": [], "refs": []})["refs"].append(
            "%s:%d" % (item["path"], item["line"])
        )
    return {
        "definitions": len(definitions),
        "references": len(references),
        "titles": len(per_title),
        "dangling": len(dangling),
        "per_title": per_title,
    }


def summarize(findings):
    """Count findings per rule plus top offender files and partial names."""
    by_rule: dict = {}
    by_file: dict = {}
    by_partial: dict = {}
    for item in findings:
        by_rule[item["rule"]] = by_rule.get(item["rule"], 0) + 1
        by_file[item["path"]] = by_file.get(item["path"], 0) + 1
        if item["rule"] == "partial":
            by_partial[item["name"]] = by_partial.get(item["name"], 0) + 1
    top_files = sorted(by_file.items(), key=lambda kv: (-kv[1], kv[0]))[:10]
    top_partials = sorted(by_partial.items(), key=lambda kv: (-kv[1], kv[0]))
    return {
        "total": len(findings),
        "by_rule": by_rule,
        "top_files": top_files,
        "top_partials": top_partials,
    }


def render_report(findings, note_stats, scope_label):
    """Render the Markdown quality report."""
    summary = summarize(findings)
    lines = []
    lines.append("# GHC Quality Lint Report (INV-QUAL-004)")
    lines.append("")
    lines.append("Scope: %s" % scope_label)
    lines.append("")
    lines.append("## Summary")
    lines.append("")
    lines.append("| rule | count |")
    lines.append("| --- | --- |")
    for rule in ("partial", "catchall", "flags", "note-dangling",
                 "note-duplicate", "synthetic-kernel-emitter"):
        lines.append("| %s | %d |" % (rule, summary["by_rule"].get(rule, 0)))
    lines.append("| total | %d |" % summary["total"])
    lines.append("")
    lines.append("## Top offender files")
    lines.append("")
    if summary["top_files"]:
        lines.append("| file | findings |")
        lines.append("| --- | --- |")
        for path, count in summary["top_files"]:
            lines.append("| %s | %d |" % (path, count))
    else:
        lines.append("None.")
    lines.append("")
    lines.append("## Top partial functions")
    lines.append("")
    if summary["top_partials"]:
        lines.append("| name | count |")
        lines.append("| --- | --- |")
        for name, count in summary["top_partials"]:
            lines.append("| %s | %d |" % (name, count))
    else:
        lines.append("None.")
    lines.append("")
    lines.append("## Note graph stats")
    lines.append("")
    lines.append("| metric | count |")
    lines.append("| --- | --- |")
    lines.append("| definitions | %d |" % note_stats["definitions"])
    lines.append("| references | %d |" % note_stats["references"])
    lines.append("| distinct titles | %d |" % note_stats["titles"])
    lines.append("| dangling references | %d |" % note_stats["dangling"])
    lines.append("")
    if note_stats["per_title"]:
        lines.append("### Titles")
        lines.append("")
        lines.append("| title | definitions | references |")
        lines.append("| --- | --- | --- |")
        for title in sorted(note_stats["per_title"]):
            entry = note_stats["per_title"][title]
            lines.append(
                "| %s | %d | %d |"
                % (title, len(entry["defs"]), len(entry["refs"]))
            )
        lines.append("")
    lines.append("## Findings (first 200)")
    lines.append("")
    if findings:
        lines.append("| file:line | rule | name | message |")
        lines.append("| --- | --- | --- | --- |")
        for item in findings[:200]:
            lines.append(
                "| %s:%d | %s | %s | %s |"
                % (
                    item["path"],
                    item["line"],
                    item["rule"],
                    item["name"],
                    item["message"],
                )
            )
        if len(findings) > 200:
            lines.append("")
            lines.append(
                "... and %d more (see --json output)." % (len(findings) - 200)
            )
    else:
        lines.append("None.")
    lines.append("")
    return "\n".join(lines)


def main(argv=None):
    """Parse arguments, run audits, write artifacts, set exit status."""
    parser = argparse.ArgumentParser(
        description="GHC industrial-quality linter (INV-QUAL-004)."
    )
    parser.add_argument(
        "paths",
        nargs="*",
        default=[str(REPO_ROOT)],
        help="files or directories to scan (default: repo root)",
    )
    parser.add_argument(
        "--since",
        default=None,
        help="limit --check scope to files changed since git <ref>",
    )
    parser.add_argument(
        "--strict-paths",
        nargs="*",
        default=[],
        help="gate catch-all findings only under these path prefixes",
    )
    parser.add_argument(
        "--baseline",
        default=None,
        help="JSON baseline of legacy suppressions",
    )
    parser.add_argument(
        "--check",
        action="store_true",
        help="exit 1 when an in-scope violation exists",
    )
    parser.add_argument(
        "--report",
        default=None,
        help="write Markdown report to <path>",
    )
    parser.add_argument(
        "--json",
        default=None,
        help="write full findings JSON to <path>",
    )
    parser.add_argument(
        "--check-fix-triad",
        nargs="?",
        const="HEAD",
        default=None,
        metavar="REV",
        help=(
            "enforce the INV-QUAL-007 + / - / regression triad on REV "
            "(single commit SHA, range A..B, or HEAD)"
        ),
    )
    parser.add_argument(
        "--staged",
        action="store_true",
        help="enforce the INV-QUAL-007 triad on staged changes",
    )
    parser.add_argument(
        "--require-triad",
        action="store_true",
        help="require the triad of every in-scope commit, not just fixes",
    )
    parser.add_argument(
        "--repo",
        default=None,
        help="repository root for the triad gate (default: enclosing "
        "git work-tree of the current directory)",
    )
    args = parser.parse_args(argv)

    if args.check_fix_triad is not None or args.staged:
        repo = Path(args.repo) if args.repo else git_toplevel(Path.cwd())
        if repo is None:
            print("fix-triad: error: not inside a git repository",
                  file=sys.stderr)
            return 2
        rev = (
            args.check_fix_triad
            if args.check_fix_triad is not None
            else "HEAD"
        )
        try:
            results = check_fix_triad(
                repo,
                rev,
                staged=args.staged,
                require_triad=args.require_triad,
            )
        except TriadGitError as exc:
            print("fix-triad: error: %s" % exc, file=sys.stderr)
            return 2
        print(render_triad_text(results))
        if args.json:
            out = Path(args.json)
            _atomic_write_text(
                out,
                json.dumps(
                    triad_payload(
                        results,
                        rev=rev,
                        staged=args.staged,
                        require_triad=args.require_triad,
                    ),
                    indent=2,
                    sort_keys=True,
                )
                + "\n",
            )
        failed = any(
            item["required"] and not item["passed"] for item in results
        )
        return 1 if failed else 0

    if args.baseline:
        try:
            baseline = load_baseline_strict(args.baseline)
        except BaselineError as exc:
            print("ghc-quality: error: %s" % exc, file=sys.stderr)
            return 2
    else:
        baseline = []
    roots = [Path(p) for p in args.paths]
    only = None
    if args.since:
        absolute = [str(p.resolve()) for p in roots]
        try:
            since_root = Path(os.path.commonpath(absolute))
        except ValueError:
            since_root = REPO_ROOT
        changed = files_since(since_root, args.since)
        if changed is not None:
            only = changed
    findings, note_stats = lint_roots(
        roots,
        strict_paths=args.strict_paths,
        baseline=baseline,
        only_paths=only,
    )

    if args.json:
        out = Path(args.json)
        payload = {
            "findings": findings,
            "summary": summarize(findings),
            "notes": note_stats,
        }
        _atomic_write_text(
            out, json.dumps(payload, indent=2, sort_keys=True) + "\n")
    if args.report:
        out = Path(args.report)
        scope_label = ", ".join(
            os.path.relpath(p, os.getcwd()) for p in args.paths
        )
        if args.since:
            scope_label += " (since %s)" % args.since
        _atomic_write_text(out, render_report(findings, note_stats,
                                             scope_label))

    summary = summarize(findings)
    print(
        "ghc-quality: %d findings (%s)"
        % (
            summary["total"],
            ", ".join(
                "%s=%d" % (rule, summary["by_rule"].get(rule, 0))
                for rule in (
                    "partial",
                    "catchall",
                    "flags",
                    "note-dangling",
                    "note-duplicate",
                    "synthetic-kernel-emitter",
                )
            ),
        )
    )
    if args.check and findings:
        return 1
    return 0


if __name__ == "__main__":
    sys.exit(main())



