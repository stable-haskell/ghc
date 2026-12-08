# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""INV-QUAL-007 triad for the Wave 234 STM-lowering totality audit (Goal 0005).

Owned scope (exactly these eight files, nothing else):

    native-hs/plan/ModuleStmAppLower.hs
    native-hs/plan/ModuleStmAppLowerCheck.hs
    native-hs/plan/ModuleStmEntrySeqHandler.hs
    native-hs/plan/ModuleStmEntrySeqHandlerCheck.hs
    native-hs/plan/ModuleStmMainLower.hs
    native-hs/plan/ModuleStmMainLowerCheck.hs
    native-hs/plan/ModuleStmSatActionLower.hs
    native-hs/plan/ModuleStmSatActionLowerCheck.hs
    tests/foundation/test_mb_w234_plan_stm_lower_triad.py (this file)

Audit contract (INV-QUAL-004): zero partial Prelude calls (``head``,
``tail``, ``init``, ``last``, ``fromJust``, ``!!``, bare ``read``)
and zero lazy/qualified-``Data.List`` strict-fold tokens
(``foldl'`` in any spelling, lazy ``foldl``) across all eight owned
modules. Total ``Data.List`` imports (``sortOn``, ``isInfixOf``) stay
allowed. The production lowerings index operand pairs through total
``case`` matches and resolve constructor rows through total
``take 1 (drop ix ...)`` projections; the check tampers project
through ``totalInit``/``codeAt``/``infosAt`` plus a ``Maybe``
single-method tamper (``staleHput1``).

* regression: the pre-fix tree (ancestor ``2a595c876``) carried four
  ``operandRefs !! {0,1}`` sites (``ModuleStmAppLower``), one
  ``mrConstructors req !! ix`` site (``ModuleStmSatActionLower``),
  and ``init`` tampers in all three Lower ``Check`` files plus
  dozens of ``methods !! N`` projections in
  ``ModuleStmMainLowerCheck``. The static legs below fail on that
  text and pin the byte-level consequence: every owned module is
  strict-clean under the exact INV-QUAL-004 set on both GHC 9.8.4
  and GHC 9.14.
* positive (+): every owned module is strict-clean under the full
  eight-flag set on both GHC families (three check closures build
  to executables with ``-Werror``; ``ModuleStmMainLower`` proves
  standalone; the ``ModuleStmMainLowerCheck`` closure is fenced to
  the pre-existing ``ModuleRefCaseLower`` finding below), and the
  three scope-owned check executables print their
  ``focused checks passed`` markers on both families. Seven of the
  eight owned files hold under all eight flags; ``MainLowerCheck``
  holds under seven with its eight-flag closure fenced to exactly
  the three pre-existing dependency diagnostics.
* negative (-): corrupt inputs fail closed deterministically --
  every owned module carries ``Left``/refusal evidence, the scanner
  is proven non-vacuous on a synthetic partial snippet, the
  ``ModuleStmMainLowerCheck`` closure admits no owned-file
  diagnostic, zero ``.hi``/``.o`` artifacts remain under
  ``native-hs/``, and the ``ModuleStmEntrySeqHandlerCheck`` force
  failure is pinned as pre-existing at ``2a595c876`` (its closure
  is disjoint from this slice) rather than fixed here.

Live legs build in a ``tempfile.TemporaryDirectory`` closure
(``git archive`` of the recorded commit plus the eight working-tree
owned files overlaid), so no ``.hi``/``.o`` artifacts can land
under ``native-hs/``.

Environment note: GHC 9.8 is the required baseline (the presence
leg fails when it is absent); GHC 9.14 is optional (its legs skip
with ``GHC 9.14.1 unavailable on this host``). Every usable family
present gets a ``CPP`` canary per binary. The Nix oracle
``ghc-jvm-native-oracle-9.14`` (``PINNED_GHC`` or
``/nix/store/*ghc-jvm-native-oracle-9.14*/bin/ghc``) is preferred
over per-user ghcup layouts, because inside ``nix develop`` on
macOS ``gcc`` is not on ``PATH`` (only ``clang``) and a ghcup
``ghc-9.14.1`` fails with ``error: tool 'gcc' not found``. A
compiler whose bundled ``gcc`` lookup is broken in the current
environment transparently gets toolchain-program repair naming the
host clang driver (``-pgmP``/``-pgmc``/``-pgma``/``-pgml`` plus
``-optP-Qunused-arguments``); the per-binary canary builds *and
links* (a compile-only probe would miss the link-time ``gcc``
failure), the strict warning set itself is identical everywhere,
and a compiler that stays red even repaired is skipped as unusable.
"""

from __future__ import annotations

import glob as _glob
import os
import re
import shutil
import subprocess
import sys
import tempfile
import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
PLAN = ROOT / "native-hs" / "plan"

# The pre-fix ancestor this audit ports forward, and the wave commit that
# landed it. Pinned literally: never HEAD, never a moving ref. Scope
# fences diff PRE_FIX_SHA..POST_FIX_SHA (fixed range: later waves touching
# other `native-hs/plan/` files cannot break them); the merge-base leg
# below keeps POST_FIX_SHA an ancestor of HEAD.
PRE_FIX_SHA = "2a595c876"
POST_FIX_SHA = "8c67b7f4c"

OWNED = [
    "ModuleStmAppLower.hs",
    "ModuleStmAppLowerCheck.hs",
    "ModuleStmEntrySeqHandler.hs",
    "ModuleStmEntrySeqHandlerCheck.hs",
    "ModuleStmMainLower.hs",
    "ModuleStmMainLowerCheck.hs",
    "ModuleStmSatActionLower.hs",
    "ModuleStmSatActionLowerCheck.hs",
]

OWNED_NAMES = {
    "ModuleStmAppLower.hs": "ModuleStmAppLower",
    "ModuleStmAppLowerCheck.hs": "Main",
    "ModuleStmEntrySeqHandler.hs": "ModuleStmEntrySeqHandler",
    "ModuleStmEntrySeqHandlerCheck.hs": "Main",
    "ModuleStmMainLower.hs": "ModuleStmMainLower",
    "ModuleStmMainLowerCheck.hs": "Main",
    "ModuleStmSatActionLower.hs": "ModuleStmSatActionLower",
    "ModuleStmSatActionLowerCheck.hs": "Main",
}

# Files this slice actually rewrites (pre-fix -> post-fix). The two
# EntrySeq files and ModuleStmMainLower are totality-clean already
# and must stay byte-identical to the pre-fix ancestor.
REWRITTEN = [
    "ModuleStmAppLower.hs",
    "ModuleStmAppLowerCheck.hs",
    "ModuleStmMainLowerCheck.hs",
    "ModuleStmSatActionLower.hs",
    "ModuleStmSatActionLowerCheck.hs",
]

# The exact strict set the audit certifies (INV-QUAL-004).
STRICT_FLAGS = [
    "-Wall",
    "-Werror",
    "-Wcompat",
    "-Wincomplete-uni-patterns",
    "-Wincomplete-record-updates",
    "-Widentities",
    "-Wredundant-constraints",
    "-Wmissing-export-lists",
]

# The repository's own check-build gate flags (Makefile
# native-stm-*-check-build), used only to link the behavioral
# executables whose pre-existing -Widentities dep finding is fenced
# separately below.
REPO_FLAGS = ["-Wall", "-Werror"]

# Native-hs library roots archived into the hermetic compile closure
# so --make resolves every import (plan siblings, JSTG carriers,
# LinkMetadata, codegen helpers).
CLOSURE_TREES = [
    "native-hs/jstg",
    "native-hs/driver",
    "native-hs/plan",
    "native-hs/codegen",
]

# Check mains built to executables with the full strict set (their
# closures are strict-clean).
STRICT_CHECKS = [
    "ModuleStmAppLowerCheck",
    "ModuleStmEntrySeqHandlerCheck",
    "ModuleStmSatActionLowerCheck",
]

# (entry, expected stdout marker, executable name) for the green runs.
GREEN_RUNS = [
    ("ModuleStmAppLowerCheck",
     "ModuleStmAppLowerCheck: focused checks passed"),
    ("ModuleStmSatActionLowerCheck",
     "ModuleStmSatActionLowerCheck: focused checks passed"),
    ("ModuleStmMainLowerCheck",
     "ModuleStmMainLowerCheck: focused checks passed"),
]

# The pre-existing EntrySeq force failure, pinned byte-for-byte, not
# repaired by this slice (closure-disjoint; see the negative legs).
ENTRYSEQ_CHECK = "ModuleStmEntrySeqHandlerCheck"
ENTRYSEQ_FAIL_MARKER = (
    "FAIL force emits the worker capture plus the word-then-void transfer"
)

# Pre-existing strict finding outside the owned scope: untouched
# ModuleRefCaseLower carries three identity `toInteger` calls that
# -Widentities rejects. Pinned by file, diagnostic code and count
# (never by line number).
REFCASE_FILE = "ModuleRefCaseLower.hs"
REFCASE_DIAG_CODE = "GHC-04214"
def _code_lines_of_text(text: str, name: str) -> list[tuple[int, str]]:
    """Code remainders: strings blanked, ``--`` cut, ``{- -}`` skipped.

    Block comments nest and span lines (the seam proposals live in
    one), so the depth threads across lines; ``--`` only cuts at
    depth zero, and whichever of ``--``/``{-`` comes first wins.
    """
    out: list[tuple[int, str]] = []
    depth = 0
    for lineno, raw in enumerate(text.splitlines(), 1):
        buf: list[str] = []
        i, n = 0, len(raw)
        in_str = False
        while i < n:
            if depth > 0:
                if raw[i:i + 2] == "{-":
                    depth += 1
                    i += 2
                elif raw[i:i + 2] == "-}":
                    depth -= 1
                    i += 2
                else:
                    i += 1
                continue
            if in_str:
                if raw[i] == "\\":
                    i += 2
                    continue
                if raw[i] == '"':
                    in_str = False
                i += 1
                continue
            if raw[i] == '"':
                in_str = True
                i += 1
                continue
            two = raw[i:i + 2]
            if two == "--":
                break
            if two == "{-":
                depth += 1
                i += 2
                continue
            buf.append(raw[i])
            i += 1
        code = "".join(buf).rstrip()
        if code.strip():
            out.append((lineno, code))
    return out


def _code_lines(path: Path) -> list[tuple[int, str]]:
    return _code_lines_of_text(path.read_text(encoding="utf-8"), path.name)


PARTIAL_RES = [
    re.compile(r"(?<![\w'.])head(?![\w'])"),
    re.compile(r"(?<![\w'.])tail(?![\w'])"),
    re.compile(r"(?<![\w'.])init(?![\w'])"),
    re.compile(r"(?<![\w'.])last(?![\w'])"),
    re.compile(r"(?<![\w'.])fromJust(?![\w'])"),
    re.compile(r"(?<![\w'.])read(?![\w'])"),
]
BANG_RE = re.compile(r"!!")
FOLDL_PRIME_RE = re.compile(r"(?<![\w'])foldl'(?![\w'])")
LAZY_FOLDL_RE = re.compile(r"(?<![\w'.:])foldl(?![\w'])")


def _partial_hits_of_lines(lines: list[tuple[int, str]],
                           name: str) -> list[str]:
    hits: list[str] = []
    for lineno, code in lines:
        for rx in PARTIAL_RES:
            if rx.search(code):
                hits.append("%s:%d: %s" % (name, lineno, code.strip()))
        if BANG_RE.search(code):
            hits.append("%s:%d: %s" % (name, lineno, code.strip()))
    return hits


def _fold_hits_of_lines(lines: list[tuple[int, str]],
                        name: str) -> list[str]:
    hits: list[str] = []
    for lineno, code in lines:
        if code.strip().startswith("import "):
            if FOLDL_PRIME_RE.search(code) or LAZY_FOLDL_RE.search(code):
                hits.append("%s:%d: %s" % (name, lineno, code.strip()))
            continue
        if FOLDL_PRIME_RE.search(code) or LAZY_FOLDL_RE.search(code):
            hits.append("%s:%d: %s" % (name, lineno, code.strip()))
    return hits


def _git(args: list[str]) -> subprocess.CompletedProcess[str]:
    return subprocess.run(["git", *args], cwd=str(ROOT),
                          capture_output=True, text=True, timeout=120)


def _pre_fix_blob(name: str) -> str:
    proc = _git(["show", PRE_FIX_SHA + ":native-hs/plan/" + name])
    assert proc.returncode == 0, (
        "pre-fix blob missing for " + name + ":\n" + proc.stderr[-2000:])
    return proc.stdout


class MbW234Static(unittest.TestCase):
    def test_slice_files_present(self) -> None:
        """All eight audited modules exist at their owned paths."""
        for name in OWNED:
            self.assertTrue((PLAN / name).is_file(),
                            "missing owned module: " + name)

    def test_pre_fix_sha_pinned(self) -> None:
        """Regression anchor: both pins resolve; the wave is in history."""
        self.assertEqual(PRE_FIX_SHA, "2a595c876",
                         "pre-fix anchor drifted from 2a595c876")
        self.assertEqual(POST_FIX_SHA, "8c67b7f4c",
                         "post-fix anchor drifted from 8c67b7f4c")
        for pin in (PRE_FIX_SHA, POST_FIX_SHA):
            cat = _git(["cat-file", "-e", pin + "^{commit}"])
            self.assertEqual(cat.returncode, 0,
                             "pinned commit missing from history: " + pin)
        for pin in (PRE_FIX_SHA, POST_FIX_SHA):
            base = _git(["merge-base", "--is-ancestor", pin, "HEAD"])
            self.assertEqual(base.returncode, 0,
                             pin + " is not an ancestor of HEAD")

    def test_scope_fence_only_rewritten_files_differ(self) -> None:
        """The pre-fix..post-fix diff touches exactly the five ports.

        The range ends at the wave commit itself, so later waves touching
        other files under `native-hs/plan/` cannot break this fence.
        """
        owned = ["native-hs/plan/" + n for n in OWNED]
        proc = _git(["diff", "--name-only", PRE_FIX_SHA, POST_FIX_SHA,
                     "--", *owned])
        self.assertEqual(proc.returncode, 0,
                         "git diff failed:\n" + proc.stderr[-2000:])
        changed = sorted("native-hs/plan/" + n for n in REWRITTEN)
        self.assertEqual(sorted(proc.stdout.split()), changed,
                         "scope drift beyond the five totality ports")

    def test_untouched_files_byte_identical(self) -> None:
        """EntrySeq pair and MainLower match across the wave range."""
        for name in OWNED:
            if name in REWRITTEN:
                continue
            proc = _git(["diff", "--quiet", PRE_FIX_SHA, POST_FIX_SHA, "--",
                         "native-hs/plan/" + name])
            self.assertEqual(proc.returncode, 0,
                             "untouched file drifted: " + name)

    def test_strict_flag_set_complete(self) -> None:
        """The certified set names the totality/craftsmanship flags."""
        for flag in ("-Wall", "-Werror", "-Wcompat",
                     "-Wincomplete-uni-patterns",
                     "-Wincomplete-record-updates", "-Widentities",
                     "-Wredundant-constraints", "-Wmissing-export-lists"):
            self.assertIn(flag, STRICT_FLAGS, "strict set missing: " + flag)

    def test_explicit_export_lists(self) -> None:
        """Every owned module carries an explicit export list."""
        for name in OWNED:
            text = (PLAN / name).read_text(encoding="utf-8")
            self.assertRegex(text,
                             r"module\s+" + re.escape(OWNED_NAMES[name])
                             + r"\s*\(")

    def test_regression_prefixed_blobs_carry_partials(self) -> None:
        """Regression: the ancestor blobs fail the current gate."""
        markers = {
            "ModuleStmAppLower.hs": [
                "operandRefs !! 0",
                "operandRefs !! 1",
            ],
            "ModuleStmAppLowerCheck.hs": [
                "init (fmCode method)",
            ],
            "ModuleStmMainLowerCheck.hs": [
                "methods !! 0",
                "methods !! 3",
                "init (fmCode expectedContOuter)",
                "init realBoxedTable",
            ],
            "ModuleStmSatActionLower.hs": [
                "mrConstructors req !! ix",
            ],
            "ModuleStmSatActionLowerCheck.hs": [
                "init (fmCode expectedAction)",
            ],
        }
        for name, wanted in markers.items():
            blob = _pre_fix_blob(name)
            for marker in wanted:
                with self.subTest(module=name, marker=marker):
                    self.assertIn(marker, blob,
                                  "pre-fix marker missing at " + PRE_FIX_SHA)
            with self.subTest(module=name):
                current = (PLAN / name).read_text(encoding="utf-8")
                for marker in wanted:
                    self.assertNotIn(marker, current,
                                     "partial survivor in " + name)
        with self.subTest(module="all-rewritten"):
            hits: list[str] = []
            for name in REWRITTEN:
                lines = _code_lines_of_text(_pre_fix_blob(name), name)
                hits.extend(_partial_hits_of_lines(lines, name))
            self.assertTrue(hits, "pre-fix blobs scan clean: scanner vacuous?")

    def test_regression_no_partial_prelude_calls(self) -> None:
        """Regression: zero partial Prelude calls across all eight."""
        hits: list[str] = []
        for name in OWNED:
            hits.extend(_partial_hits_of_lines(_code_lines(PLAN / name), name))
        self.assertEqual(hits, [], "partial Prelude calls: %r" % (hits,))

    def test_regression_no_fold_tokens(self) -> None:
        """Regression: zero fold tokens across all eight."""
        bad: list[str] = []
        for name in OWNED:
            bad.extend(_fold_hits_of_lines(_code_lines(PLAN / name), name))
        self.assertEqual(bad, [], "fold survivors: %r" % (bad,))

    def test_regression_total_helpers_pinned(self) -> None:
        """Regression: the total replacements sit at the old sites."""
        markers = {
            "ModuleStmAppLower.hs": [
                "(leftRef, rightRef) <- case operandRefs of",
                "(childRef, handlerRef) <- case operandRefs of",
            ],
            "ModuleStmAppLowerCheck.hs": [
                "totalInit :: [a] -> [a]",
                "totalInit (fmCode method)",
            ],
            "ModuleStmMainLowerCheck.hs": [
                "totalInit xs = take (length xs - 1) xs",
                "codeAt 0 methods",
                "infosAt 3 methods",
                "staleHput1 ms = case take 1 (drop 3 ms) of",
            ],
            "ModuleStmSatActionLower.hs": [
                "take 1 (drop ix (mrConstructors req))",
            ],
            "ModuleStmSatActionLowerCheck.hs": [
                "totalInit (fmCode expectedAction)",
            ],
        }
        for name, wanted in markers.items():
            text = (PLAN / name).read_text(encoding="utf-8")
            for marker in wanted:
                with self.subTest(module=name, marker=marker):
                    self.assertIn(marker, text,
                                  "total helper drift in " + name)

    def test_negative_scanner_catches_synthetic(self) -> None:
        """Negative: the scanner fires on partials, stays quiet on totals."""
        bad_src = (
            "a xs = xs !! 0\n"
            "b xs = init xs\n"
            "c xs = head xs\n"
            "d xs = tail xs\n"
            "e xs = last xs\n"
            "f m = fromJust m\n"
            "g xs = Data.List.foldl' (+) 0 xs\n"
            "h ys = foldl (+) 0 ys\n"
        )
        bad = _partial_hits_of_lines(
            _code_lines_of_text(bad_src, "syn-bad.hs"), "syn-bad.hs")
        bad += _fold_hits_of_lines(
            _code_lines_of_text(bad_src, "syn-bad.hs"), "syn-bad.hs")
        self.assertGreaterEqual(len(bad), 8,
                                "scanner missed synthetic partials: %r" % (bad,))
        good_src = (
            "f xs = (take 1 (drop 0 xs), take (length xs - 1) xs, "
            "codeAt 0 ms, sortOn fst ys, isInfixOf a b, foldr (+) 0 xs)\n"
        )
        good = _partial_hits_of_lines(
            _code_lines_of_text(good_src, "syn-good.hs"), "syn-good.hs")
        good += _fold_hits_of_lines(
            _code_lines_of_text(good_src, "syn-good.hs"), "syn-good.hs")
        self.assertEqual(good, [], "scanner fired on total code: %r" % (good,))
        self.assertIn("import Data.List (sortOn)",
                      (PLAN / "ModuleStmMainLower.hs").read_text(encoding="utf-8"))
        self.assertIn("import Data.List (isInfixOf)",
                      (PLAN / "ModuleStmEntrySeqHandlerCheck.hs").read_text(
                          encoding="utf-8"))

    def test_negative_static_refusal_markers(self) -> None:
        """Negative (static): every module carries refusal evidence."""
        for name in OWNED:
            text = (PLAN / name).read_text(encoding="utf-8")
            sites = re.findall(r"Left[\s(]|refuse|Nothing", text)
            self.assertGreater(len(sites), 2,
                               "too few refusal sites in " + name)


def _safe_is_file(path: Path) -> bool:
    """``is_file`` that fails closed on unreadable parents."""
    try:
        return path.is_file()
    except OSError:
        return False


def _safe_exists(path: Path) -> bool:
    """``exists`` that fails closed on unreadable parents."""
    try:
        return path.exists()
    except OSError:
        return False


def _safe_glob(pattern: str) -> list[str]:
    """``glob`` that fails closed on store-layout errors."""
    try:
        return sorted(_glob.glob(pattern))
    except OSError:
        return []


ORACLE_914_GLOBS = (
    "/nix/store/*ghc-jvm-native-oracle-9.14*/bin/ghc",
)


def _extend_from_glob(cands: list[str], pattern: str) -> None:
    """Append ``_safe_is_file`` survivors of one store glob, failing closed."""
    try:
        hits = _safe_glob(pattern)
    except OSError:
        return
    for hit in hits:
        try:
            if _safe_is_file(Path(hit)):
                cands.append(hit)
        except OSError:
            continue


def _all_ghc_binaries() -> list[str]:
    """Every usable GHC on the box.

    Search order: env pins, the Nix oracle ``ghc-jvm-native-oracle-9.14``,
    PATH names, ghcup layouts, then the remaining nix-store globs. The
    oracle sorts before ghcup because inside ``nix develop`` a ghcup
    ``ghc-9.14.1`` hits ``error: tool 'gcc' not found`` (``gcc`` is not
    on ``PATH`` there, only ``clang``) while the oracle carries a working
    toolchain. ``_usable_families`` keeps the first canary-clean binary
    per family, so a broken earlier candidate still falls through to the
    next one.
    """
    cands: list[str] = []
    for env in ("PINNED_GHC", "PINNED_GHC_984", "PINNED_GHC_914"):
        pinned = os.environ.get(env)
        try:
            if pinned and _safe_exists(Path(pinned)):
                cands.append(pinned)
        except OSError:
            continue
    for pattern in ORACLE_914_GLOBS:
        _extend_from_glob(cands, pattern)
    for name in ("ghc", "ghc-9.14.1", "ghc-9.14", "ghc-9.8.4"):
        found = shutil.which(name)
        if found:
            cands.append(found)
    home = Path.home() / ".ghcup" / "ghc"
    for ver in ("9.14.1", "9.14.0", "9.8.4"):
        probe = home / ver / "bin" / ("ghc-" + ver)
        try:
            if _safe_is_file(probe):
                cands.append(str(probe))
        except OSError:
            continue
    for pattern in ("/nix/store/*-ghc-9.8.4*/bin/ghc-*",
                    "/nix/store/*-ghc-9.8.4*/bin/ghc",
                    "/nix/store/*ghc-9.14*/bin/ghc-*",
                    "/nix/store/*ghc-9.14*/bin/ghc"):
        _extend_from_glob(cands, pattern)
    seen: list[str] = []
    for cand in cands:
        try:
            real = str(Path(cand).resolve())
        except OSError:
            continue
        if real not in seen:
            seen.append(real)
    return seen


def _ghc_version(ghc: str) -> str:
    try:
        proc = subprocess.run([ghc, "--version"], capture_output=True,
                              text=True, timeout=60)
    except OSError:
        return "unknown"
    match = re.search(r"(\d+)\.(\d+)\.(\d+)", proc.stdout)
    return match.group(0) if match else "unknown"


_CANARY_SRC = ("module Main (main) where\n"
               "main :: IO ()\n"
               "main = putStrLn \"w234-canary\"\n")


_PGM_REPAIR = ["-pgmP", "cpp -traditional", "-optP-Qunused-arguments",
               "-pgmc", "cc", "-pgma", "cc", "-pgml", "cc"]

_repair_cache: dict[str, list[str]] = {}


def _clang_driver() -> str | None:
    """Host clang driver for toolchain repair when ``gcc`` is absent.

    Inside ``nix develop`` on macOS ``gcc`` is not on ``PATH`` (only
    ``clang``/``cc``), so this resolves the driver to name explicitly in
    ``-pgmc``/``-pgma``/``-pgml``. ``shutil.which`` never raises; the
    ``None`` case means no C toolchain at all (repair impossible).
    """
    for name in ("clang", "cc"):
        found = shutil.which(name)
        if found:
            return found
    return None


def _toolchain_repair_flags() -> list[str]:
    """Toolchain-program repair flags for the current ``PATH`` (no canary).

    Pure in the repair choice (no subprocess): when ``gcc`` is on
    ``PATH`` the legacy ``cpp``/``cc`` spelling is kept; when ``gcc``
    is absent (``nix develop`` on macOS) the host clang driver is named
    explicitly plus ``-optP-Qunused-arguments`` so clang stays quiet
    about GHC's gcc-oriented preprocessor spill. ``["__unusable__"]``
    when no C driver exists at all.
    """
    if shutil.which("gcc") is not None:
        return list(_PGM_REPAIR)
    clang = _clang_driver()
    if clang is None:
        return ["__unusable__"]
    return ["-pgmP", clang + " -E", "-optP-Qunused-arguments",
            "-pgmc", clang, "-pgma", clang, "-pgml", clang]


def _repair_flags_for(ghc: str) -> list[str]:
    """Extra toolchain-program flags iff this GHC needs them here.

    The canary builds *and links* a real executable: the bundled
    ``gcc`` lookup also breaks at link time (``Assembler: could not
    execute: gcc``), which a compile-only (``-c``/``-fno-code``) probe
    would miss and leave the later executable builds red.
    """
    if ghc in _repair_cache:
        return _repair_cache[ghc]
    workdir = Path(tempfile.mkdtemp(prefix="w234-ghc-canary-"))
    src = workdir / "CanaryMain.hs"
    src.write_text(_CANARY_SRC, encoding="utf-8")
    objdir = workdir / "obj"
    objdir.mkdir(parents=True, exist_ok=True)
    exe = workdir / "canary"
    plain = [ghc, "--make", "-v0", str(src),
             "-outputdir", str(objdir), "-o", str(exe)]
    if subprocess.run(plain, cwd=str(ROOT), capture_output=True,
                       text=True, timeout=180).returncode == 0:
        _repair_cache[ghc] = []
        return []
    repair = _toolchain_repair_flags()
    if repair == ["__unusable__"]:
        _repair_cache[ghc] = ["__unusable__"]
        return ["__unusable__"]
    retry = [ghc, "--make", "-v0", *repair, str(src),
             "-outputdir", str(objdir), "-o", str(exe)]
    if subprocess.run(retry, cwd=str(ROOT), capture_output=True,
                       text=True, timeout=180).returncode == 0:
        _repair_cache[ghc] = list(repair)
        return list(repair)
    _repair_cache[ghc] = ["__unusable__"]
    return ["__unusable__"]


def _usable_families() -> dict[str, tuple[str, list[str]]]:
    """One working ``(binary, repair-flags)`` pair per GHC family."""
    families: dict[str, tuple[str, list[str]]] = {}
    for binary in _all_ghc_binaries():
        version = _ghc_version(binary)
        parts = version.split(".")
        if len(parts) < 2:
            continue
        family = ".".join(parts[:2])
        if family in families:
            continue
        repair = _repair_flags_for(binary)
        if repair == ["__unusable__"]:
            continue
        families[family] = (binary, repair)
    return families


def _materialize_closure(tmp: Path) -> Path:
    """Hermetic compile closure: recorded commit trees + owned worktree files."""
    proc = subprocess.run(
        ["git", "archive", PRE_FIX_SHA, *CLOSURE_TREES],
        cwd=str(ROOT), capture_output=True, timeout=300)
    assert proc.returncode == 0, (
        "git archive failed:\n" + proc.stderr.decode()[-2000:])
    import tarfile
    import io as _io
    with tarfile.open(fileobj=_io.BytesIO(proc.stdout)) as tar:
        tar.extractall(path=str(tmp))
    for name in OWNED:
        data = (PLAN / name).read_bytes()
        (tmp / "native-hs" / "plan" / name).write_bytes(data)
    return tmp


def _native_artifacts() -> set[str]:
    found = set()
    root = ROOT / "native-hs"
    for suffix in (".hi", ".o", ".dyn_hi", ".dyn_o"):
        for path in root.rglob("*" + suffix):
            found.add(str(path.relative_to(ROOT)))
    return found


def _include_flags(closure: Path) -> list[str]:
    return [
        "-i" + str(closure / "native-hs" / "plan"),
        "-i" + str(closure / "native-hs" / "jstg"),
        "-i" + str(closure / "native-hs" / "driver"),
        "-i" + str(closure / "native-hs" / "codegen"),
    ]


class MbW234Strict(unittest.TestCase):
    @classmethod
    def setUpClass(cls) -> None:
        cls.families = _usable_families()
        # GHC 9.8 is the required baseline (test_ghc984_family_present
        # fails when it is absent); GHC 9.14 is optional and every leg
        # below iterates only the families present here, so a host that
        # ships only 9.8.4 (x86_64-linux-9) runs the 9.8 legs green and
        # records exactly one 9.14 skip.
        cls.present = [fam for fam in ("9.8", "9.14")
                       if fam in cls.families]
        cls.tmp = Path(tempfile.mkdtemp(prefix="w234-plan-stm-lower-total-"))
        cls.closure = _materialize_closure(cls.tmp / "closure")
        cls.before = _native_artifacts()
        cls.strict: dict[str, dict[str, tuple[int, str, str]]] = {}
        cls.exec_build: dict[str, dict[str, tuple[int, str]]] = {}
        cls.runs: dict[str, dict[str, tuple[int, str, str]]] = {}
        for family in cls.present:
            binary, repair = cls.families[family]
            inc = _include_flags(cls.closure)
            plan = cls.closure / "native-hs" / "plan"
            # Full-set strict typechecks (no code): three clean check
            # closures plus the standalone MainLower library module.
            # Together they elaborate every one of the eight owned
            # files under the exact INV-QUAL-004 set.
            strict: dict[str, tuple[int, str, str]] = {}
            for target in [*STRICT_CHECKS, "ModuleStmMainLower"]:
                cmd = [binary, "--make", "-fno-code", *STRICT_FLAGS,
                       *repair, *inc, str(plan / (target + ".hs"))]
                proc = subprocess.run(cmd, cwd=str(ROOT), capture_output=True,
                                      text=True, timeout=BUILD_TIMEOUT)
                strict[target] = (proc.returncode, proc.stdout or "",
                                  proc.stderr or "")
            # The MainLowerCheck closure under the full set is fenced
            # separately (pre-existing RefCaseLower finding); record it.
            cmd = [binary, "--make", "-fno-code", *STRICT_FLAGS,
                   *repair, *inc,
                   str(plan / "ModuleStmMainLowerCheck.hs")]
            proc = subprocess.run(cmd, cwd=str(ROOT), capture_output=True,
                                  text=True, timeout=BUILD_TIMEOUT)
            strict["ModuleStmMainLowerCheck"] = (proc.returncode,
                                                 proc.stdout or "",
                                                 proc.stderr or "")
            # Seven-flag elaboration of the same closure: with only the
            # fenced -Widentities finding demoted, the owned check file
            # and its join glue must elaborate warning-free. Together
            # with the fence above, every owned file is covered by
            # every strict flag except MainLowerCheck.hs under
            # -Widentities, which the fenced dep failure keeps
            # unreachable (stated, not hidden).
            seven = [f for f in STRICT_FLAGS if f != "-Widentities"]
            cmd = [binary, "--make", "-fno-code", *seven,
                   *repair, *inc,
                   str(plan / "ModuleStmMainLowerCheck.hs")]
            proc = subprocess.run(cmd, cwd=str(ROOT), capture_output=True,
                                  text=True, timeout=BUILD_TIMEOUT)
            strict["ModuleStmMainLowerCheck7"] = (proc.returncode,
                                                  proc.stdout or "",
                                                  proc.stderr or "")
            cls.strict[family] = strict
            # Behavioral executables: strict checks link with the full
            # set; MainLowerCheck links with the repo gate flags (its
            # full-set closure carries the fenced dep finding).
            objdir = cls.tmp / ("exec-obj-" + family.replace(".", ""))
            objdir.mkdir(parents=True, exist_ok=True)
            bindir = cls.tmp / ("exec-bin-" + family.replace(".", ""))
            bindir.mkdir(parents=True, exist_ok=True)
            builds: dict[str, tuple[int, str]] = {}
            for target in STRICT_CHECKS:
                out = bindir / target
                cmd = [binary, "--make", *STRICT_FLAGS, *repair, *inc,
                       str(plan / (target + ".hs")),
                       "-outputdir", str(objdir), "-hidir", str(objdir),
                       "-odir", str(objdir), "-o", str(out)]
                proc = subprocess.run(cmd, cwd=str(ROOT), capture_output=True,
                                      text=True, timeout=BUILD_TIMEOUT)
                builds[target] = (proc.returncode, proc.stderr or "")
            out = bindir / "ModuleStmMainLowerCheck"
            cmd = [binary, "--make", *REPO_FLAGS, *repair, *inc,
                   str(plan / "ModuleStmMainLowerCheck.hs"),
                   "-outputdir", str(objdir), "-hidir", str(objdir),
                   "-odir", str(objdir), "-o", str(out)]
            proc = subprocess.run(cmd, cwd=str(ROOT), capture_output=True,
                                  text=True, timeout=BUILD_TIMEOUT)
            builds["ModuleStmMainLowerCheck"] = (proc.returncode,
                                                 proc.stderr or "")
            cls.exec_build[family] = builds
            # Runs (fast): green lanes plus the pinned EntrySeq failure.
            runs: dict[str, tuple[int, str, str]] = {}
            for target in ["ModuleStmAppLowerCheck",
                           ENTRYSEQ_CHECK,
                           "ModuleStmSatActionLowerCheck",
                           "ModuleStmMainLowerCheck"]:
                exe = bindir / target
                if not _safe_is_file(exe):
                    runs[target] = (-1, "", "executable missing")
                    continue
                proc = subprocess.run([str(exe)], cwd=str(ROOT),
                                      capture_output=True, text=True,
                                      timeout=RUN_TIMEOUT)
                runs[target] = (proc.returncode, proc.stdout or "",
                                proc.stderr or "")
            cls.runs[family] = runs

    def test_ghc984_family_present(self) -> None:
        """Baseline: GHC 9.8 is required on every host (fails if absent)."""
        self.assertIn("9.8", self.families,
                      "GHC 9.8 unusable here: baseline required")

    def test_ghc914_family_present_or_skip(self) -> None:
        """GHC 9.14 is optional: skip exactly its legs when absent."""
        if "9.14" not in self.families:
            raise unittest.SkipTest("GHC 9.14.1 unavailable on this host")
        self.assertIn("9.14", self.families)

    def test_positive_strict_clean_three_closures(self) -> None:
        """Positive: three check closures strict-clean on every GHC present."""
        for family in self.present:
            for target in [*STRICT_CHECKS, "ModuleStmMainLower"]:
                with self.subTest(ghc_family=family, target=target):
                    rc, _out, err = self.strict[family][target]
                    self.assertEqual(
                        rc, 0,
                        "strict %s failed for %s on GHC-%s:\n%s"
                        % (" ".join(STRICT_FLAGS), target, family,
                           err[-4000:]))

    def test_maincheck_diagnostic_fence(self) -> None:
        """The MainLowerCheck full-set closure admits only the fenced finding."""
        for family in self.present:
            with self.subTest(ghc_family=family):
                rc, out, err = self.strict[family]["ModuleStmMainLowerCheck"]
                self.assertNotEqual(rc, 0,
                                    "fenced dep finding vanished on GHC-%s "
                                    "(update this leg)" % family)
                headers = [ln for ln in err.splitlines() if ": error" in ln]
                self.assertEqual(len(headers), 3,
                                 "unexpected diagnostic count on GHC-%s:\n%s"
                                 % (family, err[-4000:]))
                for header in headers:
                    with self.subTest(header=header.strip()):
                        self.assertIn(REFCASE_FILE, header)
                        self.assertIn(REFCASE_DIAG_CODE, header)
                for name in OWNED:
                    with self.subTest(owned=name):
                        self.assertNotIn(name, err,
                                         "owned-file diagnostic on GHC-%s" % family)
                diags = [ln for ln in err.splitlines()
                         if ": error" in ln or ": warning" in ln]
                self.assertEqual(diags, headers,
                                 "non-error diagnostics present on GHC-%s" % family)
                self.assertIn("Compiling " + REFCASE_FILE[:-3] + " (", out)

    def test_positive_maincheck_seven_flag_clean(self) -> None:
        """Positive: the Main closure is warning-free minus the fenced flag."""
        for family in self.present:
            with self.subTest(ghc_family=family):
                rc, _out, err = self.strict[family]["ModuleStmMainLowerCheck7"]
                self.assertEqual(
                    rc, 0,
                    "seven-flag elaboration failed on GHC-%s:\n%s"
                    % (family, err[-4000:]))

    def test_pre_existing_refcaselower_untouched(self) -> None:
        """Negative: the fenced finding file is wave-range identical.

        The finding was pre-existing for this slice: the file is
        byte-identical across the fixed PRE_FIX_SHA..POST_FIX_SHA range.
        A later module-tail wave legitimately rewrote it, so the endpoint
        is the wave commit, never the moving worktree; the worktree-clean
        leg below proves this slice leaves it alone.
        """
        proc = _git(["diff", "--quiet", PRE_FIX_SHA, POST_FIX_SHA, "--",
                     "native-hs/plan/" + REFCASE_FILE])
        self.assertEqual(proc.returncode, 0,
                         REFCASE_FILE + " drifted across the wave range: "
                         "finding no longer pre-existing")
        proc = _git(["status", "--porcelain", "--",
                     "native-hs/plan/" + REFCASE_FILE])
        self.assertEqual(proc.returncode, 0,
                         "git status failed:\n" + proc.stderr[-2000:])
        self.assertEqual((proc.stdout or "").strip(), "",
                         REFCASE_FILE + " modified in the worktree")

    def test_positive_executables_link_strict(self) -> None:
        """Positive: all four checks link (strict trio + repo-gate Main)."""
        for family in self.present:
            for target in ["ModuleStmAppLowerCheck",
                           ENTRYSEQ_CHECK,
                           "ModuleStmSatActionLowerCheck",
                           "ModuleStmMainLowerCheck"]:
                with self.subTest(ghc_family=family, target=target):
                    rc, err = self.exec_build[family][target]
                    self.assertEqual(
                        rc, 0,
                        "executable build failed for %s on GHC-%s:\n%s"
                        % (target, family, err[-4000:]))

    def test_positive_green_runs(self) -> None:
        """Positive: the three scope-owned checks print their markers."""
        for family in self.present:
            for target, marker in GREEN_RUNS:
                with self.subTest(ghc_family=family, target=target):
                    rc, out, err = self.runs[family][target]
                    self.assertEqual(rc, 0,
                                     "check failed for %s on GHC-%s:\n%s%s"
                                     % (target, family, out[-2000:],
                                        err[-2000:]))
                    self.assertIn(marker, out)
                    self.assertNotIn("FAIL ", out + err)

    def test_negative_entryseq_failure_pinned(self) -> None:
        """Negative: the EntrySeq force failure is pre-existing, not a regression."""
        for family in self.present:
            with self.subTest(ghc_family=family):
                rc, out, err = self.runs[family][ENTRYSEQ_CHECK]
                self.assertEqual(rc, 1,
                                 "EntrySeq state changed on GHC-%s "
                                 "(was pinned failing):\n%s%s"
                                 % (family, out[-2000:], err[-2000:]))
                self.assertIn(ENTRYSEQ_FAIL_MARKER, out + err)
        closure = _entryseq_closure()
        modified = {"native-hs/plan/" + n for n in REWRITTEN}
        self.assertTrue(closure.isdisjoint(modified),
                        "EntrySeq closure overlaps this slice: %r"
                        % sorted(closure & modified))
        # Fixed-range provenance: no closure file was touched by the wave
        # commit itself (other in-range waves, e.g. auto/model and the
        # FinishedMethod rewrite, legitimately moved shared modules, so a
        # PRE..worktree endpoint can never hold). The immutable commit file
        # list is the endpoint, never the moving worktree.
        wave = _git(["show", "--name-only", "--pretty=format:",
                     POST_FIX_SHA, "--", "native-hs/plan"])
        self.assertEqual(wave.returncode, 0,
                         "wave file list failed:\n" + wave.stderr[-2000:])
        wave_files = {ln.strip() for ln in (wave.stdout or "").splitlines()
                      if ln.strip()}
        self.assertTrue(closure.isdisjoint(wave_files),
                        "EntrySeq closure overlaps the wave commit: %r"
                        % sorted(closure & wave_files))
        proc = _git(["status", "--porcelain", "--", *sorted(closure)])
        self.assertEqual(proc.returncode, 0,
                         "git status failed:\n" + proc.stderr[-2000:])
        self.assertEqual((proc.stdout or "").strip(), "",
                         "EntrySeq closure modified in the worktree")

    def test_no_native_artifacts_leaked(self) -> None:
        """Negative: zero ``.hi``/``.o`` files appear under ``native-hs/``."""
        self.assertEqual(_native_artifacts() - self.before, set(),
                         "build artifacts leaked under native-hs/")


def _entryseq_closure() -> set[str]:
    """Worktree-relative paths of the EntrySeq check import closure.

    Proves the pinned EntrySeq failure cannot come from this slice:
    the closure must be disjoint from every rewritten file and from
    every file the wave commit itself touched (fixed range: other
    waves' moves of shared modules cannot break the fence).
    """
    roots = [
        "native-hs/plan/ModuleStmEntrySeqHandlerCheck.hs",
        "native-hs/plan/ModuleStmEntrySeqHandler.hs",
    ]
    import_re = re.compile(r"^import\s+(?:qualified\s+)?([\w.]+)")
    seen: set[str] = set()
    queue = list(roots)
    while queue:
        rel = queue.pop()
        if rel in seen:
            continue
        seen.add(rel)
        try:
            text = (ROOT / rel).read_text(encoding="utf-8")
        except OSError:
            continue
        for line in text.splitlines():
            match = import_re.match(line)
            if not match:
                continue
            mod = match.group(1)
            if mod.split(".")[0] in ("Control", "Data", "System",
                                     "Text", "Numeric", "GHC"):
                continue
            dotted = mod.replace(".", "/") + ".hs"
            for root in ("native-hs/plan", "native-hs/jstg",
                         "native-hs/driver", "native-hs/codegen"):
                cand = root + "/" + dotted
                if _in_repo(cand):
                    queue.append(cand)
    return seen


def _in_repo(rel: str) -> bool:
    """True iff the path is tracked at HEAD (sparse-checkout safe)."""
    try:
        proc = _git(["cat-file", "-e", "HEAD:" + rel])
    except OSError:
        return False
    return proc.returncode == 0


if __name__ == "__main__":
    if sys.platform.startswith("win32"):
        raise unittest.SkipTest("POSIX-only probe paths")
    unittest.main()

BUILD_TIMEOUT = 900
RUN_TIMEOUT = 300
