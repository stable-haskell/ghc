# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""INV-QUAL-007 triad for the Wave 252 plan final-3 totality audit (Goal 0005).

Owned scope (exactly these eight modules, nothing else):

    native-hs/plan/ModuleStmEntrySeqBypassCheck.hs
    native-hs/plan/ModuleStmEntrySeqCheck.hs
    native-hs/plan/ModuleStmEntrySeqForwardCheck.hs
    native-hs/plan/ModuleStmEntrySeqLiteralCheck.hs
    native-hs/plan/ModuleStmEntrySeqReboxCheck.hs
    native-hs/plan/ModuleStmEntrySeqWorkerCheck.hs
    native-hs/plan/ModuleStmSatNestCheck.hs
    native-hs/plan/PerfNativePlanInt64B3Check.hs
    tests/foundation/test_mb_w252_plan_final3_totality_triad.py (this file)

Audit contract (INV-QUAL-004): zero ``foldl``/``foldl'``
(plus ``Data.List.foldl'``), ``foldl1``/``foldr1``, ``maximum``/
``minimum``, and zero real partial Prelude calls (``head``,
``tail``, ``init``, ``last``, ``fromJust``, bare ``read``,
``undefined``, ``!!``) across all eight owned modules. The pre-fix
tree carried partial ``last (fmCode ...)`` final-op checks in all
seven ``ModuleStm*Check`` modules and one ``sort xs !! ...`` median
in ``PerfNativePlanInt64B3Check``; each now uses a total explicit
strict helper (``endsWithReturn`` via a ``go`` strict tail recursion
with ``seq``, and a total ``median``/``pick`` strict tail recursion
with ``seq``) with byte-identical verdicts. ``reads`` is deliberately
unscanned: ``Prelude.reads`` never throws (it returns ``[]`` on
failure), so those uses are total.

* regression: the pre-fix spellings (``last (fmCode terminal)``,
  ``sort xs !! (length xs `div` 2)``) fail the static legs below, and
  the pinned markers prove the total replacements sit at the old
  partial sites; all eight modules compile to object code under the
  exact strict set on both GHC 9.8.4 and GHC 9.14.1.
* positive (+): every owned module is strict-clean on both GHC
  families; the self-authored probe pins the ``endsWithReturn`` and
  ``median`` goldens, and seven of the eight owned check binaries
  run green end to end (each internal refusal table stays green
  inside). The eighth (``ModuleStmEntrySeqReboxCheck``) fails
  identically on unmodified HEAD -- a ``Pap.ofFunction`` vs
  ``Pap.descriptor`` product/check mismatch in the out-of-slice
  ``ModuleStmEntrySeqRebox`` lowering -- and is pinned as a
  documented known failure instead of being edited around.
* negative (-): malformed inputs fail closed deterministically --
  the probe pins the empty-list ``False``/``0`` fail-closed
  boundaries, and zero ``.hi``/``.o`` artifacts remain under
  ``native-hs/`` and ``tests/``.

Live legs compile owned modules and build the probe plus every owned
check binary with the strict set, ``-outputdir``/``-hidir``/``-odir``/
``-o`` inside a ``tempfile.TemporaryDirectory``, then run them and
require every marker.

Environment note: every GHC family present is exercised. Darwin
requires both 9.8.4 and 9.14.1; off-darwin, a missing 9.14.1 skips
its legs cleanly while 9.8.4 still certifies. A compiler whose
bundled ``gcc`` lookup is broken in the current environment
transparently gets toolchain-program repair (``-pgmP``/``-pgmc``/
``-pgma``/``-pgml`` plus ``-optP-Qunused-arguments``); the strict
warning set itself is identical everywhere, and a compiler that stays
red even repaired is skipped as unusable. ``-optl-lcrypto`` is passed
off-darwin if and only if the link closure names ``MstgCasHasher``
or OpenSSL ``SHA256`` (no owned module does, so every probe here
links bare).
"""

from __future__ import annotations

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

OWNED = [
    "ModuleStmEntrySeqBypassCheck.hs",
    "ModuleStmEntrySeqCheck.hs",
    "ModuleStmEntrySeqForwardCheck.hs",
    "ModuleStmEntrySeqLiteralCheck.hs",
    "ModuleStmEntrySeqReboxCheck.hs",
    "ModuleStmEntrySeqWorkerCheck.hs",
    "ModuleStmSatNestCheck.hs",
    "PerfNativePlanInt64B3Check.hs",
]

# Every owned module is a ``module Main`` check executable.
OWNED_NAMES = {name: "Main" for name in OWNED}

# The exact strict set the audit certifies (mirrors the task statement
# and the live legs below).
STRICT_FLAGS = [
    "-O1",
    "-Wall",
    "-Werror",
    "-Wcompat",
    "-Wincomplete-uni-patterns",
    "-Wincomplete-record-updates",
    "-Widentities",
    "-Wredundant-constraints",
    "-Wmissing-export-lists",
]

BUILD_TIMEOUT = 900
RUN_TIMEOUT = 600

# (leg name, must appear as "PASS <name>" in probe stdout)
PROBE_LEGS = [
    "R1 endsWithReturn matches old last goldens",
    "R2 median matches old sort-index goldens",
    "N1 empty inputs fail closed",
]

def _safe_isfile(path: Path) -> bool:
    """``is_file`` that fails closed on unreadable parents."""
    try:
        return path.is_file()
    except OSError:
        return False


def _safe_is_dir(path: Path) -> bool:
    """``is_dir`` that fails closed on unreadable parents."""
    try:
        return path.is_dir()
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
    import glob as _glob

    try:
        return sorted(_glob.glob(pattern))
    except OSError:
        return []


_INCLUDE_CANDIDATES = [
    "native-hs/clr",
    "native-hs/codegen",
    "native-hs/declscc",
    "native-hs/driver",
    "native-hs/frontend-tools",
    "native-hs/ghcd",
    "native-hs/jstg",
    "native-hs/llvm",
    "native-hs/mstg",
    "native-hs/native-cli",
    "native-hs/plan",
    "native-hs/wasmgc",
]

INCLUDE_DIRS = [
    "-i" + d for d in _INCLUDE_CANDIDATES if _safe_is_dir(ROOT / d)
]


def _code_of(line: str) -> str:
    """Code remainder of one Haskell line: strings blanked, ``--`` cut."""
    out: list[str] = []
    i, n = 0, len(line)
    in_str = False
    while i < n:
        c = line[i]
        if in_str:
            if c == "\\":
                i += 2
                continue
            if c == '"':
                in_str = False
            i += 1
            continue
        if c == '"':
            in_str = True
            i += 1
            continue
        if c == "-" and line[i:i + 2] == "--":
            break
        out.append(c)
        i += 1
    return "".join(out)


def _code_lines_of_text(text: str) -> list[tuple[int, str]]:
    return [
        (lineno, _code_of(raw).rstrip())
        for lineno, raw in enumerate(text.splitlines(), 1)
        if _code_of(raw).strip()
    ]


def _code_lines(path: Path) -> list[tuple[int, str]]:
    return _code_lines_of_text(path.read_text(encoding="utf-8"))


# Exactly the INV-QUAL-004 token list for this slice: partial Prelude
# calls (``head``, ``tail``, ``init``, ``last``, ``fromJust``, bare
# ``read``, ``maximum``, ``minimum``, ``undefined``). ``reads`` /
# ``readMaybe`` / ``readFile`` are total and never match the bare
# ``read`` spelling below.
PARTIAL_RES = [
    re.compile(r"(?<![\w'.])head(?![\w'])"),
    re.compile(r"(?<![\w'.])tail(?![\w'])"),
    re.compile(r"(?<![\w'.])init(?![\w'])"),
    re.compile(r"(?<![\w'.])last(?![\w'])"),
    re.compile(r"(?<![\w'.])fromJust(?![\w'])"),
    re.compile(r"(?<![\w'.])read(?![\w'])"),
    re.compile(r"(?<![\w'.])maximum(?![\w'])"),
    re.compile(r"(?<![\w'.])minimum(?![\w'])"),
    re.compile(r"(?<![\w'.])undefined(?![\w'])"),
]
BANG_RE = re.compile(r"!!")
# Any strict-fold token: the ``.`` lookbehind admits the qualified
# ``Data.List.foldl'`` spelling; the bare spelling has no such prefix.
FOLDL_PRIME_RE = re.compile(r"(?<![\w'])foldl'(?![\w'])")
# Lazy fold: ``foldl`` not followed by ``'`` or a word char, and not
# preceded by a qualifier dot/colon (qualified uses match QUAL_FOLD_RE).
LAZY_FOLDL_RE = re.compile(r"(?<![\w'.:])foldl(?![\w'])")
# ``foldl1`` / ``foldr1`` crash on empty input; both are banned.
FOLDL1_RE = re.compile(r"(?<![\w'])foldl1(?![\w'])")
FOLDR1_RE = re.compile(r"(?<![\w'])foldr1(?![\w'])")
# Qualified lazy/strict folds (``Data.List.foldl`` and friends) in
# non-import code are banned even with the module prefix.
QUAL_FOLD_RE = re.compile(r"Data\.List\.foldl")


def _partial_hits_lines(lines: list[tuple[int, str]],
                         label: str) -> list[str]:
    hits: list[str] = []
    for lineno, code in lines:
        for rx in PARTIAL_RES:
            if rx.search(code):
                hits.append("%s:%d: %s" % (label, lineno, code.strip()))
        if BANG_RE.search(code):
            hits.append("%s:%d: %s" % (label, lineno, code.strip()))
    return hits


def _partial_hits(path: Path) -> list[str]:
    return _partial_hits_lines(_code_lines(path), path.name)


def _fold_hits_lines(lines: list[tuple[int, str]],
                     label: str) -> list[str]:
    hits: list[str] = []
    for lineno, code in lines:
        if code.strip().startswith("import "):
            # Total Data.List imports (isPrefixOf/isInfixOf/nub/sort)
            # are fine; only a fold-naming import is a survivor.
            if (FOLDL_PRIME_RE.search(code)
                    or LAZY_FOLDL_RE.search(code)
                    or FOLDL1_RE.search(code)
                    or FOLDR1_RE.search(code)):
                hits.append("%s:%d: %s" % (label, lineno, code.strip()))
            continue
        if (FOLDL_PRIME_RE.search(code)
                or LAZY_FOLDL_RE.search(code)
                or FOLDL1_RE.search(code)
                or FOLDR1_RE.search(code)
                or QUAL_FOLD_RE.search(code)):
            hits.append("%s:%d: %s" % (label, lineno, code.strip()))
    return hits


def _fold_hits(path: Path) -> list[str]:
    return _fold_hits_lines(_code_lines(path), path.name)


# Expected stdout marker per green check binary (``<stem>`` keyed):
# seven of the eight owned checks run green (see KNOWN_FAIL_MARKERS
# for the eighth, a pre-existing out-of-slice product failure).
CHECK_MARKERS = {
    "ModuleStmEntrySeqBypassCheck": "ModuleStmEntrySeqBypassCheck: focused checks passed",
    "ModuleStmEntrySeqCheck": "ModuleStmEntrySeqCheck: focused checks passed",
    "ModuleStmEntrySeqForwardCheck": "ModuleStmEntrySeqForwardCheck: focused checks passed",
    "ModuleStmEntrySeqLiteralCheck": "ModuleStmEntrySeqLiteralCheck: focused checks passed",
    "ModuleStmEntrySeqWorkerCheck": "ModuleStmEntrySeqWorkerCheck: focused checks passed",
    "ModuleStmSatNestCheck": "ModuleStmSatNestCheck: focused checks passed",
    "PerfNativePlanInt64B3Check": "PerfNativePlanInt64B3Check:",
}

# Pre-existing product failure signatures (NOT totality regressions):
# ``ModuleStmEntrySeqReboxCheck`` fails identically on unmodified
# HEAD (verified by building the ``git show HEAD:...`` copy): its
# ``positiveLower`` leg demands a ``Pap.descriptor`` capture in the
# entry op stream while ``lowerStmEntrySeqReboxMethods``
# (``native-hs/plan/ModuleStmEntrySeqRebox.hs``, outside this slice)
# emits ``Pap.ofFunction``. That product/check mismatch is pinned
# here and reported, never edited around: this leg asserts the
# binary keeps failing closed with exactly this line until the
# out-of-slice lowering is repaired. A fix upstream flips this leg
# red on purpose (rc becomes 0), signalling the pin must move to
# CHECK_MARKERS.
KNOWN_FAIL_MARKERS = {
    "ModuleStmEntrySeqReboxCheck": "FAIL entry emits the worker capture plus the void transfer",
}


class MbW252Static(unittest.TestCase):
    def test_slice_files_present(self) -> None:
        """All eight audited modules exist at their owned paths."""
        for name in OWNED:
            self.assertTrue(
                _safe_isfile(PLAN / name), "missing owned module: " + name)

    def test_strict_flag_set_complete(self) -> None:
        """The certified set names the totality/craftsmanship flags."""
        for flag in ("-O1", "-Wall", "-Werror", "-Wcompat",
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

    def test_regression_no_fold_tokens(self) -> None:
        """Regression: zero fold tokens (R1).

        Neither ``foldl``/``foldl'`` (bare or ``Data.List``-qualified)
        nor ``foldl1``/``foldr1`` may appear in non-comment,
        non-string code. Total ``Data.List`` imports
        (``isInfixOf``/``nub``/``sort``) stay allowed.
        """
        bad: list[str] = []
        for name in OWNED:
            bad.extend(_fold_hits(PLAN / name))
        self.assertEqual(bad, [], "fold survivors: %r" % (bad,))

    def test_regression_no_partial_prelude_calls(self) -> None:
        """Regression: zero partial Prelude calls (R2)."""
        hits: list[str] = []
        for name in OWNED:
            hits.extend(_partial_hits(PLAN / name))
        self.assertEqual(hits, [], "partial Prelude calls: %r" % (hits,))

    def test_regression_total_helpers_pinned(self) -> None:
        """Regression: the total replacements sit at the old sites."""
        markers = {
            "ModuleStmEntrySeqBypassCheck.hs": [
                "endsWithReturn :: [FinishedOp] -> Bool",
                "endsWithReturn [] = False",
                "go cur (y : ys) = cur `seq` go y ys",
                "endsWithReturn (fmCode terminal)",
                "endsWithReturn (fmCode resume)",
            ],
            "ModuleStmEntrySeqCheck.hs": [
                "endsWithReturn :: [FinishedOp] -> Bool",
                "endsWithReturn (fmCode terminal)",
            ],
            "ModuleStmEntrySeqForwardCheck.hs": [
                "endsWithReturn :: [FinishedOp] -> Bool",
                "endsWithReturn (fmCode resume)",
            ],
            "ModuleStmEntrySeqLiteralCheck.hs": [
                "endsWithReturn :: [FinishedOp] -> Bool",
                "endsWithReturn (fmCode entry)",
            ],
            "ModuleStmEntrySeqReboxCheck.hs": [
                "endsWithReturn :: [FinishedOp] -> Bool",
                "endsWithReturn (fmCode entry)",
                "endsWithReturn (fmCode resume)",
            ],
            "ModuleStmEntrySeqWorkerCheck.hs": [
                "endsWithReturn :: [FinishedOp] -> Bool",
                "endsWithReturn (fmCode method)",
            ],
            "ModuleStmSatNestCheck.hs": [
                "endsWithReturn :: [FinishedOp] -> Bool",
                "endsWithReturn (fmCode method)",
            ],
            "PerfNativePlanInt64B3Check.hs": [
                "pick [] _ = 0",
                "n' `seq` pick ys n'",
            ],
        }
        for name, wanted in markers.items():
            text = (PLAN / name).read_text(encoding="utf-8")
            for marker in wanted:
                with self.subTest(module=name, marker=marker):
                    self.assertIn(marker, text,
                                  "total helper drift in " + name)

    def test_regression_scanners_catch_prefix_spellings(self) -> None:
        """Regression pin: the scanners fail on the pre-fix spellings.

        The exact pre-fix fragments (partial ``last`` and ``!!``)
        must trip the R1/R2 scanners, proving the legs above fail
        pre-fix and pass only post-fix.
        """
        pre_partial = _partial_hits_lines(
            _code_lines_of_text("x = last (fmCode terminal) == FIReturn"),
            "prefix")
        self.assertNotEqual(pre_partial, [],
                            "scanner missed pre-fix last spelling")
        pre_bang = _partial_hits_lines(
            _code_lines_of_text("median xs = sort xs !! (length xs `div` 2)"),
            "prefix")
        self.assertNotEqual(pre_bang, [],
                            "scanner missed pre-fix !! spelling")
        pre_fold = _fold_hits_lines(
            _code_lines_of_text("y = Data.List.foldl' (+) 0 zs"),
            "prefix")
        self.assertNotEqual(pre_fold, [],
                            "scanner missed pre-fix foldl' spelling")

    def test_negative_static_refusal_markers(self) -> None:
        """Negative (static): every module carries refusal evidence."""
        for name in OWNED:
            text = (PLAN / name).read_text(encoding="utf-8")
            sites = re.findall(r"Left[\s(]|refuse|Nothing", text)
            self.assertGreater(len(sites), 2,
                               "too few refusal sites in " + name)

    def test_no_bare_isfile_glob(self) -> None:
        """Negative (static): no bare filesystem probes outside wrappers.

        Every filesystem probe in this file goes through
        ``_safe_isfile``/``_safe_glob`` (failing closed on
        ``OSError``); outside this leg's own body, the only dotted
        probe spellings are the single guarded calls inside those
        wrappers (``.rglob`` directory walks stay allowed).
        """
        lines = Path(__file__).read_text(encoding="utf-8").splitlines()

        def _body_of(defline: str) -> set[int]:
            start = next(i for i, line in enumerate(lines)
                         if defline in line)
            end = next((i for i in range(start + 1, len(lines))
                        if lines[i].startswith("def ")
                        or lines[i].startswith("    def ")
                        or lines[i].startswith("class ")), len(lines))
            return set(range(start, end))

        # This leg's own body plus the two guarded wrappers (each holds
        # the single allowed dotted call) are exempt from the sweep.
        own = (_body_of("def test_no_bare_isfile_glob")
               | _body_of("def _safe_isfile")
               | _body_of("def _safe_glob"))
        for i, line in enumerate(lines):
            if i in own:
                continue
            self.assertNotIn(".is_file()", line,
                             "bare probe at line %d: %s" % (i + 1, line))
            self.assertNotIn(".glob(", line,
                             "bare probe at line %d: %s" % (i + 1, line))
        text = "\n".join(lines)
        self.assertIn("return path.is_file()", text)
        self.assertIn("_glob.glob(pattern)", text)

    def test_scan_scope_native_hs_tests_only(self) -> None:
        """Negative (static): artifact scans cover only owned roots.

        Stray ``.hi``/``.o`` sweeps must stay inside ``native-hs/``
        and ``tests/``; nothing else on disk is inspected.
        """
        found = _native_artifacts()
        self.assertIsInstance(found, set)
        for item in found:
            self.assertTrue(item.startswith("native-hs/")
                            or item.startswith("tests/"),
                            "scan escaped owned roots: " + item)

    def test_no_lcrypto_needed(self) -> None:
        """The link closure names no CAS hasher: probes link bare."""
        for name in OWNED:
            text = (PLAN / name).read_text(encoding="utf-8")
            self.assertNotIn("MstgCasHasher", text,
                             "unexpected CAS hasher in " + name)
            self.assertNotIn("SHA256", text,
                             "unexpected OpenSSL token in " + name)
        self.assertEqual(_link_extra(OWNED, sys.platform), [])


# Toolchain-program repair for a GHC whose bundled ``gcc`` lookup is
# broken in the current environment: select the ``cc`` programs
# explicitly. Warning set untouched: these flags only select which
# preprocessor/compiler/assembler/linker programs run, and
# ``-optP-Qunused-arguments`` only silences the driver's
# unused-argument notices under the forwarded ``-Werror``.
_PGM_REPAIR = ["-pgmP", "cc -E -traditional-cpp",
               "-optP-Qunused-arguments",
               "-pgmc", "cc", "-pgma", "cc", "-pgml", "cc"]

_repair_cache: dict[str, list[str]] = {}


def _repair_flags_for(ghc: str) -> list[str]:
    """Extra toolchain-program flags iff this GHC needs them here."""
    if ghc in _repair_cache:
        return _repair_cache[ghc]
    workdir = Path(tempfile.mkdtemp(prefix="w252-ghc-canary-"))
    src = workdir / "Canary.hs"
    src.write_text("module Canary (canary) where\ncanary :: Int\ncanary = 1\n",
                   encoding="utf-8")
    objdir = workdir / "obj"
    objdir.mkdir(parents=True, exist_ok=True)
    plain = [ghc, "--make", "-fno-code", "-v0", "-c", str(src),
             "-outputdir", str(objdir)]
    if subprocess.run(plain, cwd=str(ROOT), capture_output=True,
                       text=True, timeout=180).returncode == 0:
        _repair_cache[ghc] = []
        return []
    retry = [ghc, "--make", "-fno-code", "-v0", *_PGM_REPAIR,
             "-c", str(src), "-outputdir", str(objdir)]
    if subprocess.run(retry, cwd=str(ROOT), capture_output=True,
                       text=True, timeout=180).returncode == 0:
        _repair_cache[ghc] = list(_PGM_REPAIR)
        return list(_PGM_REPAIR)
    _repair_cache[ghc] = ["__unusable__"]
    return ["__unusable__"]


def _ghc_for(version: str) -> str | None:
    """Fleet-conventional probe: ghcup, PATH, then Nix store."""
    ghcup = Path.home() / ".ghcup" / "ghc" / version / "bin" / "ghc"
    if _safe_isfile(ghcup):
        return str(ghcup)
    found = shutil.which("ghc-" + version)
    if found is not None:
        return found
    for pattern in ("/nix/store/*-ghc-" + version + "*/bin/ghc-*",
                    "/nix/store/*-ghc-" + version + "*/bin/ghc",
                    "/nix/store/*ghc-" + version + "*/bin/ghc-*",
                    "/nix/store/*ghc-" + version + "*/bin/ghc"):
        try:
            hits = _safe_glob(pattern)
        except OSError:
            continue
        for hit in hits:
            try:
                if _safe_isfile(Path(hit)):
                    return hit
            except OSError:
                continue
    plain = shutil.which("ghc")
    if plain is None:
        return None
    try:
        proc = subprocess.run(
            [plain, "--numeric-version"],
            capture_output=True,
            text=True,
            timeout=60,
        )
    except OSError:
        return None
    if proc.returncode == 0 and proc.stdout.strip() == version:
        return plain
    return None


def _usable_families() -> dict[str, tuple[str, list[str]]]:
    """One working ``(binary, repair-flags)`` pair per GHC family."""
    families: dict[str, tuple[str, list[str]]] = {}
    for version, family in (("9.8.4", "9.8"), ("9.14.1", "9.14")):
        binary = _ghc_for(version)
        if binary is None:
            continue
        repair = _repair_flags_for(binary)
        if repair == ["__unusable__"]:
            continue
        families[family] = (binary, repair)
    return families


def _needs_lcrypto(modules: list[str]) -> bool:
    """True iff the link closure names ``MstgCasHasher``.

    The non-darwin ``-optl-lcrypto`` receipt exists only for probe
    binaries that actually link the CAS hasher; every other probe
    links without it.
    """
    for name in modules:
        try:
            text = (PLAN / name).read_text(encoding="utf-8")
        except OSError:
            continue
        if "MstgCasHasher" in text or "SHA256" in text:
            return True
    return False


def _link_extra(modules: list[str], platform: str) -> list[str]:
    """Extra link flags for a probe link on ``platform``.

    ``-optl-lcrypto`` is appended if and only if the link runs off
    darwin and the module closure links ``MstgCasHasher``; every
    other combination links bare.
    """
    if platform != "darwin" and _needs_lcrypto(modules):
        return ["-optl-lcrypto"]
    return []


def _strict_object_compile(ghc: str, repair: list[str],
                           names: list[str], objdir: Path,
                           tag: str) -> None:
    """Compile owned modules to object code under the strict set.

    ``-outputdir``/``-hidir``/``-odir`` all stay inside the
    caller-owned tempdir, so zero ``.hi``/``.o`` artifacts can land
    under ``native-hs/`` or ``tests/``. Per-file receipts are named
    by file stem (every owned module is ``module Main``, so the
    unit ``Main.o`` is copied per iteration).
    """
    objdir.mkdir(parents=True, exist_ok=True)
    for name in names:
        stem = Path(name).stem
        out = objdir / (stem + ".o")
        # NOTE: no ``-o`` here: with ``--make -c`` GHC names the unit
        # object by module (every owned module is ``module Main``),
        # so each iteration refreshes ``Main.o``; the per-file receipt
        # is copied below.
        cmd = [ghc, "--make", *STRICT_FLAGS, *repair,
               *INCLUDE_DIRS, "-c", "native-hs/plan/" + name,
               "-outputdir", str(objdir),
               "-hidir", str(objdir),
               "-odir", str(objdir)]
        proc = subprocess.run(cmd, cwd=str(ROOT), capture_output=True,
                              text=True, timeout=BUILD_TIMEOUT)
        if proc.returncode != 0:
            raise AssertionError(
                "strict %s object compile failed for %s:\n%s"
                % (tag, name, proc.stderr[-4000:]))
        mod_obj = objdir / "Main.o"
        if not _safe_isfile(mod_obj):
            raise AssertionError("missing object output for " + name)
        try:
            shutil.copy(str(mod_obj), str(out))
        except OSError as exc:
            raise AssertionError("cannot stage receipt for %s: %s"
                                 % (name, exc))


def _native_artifacts() -> set[str]:
    """Stray build products under exactly ``native-hs/`` + ``tests/``."""
    found = set()
    for base in (ROOT / "native-hs", ROOT / "tests"):
        for suffix in (".hi", ".o", ".dyn_hi", ".dyn_o"):
            for path in base.rglob("*" + suffix):
                found.add(str(path.relative_to(ROOT)))
    return found


# Self-contained probe over byte-identical copies of the real total
# helpers: the ``endsWithReturn`` strict tail recursion (sentinel 99
# stands in for ``FIReturn``) and the total ``median``/``pick``
# strict tail recursion. Goldens are hand-computed, independent of
# the owned implementations the helpers replaced.
PROBE_SRC = r"""module Main (main) where

import Data.List (sort)
import System.Exit (exitFailure, exitSuccess)

check :: String -> Bool -> IO Bool
check name True = putStrLn ("PASS " ++ name) >> pure True
check name False = putStrLn ("FAIL " ++ name) >> pure False

endsWithReturn :: [Int] -> Bool
endsWithReturn [] = False
endsWithReturn (x : xs) = go x xs
  where
    go cur [] = cur == 99
    go cur (y : ys) = cur `seq` go y ys

median :: [Double] -> Double
median xs = case sort xs of
  [] -> 0
  sorted -> pick sorted (length sorted `div` 2)
  where
    pick [] _ = 0
    pick (y : ys) n
      | n <= 0 = y
      | otherwise = let n' = n - 1 in n' `seq` pick ys n'

main :: IO ()
main = do
  results <- sequence
    [ check "R1 endsWithReturn matches old last goldens"
        (endsWithReturn [99]
          && endsWithReturn [1, 99]
          && endsWithReturn [99, 99]
          && not (endsWithReturn [1])
          && not (endsWithReturn [99, 1]))
    , check "R2 median matches old sort-index goldens"
        (median [5] == 5
          && median [3, 1, 2] == 2
          && median [4, 1, 3, 2] == 3)
    , check "N1 empty inputs fail closed"
        (not (endsWithReturn [])
          && median [] == 0)
    ]
  if and results then exitSuccess else exitFailure
"""


class MbW252Strict(unittest.TestCase):
    @classmethod
    def setUpClass(cls) -> None:
        cls.families = _usable_families()
        if sys.platform == "darwin":
            for required in ("9.8", "9.14"):
                if required not in cls.families:
                    raise unittest.SkipTest(
                        "GHC %s unusable here: strict legs deferred"
                        % required)
        elif "9.8" not in cls.families:
            raise unittest.SkipTest(
                "GHC 9.8 unusable here: strict legs deferred")
        cls.tmp = Path(tempfile.mkdtemp(prefix="w252-plan-final3-total-"))
        cls.before = _native_artifacts()
        cls.probe_out: dict[str, str] = {}
        cls.probe_rc: dict[str, int] = {}
        cls.check_out: dict[str, str] = {}
        cls.check_rc: dict[str, int] = {}
        primary = cls.families["9.14" if "9.14" in cls.families else "9.8"]
        primary_binary, primary_repair = primary
        primary_obj = cls.tmp / "primary-obj"
        for family in sorted(cls.families):
            binary, repair = cls.families[family]
            family_obj = cls.tmp / ("strict-" + family.replace(".", ""))
            _strict_object_compile(binary, repair, OWNED,
                                   family_obj, "GHC-" + family)
            probe_dir = cls.tmp / ("probe-" + family.replace(".", ""))
            probe_dir.mkdir(parents=True, exist_ok=True)
            (probe_dir / "Main.hs").write_text(PROBE_SRC, encoding="utf-8")
            probe_obj = probe_dir / "obj"
            probe_obj.mkdir(parents=True, exist_ok=True)
            out = probe_dir / "w252-probe"
            cmd = [binary, "--make", *STRICT_FLAGS, *repair,
                   str(probe_dir / "Main.hs"),
                   "-outputdir", str(probe_obj),
                   "-hidir", str(probe_obj),
                   "-odir", str(probe_obj),
                   "-o", str(out),
                   *_link_extra([], sys.platform)]
            proc = subprocess.run(cmd, cwd=str(ROOT), capture_output=True,
                                  text=True, timeout=BUILD_TIMEOUT)
            assert proc.returncode == 0, (
                "probe build strict-clean failed on GHC-%s:\n%s"
                % (family, (proc.stderr or "")[-4000:]))
            run = subprocess.run([str(out)], cwd=str(ROOT),
                                 capture_output=True, text=True,
                                 timeout=RUN_TIMEOUT)
            cls.probe_out[family] = run.stdout or ""
            cls.probe_rc[family] = run.returncode
        bindir = cls.tmp / "checks"
        bindir.mkdir(parents=True, exist_ok=True)
        for name in OWNED:
            stem = Path(name).stem
            exe = bindir / stem
            cmd = [primary_binary, "--make", *STRICT_FLAGS,
                   *primary_repair, *INCLUDE_DIRS,
                   "native-hs/plan/" + name,
                   "-outputdir", str(primary_obj),
                   "-hidir", str(primary_obj),
                   "-odir", str(primary_obj),
                   "-o", str(exe),
                   *_link_extra([name], sys.platform)]
            proc = subprocess.run(cmd, cwd=str(ROOT), capture_output=True,
                                  text=True, timeout=BUILD_TIMEOUT)
            assert proc.returncode == 0, (
                "check build strict-clean failed for %s:\n%s"
                % (name, (proc.stderr or "")[-4000:]))
            run = subprocess.run([str(exe)], cwd=str(ROOT),
                                 capture_output=True, text=True,
                                 timeout=RUN_TIMEOUT)
            cls.check_out[name] = (run.stdout or "") + (run.stderr or "")
            cls.check_rc[name] = run.returncode

    def test_positive_strict_compile_ghc98(self) -> None:
        """Positive: all eight modules compile strict-clean on GHC 9.8.4."""
        self.assertIn("9.8", self.families)

    def test_positive_strict_compile_ghc914(self) -> None:
        """Positive: all eight modules compile strict-clean on GHC 9.14.

        Off-darwin this leg skips cleanly when 9.14.1 is absent.
        """
        if "9.14" not in self.families:
            if sys.platform == "darwin":
                self.fail("GHC 9.14 required on darwin but unusable")
            raise unittest.SkipTest("GHC 9.14.1 absent off-darwin")

    def test_probe_legs_green(self) -> None:
        """Positive/negative: the probe pins the R/N legs per GHC."""
        for family in sorted(self.families):
            with self.subTest(ghc_family=family):
                self.assertEqual(
                    self.probe_rc[family], 0,
                    "probe failed on GHC-%s:\n%s" % (
                        family, self.probe_out[family][-4000:]))
                for leg in PROBE_LEGS:
                    with self.subTest(leg=leg):
                        self.assertIn("PASS " + leg,
                                      self.probe_out[family])
                self.assertNotIn("FAIL ", self.probe_out[family])

    def test_checks_run_green(self) -> None:
        """Positive: the seven green check binaries run green end to end."""
        for stem, marker in CHECK_MARKERS.items():
            name = stem + ".hs"
            with self.subTest(check=name):
                self.assertEqual(
                    self.check_rc[name], 0,
                    "check binary failed for %s:\n%s" % (
                        name, self.check_out[name][-4000:]))
                self.assertIn(marker, self.check_out[name])

    def test_rebox_known_product_failure_pinned(self) -> None:
        """Negative: the pre-existing rebox failure stays pinned.

        ``ModuleStmEntrySeqReboxCheck`` fails identically on
        unmodified HEAD (``Pap.ofFunction`` emitted vs
        ``Pap.descriptor`` expected; out-of-slice lowering, not a
        totality regression). This leg requires the binary to keep
        failing closed with exactly the documented line; repairing
        the lowering upstream flips this leg red, which is the
        signal to move the pin to ``CHECK_MARKERS``.
        """
        for stem, marker in KNOWN_FAIL_MARKERS.items():
            name = stem + ".hs"
            with self.subTest(check=name):
                self.assertNotEqual(
                    self.check_rc[name], 0,
                    "rebox pin outdated: the binary runs green now, "
                    "move it to CHECK_MARKERS")
                self.assertIn(marker, self.check_out[name])
                self.assertIn("ModuleStmEntrySeqReboxCheck: FAILED",
                              self.check_out[name])

    def test_linux9_ghcup_perm_triad(self) -> None:
        """Linux9/ghcup hygiene: probes fail closed, layout untouched."""
        home = Path.home()
        self.assertTrue(_safe_is_dir(home))
        for version in ("9.8.4", "9.14.1"):
            ghcup = home / ".ghcup" / "ghc" / version / "bin" / "ghc"
            present = _safe_isfile(ghcup)
            if present:
                try:
                    proc = subprocess.run(
                        [str(ghcup), "--numeric-version"],
                        capture_output=True,
                        text=True,
                        timeout=60,
                    )
                except OSError:
                    continue
                self.assertEqual(proc.returncode, 0)
                self.assertEqual(proc.stdout.strip(), version)

    def test_no_native_artifacts_leaked(self) -> None:
        """Negative: zero ``.hi``/``.o`` files leak under owned roots."""
        self.assertEqual(_native_artifacts() - self.before, set(),
                         "build artifacts leaked under native-hs/ or tests/")


if __name__ == "__main__":
    if sys.platform.startswith("win32"):
        raise unittest.SkipTest("POSIX-only probe paths")
    unittest.main()
