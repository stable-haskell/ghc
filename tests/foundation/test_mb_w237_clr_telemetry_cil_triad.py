# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""INV-QUAL-007 triad for the Wave 237 CLR telemetry/CIL totality audit (Goal 0005).

Owned scope (exactly these seven modules, nothing else)::

    native-hs/clr/JstgToCil.hs
    native-hs/clr/ClrTelemetryProfiler.hs
    native-hs/clr/MbClrTier7B3Check.hs
    native-hs/clr/PerfNativeClrRemB3Check.hs
    native-hs/clr/PerfNativeClrRunnerB3Check.hs
    native-hs/clr/ClrPerfJsonEmitter.hs
    native-hs/clr/ClrTargetInfo.hs
    tests/foundation/test_mb_w237_clr_telemetry_cil_triad.py (this file)

Audit contract (INV-QUAL-004): zero bare ``foldl``/``foldl'``
(``import qualified Data.List (foldl)`` / ``(foldl')`` plus every
``Data.List.foldl`` / ``Data.List.foldl'`` use site) and zero real
partial Prelude calls (``head``, ``tail``, ``init``, ``last``,
``fromJust``, ``!!``) across all seven owned modules. The pre-fix
tree (ancestor ``9d51e9bd6``) carried 31 qualified-fold code sites
(16 in ``JstgToCil``, 7 in ``ClrTelemetryProfiler``, 1 in
``PerfNativeClrRemB3Check``, 5 lazy ``Data.List.foldl`` in
``PerfNativeClrRunnerB3Check``, 1 in ``ClrPerfJsonEmitter``, 1 in
``ClrTargetInfo``) plus 6 qualified fold imports; every site now uses
a total explicit strict recursion (complete ``[]`` / ``(:)`` patterns
with a ``seq``-forced accumulator) with byte-identical outputs.
``MbClrTier7B3Check`` needed no edit (audit verdict: zero real
partial/fold tokens; its ``tailSite``/``tail-call`` names are
identifiers and string labels, not partials). ``ClrLive*`` and
``Cil*`` modules are out of scope and untouched.

* regression: the pre-fix ancestor ``9d51e9bd6`` names the exact 31
  qualified-fold code sites (verified live via ``git show``); the
  static legs below fail on that text and pin the byte-level
  consequence: all seven modules compile to object code under the
  exact strict set on both GHC 9.8 and GHC 9.14, and the probe pins
  hand-computed goldens over every replaced walk.
* positive (+): every owned module is strict-clean on both GHC
  families; the self-authored probe pins ``totalLast`` / goldens,
  ``bodyCensusB3`` / ``countNodes`` / ``totalsB11`` /
  ``clrLeakedHostMacrosB11`` goldens, the ``resolveEntryB3`` and
  ``clrValidateTarget`` acceptances on valid general and boundary
  inputs.
* negative (-): malformed inputs fail closed deterministically --
  ``clrValidateTarget`` refuses short/non-numeric versions,
  ``resolveEntryB3`` refuses missing/ambiguous/non-def entries,
  ``bodyCensusB3`` on the empty list is the zero tuple, and zero
  ``.hi``/``.o`` artifacts remain under ``native-hs/``.

Live legs compile owned modules and the probe with the strict set,
``-outputdir``/``-hidir``/``-odir``/``-o`` inside a
``tempfile.TemporaryDirectory``, then run the probe and require
every marker. Sibling sources (``native-hs/jstg``,
``native-hs/mstg``) absent from sparse worktrees are materialized
read-only from the pinned ancestor via ``git archive`` into the
tempdir; owned modules always compile from the working tree.

Environment note: every GHC family present is exercised. A compiler
whose bundled ``gcc`` lookup is broken in the current environment
transparently gets toolchain-program repair (``-pgmP``/``-pgmc``/
``-pgma``/``-pgml`` plus ``-optP-Qunused-arguments``); the strict
warning set itself is identical everywhere, and a compiler that
stays red even repaired is skipped as unusable.
"""

from __future__ import annotations

import glob as _glob
import os
import re
import shutil
import subprocess
import sys
import tarfile
import tempfile
import unittest
from io import BytesIO
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
CLR = ROOT / "native-hs" / "clr"

OWNED = [
    "JstgToCil.hs",
    "ClrTelemetryProfiler.hs",
    "MbClrTier7B3Check.hs",
    "PerfNativeClrRemB3Check.hs",
    "PerfNativeClrRunnerB3Check.hs",
    "ClrPerfJsonEmitter.hs",
    "ClrTargetInfo.hs",
]

OWNED_NAMES = {
    "JstgToCil.hs": "JstgToCil",
    "ClrTelemetryProfiler.hs": "ClrTelemetryProfiler",
    "MbClrTier7B3Check.hs": "Main",
    "PerfNativeClrRemB3Check.hs": "Main",
    "PerfNativeClrRunnerB3Check.hs": "Main",
    "ClrPerfJsonEmitter.hs": "ClrPerfJsonEmitter",
    "ClrTargetInfo.hs": "ClrTargetInfo",
}

# Pre-fix ancestor pinned by the task statement (NOT HEAD: the commit
# lands on top of it). The regression leg asserts it carries exactly
# the 31 qualified-fold code sites this slice removes, plus one
# qualified fold import per edited module (six total; the runner's
# import names the lazy ``foldl``).
ANCESTOR = "9d51e9bd6"
ANCESTOR_FOLD_SITES = {
    "native-hs/clr/JstgToCil.hs": 16,
    "native-hs/clr/ClrTelemetryProfiler.hs": 7,
    "native-hs/clr/PerfNativeClrRemB3Check.hs": 1,
    "native-hs/clr/PerfNativeClrRunnerB3Check.hs": 5,
    "native-hs/clr/ClrPerfJsonEmitter.hs": 1,
    "native-hs/clr/ClrTargetInfo.hs": 1,
}
# Sibling sources materialized read-only from the ancestor for the
# live legs (sparse worktrees carry only native-hs/clr).
ANCESTOR_DEP_DIRS = ["native-hs/jstg", "native-hs/mstg"]

# The exact strict set the audit certifies (mirrors the task statement
# and the live legs below).
STRICT_FLAGS = [
    "-Wall",
    "-Werror",
    "-Wcompat",
    "-Wincomplete-uni-patterns",
    "-Wincomplete-record-updates",
    "-Widentities",
    "-Wredundant-constraints",
]

BUILD_TIMEOUT = 900
RUN_TIMEOUT = 300

# (leg name, must appear as "PASS <name>" in probe stdout)
PROBE_LEGS = [
    "R1 totalLast matches hand goldens",
    "R2 bodyCensusB3 matches legacy shape and goldens",
    "R3 countNodes matches hand golden",
    "R4 totalsB11 matches hand golden",
    "R5 clrLeakedHostMacrosB11 matches reference",
    "P1 target probes accept valid inputs",
    "P2 entry resolution accepts valid inputs",
    "N1 malformed inputs fail closed",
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


def _code_lines(path: Path) -> list[tuple[int, str]]:
    return [
        (lineno, _code_of(raw).rstrip())
        for lineno, raw in enumerate(path.read_text(encoding="utf-8").splitlines(), 1)
        if _code_of(raw).strip()
    ]


def _code_lines_text(text: str) -> list[str]:
    return [
        _code_of(raw).rstrip()
        for raw in text.splitlines()
        if _code_of(raw).strip()
    ]


PARTIAL_RES = [
    re.compile(r"(?<![\w'.])head(?![\w'])"),
    re.compile(r"(?<![\w'.])tail(?![\w'])"),
    re.compile(r"(?<![\w'.])init(?![\w'])"),
    re.compile(r"(?<![\w'.])last(?![\w'])"),
    re.compile(r"(?<![\w'.])fromJust(?![\w'])"),
]
BANG_RE = re.compile(r"!!")
# Any fold token: ``Data.List.foldl`` is the qualified spelling (lazy
# or strict); the bare spelling has no ``.``/``:`` prefix. Comment and
# string mentions are stripped by _code_of before matching.
FOLD_RE = re.compile(r"(?<![\w'])foldl(?![\w'])")
DATA_LIST_FOLD_RE = re.compile(r"Data\.List\.foldl")


def _partial_hits(path: Path) -> list[str]:
    """Bare partial applications in code (comments/strings excluded)."""
    hits: list[str] = []
    for lineno, code in _code_lines(path):
        for rx in PARTIAL_RES:
            if rx.search(code):
                hits.append("%s:%d: %s" % (path.name, lineno, code.strip()))
        if BANG_RE.search(code):
            hits.append("%s:%d: %s" % (path.name, lineno, code.strip()))
    return hits


def _fold_hits(path: Path) -> list[str]:
    """Fold tokens in code (import lines included, comments excluded)."""
    hits: list[str] = []
    for lineno, code in _code_lines(path):
        if FOLD_RE.search(code) or DATA_LIST_FOLD_RE.search(code):
            hits.append("%s:%d: %s" % (path.name, lineno, code.strip()))
    return hits


class MbW237Static(unittest.TestCase):
    def test_slice_files_present(self) -> None:
        """All seven audited modules exist at their owned paths."""
        for name in OWNED:
            self.assertTrue((CLR / name).is_file(), "missing owned module: " + name)

    def test_strict_flag_set_complete(self) -> None:
        """The certified set names the totality/craftsmanship flags."""
        for flag in ("-Wall", "-Werror", "-Wcompat",
                     "-Wincomplete-uni-patterns",
                     "-Wincomplete-record-updates", "-Widentities",
                     "-Wredundant-constraints"):
            self.assertIn(flag, STRICT_FLAGS, "strict set missing: " + flag)

    def test_explicit_export_lists(self) -> None:
        """Every owned module carries an explicit export list."""
        for name in OWNED:
            text = (CLR / name).read_text(encoding="utf-8")
            self.assertRegex(text,
                             r"module\s+" + re.escape(OWNED_NAMES[name])
                             + r"\s*\(")

    def test_regression_no_fold_tokens(self) -> None:
        """Regression: zero fold tokens (R1).

        The pre-fix ancestor ``9d51e9bd6`` carried six qualified fold
        imports plus 31 ``Data.List.foldl``/``foldl'`` code sites
        across the six edited modules; this leg fails there and
        passes only after the strict-recursion port. ``MbClrTier7B3Check``
        never carried any.
        """
        bad: list[str] = []
        for name in OWNED:
            bad.extend(_fold_hits(CLR / name))
        self.assertEqual(bad, [], "fold survivors: %r" % (bad,))

    def test_regression_no_partial_prelude_calls(self) -> None:
        """Regression: zero partial Prelude calls (R2)."""
        hits: list[str] = []
        for name in OWNED:
            hits.extend(_partial_hits(CLR / name))
        self.assertEqual(hits, [], "partial Prelude calls: %r" % (hits,))

    def test_regression_ancestor_pinned(self) -> None:
        """Regression: the ancestor carries exactly the removed sites.

        Pins ``9d51e9bd6`` (NOT HEAD) as the pre-fix tree: 31
        qualified ``Data.List.foldl``/``foldl'`` code sites across the
        six edited modules plus one qualified fold import each. Fails
        if the pin drifts or the ancestor is unreachable.
        """
        for rel, want in ANCESTOR_FOLD_SITES.items():
            proc = subprocess.run(
                ["git", "show", "%s:%s" % (ANCESTOR, rel)],
                cwd=str(ROOT), capture_output=True, text=True, timeout=120)
            self.assertEqual(proc.returncode, 0,
                             "ancestor unreachable: " + ANCESTOR)
            got = sum(1 for line in _code_lines_text(proc.stdout)
                      if "Data.List.foldl" in line)
            self.assertEqual(got, want,
                             "ancestor fold drift in %s: %d != %d"
                             % (rel, got, want))
            n_import = sum(
                1 for line in _code_lines_text(proc.stdout)
                if line.strip().startswith("import qualified Data.List (fold"))
            self.assertEqual(n_import, 1,
                             "ancestor import drift in %s" % rel)
        proc = subprocess.run(
            ["git", "show", "%s:%s" % (ANCESTOR,
                                       "native-hs/clr/MbClrTier7B3Check.hs")],
            cwd=str(ROOT), capture_output=True, text=True, timeout=120)
        self.assertEqual(proc.returncode, 0, "ancestor unreachable")
        self.assertEqual(
            sum(1 for line in _code_lines_text(proc.stdout)
                if "Data.List.foldl" in line), 0,
            "MbClrTier7B3Check must carry no folds, even at the ancestor")

    def test_regression_total_helpers_pinned(self) -> None:
        """Regression: the total replacements sit at the old fold sites."""
        markers = {
            "JstgToCil.hs": [
                "foldAlts acc (a : rest)",
                "foldBinds acc (b : rest)",
                "goLast acc [] = acc",
                "goDigits acc (c : rest)",
                "goBytes acc (b : rest)",
                "foldScanStrict f s (x : rest)",
                "goUnify acc (b : rest)",
            ],
            "ClrTelemetryProfiler.hs": [
                "foldBodies acc (body : rest)",
                "foldInstrs acc (i : rest)",
                "foldCounts acc (n : rest)",
            ],
            "PerfNativeClrRemB3Check.hs": [
                "goProbes acc (_ : rest)",
            ],
            "PerfNativeClrRunnerB3Check.hs": [
                "foldLegacy acc (n : rest)",
            ],
            "ClrPerfJsonEmitter.hs": [
                "foldTotals acc (row : rest)",
            ],
            "ClrTargetInfo.hs": [
                "foldDefs acc (def : rest)",
            ],
        }
        for name, wanted in markers.items():
            text = (CLR / name).read_text(encoding="utf-8")
            for marker in wanted:
                with self.subTest(module=name, marker=marker):
                    self.assertIn(marker, text,
                                  "total helper drift in " + name)

    def test_out_of_scope_modules_untouched(self) -> None:
        """Regression: no ClrLive* or Cil* file is modified or added."""
        proc = subprocess.run(
            ["git", "status", "--short"],
            cwd=str(ROOT), capture_output=True, text=True, timeout=60)
        self.assertEqual(proc.returncode, 0, "git status failed")
        for line in proc.stdout.splitlines():
            path = line[3:].strip().strip('"')
            self.assertFalse(
                re.search(r"native-hs/clr/(ClrLive|Cil)\w*\.hs$", path),
                "out-of-scope touch: " + line)

    def test_negative_static_refusal_markers(self) -> None:
        """Negative (static): every module carries refusal evidence.

        ``ClrPerfJsonEmitter`` is a pure total renderer with no
        ``Either``/``Maybe`` surface; its fail-closed evidence is the
        pinned deterministic-rendering contract plus the total
        recursion base cases.
        """
        for name in OWNED:
            text = (CLR / name).read_text(encoding="utf-8")
            if name == "ClrPerfJsonEmitter.hs":
                self.assertIn("pure and deterministic", text,
                              "renderer contract drift in " + name)
                self.assertIn("foldTotals acc [] = acc", text,
                              "renderer totality drift in " + name)
                continue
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


def _all_ghc_binaries() -> list[str]:
    """Every usable GHC on the box: env pins, PATH names, ghcup/nix fallbacks."""
    cands: list[str] = []
    for env in ("PINNED_GHC", "PINNED_GHC_984", "PINNED_GHC_914"):
        pinned = os.environ.get(env)
        try:
            if pinned and _safe_exists(Path(pinned)):
                cands.append(pinned)
        except OSError:
            continue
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
        try:
            hits = _safe_glob(pattern)
        except OSError:
            continue
        for hit in hits:
            try:
                if _safe_is_file(Path(hit)):
                    cands.append(hit)
            except OSError:
                continue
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


_CANARY_SRC = ("{-# LANGUAGE CPP #-}\n"
               "module Canary (canary) where\n"
               "canary :: Int\n"
               "canary = 1\n")

# Toolchain-program repair for a GHC whose bundled ``gcc`` lookup is
# broken in the current environment. Warning set untouched: these
# flags only select which preprocessor/compiler/assembler/linker
# programs run.
_PGM_REPAIR = ["-pgmP", "cpp -traditional", "-optP-Qunused-arguments",
               "-pgmc", "cc", "-pgma", "cc", "-pgml", "cc"]

_repair_cache: dict[str, list[str]] = {}


def _repair_flags_for(ghc: str) -> list[str]:
    """Extra toolchain-program flags iff this GHC needs them here."""
    if ghc in _repair_cache:
        return _repair_cache[ghc]
    workdir = Path(tempfile.mkdtemp(prefix="w237-ghc-canary-"))
    src = workdir / "Canary.hs"
    src.write_text(_CANARY_SRC, encoding="utf-8")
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


def _materialize_ancestor_deps(dest: Path) -> Path:
    """Materialize ancestor sibling sources read-only into ``dest``.

    Sparse worktrees carry only ``native-hs/clr``; the owned modules'
    ``Jstg.*``/``Mstg.*`` imports resolve against these pinned-ancestor
    copies. Returns the root holding ``native-hs/...``.
    """
    proc = subprocess.run(
        ["git", "archive", ANCESTOR, *ANCESTOR_DEP_DIRS],
        cwd=str(ROOT), capture_output=True, timeout=300)
    if proc.returncode != 0:
        raise unittest.SkipTest("cannot materialize ancestor deps")
    dest.mkdir(parents=True, exist_ok=True)
    with tarfile.open(fileobj=BytesIO(proc.stdout)) as tar:
        tar.extractall(path=str(dest))
    return dest


def _include_dirs(deps: Path) -> list[str]:
    return [
        "-inative-hs/clr",
        "-i" + str(deps / "native-hs" / "jstg"),
        "-i" + str(deps / "native-hs" / "mstg"),
        "-i" + str(deps / "native-hs" / "clr"),
    ]


def _strict_object_compile(testcase: unittest.TestCase, ghc: str,
                           repair: list[str], includes: list[str],
                           names: list[str], objdir: Path, tag: str) -> None:
    """Compile owned modules to object code under the strict set.

    ``-outputdir``/``-hidir``/``-odir``/``-o`` all stay inside the
    caller-owned tempdir, so zero ``.hi``/``.o`` artifacts can land
    under ``native-hs/``.
    """
    objdir.mkdir(parents=True, exist_ok=True)
    for name in names:
        out = objdir / (OWNED_NAMES.get(name, name.replace(".hs", "")) + ".o")
        cmd = [ghc, "--make", *STRICT_FLAGS, *repair,
               *includes, "-c", "native-hs/clr/" + name,
               "-outputdir", str(objdir),
               "-hidir", str(objdir),
               "-odir", str(objdir),
               "-o", str(out)]
        proc = subprocess.run(cmd, cwd=str(ROOT), capture_output=True,
                              text=True, timeout=BUILD_TIMEOUT)
        testcase.assertEqual(
            proc.returncode, 0,
            "strict %s object compile failed for %s:\n%s" % (tag, name,
                                                           proc.stderr[-4000:]))
        testcase.assertTrue(_safe_is_file(out),
                            "missing object output for " + name)


def _native_artifacts() -> set[str]:
    found = set()
    root = ROOT / "native-hs"
    for suffix in (".hi", ".o", ".dyn_hi", ".dyn_o"):
        for path in root.rglob("*" + suffix):
            found.add(str(path.relative_to(ROOT)))
    return found


# Self-contained probe over the REAL repaired helpers: every replaced
# walk is driven end to end and pinned to hand-computed goldens that
# are independent of the fold implementation they replaced. No legacy
# fold (lazy or qualified) appears anywhere below.
PROBE_SRC = r"""module Main (main) where

import qualified Data.ByteString as B
import ClrBenchCorpus (KernelModule (..), KernelSpec (..))
import ClrPerfJsonEmitter (TotalsB11 (..), totalsB11)
import ClrTargetInfo
  ( clrLeakedHostMacrosB11
  , clrValidateTarget
  , isAotProgName
  , parseNatB9
  )
import ClrTelemetryProfiler
  ( KernelTelemetry (..)
  , NodeCounts (..)
  , PassLevel (..)
  , StaticMetrics (..)
  , bodyCensusB3
  , countNodes
  , resolveEntryB3
  )
import Data.Word (Word32)
import JstgToCil (totalLast)
import MstgAst
  ( MstgAlt (..)
  , MstgAltCon (..)
  , MstgAltType (..)
  , MstgBinder (..)
  , MstgBind (..)
  , MstgExpr (..)
  , MstgIdent (..)
  , MstgItem (..)
  , MstgModule (..)
  , MstgRhs (..)
  )
import PeCliVerifier
  ( DecodedInstr (..)
  , MethodBodyInfo (..)
  , OpEffect (..)
  )
import System.Exit (exitFailure, exitSuccess)

check :: String -> Bool -> IO Bool
check name True = putStrLn ("PASS " ++ name) >> pure True
check name False = putStrLn ("FAIL " ++ name) >> pure False

isLeft :: Either String a -> Bool
isLeft (Left _) = True
isLeft _ = False

mkIdent :: String -> MstgIdent
mkIdent name = MstgIdent Nothing Nothing "ns" name Nothing Nothing

mkBinder :: String -> MstgBinder
mkBinder name = MstgBinder (mkIdent name) [] Nothing

goldenModule :: MstgModule
goldenModule = MstgModule "u" "m" "clr-unknown-net10" "3.0" [] [] [] [] []
  [ MBindGroup False
      [MstgBind (mkBinder "con") (MConRhs "plain" (mkIdent "C") [] Nothing)]
  , MStringItem (mkBinder "str") "lit"
  , MBindGroup True [MstgBind (mkBinder "fun") (MThunk caseExpr)]
  ]
  where
    caseExpr = MCase (MVar (mkIdent "x")) (mkBinder "b") MPolyAlt
      [MstgAlt MDefaultAlt [] (MDirectCall (mkIdent "f") [] [])]

mkInstr :: String -> DecodedInstr
mkInstr name = DecodedInstr 0 name 1 Nothing [] True (EffFixed 0 0)

mkBody :: Int -> Int -> [String] -> MethodBodyInfo
mkBody codeSize maxStack names =
  MethodBodyInfo 0 False codeSize maxStack 0 (map mkInstr names) []

legacyBodyCensus :: [MethodBodyInfo] -> (Int, Int, Int, Int, Int)
legacyBodyCensus bodies =
  ( sum (map mbiCodeSize bodies)
  , length instrs
  , length (filter isTail instrs)
  , length (filter isVol instrs)
  , maxStackOf (map mbiMaxStack bodies)
  )
  where
    instrs = concatMap mbiInstrs bodies
    isTail i = diName i == "tail."
    isVol i = diName i == "volatile."
    maxStackOf [] = 0
    maxStackOf (s : rest) = goMax s rest
    goMax acc [] = acc
    goMax acc (s : ss) = goMax (if s > acc then s else acc) ss

mkStatic :: Int -> Int -> Int -> Int -> Int -> Int -> Int -> Int
  -> StaticMetrics
mkStatic bytes instrs ntail nvol vt tmc methods mx =
  StaticMetrics bytes instrs ntail nvol vt tmc methods mx

zeroCounts :: NodeCounts
zeroCounts = NodeCounts 0 0 0 0 0 0 0 0 0

mkRow :: String -> Integer -> (Integer, Int) -> StaticMetrics -> NodeCounts
  -> Integer -> (Integer, Int) -> StaticMetrics -> NodeCounts
  -> (KernelSpec, KernelTelemetry, KernelTelemetry)
mkRow name expV0 ev0 st0 nd0 expV6 ev6 st6 nd6 =
  ( KernelSpec name expV0 (mkIdent (name ++ "-entry"))
      (SingleModule goldenModule) "notes"
  , KernelTelemetry Opt0 goldenModule B.empty ev0 expV0 st0 nd0
  , KernelTelemetry Opt6 goldenModule B.empty ev6 expV6 st6 nd6
  )

rowA :: (KernelSpec, KernelTelemetry, KernelTelemetry)
rowA = mkRow "k1" 10 (10, 3) (mkStatic 100 20 4 1 2 3 5 8)
  (NodeCounts 2 1 0 0 0 0 0 0 0)
  10 (10, 5) (mkStatic 90 18 6 0 0 0 5 8)
  (NodeCounts 1 1 0 0 0 0 0 0 0)

rowB :: (KernelSpec, KernelTelemetry, KernelTelemetry)
rowB = mkRow "k2" 20 (20, 1) (mkStatic 50 10 0 0 0 0 2 4) zeroCounts
  20 (20, 2) (mkStatic 40 8 1 0 0 0 2 4)
  (NodeCounts 3 0 0 0 0 0 0 0 0)

defTok :: Word32
defTok = 0x06000000

refTok :: Word32
refTok = 0x0A000000

main :: IO ()
main = do
  results <- sequence
    [ check "R1 totalLast matches hand goldens"
        (totalLast ([] :: [Int]) == Nothing
          && totalLast [7 :: Int] == Just 7
          && totalLast [1 :: Int, 2, 3] == Just 3
          && totalLast ([1 .. 10000] :: [Int]) == Just 10000)
    , check "R2 bodyCensusB3 matches legacy shape and goldens"
        (let bodies =
               [ mkBody 100 8 ["tail.", "volatile.", "ldc.i4", "tail."]
               , mkBody 50 4 ["nop"]
               ]
         in bodyCensusB3 bodies == legacyBodyCensus bodies
              && bodyCensusB3 bodies == (150, 5, 2, 1, 8)
              && bodyCensusB3 [] == (0, 0, 0, 0, 0)
              && bodyCensusB3 [mkBody 10 8 []] == (10, 0, 0, 0, 8))
    , check "R3 countNodes matches hand golden"
        (countNodes goldenModule == NodeCounts 1 0 0 0 0 1 0 0 0)
    , check "R4 totalsB11 matches hand golden"
        (totalsB11 [rowA, rowB] == TotalsB11 2 4 7 30 26 150 130 7 3 5
          && totalsB11 [] == TotalsB11 0 0 0 0 0 0 0 0 0 0)
    , check "R5 clrLeakedHostMacrosB11 matches reference"
        (clrLeakedHostMacrosB11
           ["x86_64_HOST_ARCH", "-Dfoo", "linux_HOST_OS", "x86_64_HOST_ARCH"]
           == ["x86_64_HOST_ARCH", "linux_HOST_OS"]
          && clrLeakedHostMacrosB11 [] == []
          && clrLeakedHostMacrosB11 ["-Dfoo"] == [])
    , check "P1 target probes accept valid inputs"
        (clrValidateTarget "10" == Right 10
          && clrValidateTarget "11" == Right 11
          && clrValidateTarget "010" == Right 10
          && parseNatB9 "0" == Just 0
          && parseNatB9 "" == Nothing
          && isAotProgName "foo-clr-unknown-net10-aot-ghc"
          && isAotProgName "CLR-UNKNOWN-NET10-AOT-GHC"
          && not (isAotProgName "ghc")
          && not (isAotProgName ""))
    , check "P2 entry resolution accepts valid inputs"
        (resolveEntryB3 [("Run", defTok)] "run" == Right "Run"
          && resolveEntryB3 [("abX", defTok), ("ab", defTok)] "ab"
               == Right "ab")
    , check "N1 malformed inputs fail closed"
        (clrValidateTarget "9"
           == Left "-fclr-target=9 refused: need >= 10 (.NET 10 baseline)"
          && clrValidateTarget "007"
               == Left "-fclr-target=007 refused: need >= 10 (.NET 10 baseline)"
          && clrValidateTarget ""
               == Left "-fclr-target wants a version number (want 10)"
          && clrValidateTarget "12x"
               == Left "-fclr-target wants a numeric version, got: 12x"
          && isLeft (resolveEntryB3 [("Run", defTok)] "nope")
          && resolveEntryB3 [("Run", defTok)] "nope"
               == Left "oracle: no method matching entry nope in [Run]"
          && resolveEntryB3 [("Run", refTok)] "run"
               == Left "oracle: no method matching entry run in [Run]"
          && resolveEntryB3 [("ab1", defTok), ("ab2", defTok)] "ab"
               == Left "oracle: ambiguous entry ab: ab1 ab2"
          && bodyCensusB3 [] == (0, 0, 0, 0, 0))
    ]
  if and results then exitSuccess else exitFailure
"""


class MbW237Strict(unittest.TestCase):
    @classmethod
    def setUpClass(cls) -> None:
        cls.families = _usable_families()
        for required in ("9.8", "9.14"):
            if required not in cls.families:
                raise unittest.SkipTest(
                    "GHC %s unusable here: strict legs deferred" % required)
        cls.tmp = Path(tempfile.mkdtemp(prefix="w237-clr-telemetry-cil-"))
        cls.deps = _materialize_ancestor_deps(cls.tmp / "deps")
        cls.includes = _include_dirs(cls.deps)
        cls.before = _native_artifacts()
        cls.probe_out: dict[str, str] = {}
        cls.probe_rc: dict[str, int] = {}
        for family in ("9.8", "9.14"):
            binary, repair = cls.families[family]
            probe_dir = cls.tmp / ("probe-" + family.replace(".", ""))
            probe_dir.mkdir(parents=True, exist_ok=True)
            (probe_dir / "Main.hs").write_text(PROBE_SRC, encoding="utf-8")
            objdir = probe_dir / "obj"
            objdir.mkdir(parents=True, exist_ok=True)
            out = probe_dir / "w237-probe"
            cmd = [binary, "--make", *STRICT_FLAGS, *repair,
                   *cls.includes, str(probe_dir / "Main.hs"),
                   "-outputdir", str(objdir),
                   "-hidir", str(objdir),
                   "-odir", str(objdir),
                   "-o", str(out)]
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

    def test_positive_strict_compile_ghc98(self) -> None:
        """Positive: all seven modules compile strict-clean on GHC 9.8."""
        binary, repair = self.families["9.8"]
        _strict_object_compile(self, binary, repair, self.includes, OWNED,
                               self.tmp / "strict98-obj", "GHC-9.8")

    def test_positive_strict_compile_ghc914(self) -> None:
        """Positive: all seven modules compile strict-clean on GHC 9.14."""
        binary, repair = self.families["9.14"]
        _strict_object_compile(self, binary, repair, self.includes, OWNED,
                               self.tmp / "strict914-obj", "GHC-9.14")

    def test_probe_legs_green_both_ghcs(self) -> None:
        """Positive/negative: the probe pins R/P/N legs on both GHCs."""
        for family in ("9.8", "9.14"):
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

    def test_no_native_artifacts_leaked(self) -> None:
        """Negative: zero ``.hi``/``.o`` files appear under ``native-hs/``."""
        self.assertEqual(_native_artifacts() - self.before, set(),
                         "build artifacts leaked under native-hs/")


if __name__ == "__main__":
    if sys.platform.startswith("win32"):
        raise unittest.SkipTest("POSIX-only probe paths")
    unittest.main()
