#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""Wave 252 Slot w252-08 triad: INV-QUAL-004 strict warnings + INV-QUAL-007.

Owned scope (ONLY these Haskell sources changed in this slot)::

    native-hs/jstg/*.hs (54 files) +
    native-hs/jstg/Jstg/{Gate,Model,SrcLocRewrite}.hs (3 files) +
    native-hs/declscc/*.hs (56 files) = 113 modules, and
    tests/foundation/test_unified_w252_jstg_declscc_strict_warnings_triad.py
    (this file)

Excluded (owned by w252-01, never touched here)::

    native-hs/jstg/Jstg/Ast.hs
    native-hs/jstg/Jstg/Json.hs

Audit (observed): every owned module already compiled warning-free
except 23 ``module Main where`` binaries/checks with no explicit
export list (22 under ``native-hs/jstg/``, 1 under
``native-hs/declscc/``). The fix is ``module Main where`` ->
``module Main (main) where`` in exactly those 23 files; every one
carries a top-level ``main``, so ``(main)`` is the complete list.
No redundant constraints, incomplete uni-patterns, incomplete record
updates, or other ``-Wall`` warnings survived once the export lists
landed (the strict gate below fails closed on all of them).

* regression: zero bare ``module X where`` headers in the owned set
  (a header scanner pins every owned module to an explicit export
  list); the excluded ``Jstg/Ast.hs`` + ``Jstg/Json.hs`` show zero
  working-tree diff; the exact pre-fix header
  (``module Main where``) is still flagged by the scanner below
  (zero-vacuous self-check) while the working tree is clean.
* positive (``+``): all 113 owned modules compile strict-clean
  (``-fno-code`` gate under the full ``-O1 -Wall -Werror -Wcompat``
  ``-Wincomplete-uni-patterns -Wincomplete-record-updates``
  ``-Widentities -Wredundant-constraints -Wmissing-export-lists``
  set plus ``-package ghc`` per the repo's own check-build recipe,
  shared ``-outputdir`` under a temp dir) on GHC 9.8.4 and GHC
  9.14.1 (9.14.1 required on darwin, cleanly skipped when absent
  elsewhere), except ``GhcParserDeclSccCheck``, which gates on 9.14
  only: its transitive ``CoreSemHasher`` dependency (via mstg,
  pristine at HEAD outside this slot) imports GHC 9.14-only API
  (``GHC.Types.Tickish.BreakpointId``,
  ``Language.Haskell.Syntax.Specificity``) with no version guards;
  the self-contained probe pins every ``PASS`` leg on each available
  GHC, and its ``validateJson``/``tyFreeVars`` battery agrees with
  the hardcoded goldens byte for byte.
* negative (``-``): malformed JSON inputs refuse fail-closed (probe
  ``N1`` leg: ``""``/``"{"`` are ``Fail``, never a crash), the
  header scanner rejects bare-module offenders, and zero new
  ``.hi``/``.o``/``.dyn_*`` artifacts appear under ``native-hs/``
  or ``tests/`` (artifact scans cover ONLY those two roots, via
  ``_safe_glob``).

GHC discovery uses ``_safe_isfile`` / ``_safe_glob`` failing closed
on ``OSError`` (never bare ``.is_file()`` / ``.glob()``), which is
what ``test_linux9_ghcup_perm_triad`` exercises.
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
from unittest import mock

ROOT = Path(__file__).resolve().parents[2]

OWNED = [
    "native-hs/declscc/DeclSccAbiCasStore.hs",
    "native-hs/declscc/DeclSccAsPatternCheck.hs",
    "native-hs/declscc/DeclSccBoot207Oracle.hs",
    "native-hs/declscc/DeclSccBoot207OracleCheck.hs",
    "native-hs/declscc/DeclSccBootInterface.hs",
    "native-hs/declscc/DeclSccBootInterfaceCheck.hs",
    "native-hs/declscc/DeclSccBootWaveBridge.hs",
    "native-hs/declscc/DeclSccBootWaveBridgeCheck.hs",
    "native-hs/declscc/DeclSccCachePar.hs",
    "native-hs/declscc/DeclSccDriverApi.hs",
    "native-hs/declscc/DeclSccDriverApiCheck.hs",
    "native-hs/declscc/DeclSccFrontendCheck.hs",
    "native-hs/declscc/DeclSccGranularCutoff.hs",
    "native-hs/declscc/DeclSccGranularCutoffCheck.hs",
    "native-hs/declscc/DeclSccGraph.hs",
    "native-hs/declscc/DeclSccGuardCheck.hs",
    "native-hs/declscc/DeclSccHieScaleCache.hs",
    "native-hs/declscc/DeclSccHieScaleCacheCheck.hs",
    "native-hs/declscc/DeclSccIfaceDelta.hs",
    "native-hs/declscc/DeclSccIfaceDeltaCheck.hs",
    "native-hs/declscc/DeclSccLamCaseCheck.hs",
    "native-hs/declscc/DeclSccListCompCheck.hs",
    "native-hs/declscc/DeclSccMultiIfCheck.hs",
    "native-hs/declscc/DeclSccMultimodJn.hs",
    "native-hs/declscc/DeclSccMultimodJnCheck.hs",
    "native-hs/declscc/DeclSccMultiTargetCheck.hs",
    "native-hs/declscc/DeclSccMultiTargetMain.hs",
    "native-hs/declscc/DeclSccPatGuardCheck.hs",
    "native-hs/declscc/DeclSccPkgCasHandoff.hs",
    "native-hs/declscc/DeclSccPkgCasHandoffCheck.hs",
    "native-hs/declscc/DeclSccPkgClosure.hs",
    "native-hs/declscc/DeclSccPkgClosureCheck.hs",
    "native-hs/declscc/DeclSccRecordsCheck.hs",
    "native-hs/declscc/DeclSccReproJnCheck.hs",
    "native-hs/declscc/DeclSccReproParallelCheck.hs",
    "native-hs/declscc/DeclSccReproWaves.hs",
    "native-hs/declscc/DeclSccTargets.hs",
    "native-hs/declscc/DeclSccToMstg.hs",
    "native-hs/declscc/DeclSccViewPatCheck.hs",
    "native-hs/declscc/DeclSccWaveBenchCheck.hs",
    "native-hs/declscc/DeclSccWaveSchedCheck.hs",
    "native-hs/declscc/DeclSccWaveScheduler.hs",
    "native-hs/declscc/DeclSccWaveTiming.hs",
    "native-hs/declscc/GhcParserDeclSccCheck.hs",
    "native-hs/declscc/GhcParserExtractor.hs",
    "native-hs/declscc/HindleyMilnerTc.hs",
    "native-hs/declscc/ParallelUnitParser.hs",
    "native-hs/declscc/PerfNativeDeclSccB3Check.hs",
    "native-hs/declscc/PkgCasBundle.hs",
    "native-hs/declscc/PkgCasJnCheck.hs",
    "native-hs/declscc/PkgCasRemoteE2E.hs",
    "native-hs/declscc/PkgCasRemoteE2ECheck.hs",
    "native-hs/declscc/SurfaceRecords.hs",
    "native-hs/declscc/SurfaceSyntax.hs",
    "native-hs/declscc/UnitSymbolResolver.hs",
    "native-hs/declscc/WorkStealingDriver.hs",
    "native-hs/jstg/AstCheck.hs",
    "native-hs/jstg/BinderValidate.hs",
    "native-hs/jstg/BinderValidateCheck.hs",
    "native-hs/jstg/BoundedInput.hs",
    "native-hs/jstg/BoundedInputCheck.hs",
    "native-hs/jstg/CanonicalValidate.hs",
    "native-hs/jstg/CanonicalValidateCheck.hs",
    "native-hs/jstg/CaseValidate.hs",
    "native-hs/jstg/CaseValidateCheck.hs",
    "native-hs/jstg/Composer.hs",
    "native-hs/jstg/ComposerCheck.hs",
    "native-hs/jstg/EncoderMain.hs",
    "native-hs/jstg/ExprValidate.hs",
    "native-hs/jstg/ExprValidateCheck.hs",
    "native-hs/jstg/ExternalValidate.hs",
    "native-hs/jstg/ExternalValidateCheck.hs",
    "native-hs/jstg/FeatureValidate.hs",
    "native-hs/jstg/FeatureValidateCheck.hs",
    "native-hs/jstg/FreeValidate.hs",
    "native-hs/jstg/FreeValidateCheck.hs",
    "native-hs/jstg/FullValidation.hs",
    "native-hs/jstg/FullValidationCheck.hs",
    "native-hs/jstg/GateCheck.hs",
    "native-hs/jstg/HeaderValidate.hs",
    "native-hs/jstg/HeaderValidateCheck.hs",
    "native-hs/jstg/Jstg/Gate.hs",
    "native-hs/jstg/Jstg/Model.hs",
    "native-hs/jstg/Jstg/SrcLocRewrite.hs",
    "native-hs/jstg/JstgTypecheck.hs",
    "native-hs/jstg/LetValidate.hs",
    "native-hs/jstg/LetValidateCheck.hs",
    "native-hs/jstg/LiteralValidate.hs",
    "native-hs/jstg/LiteralValidateCheck.hs",
    "native-hs/jstg/LowerAddLiteral.hs",
    "native-hs/jstg/LowerAddLiteralCheck.hs",
    "native-hs/jstg/Lowerer.hs",
    "native-hs/jstg/LowererCheck.hs",
    "native-hs/jstg/Main.hs",
    "native-hs/jstg/MetadataValidate.hs",
    "native-hs/jstg/MetadataValidateCheck.hs",
    "native-hs/jstg/MstgCasHasher.hs",
    "native-hs/jstg/MstgCasHasherCheck.hs",
    "native-hs/jstg/NonRecCardinalityCheck.hs",
    "native-hs/jstg/PerfNativeJstgFrontendB3Check.hs",
    "native-hs/jstg/PixelJstgValidatePerfCheck.hs",
    "native-hs/jstg/RoundtripCheck.hs",
    "native-hs/jstg/SchemaValidate.hs",
    "native-hs/jstg/SchemaValidateCheck.hs",
    "native-hs/jstg/ScopeValidate.hs",
    "native-hs/jstg/ScopeValidateCheck.hs",
    "native-hs/jstg/T1Encoder.hs",
    "native-hs/jstg/TableValidate.hs",
    "native-hs/jstg/TableValidateCheck.hs",
    "native-hs/jstg/TickValidate.hs",
    "native-hs/jstg/TickValidateCheck.hs",
    "native-hs/jstg/Validate.hs",
    "native-hs/jstg/ValidateCheck.hs",
]

# Excluded: owned by w252-01, this slot must not touch them.
EXCLUDED = [
    "native-hs/jstg/Jstg/Ast.hs",
    "native-hs/jstg/Jstg/Json.hs",
]

# The 23 files this slot repaired (bare ``module Main where`` ->
# ``module Main (main) where``). Every one carries a top-level
# ``main``, so ``(main)`` is the complete export list.
FIXED_23 = [
    "native-hs/declscc/DeclSccFrontendCheck.hs",
    "native-hs/jstg/AstCheck.hs",
    "native-hs/jstg/BinderValidateCheck.hs",
    "native-hs/jstg/CanonicalValidateCheck.hs",
    "native-hs/jstg/CaseValidateCheck.hs",
    "native-hs/jstg/ComposerCheck.hs",
    "native-hs/jstg/EncoderMain.hs",
    "native-hs/jstg/ExprValidateCheck.hs",
    "native-hs/jstg/ExternalValidateCheck.hs",
    "native-hs/jstg/FeatureValidateCheck.hs",
    "native-hs/jstg/FullValidationCheck.hs",
    "native-hs/jstg/GateCheck.hs",
    "native-hs/jstg/HeaderValidateCheck.hs",
    "native-hs/jstg/LetValidateCheck.hs",
    "native-hs/jstg/LiteralValidateCheck.hs",
    "native-hs/jstg/LowerAddLiteralCheck.hs",
    "native-hs/jstg/LowererCheck.hs",
    "native-hs/jstg/Main.hs",
    "native-hs/jstg/PixelJstgValidatePerfCheck.hs",
    "native-hs/jstg/SchemaValidateCheck.hs",
    "native-hs/jstg/ScopeValidateCheck.hs",
    "native-hs/jstg/TickValidateCheck.hs",
    "native-hs/jstg/ValidateCheck.hs",
]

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

# The repo's own check builds pass ``-package ghc`` (its check-build
# recipe needs the compiler API for ``GhcParserExtractor`` and friends);
# ``array``/``transformers``/``pretty`` cover the transitive sim-oracle
# and pretty-printing imports (``Rv64SimOracle``, ``X86_64SimOracle``).
EXTRA_PACKAGES = [
    "-package",
    "base",
    "-package",
    "array",
    "-package",
    "containers",
    "-package",
    "bytestring",
    "-package",
    "directory",
    "-package",
    "process",
    "-package",
    "filepath",
    "-package",
    "text",
    "-package",
    "unix",
    "-package",
    "time",
    "-package",
    "transformers",
    "-package",
    "pretty",
    "-package",
    "ghc",
    "-package",
    "ghc-boot",
]

# ``GhcParserDeclSccCheck`` reaches ``CoreSemHasher`` (via mstg,
# pristine at HEAD outside this slot), whose unguarded imports
# (``GHC.Types.Tickish.BreakpointId``,
# ``Language.Haskell.Syntax.Specificity``) exist only in the GHC
# 9.14 API; its strict gate runs on GHC 9.14 only. The other 112
# owned modules gate on both GHCs.
NEEDS_914 = {"native-hs/declscc/GhcParserDeclSccCheck.hs"}

OWNED_98 = [name for name in OWNED if name not in NEEDS_914]

# Every owned module resolves its sibling imports from these roots.
INCLUDE_DIRS = [
    "-inative-hs/mstg",
    "-inative-hs/jstg",
    "-inative-hs/codegen",
    "-inative-hs/clr",
    "-inative-hs/llvm",
    "-inative-hs/wasmgc",
    "-inative-hs/driver",
    "-inative-hs/native-cli",
    "-inative-hs/frontend-tools",
    "-inative-hs/plan",
    "-inative-hs/ghcd",
    "-inative-hs/declscc",
]

BUILD_TIMEOUT = 900
RUN_TIMEOUT = 300

# (leg name, must appear as "PASS <name>" in probe stdout)
PROBE_LEGS = [
    "R1 validate-exports-link",
    "P1 r-top-goldens",
    "P2 surface-ty-freevars",
    "N1 malformed-refused",
]

# Exact pre-fix header (one repaired site). The scanner below must
# still flag this (zero-vacuous self-check) while the working tree
# is clean.
OLD_BARE_SAMPLE = "module Main where"

# Hardcoded goldens for the probe battery: the exact ``show``
# output of ``validateJson`` on five inputs, observed live against
# the real owned ``Validate`` module (see the ``+`` leg), plus the
# ``tyFreeVars`` golden from the real owned ``SurfaceSyntax``.
VJ_INPUTS = ["", "{", "null", "{}", "[]"]
VJ_GOLDENS = [
    'Fail "json syntax: unexpected end of input"',
    'Fail "json syntax: unterminated object"',
    'Fail "R-TOP: document is not a JSON object"',
    'Fail "R-TOP: missing field: bindings"',
    'Fail "R-TOP: document is not a JSON object"',
]
TYFREE_GOLDEN = '["a"]'


def module_header(text: str) -> str:
    """The ``module ... where`` header span (possibly multiline)."""
    match = re.search(r"^module\b.*?where", text, re.M | re.S)
    return match.group(0) if match else ""


def has_export_list(text: str) -> bool:
    """True when the module header carries an explicit export list."""
    return "(" in module_header(text)


def _safe_isfile(path: Path) -> bool:
    """File probe that fails closed on ``OSError`` (never raises)."""
    try:
        return path.is_file()
    except OSError:
        return False


def _safe_isdir(path: Path) -> bool:
    """Directory probe that fails closed on ``OSError`` (never raises)."""
    try:
        return path.is_dir()
    except OSError:
        return False


def _safe_glob(pattern: str) -> list[str]:
    """Recursive glob that fails closed on ``OSError`` (never raises)."""
    try:
        return sorted(_glob.glob(pattern, recursive=True))
    except OSError:
        return []


def _resolve_ghc(version: str) -> str | None:
    """Resolve one GHC version without ever raising on stat denial.

    Search order: versioned env pins, per-user ghcup layouts, nix-store
    globs, then PATH. Any ``OSError`` (including ``EACCES`` on locked
    home directories) fails closed to the next candidate; ``None``
    means the version is genuinely absent.
    """
    for env in ("PINNED_GHC_" + version.replace(".", ""),
                "PINNED_GHC"):
        pinned = os.environ.get(env)
        if pinned and _safe_isfile(Path(pinned)):
            return pinned
    home = Path(os.path.expanduser("~"))
    for cand in (home / ".ghcup" / "ghc" / version / "bin" / ("ghc-" + version),
                 home / ".ghcup" / "bin" / ("ghc-" + version),
                 home / ".ghcup" / "bin" / "ghc"):
        if _safe_isfile(cand):
            return str(cand)
    store = Path("/nix/store")
    if _safe_isdir(store):
        for hit in _safe_glob("/nix/store/*ghc-%s*/bin/ghc*" % version):
            if _safe_isfile(Path(hit)):
                return hit
    try:
        which = shutil.which("ghc-" + version)
    except OSError:
        which = None
    if which:
        return which
    return None


def _ghc_version(ghc: str) -> str:
    try:
        proc = subprocess.run([ghc, "--numeric-version"], capture_output=True,
                              text=True, timeout=60)
    except OSError:
        return "unknown"
    return proc.stdout.strip()


def _native_artifacts() -> set[str]:
    """``.hi``/``.o``/``.dyn_*`` under ONLY ``native-hs/`` and ``tests/``."""
    found = set()
    for top in ("native-hs", "tests"):
        for suffix in (".hi", ".o", ".dyn_hi", ".dyn_o"):
            for hit in _safe_glob(str(ROOT / top / "**" / ("*" + suffix))):
                found.add(os.path.relpath(hit, str(ROOT)))
    return found


# Self-contained probe: links the REAL owned ``Validate`` (jstg) and
# the REAL owned ``SurfaceSyntax`` (declscc) through their repaired
# export lists -- no ``MstgCasHasher`` linkage, so no
# ``-optl-lcrypto`` is needed on any platform. Imports only
# ``base`` + ``containers`` beyond the two owned modules.
PROBE_SRC = r"""module Main (main) where

import SurfaceSyntax (Ty (..), tyFreeVars)
import System.Exit (exitFailure, exitSuccess)
import Validate (Verdict (..), validateJson)

check :: String -> Bool -> IO Bool
check name True = putStrLn ("PASS " ++ name) >> pure True
check name False = putStrLn ("FAIL " ++ name) >> pure False

vjInputs :: [String]
vjInputs =
  [ ""
  , "{"
  , "null"
  , "{}"
  , "[]"
  ]

main :: IO ()
main = do
  mapM_ (\(i, s) -> putStrLn ("VJ " ++ show (i :: Int) ++ "=" ++ show (validateJson s)))
    (zip [0 ..] vjInputs)
  putStrLn ("TYFREE=" ++ show (tyFreeVars (TFun (TVar "a") (TCon "Int"))))
  results <- sequence
    [ check "R1 validate-exports-link"
        (case validateJson "{}" of
          Fail _ -> True
          _ -> False)
    , check "P1 r-top-goldens"
        (show (validateJson "null") == "Fail \"R-TOP: document is not a JSON object\""
          && show (validateJson "{}") == "Fail \"R-TOP: missing field: bindings\""
          && show (validateJson "[]") == "Fail \"R-TOP: document is not a JSON object\"")
    , check "P2 surface-ty-freevars"
        (tyFreeVars (TFun (TVar "a") (TCon "Int")) == ["a"])
    , check "N1 malformed-refused"
        (case validateJson "" of
          Fail _ -> True
          _ -> False)
    , check "N1 malformed-refused"
        (case validateJson "{" of
          Fail _ -> True
          _ -> False)
    ]
  if and results then exitSuccess else exitFailure
"""


class W252Static(unittest.TestCase):
    def test_slice_files_present(self) -> None:
        """All 113 audited modules exist at their owned paths."""
        self.assertEqual(len(OWNED), 113)
        for name in OWNED:
            self.assertTrue(_safe_isfile(ROOT / name),
                            "missing owned module: " + name)
        for name in EXCLUDED:
            self.assertTrue(_safe_isfile(ROOT / name),
                            "missing excluded module: " + name)

    def test_excluded_files_untouched(self) -> None:
        """Regression: w252-01's Ast.hs/Json.hs show zero diff."""
        try:
            proc = subprocess.run(
                ["git", "diff", "--quiet", "HEAD", "--", *EXCLUDED],
                cwd=str(ROOT), timeout=120)
        except OSError as exc:
            self.fail("git diff refused to run: %r" % (exc,))
        self.assertEqual(proc.returncode, 0,
                         "excluded files touched: " + ", ".join(EXCLUDED))

    def test_slot_touches_only_owned(self) -> None:
        """Regression: native-hs diffs stay inside the owned set."""
        try:
            proc = subprocess.run(
                ["git", "status", "--porcelain", "--", "native-hs"],
                cwd=str(ROOT), capture_output=True, text=True, timeout=120)
        except OSError as exc:
            self.fail("git status refused to run: %r" % (exc,))
        self.assertEqual(proc.returncode, 0)
        changed = set()
        for line in proc.stdout.splitlines():
            path = line[3:].strip().strip('"')
            if path:
                changed.add(path)
        allowed = set(OWNED)
        self.assertEqual(changed - allowed, set(),
                         "out-of-scope native-hs churn: %r" % (changed - allowed,))

    def test_strict_flag_set_complete(self) -> None:
        """The certified set names the totality/craftsmanship flags."""
        for flag in ("-O1", "-Wall", "-Werror", "-Wcompat",
                     "-Wincomplete-uni-patterns",
                     "-Wincomplete-record-updates", "-Widentities",
                     "-Wredundant-constraints", "-Wmissing-export-lists"):
            self.assertIn(flag, STRICT_FLAGS, "strict set missing: " + flag)

    def test_explicit_export_lists(self) -> None:
        """Every owned module carries an explicit export list."""
        missing = [name for name in OWNED
                   if not has_export_list((ROOT / name).read_text(encoding="utf-8"))]
        self.assertEqual(missing, [])

    def test_fixed_23_carry_main(self) -> None:
        """The 23 repaired modules export exactly ``(main)``."""
        self.assertEqual(len(FIXED_23), 23)
        for name in FIXED_23:
            text = (ROOT / name).read_text(encoding="utf-8")
            self.assertRegex(text, r"module\s+Main\s*\(main\)")
            self.assertRegex(text, r"(?m)^main\s",
                             "repaired module has no main: " + name)

    def test_regression_scanner_self_check_nonvacuous(self) -> None:
        """The header scanner flags the old bare header shape."""
        self.assertFalse(has_export_list(OLD_BARE_SAMPLE),
                         "header scanner vacuous on: " + OLD_BARE_SAMPLE)
        self.assertTrue(has_export_list("module Main (main) where"))
        self.assertTrue(has_export_list("module Validate\n  ( Verdict (..)\n  ) where"))

    def test_regression_ghc_matrix_split_pinned(self) -> None:
        """Only the GhcParser check needs GHC 9.14.

        The split exists because the pristine ``CoreSemHasher``
        dependency (reached via mstg) imports GHC 9.14-only API with
        no version guards; widening or narrowing the carve-out
        without updating the reason fails here.
        """
        self.assertEqual(NEEDS_914, {"native-hs/declscc/GhcParserDeclSccCheck.hs"})
        self.assertEqual(OWNED_98,
                         [name for name in OWNED if name not in NEEDS_914])
        self.assertEqual(len(OWNED_98), len(OWNED) - 1)
        real = (ROOT / "native-hs" / "mstg" / "CoreSemHasher.hs").read_text(
            encoding="utf-8")
        for token in ("BreakpointId", "Specificity"):
            self.assertIn(token, real,
                          "CoreSemHasher lost its 9.14-only import: " + token)

    def test_negative_probe_needs_no_crypto_link(self) -> None:
        """The probe links no cas hasher on any platform."""
        for token in ("MstgCasHasher", "PkgCasHash", "-optl-lcrypto"):
            self.assertNotIn(token, PROBE_SRC,
                             "probe must stay crypto-link-free: " + token)


class W252Strict(unittest.TestCase):
    @classmethod
    def setUpClass(cls) -> None:
        ghc984 = _resolve_ghc("9.8.4")
        assert ghc984 is not None, "GHC 9.8.4 is required on every host"
        cls.ghcs: dict[str, str] = {"9.8": ghc984}
        found914 = _resolve_ghc("9.14.1")
        if found914 is None:
            if sys.platform == "darwin":
                raise AssertionError(
                    "GHC 9.14.1 is required on darwin but unresolvable")
        else:
            cls.ghcs["9.14"] = found914
        for ghc in cls.ghcs.values():
            version = _ghc_version(ghc)
            assert version != "unknown", "cannot run " + ghc
        cls.tmp = Path(tempfile.mkdtemp(prefix="w252-jstg-declscc-"))
        cls.addClassCleanup(shutil.rmtree, str(cls.tmp), True)
        cls.before = _native_artifacts()
        cls.probe_out: dict[str, str] = {}
        cls.probe_rc: dict[str, int] = {}
        for family, ghc in cls.ghcs.items():
            probe_dir = cls.tmp / ("probe-" + family.replace(".", ""))
            probe_dir.mkdir(parents=True, exist_ok=True)
            (probe_dir / "Main.hs").write_text(PROBE_SRC, encoding="utf-8")
            objdir = probe_dir / "obj"
            objdir.mkdir(parents=True, exist_ok=True)
            out = probe_dir / "w252-probe"
            cmd = [ghc, "--make", *STRICT_FLAGS, *EXTRA_PACKAGES,
                   *INCLUDE_DIRS,
                   str(probe_dir / "Main.hs"),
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

    def _objdir(self, family: str) -> Path:
        objdir = self.tmp / ("strict-" + family.replace(".", ""))
        objdir.mkdir(parents=True, exist_ok=True)
        return objdir

    def _strict_gate(self, family: str, names: list[str]) -> None:
        ghc = self.ghcs[family]
        objdir = self._objdir(family)
        for name in names:
            out = objdir / (Path(name).stem + ".o")
            cmd = [ghc, "--make", "-fno-code", *STRICT_FLAGS,
                   *EXTRA_PACKAGES,
                   *INCLUDE_DIRS, name,
                   "-outputdir", str(objdir),
                   "-hidir", str(objdir),
                   "-odir", str(objdir),
                   "-o", str(out)]
            proc = subprocess.run(cmd, cwd=str(ROOT), capture_output=True,
                                  text=True, timeout=BUILD_TIMEOUT)
            self.assertEqual(
                proc.returncode, 0,
                "strict %s gate failed for %s on GHC-%s:\n%s" % (
                    "compile", name, family, proc.stderr[-4000:]))

    def test_positive_strict_compile_ghc98(self) -> None:
        """Positive: the 112 9.8-clean modules pass the gate on 9.8.4."""
        self._strict_gate("9.8", OWNED_98)

    def test_positive_strict_compile_ghc914(self) -> None:
        """Positive: all 113 modules pass the strict gate on 9.14.1."""
        if "9.14" not in self.ghcs:
            self.skipTest("GHC 9.14 absent on non-darwin")
        self._strict_gate("9.14", OWNED)

    def test_probe_legs_green(self) -> None:
        """Positive/negative: the probe pins R/P/N legs."""
        for family in self.ghcs:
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

    def _battery_lines(self, family: str, tag: str) -> dict[int, str]:
        found: dict[int, str] = {}
        for line in self.probe_out[family].splitlines():
            if line.startswith(tag + " "):
                idx, _, value = line[len(tag) + 1:].partition("=")
                found[int(idx)] = value
        return found

    def test_positive_vj_battery_agrees(self) -> None:
        """Positive: probe verdicts agree with the hardcoded goldens."""
        for family in self.ghcs:
            with self.subTest(ghc_family=family):
                got = self._battery_lines(family, "VJ")
                self.assertEqual(len(got), len(VJ_GOLDENS),
                                 "VJ battery short on GHC-%s" % family)
                for i, golden in enumerate(VJ_GOLDENS):
                    with self.subTest(input=VJ_INPUTS[i]):
                        self.assertEqual(got[i], golden)

    def test_positive_tyfree_battery_agrees(self) -> None:
        """Positive: probe tyFreeVars agrees with the golden."""
        for family in self.ghcs:
            with self.subTest(ghc_family=family):
                lines = [line for line in self.probe_out[family].splitlines()
                         if line.startswith("TYFREE=")]
                self.assertEqual(len(lines), 1)
                self.assertEqual(lines[0][len("TYFREE="):], TYFREE_GOLDEN)

    def test_no_native_artifacts_leaked(self) -> None:
        """Negative: zero new ``.hi``/``.o`` files under native-hs/tests."""
        self.assertEqual(_native_artifacts() - self.before, set(),
                         "build artifacts leaked under native-hs/tests/")


class W252Perm(unittest.TestCase):
    def test_safe_helpers_fail_closed_on_oserror(self) -> None:
        """Guards fail closed (``False``/``[]``) instead of raising."""
        denied = PermissionError(13, "Permission denied")
        with mock.patch.object(Path, "is_file", side_effect=denied):
            self.assertFalse(_safe_isfile(Path("/x")))
        with mock.patch.object(Path, "is_dir", side_effect=denied):
            self.assertFalse(_safe_isdir(Path("/x")))
        with mock.patch.object(_glob, "glob", side_effect=denied):
            self.assertEqual(_safe_glob("native-hs/**/*.hi"), [])
        self.assertFalse(_safe_isfile(Path("/nonexistent-w252-guard")))
        self.assertFalse(_safe_isdir(Path("/nonexistent-w252-guard")))
        self.assertFalse(_safe_isfile(Path("/" + "x" * 5000)))
        self.assertFalse(_safe_isdir(Path("/" + "x" * 5000)))
        self.assertEqual(_safe_glob("/nonexistent-w252-guard/**/*.hi"), [])

    def test_linux9_ghcup_perm_triad(self) -> None:
        """Toolchain probes fail closed; present GHCs report versions."""
        home = Path(os.path.expanduser("~"))
        self.assertTrue(_safe_isdir(home))
        for version in ("9.8.4", "9.14.1"):
            ghcup = (home / ".ghcup" / "ghc" / version / "bin"
                     / ("ghc-" + version))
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


if __name__ == "__main__":
    if sys.platform.startswith("win32"):
        raise unittest.SkipTest("POSIX-only probe paths")
    unittest.main()

