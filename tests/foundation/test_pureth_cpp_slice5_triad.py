# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""INV-QUAL-007 triad for Slice 5: -XCPP + -XTemplateHaskell and multi-module.

Carries ``-XCPP`` through the ``PureTH`` file gate
(``pureThSpliceHook`` / ``PureThPhaseHook.evaluateSource``) and across
module boundaries, against the upstream ``testsuite/tests/cpp/`` +
``testsuite/tests/th/`` patterns (conditional ``#ifdef`` / ``#define``
macros feeding TH splices, quoted declarations, ``reify``): real
``native-hs`` CPP differential-oracle fixtures execute under the
pinned 9.14 oracle, the real frontend exports them to JSTG, and the
conditional full JVM pipeline runs them.

Regression: the Slice 4 gate scanned raw source, so an inactive
``#ifdef NEVER_DEFINED`` (or ``#if 0``) branch hiding ``runIO``
refused while the native oracle ``ghc`` compiled the module
successfully (the exact reproducer below passed the oracle, failed
the gate). The pre-fix Haskell gate was observed refusing this exact
source (``OLD GATE REFUSED ... fphSplicePureTh``); post-fix both
mirrors pass it, and the oracle output is unchanged. A second
regression leg pins the helper-module bypass: a pure-looking top
module importing an impure helper passed the file gate while the
oracle compiled (and executed) the helper; now the driver gate
classifies every sibling source and refuses with a ``via``
attribution.

Positive (+): pure CPP+TH shapes pass deterministically on both
sides with no subprocess, no socket, and no ``iserv``; the same
shapes execute for real under the pinned 9.14 oracle
(``#define``-fed splices, inactive branches, ``#elif`` chains,
header guards, quoted declarations, cross-module ``reify`` /
``qLocation`` / ``qLookupName``, nested typed splices), multi-module
fixtures export through the real frontend, and a pure TH+CPP program
additionally runs on the JVM when installed pipeline resources are
present.

Negative (-): active-branch ``runIO``, macro-expanded ``runIO``
(object-like and function-like bodies), ``-D``-activated branches,
impure helpers, and impure ``#include`` headers refuse fail-closed
deterministically alongside the carry-over ``qRunIO`` / ``runIO`` /
empty-splice / unclosed-quasiquoter refusals (Haskell ``Left
PhaseHookRefusal``; Java ``HookRefusal``; end-to-end pipeline
``REFUSED`` with exit 3 and no published artifact), every refusal
attributed with ``(no iserv)`` per ``INV-COMP-006``.

Zero-``iserv`` (``INV-COMP-006``): static hermetic legs assert the
committed hook sources spawn no processes, open no sockets, never
self-bind, and name ``iserv`` only as the refused banned-table
symbol, in doc markup naming that refused effect, or inside the
``(no iserv)`` attribution; the live legs assert every refusal
carries it.
"""

from __future__ import annotations

import glob
import json
import os
import shutil
import subprocess
import tempfile
import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
HS_HOOK = ROOT / "frontend/src/GhcJvm/Frontend/PureThSplice.hs"
JAVA_HOOK = ROOT / "jvm/compiler/src/ghcjvm/compiler/driver/PureThPhaseHook.java"

STRICT_HS_FLAGS = [
    "-Wall",
    "-Werror",
    "-Wcompat",
    "-Wincomplete-uni-patterns",
    "-Wincomplete-record-updates",
    "-Widentities",
    "-Wredundant-constraints",
    "-Wmissing-export-lists",
]

# (label, module name, source): pure CPP+TH shapes, all must pass.
# The inactive-branch and macro-fed bodies mirror the native-oracle
# fixtures below (S5Data/S5Use), so the gate corpus and the real
# pinned-GHC execution stay in lockstep.
PASS_ITEMS: list[tuple[str, str, str]] = [
    ("helper-free", "Helper",
     "module Helper where\nmkTwo :: Int\nmkTwo = 1 + 2\n"),
    ("cpp-inactive-ifdef", "InactiveIfdef",
     "{-# LANGUAGE CPP #-}\n{-# LANGUAGE TemplateHaskell #-}\n"
     "module InactiveIfdef where\nimport Language.Haskell.TH\n"
     "#ifdef NEVER_DEFINED_S5\nbad = $(runIO getLine)\n#endif\n"
     "good :: Int\ngood = $(litE (integerL 41))\n"),
    ("cpp-inactive-if0", "InactiveIf0",
     "{-# LANGUAGE CPP #-}\n{-# LANGUAGE TemplateHaskell #-}\n"
     "module InactiveIf0 where\nimport Language.Haskell.TH\n"
     "#if 0\ndead = $(runIO getLine)\n#else\nlive = $(litE (integerL 1))\n#endif\n"),
    ("cpp-macro-splice", "MacroSplice",
     "{-# LANGUAGE CPP #-}\n{-# LANGUAGE TemplateHaskell #-}\n"
     "module MacroSplice where\nimport Language.Haskell.TH\n"
     "#define GEN_SPLICE litE (integerL 41)\nval :: Int\nval = $(GEN_SPLICE)\n"),
    ("cpp-elif-chain", "ElifChain",
     "{-# LANGUAGE CPP #-}\n{-# LANGUAGE TemplateHaskell #-}\n"
     "module ElifChain where\nimport Language.Haskell.TH\n"
     "#if 0\na = $(runIO getLine)\n#elif 1\nb = $(litE (integerL 2))\n#else\n"
     "c = $(runIO getLine)\n#endif\n"),
    ("cpp-quoted-decl", "QuotedDecl",
     "{-# LANGUAGE CPP #-}\n{-# LANGUAGE TemplateHaskell #-}\n"
     "module QuotedDecl where\nimport Language.Haskell.TH\n"
     "#define MKINT litE (integerL 7)\nval :: Int\nval = $(MKINT)\n"
     "q = [d| f :: Int |]\n"),
    ("cpp-reify-gated", "ReifyGated",
     "{-# LANGUAGE CPP #-}\n{-# LANGUAGE TemplateHaskell #-}\n"
     "module ReifyGated where\nimport Language.Haskell.TH\n"
     "#ifndef NEVER_DEFINED_S5\nn :: Int\n"
     "n = $(do ds <- qReifyInstances ''Show [ConT ''Int]\n"
     " return (LitE (IntegerL 1)))\n#endif\n"),
    ("cpp-undef-drops", "UndefDrops",
     "{-# LANGUAGE CPP #-}\n{-# LANGUAGE TemplateHaskell #-}\n"
     "module UndefDrops where\nimport Language.Haskell.TH\n"
     "#define FOO_S5 1\n#undef FOO_S5\n#ifdef FOO_S5\n"
     "bad = $(runIO getLine)\n#else\ngood = $(litE (integerL 1))\n#endif\n"),
    ("cpp-include-guard", "IncludeGuard",
     "{-# LANGUAGE CPP #-}\n{-# LANGUAGE TemplateHaskell #-}\n"
     "module IncludeGuard where\nimport Language.Haskell.TH\n"
     "#ifndef S5_GUARD_H\n#define S5_GUARD_H 1\n#endif\n"
     "val :: Int\nval = $(litE (integerL 9))\n"),
    ("tuple-column-zero", "TupZero",
     "module TupZero where\ntup = (# 1#, 2# #)\n"),
    ("indented-directive", "IndentedDir",
     "module IndentedDir where\n   #define FOO_S5 1\nx = 1\n"),
    ("boundary-qrunio", "BoundaryQRun",
     "module BoundaryQRun where\nx = $(myqRunIO 1)\n"),
    ("boundary-runio-suffix", "BoundaryRunSfx",
     "module BoundaryRunSfx where\nx = $(runIOU 1)\n"),
    ("instance-splice", "InstanceSplice",
     "module InstanceSplice where\n$(genEmptyInstance ''Color5)\n"),
]

# (label, module name, source, banned token, category): impure or
# ill-scoped shapes. The inactive-branch rows are the exact Slice 4
# gap reproducer inverted: Slice 4 refused them, Slice 5 passes the
# inactive ones (PASS_ITEMS above); these rows stay refused because
# the oracle really compiles the impurity.
REFUSE_ITEMS: list[tuple[str, str, str, str, str]] = [
    ("bad-cpp-active-runio", "BadActiveRunIO",
     "{-# LANGUAGE CPP #-}\n{-# LANGUAGE TemplateHaskell #-}\n"
     "module BadActiveRunIO where\nimport Language.Haskell.TH\n"
     "#if 1\nx = $(runIO getLine)\n#endif\n",
     "runIO", "CatRunIO"),
    ("bad-cpp-macro-runio", "BadMacroRunIO",
     "{-# LANGUAGE CPP #-}\n{-# LANGUAGE TemplateHaskell #-}\n"
     "module BadMacroRunIO where\nimport Language.Haskell.TH\n"
     "#define ACT_S5 runIO\nval = $(ACT_S5 getLine)\n",
     "runIO", "CatRunIO"),
    ("bad-cpp-funcmacro", "BadFuncMacro",
     "module BadFuncMacro where\n#define MK_S5(x) runIO x\n"
     "val = $(MK_S5 getLine)\n",
     "runIO", "CatRunIO"),
    ("bad-cpp-else-runio", "BadElseRunIO",
     "{-# LANGUAGE CPP #-}\n{-# LANGUAGE TemplateHaskell #-}\n"
     "module BadElseRunIO where\nimport Language.Haskell.TH\n"
     "#ifdef NEVER_DEFINED_S5\nx = $(litE (integerL 1))\n#else\n"
     "x = $(runIO getLine)\n#endif\n",
     "runIO", "CatRunIO"),
    ("bad-cpp-undef-runio", "BadUndefRunIO",
     "{-# LANGUAGE CPP #-}\n{-# LANGUAGE TemplateHaskell #-}\n"
     "module BadUndefRunIO where\nimport Language.Haskell.TH\n"
     "#define FOO_S5 1\n#undef FOO_S5\n#ifdef FOO_S5\n"
     "x = $(litE (integerL 1))\n#else\nx = $(runIO getLine)\n#endif\n",
     "runIO", "CatRunIO"),
    ("bad-qrunio", "BadQRunIO",
     "module BadQRunIO where\nx = $(qRunIO getLine)\n",
     "qRunIO", "CatRunIO"),
    ("bad-runio", "BadRunIO5",
     "module BadRunIO5 where\nx = $(runIO getLine)\n",
     "runIO", "CatRunIO"),
    ("bad-empty-splice", "BadEmpty5",
     "module BadEmpty5 where\nx = $( )\n",
     "empty splice", "CatRunIO"),
    ("bad-unclosed-qq", "BadUnclosed5",
     "module BadUnclosed5 where\nq = [sql|select 1\n",
     "unclosed quasiquoter", "CatRunIO"),
]

EXPECTED_VERDICTS = (
    [("VERDICT " + label + " PASS") for label, _, _ in PASS_ITEMS]
    + [("VERDICT " + label + " REFUSE") for label, _, _, _, _ in REFUSE_ITEMS]
)

MARKER_FREE_LABELS = ("helper-free", "tuple-column-zero", "indented-directive")

# Real TH+CPP fixtures executed by the pinned 9.14 oracle (native leg)
# and exported by the real frontend. S5Gen provides the declaration
# builders (dataD/newtypeD/tySynD/instanceD), a quoted declaration,
# and the cross-module environment queries; S5Data carries them
# across an #ifdef/#define boundary the gate classifies at the text
# level; S5Use splices everything (including a #define-fed splice and
# a nested typed splice) across the module boundary.
S5_GEN_HS = """{-# LANGUAGE TemplateHaskell #-}
module S5Gen (Empty5, genAnswer, genColor, countEmpty, locBaseExp, lookupAnswer, quoteDecs, qqFortyTwo) where
import Language.Haskell.TH
import Language.Haskell.TH.Syntax (Quasi(..))
import System.FilePath (takeFileName)
class Empty5 a
genAnswer :: Q Exp
genAnswer = litE (integerL 41)
genColor :: Q [Dec]
genColor = sequence
  [ dataD (cxt []) (mkName "Color5") [] Nothing
      [normalC (mkName "Red5") [], normalC (mkName "Blue5") []]
      [derivClause Nothing [conT ''Show, conT ''Eq]]
  , newtypeD (cxt []) (mkName "Age5") [] Nothing
      (normalC (mkName "MkAge5") [bangType (bang noSourceUnpackedness noSourceStrictness) (conT ''Int)])
      [derivClause Nothing [conT ''Show]]
  , tySynD (mkName "Answer5") [] (conT ''Int)
  , instanceD (cxt []) (appT (conT ''Empty5) (conT ''Int)) []
  ]
countEmpty :: Name -> Q Exp
countEmpty n = do
  ds <- qReifyInstances n [ConT ''Int]
  return (LitE (IntegerL (fromIntegral (length ds))))
locBaseExp :: Q Exp
locBaseExp = do
  l <- qLocation
  return (LitE (StringL (takeFileName (loc_filename l))))
lookupAnswer :: Q Exp
lookupAnswer = do
  mn <- qLookupName False "answer5val"
  case mn of
    Just n -> return (VarE n)
    Nothing -> fail "lookupAnswer: answer5val not in scope"
quoteDecs :: Q [Dec]
quoteDecs = [d| quotedFn :: Int; quotedFn = 6 |]
qqFortyTwo :: Code Q Int
qqFortyTwo = [|| 21 * 2 ||]
"""

S5_DATA_HS = """{-# LANGUAGE CPP #-}
{-# LANGUAGE TemplateHaskell #-}
module S5Data where
import Language.Haskell.TH
import S5Gen
#define ANSWER_LIT litE (integerL 40)
#ifdef NEVER_DEFINED_S5
badInactive = $(runIO getLine)
#endif
#if 0
deadBranch = $(runIO getLine)
#else
liveBranch :: Int
liveBranch = $(ANSWER_LIT)
#endif
$(genColor)
$(quoteDecs)
answer5val :: Int
answer5val = 40
"""

S5_USE_HS = """{-# LANGUAGE CPP #-}
{-# LANGUAGE TemplateHaskell #-}
module S5Use (nEmpty5, locBase5, answer5, typedNest5, qqVal5, macroFed5) where
import Language.Haskell.TH
import S5Gen
import S5Data (answer5val)
#define DOUBLE_LIT litE (integerL 2)
nEmpty5 :: Int
nEmpty5 = $(countEmpty ''Empty5)
locBase5 :: String
locBase5 = $(locBaseExp)
answer5 :: Int
answer5 = $(lookupAnswer)
typedNest5 :: Int
typedNest5 = $$( [|| 1 + 2 ||] )
qqVal5 :: Int
qqVal5 = $$(qqFortyTwo)
macroFed5 :: Int
macroFed5 = $(DOUBLE_LIT)
"""

S5_MAIN_HS = """module Main where
import S5Data (Color5(..), Age5(..), Answer5, liveBranch, answer5val, quotedFn)
import S5Use (nEmpty5, locBase5, answer5, typedNest5, qqVal5, macroFed5)
main :: IO ()
main = do
  print nEmpty5
  putStrLn locBase5
  print answer5
  print typedNest5
  print qqVal5
  print macroFed5
  print liveBranch
  print (Red5 == Red5)
  print (MkAge5 7)
  print (40 + 2 :: Answer5)
  print quotedFn
"""

S5_ORACLE_EXPECTED = ["1", "S5Use.hs", "40", "3", "42", "2", "40",
                      "True", "MkAge5 7", "42", "6"]


def _pinned_ghc() -> Path | None:
    """Pinned 9.14 frontend compiler, store path first, PATH fallback."""
    try:
        manifest = json.loads((ROOT / "artifacts/native-ghc/manifest.json").read_text())
        candidate = Path(str(manifest["binary_path"]))
        if candidate.is_file():
            return candidate
    except (OSError, ValueError, KeyError, TypeError):
        pass
    found = shutil.which("ghc")
    return Path(found) if found else None


def _java_home() -> Path | None:
    """JDK 25 home: JAVA_HOME, then PATH java, then the Nix Temurin cellar."""
    raw = os.environ.get("JAVA_HOME", "")
    if raw and Path(raw, "bin", "javac").is_file():
        return Path(raw)
    probed = _gate_path_java(shutil.which("javac"), shutil.which("java"))
    if probed is not None:
        return probed
    for javac in sorted(glob.glob("/nix/store/*temurin-bin-25*/bin/javac")):
        java = str(Path(javac).parent / "java")
        probed = _gate_path_java(javac, java)
        if probed is not None:
            return probed
    return None


def _gate_path_java(javac: str | None, java: str | None) -> Path | None:
    if not javac or not java:
        return None
    try:
        probe = subprocess.run(
            [java, "-version"], capture_output=True, text=True, timeout=60)
    except (OSError, subprocess.SubprocessError):
        return None
    combined = (probe.stdout or "") + (probe.stderr or "")
    if 'version "25' not in combined:
        return None
    return Path(javac).resolve().parents[1]


def _hs_escape(text: str) -> str:
    return (text.replace("\\", "\\\\").replace('"', '\\"')
            .replace("\n", "\\n"))


def _hs_id(label: str) -> str:
    return label.replace("-", "_")


def _hs_check_program() -> str:
    """Generate the Haskell discriminator from the shared corpus."""
    lines = [
        "-- SPDX-License-Identifier: Apache-2.0",
        "-- Discriminator for Slice 5, generated into scratch; never committed.",
        "module Main (main) where",
        "",
        "import GhcJvm.Frontend.PhaseHooks",
        "import GhcJvm.Frontend.PureThSplice",
        "import System.Exit (exitFailure)",
        "import System.IO (hPutStrLn, stderr)",
        "",
        "check :: String -> Bool -> IO ()",
        "check _ok True = pure ()",
        "check label False = do",
        "  hPutStrLn stderr (\"FAIL: \" ++ label)",
        "  exitFailure",
        "",
        "isIn :: String -> String -> Bool",
        "isIn needle hay = any (isPre needle) (tails hay)",
        "  where",
        "    tails [] = [[]]",
        "    tails xs@(_ : rest) = xs : tails rest",
        "    isPre [] _ = True",
        "    isPre _ [] = False",
        "    isPre (a : as) (b : bs) = a == b && isPre as bs",
        "",
    ]
    for label, _mod, src in PASS_ITEMS:
        lines.append("src_" + _hs_id(label) + " :: String")
        lines.append("src_" + _hs_id(label) + " = " + '"' + _hs_escape(src) + '"')
    for label, _mod, src, _tok, _cat in REFUSE_ITEMS:
        lines.append("src_" + _hs_id(label) + " :: String")
        lines.append("src_" + _hs_id(label) + " = " + '"' + _hs_escape(src) + '"')
    lines += [
        "",
        "expectPure :: String -> String -> String -> IO ()",
        "expectPure label modName source = do",
        "  check (label ++ \" passes\") (pureThSpliceHook modName source == Right source)",
        "  check (label ++ \" impurity-clean\")",
        "    (findImpurity source == Nothing)",
        "  check (label ++ \" deterministic\")",
        "    (pureThSpliceHook modName source == pureThSpliceHook modName source)",
        "  putStrLn (\"VERDICT \" ++ label ++ \" PASS\")",
        "",
        "expectFree :: String -> String -> String -> IO ()",
        "expectFree label modName source = do",
        "  check (label ++ \" marker-free\") (not (hasSpliceMarkers source))",
        "  check (label ++ \" passes\") (pureThSpliceHook modName source == Right source)",
        "  check (label ++ \" no directives\") (not (hasCppDirectives source))",
        "  putStrLn (\"VERDICT \" ++ label ++ \" PASS\")",
        "",
        "expectRefused :: String -> String -> String -> String -> String -> IO ()",
        "expectRefused label modName token cat source = case pureThSpliceHook modName source of",
        "  Right kept -> do",
        "    hPutStrLn stderr (\"FAIL (passed impure): \" ++ label ++ \" kept \" ++ kept)",
        "    exitFailure",
        "  Left refusal -> do",
        "    check (label ++ \" names stage\") (phrStage refusal == \"fphSplicePureTh\")",
        "    check (label ++ \" names symbol\") (token `isIn` phrReason refusal)",
        "    check (label ++ \" names category\") (cat `isIn` phrReason refusal)",
        "    check (label ++ \" hermetic\") (\"no iserv\" `isIn` phrReason refusal)",
        "    check (label ++ \" deterministic\")",
        "      (pureThSpliceHook modName source == pureThSpliceHook modName source)",
        "    putStrLn (\"VERDICT \" ++ label ++ \" REFUSE\")",
        "",
        "main :: IO ()",
        "main = do",
        "  check \"noop splice slot identity\"",
        "    (fphSplicePureTh noopFrontendPhaseHooks \"M\" \"src\" == Right \"src\")",
        "  check \"hook record marker-free identity\"",
        "    (fphSplicePureTh pureThSpliceHooks \"Helper\" src_helper_free",
        "      == Right src_helper_free)",
        "  check \"chained noop identity\"",
        "    (fphSplicePureTh (chainFrontendPhaseHooks noopFrontendPhaseHooks",
        "      pureThSpliceHooks) \"Helper\" src_helper_free == Right src_helper_free)",
        "  check \"empty source total\" (pureThSpliceHook \"M\" \"\" == Right \"\")",
        "  check \"directives seen\" (hasCppDirectives src_cpp_inactive_ifdef)",
        "  check \"pragma seen\" (hasCppPragma src_cpp_inactive_ifdef)",
        "  check \"plain has no directives\" (not (hasCppDirectives src_helper_free))",
        "  check \"column-zero tuple is not a directive\"",
        "    (not (hasCppDirectives src_tuple_column_zero))",
        "  check \"indented hash is not a directive\"",
        "    (not (hasCppDirectives src_indented_directive))",
        "  check \"defines listed\"",
        "    (cppFileDefines src_cpp_macro_splice == [\"GEN_SPLICE\"])",
        "  check \"gate expands macro-fed splice\"",
        "    (\"$(litE\" `isIn` expandCppForGate [] src_cpp_macro_splice)",
        "  check \"gate drops inactive impurity\"",
        "    (findImpurity src_cpp_inactive_ifdef == Nothing)",
        "  check \"flag defines decide ifdef\"",
        "    (findImpurityWithDefines [(\"HAVE_TH_S5\", \"1\")]",
        "      \"#ifdef HAVE_TH_S5\\nx = $(runIO getLine)\\n#endif\\n\" /= Nothing)",
        "  check \"missing flag drops branch\"",
        "    (findImpurityWithDefines [] \"#ifdef HAVE_TH_S5\\nx = $(runIO getLine)\\n#else\\nx = $(litE (integerL 1))\\n#endif\\n\" == Nothing)",
        "  check \"imports parsed\"",
        "    (importedModules \"module A where\\nimport qualified Data.Map as M\\nimport B.C\\n-- import Commented\\n\" == [\"Data.Map\", \"B.C\"])",
        "  check \"includes parsed\"",
        "    (includedFiles \"#include \\\"leaf.h\\\"\\n#include <sys.h>\\n\"",
        "      == [\"leaf.h\", \"sys.h\"])",
        "  putStrLn \"regression: inactive CPP branches pass; impure macros refuse\"",
    ]
    for label, mod, _src in PASS_ITEMS:
        if label in MARKER_FREE_LABELS:
            lines.append("  expectFree \"" + label + "\" \"" + mod
                         + "\" src_" + _hs_id(label))
        else:
            lines.append("  expectPure \"" + label + "\" \"" + mod
                         + "\" src_" + _hs_id(label))
    lines.append("  putStrLn \"positive: Slice 5 CPP+TH shapes pass deterministically\"")
    for label, mod, _src, tok, cat in REFUSE_ITEMS:
        lines.append("  expectRefused \"" + label + "\" \"" + mod + "\" \""
                     + _hs_escape(tok) + "\" \"" + cat + "\" src_" + _hs_id(label))
    lines.append("  putStrLn \"negative: active/macro/flagged shapes refuse fail-closed\"")
    lines.append("  putStrLn \"Slice5SpliceCheck: all legs green\"")
    return "\n".join(lines) + "\n"


def _verdicts_of(output: str) -> list[str]:
    return [line for line in output.splitlines() if line.startswith("VERDICT ")]


class HaskellSlice5Gate(unittest.TestCase):
    def test_hook_module_compiles_clean_under_strict_flags(self) -> None:
        """Regression: the Slice 5 hook stays warning-clean under the strict set."""
        ghc = _pinned_ghc()
        if ghc is None:
            self.skipTest("no pinned compiler available; hook compile deferred")
        self.assertTrue(HS_HOOK.is_file(), "hook module missing")
        with tempfile.TemporaryDirectory(prefix="pureth-slice5-obj-") as tmp:
            seed = subprocess.run(
                [str(ghc)] + STRICT_HS_FLAGS + [
                    "-ifrontend/src", "-outputdir", tmp,
                    "-c", str(ROOT / "frontend/src/GhcJvm/Frontend/PhaseHooks.hs"),
                    "-o", str(Path(tmp) / "PhaseHooks.o"),
                ],
                cwd=str(ROOT), capture_output=True, text=True, timeout=300)
            self.assertEqual(seed.returncode, 0,
                             "seam seed compile failed:\n" + seed.stderr[-4000:])
            proc = subprocess.run(
                [str(ghc)] + STRICT_HS_FLAGS + [
                    "-ifrontend/src", "-outputdir", tmp,
                    "-c", str(HS_HOOK), "-o", str(Path(tmp) / "PureThSplice.o"),
                ],
                cwd=str(ROOT), capture_output=True, text=True, timeout=300)
        self.assertEqual(proc.returncode, 0,
                         "strict compile failed:\n" + proc.stderr[-4000:])

    def test_check_program_runs_green(self) -> None:
        """Triad on the Haskell side; records VERDICTs for parity."""
        ghc = _pinned_ghc()
        if ghc is None:
            self.skipTest("no pinned compiler available; hook run deferred")
        with tempfile.TemporaryDirectory(prefix="pureth-slice5-check-") as tmp:
            check_src = Path(tmp) / "Slice5SpliceCheck.hs"
            check_src.write_text(_hs_check_program(), encoding="utf-8")
            binary = Path(tmp) / "slice5-splice-check"
            seed = subprocess.run(
                [str(ghc)] + STRICT_HS_FLAGS + [
                    "-ifrontend/src", "-outputdir", tmp,
                    "-c", str(ROOT / "frontend/src/GhcJvm/Frontend/PhaseHooks.hs"),
                    "-o", str(Path(tmp) / "PhaseHooks.o"),
                ],
                cwd=str(ROOT), capture_output=True, text=True, timeout=300)
            self.assertEqual(seed.returncode, 0,
                             "seam seed compile failed:\n" + seed.stderr[-4000:])
            build = subprocess.run(
                [str(ghc)] + STRICT_HS_FLAGS + [
                    "-O1", "-ifrontend/src", "-outputdir", tmp,
                    str(check_src), "-o", str(binary),
                ],
                cwd=str(ROOT), capture_output=True, text=True, timeout=300)
            self.assertEqual(build.returncode, 0,
                             "check build failed:\n" + build.stderr[-4000:])
            run = subprocess.run(
                [str(binary)], capture_output=True, text=True, timeout=120)
        self.assertEqual(run.returncode, 0,
                         "check program failed:\n" + run.stderr[-4000:])
        lines = run.stdout.splitlines()
        for marker in (
            "regression: inactive CPP branches pass; impure macros refuse",
            "positive: Slice 5 CPP+TH shapes pass deterministically",
            "negative: active/macro/flagged shapes refuse fail-closed",
            "Slice5SpliceCheck: all legs green",
        ):
            self.assertIn(marker, lines, "missing leg marker: " + marker)
        self.assertEqual(_verdicts_of(run.stdout), EXPECTED_VERDICTS,
                         "Haskell VERDICT sequence mismatch")


def _java_escape(text: str) -> str:
    return (text.replace("\\", "\\\\").replace('"', '\\"')
            .replace("\n", "\\n"))


def _java_harness() -> str:
    """Generate the Java discriminator from the shared corpus."""
    rows = []
    for label, mod, src in PASS_ITEMS:
        kind = "FREE" if label in MARKER_FREE_LABELS else "PASS"
        rows.append('      new String[]{"' + label + '", "' + mod + '", "'
                    + _java_escape(src) + '", "' + kind + '", ""}')
    for label, mod, src, tok, cat in REFUSE_ITEMS:
        rows.append('      new String[]{"' + label + '", "' + mod + '", "'
                    + _java_escape(src) + '", "REFUSE", "'
                    + _java_escape(tok) + "|" + cat + '"}')
    corpus = ",\n".join(rows)
    return """// SPDX-License-Identifier: Apache-2.0
// Discriminator for Slice 5, generated into scratch; never committed.
package ghcjvm.compiler.driver;

import ghcjvm.compiler.SourceDriver;
import java.nio.charset.StandardCharsets;
import java.nio.file.Files;
import java.nio.file.Path;
import java.time.Duration;
import java.util.List;
import java.util.Objects;
import java.util.Optional;

/** Upstream CPP+TH corpus check for {@link PureThPhaseHook}, Slice 5 shapes. */
public final class Slice5ThCppCheck {
  private Slice5ThCppCheck() {}

  public static void main(String[] args) throws Exception {
    List<String[]> corpus = List.of(
""" + corpus + """
    );
    for (String[] row : corpus) {
      String label = row[0];
      String moduleName = row[1];
      String source = row[2];
      String kind = row[3];
      String detail = row[4];
      boolean marked = PureThPhaseHook.hasSpliceMarkers(source);
      Optional<DriverPhaseHooks.HookRefusal> first =
          PureThPhaseHook.evaluateSource(moduleName, source);
      Optional<DriverPhaseHooks.HookRefusal> second =
          PureThPhaseHook.evaluateSource(moduleName, source);
      assertEquals(first, second, label + " deterministic");
      if (kind.equals("FREE")) {
        assertTrue(!marked, label + " marker-free");
        assertTrue(!PureThPhaseHook.hasCppDirectives(source), label + " directive-free");
        assertTrue(first.isEmpty(), label + " passes");
      } else if (kind.equals("PASS")) {
        assertTrue(marked, label + " has markers");
        assertTrue(first.isEmpty(), label + " passes");
        assertTrue(PureThPhaseHook.findImpurity(source).isEmpty(),
            label + " impurity-clean");
      } else if (kind.equals("REFUSE")) {
        int bar = detail.indexOf('|');
        String token = detail.substring(0, bar);
        String category = detail.substring(bar + 1);
        assertTrue(marked, label + " has markers");
        assertTrue(first.isPresent(), label + " refuses");
        assertEquals("beforeFrontend", first.get().stage(), label + " stage");
        assertTrue(first.get().reason().contains(token), label + " symbol");
        assertTrue(first.get().reason().contains(category), label + " category");
        assertTrue(first.get().reason().contains("no iserv"), label + " hermetic");
      } else {
        throw new IllegalStateException("bad kind: " + kind);
      }
      System.out.println("VERDICT " + label + " " + verdictOf(kind));
    }
    System.out.println("corpus: " + corpus.size() + " upstream shapes agree");
    slice5Extras();
    flagLegs();
    multiModuleLegs(Path.of(args[0]));
    fullPipeline(Path.of(args[0]));
    System.out.println("Slice5ThCppCheck: all legs green");
  }

  private static void slice5Extras() {
    assertTrue(PureThPhaseHook.cppDirectiveWordsForCheck().contains("ifdef"),
        "directive vocabulary covers ifdef");
    assertTrue(PureThPhaseHook.cppDirectiveWordsForCheck().contains("include"),
        "directive vocabulary covers include");
    assertTrue(PureThPhaseHook.hasCppPragma(
        "{-# LANGUAGE CPP #-}\\nmodule M where\\n"),
        "CPP pragma recognised");
    assertTrue(!PureThPhaseHook.hasCppPragma("module M where\\n"),
        "plain module has no CPP pragma");
    assertTrue(PureThPhaseHook.cppFileDefines(
        "#define GEN_SPLICE litE (integerL 41)\\nval = $(GEN_SPLICE)\\n")
        .equals(List.of("GEN_SPLICE")),
        "file defines listed");
    assertTrue(PureThPhaseHook.expandCppForGate(
        new PureThPhaseHook.CppDefineEnv(),
        "#define GEN_SPLICE litE (integerL 41)\\nval = $(GEN_SPLICE)\\n")
        .contains("$(litE"),
        "gate expands macro-fed splice");
    assertTrue(PureThPhaseHook.importedModules(
        "module A where\\nimport qualified Data.Map as M\\nimport B.C\\n-- import Ghost\\n")
        .equals(List.of("Data.Map", "B.C")),
        "imports parsed, comments ignored");
    assertTrue(PureThPhaseHook.includedFiles(
        "#include \\"leaf.h\\"\\n#include <sys.h>\\n")
        .equals(List.of("leaf.h", "sys.h")),
        "includes parsed");
    System.out.println("slice5 vocabulary and gate agree on both sides");
  }

  private static void flagLegs() {
    String guarded = "#ifdef HAVE_TH_S5\\nx = $(runIO getLine)\\n#endif\\n";
    assertTrue(PureThPhaseHook.evaluateSource("M", guarded).isEmpty(),
        "unflagged ifdef branch stays dead");
    Optional<DriverPhaseHooks.HookRefusal> flagged =
        PureThPhaseHook.evaluateSourceWithFlags("M", guarded, List.of("-DHAVE_TH_S5"));
    assertTrue(flagged.isPresent(), "-D activates the branch");
    assertTrue(flagged.get().reason().contains("CatRunIO"), "-D refusal names category");
    Optional<DriverPhaseHooks.HookRefusal> undone =
        PureThPhaseHook.evaluateSourceWithFlags(
            "M", guarded, List.of("-DHAVE_TH_S5", "-UHAVE_TH_S5"));
    assertTrue(undone.isEmpty(), "-U after -D drops the branch");
    Optional<DriverPhaseHooks.HookRefusal> valued =
        PureThPhaseHook.evaluateSourceWithFlags(
            "M", "#if 0\\nx = $(runIO getLine)\\n#else\\nx = $(litE (integerL 1))\\n#endif\\n",
            List.of("-DHAVE_TH_S5=1"));
    assertTrue(valued.isEmpty(), "-D value spelling leaves #if 0 dead");
    System.out.println("-D/-U flag legs agree with the oracle command line");
  }

  private static void multiModuleLegs(Path scratch) throws Exception {
    Path dir = scratch.resolve("multimod");
    Files.createDirectories(dir);
    Files.write(dir.resolve("Helper.hs"),
        "module Helper where\\nx = $(runIO getLine)\\n".getBytes(StandardCharsets.UTF_8));
    Files.write(dir.resolve("Main.hs"),
        "module Main where\\nimport Helper\\nx = $(litE (integerL 1))\\nmain = print x\\n"
            .getBytes(StandardCharsets.UTF_8));
    SourceDriver.Request impure = new SourceDriver.Request(
        "Main.hs",
        dir.toAbsolutePath(),
        dir.resolve("impure-out.jar").toAbsolutePath(),
        "-O1",
        Duration.ofSeconds(60),
        false,
        false,
        false,
        false,
        false,
        List.of());
    SourceDriver.Result refused =
        DriverPipeline.run(impure, PureThPhaseHook.hooks());
    assertEquals(SourceDriver.Status.REFUSED, refused.status(), "helper impurity REFUSED");
    assertEquals(3, refused.exitCode(), "refusal exit");
    assertTrue(refused.message().contains("[beforeFrontend]"), "stage named");
    assertTrue(refused.message().contains("via Main"), "via attribution");
    assertTrue(refused.message().contains("CatRunIO"), "category named");
    assertTrue(refused.message().contains("no iserv"), "hermetic named");
    assertTrue(Files.notExists(dir.resolve("impure-out.jar")), "no artifact");
    Files.write(dir.resolve("Helper.hs"),
        "module Helper where\\nmkTwo = 1 + 2\\n".getBytes(StandardCharsets.UTF_8));
    SourceDriver.Request pure = new SourceDriver.Request(
        "Main.hs",
        dir.toAbsolutePath(),
        dir.resolve("pure-out.jar").toAbsolutePath(),
        "-O1",
        Duration.ofSeconds(60),
        false,
        false,
        false,
        false,
        false,
        List.of());
    assertTrue(
        DriverPipeline.checkHook("beforeFrontend",
            () -> PureThPhaseHook.hooks().beforeFrontend(
                new DriverPhaseHooks.FrontendStageContext(pure))).isEmpty(),
        "pure helper passes the multi-module gate");
    Path incDir = scratch.resolve("includes");
    Files.createDirectories(incDir);
    Files.write(incDir.resolve("evil.h"),
        "x = $(runIO getLine)\\n".getBytes(StandardCharsets.UTF_8));
    Files.write(incDir.resolve("Top.hs"),
        ("{-# LANGUAGE CPP #-}\\n{-# LANGUAGE TemplateHaskell #-}\\n"
            + "module Top where\\nimport Language.Haskell.TH\\n"
            + "#include \\"evil.h\\"\\nval = $(litE (integerL 1))\\n")
            .getBytes(StandardCharsets.UTF_8));
    SourceDriver.Request incReq = new SourceDriver.Request(
        "Top.hs",
        incDir.toAbsolutePath(),
        incDir.resolve("inc-out.jar").toAbsolutePath(),
        "-O1",
        Duration.ofSeconds(60),
        false,
        false,
        false,
        false,
        false,
        List.of("-XCPP"));
    SourceDriver.Result incRefused =
        DriverPipeline.run(incReq, PureThPhaseHook.hooks());
    assertEquals(SourceDriver.Status.REFUSED, incRefused.status(),
        "impure include REFUSED");
    assertTrue(incRefused.message().contains("via Top"), "include via attribution");
    System.out.println("E2E multi-module and include legs REFUSED with via attribution");
  }

  private static void fullPipeline(Path scratch) throws Exception {
    try {
      Resources.discover();
    } catch (Exception e) {
      System.out.println("FULL PIPELINE SKIPPED: " + e.getMessage());
      return;
    }
    Path dir = scratch.resolve("jvm-cpp-th");
    Files.createDirectories(dir);
    String prog = "{-# LANGUAGE CPP #-}\\n"
        + "{-# LANGUAGE TemplateHaskell #-}\\n"
        + "module Main where\\n"
        + "import Language.Haskell.TH\\n"
        + "#define ANSWER_PLUS_ONE litE (integerL 41)\\n"
        + "two :: Int\\n"
        + "two = $(ANSWER_PLUS_ONE)\\n"
        + "main :: IO ()\\n"
        + "main = print (two + 1)\\n";
    Files.write(dir.resolve("Main.hs"), prog.getBytes(StandardCharsets.UTF_8));
    Path out = dir.resolve("cpp-th-out.jar");
    SourceDriver.Request request = new SourceDriver.Request(
        "Main.hs",
        dir.toAbsolutePath(),
        out.toAbsolutePath(),
        "-O1",
        Duration.ofSeconds(600),
        false,
        false,
        false,
        false,
        false,
        List.of("-XCPP", "-XTemplateHaskell"));
    SourceDriver.Result result =
        DriverPipeline.run(request, PureThPhaseHook.hooks());
    if (result.status() != SourceDriver.Status.OK) {
      throw new IllegalStateException("full pipeline failed: " + result.message());
    }
    String java = System.getProperty("java.home") + "/bin/java";
    Process child =
        new ProcessBuilder(java, "-jar", out.toString()).redirectErrorStream(true).start();
    String text =
        new String(child.getInputStream().readAllBytes(), StandardCharsets.UTF_8);
    int exit = child.waitFor();
    assertEquals(0, exit, "jar exit, output was: " + text);
    assertTrue(text.strip().equals("42"), "jar prints 42, got: " + text);
    System.out.println("FULL PIPELINE CPP+TH ON JVM: 42");
  }

  private static String verdictOf(String kind) {
    if (kind.equals("REFUSE")) {
      return "REFUSE";
    }
    if (kind.equals("PASS") || kind.equals("FREE")) {
      return "PASS";
    }
    throw new IllegalStateException("bad kind: " + kind);
  }

  private static void assertTrue(boolean condition, String label) {
    if (!condition) {
      throw new IllegalStateException("FAILED: " + label);
    }
  }

  private static void assertEquals(Object want, Object got, String label) {
    if (!Objects.equals(want, got)) {
      throw new IllegalStateException(
          "FAILED " + label + ": want=" + want + " got=" + got);
    }
  }
}
"""


class JavaSlice5Gate(unittest.TestCase):
    def test_hook_source_is_hermetic_and_additive(self) -> None:
        """The Slice 5 gate never spawns processes or sockets and stays opt-in."""
        self.assertTrue(HS_HOOK.is_file(), "missing Haskell hook: " + str(HS_HOOK))
        self.assertTrue(JAVA_HOOK.is_file(), "missing Java hook: " + str(JAVA_HOOK))
        hook = JAVA_HOOK.read_text(encoding="utf-8")
        for token in ("evaluateSource", "evaluateSourceWithFlags",
                      "evaluateSourceWithEnv", "definedFromFlags",
                      "hasCppDirectives", "hasCppPragma", "cppFileDefines",
                      "expandCppForGate", "activeIncludes", "importsOfText",
                      "importedModules", "includedFiles", "findImpurity",
                      "findImpurityWithDefines", "hasSpliceMarkers",
                      "expandOnce", "checkSiblingSources", "beforeFrontend",
                      "HookRefusal", "hasNestedTyped", "pureDeclBuilders",
                      "pureEnvQueries", "cppDirectiveWordsForCheck",
                      "MAX_SIBLING_FILES", "via ",
                      "qRunIO", "no iserv"):
            self.assertIn(token, hook, "hook API missing: " + token)
        for banned in ("ProcessBuilder", "getRuntime().exec", "new Socket(",
                       "java.net.Socket", "java.lang.Process", "SocketChannel"):
            self.assertNotIn(banned, hook,
                             "hook must not spawn processes or sockets: " + banned)
        # Zero collision: the shared chokepoint files stay hook-free, and
        # the hook never binds itself ambiently.
        for path, needle in (
            (ROOT / "jvm/compiler/src/ghcjvm/compiler/driver/DriverPhaseHooks.java", "PureTh"),
            (ROOT / "jvm/compiler/src/ghcjvm/compiler/driver/DriverPipeline.java", "PureTh"),
            (ROOT / "jvm/compiler/src/ghcjvm/compiler/SourceDriver.java", "PureTh"),
            (ROOT / "frontend/src/GhcJvm/Frontend/PhaseHooks.hs", "PureThSplice"),
        ):
            self.assertNotIn(needle, path.read_text(encoding="utf-8"),
                             "seam file must stay unwired: " + str(path))
        self.assertNotIn("DriverPhaseHooks.bind", hook,
                         "hook must stay opt-in, never self-bind")
        # Slice 5 cross-reference: the Java mirror points at the Note
        # that defines the CPP and multi-module shapes in the
        # Haskell hook.
        self.assertIn("See Note [PureTH Slice 5 CPP and\n * multi-module shapes]", hook,
                      "Java mirror must reference the Slice 5 Note")
        self.assertIn("Note [PureTH Slice 5 CPP and multi-module shapes]",
                      HS_HOOK.read_text(encoding="utf-8"),
                      "Haskell hook must define the Slice 5 Note")

    def test_check_runs_green(self) -> None:
        """Live run of the Slice 5 discriminator; skips loudly without JDK 25."""
        jdk = _java_home()
        if jdk is None:
            self.skipTest("no JDK 25 on PATH: Java hook run deferred to a JDK gate")
        javac = str(jdk / "bin" / "javac")
        java = str(jdk / "bin" / "java")
        classpath = ":".join([str(ROOT / ".build" / d) for d in
                              ("jvm/rts", "jvm/compiler", "jvm/validator")])
        with tempfile.TemporaryDirectory(prefix="pureth-slice5-classes-") as tmp:
            main_out = Path(tmp) / "main"
            test_out = Path(tmp) / "test"
            main_out.mkdir()
            test_out.mkdir()
            harness = Path(tmp) / "Slice5ThCppCheck.java"
            harness.write_text(_java_harness(), encoding="utf-8")
            driver_sources = sorted(
                str(p) for p in (ROOT / "jvm/compiler/src/ghcjvm/compiler/driver").glob("*.java"))
            main_sources = [str(ROOT / "jvm/compiler/src/ghcjvm/compiler/SourceDriver.java"),
                            str(ROOT / "jvm/compiler/src/ghcjvm/compiler/AssembleExecutable.java"),
                            *driver_sources]
            compile_main = subprocess.run(
                [javac, "--release", "25", "-Xlint:all", "-Werror",
                 "-cp", classpath, "-d", str(main_out), *main_sources],
                capture_output=True, text=True, timeout=300)
            self.assertEqual(compile_main.returncode, 0,
                             "hook compile failed:\n" + compile_main.stderr[-4000:])
            compile_test = subprocess.run(
                [javac, "--release", "25", "-Xlint:all", "-Werror",
                 "-cp", str(main_out) + ":" + classpath,
                 "-d", str(test_out), str(harness)],
                capture_output=True, text=True, timeout=300)
            self.assertEqual(compile_test.returncode, 0,
                             "check compile failed:\n" + compile_test.stderr[-4000:])
            scratch = Path(tmp) / "e2e"
            scratch.mkdir()
            run = subprocess.run(
                [java, "-Xmx1g",
                 "-cp", str(test_out) + ":" + str(main_out) + ":" + classpath,
                 "ghcjvm.compiler.driver.Slice5ThCppCheck", str(scratch)],
                capture_output=True, text=True, timeout=1200)
        self.assertEqual(run.returncode, 0,
                         "Java check failed:\n" + run.stderr[-4000:])
        self.assertEqual(_verdicts_of(run.stdout), EXPECTED_VERDICTS,
                         "Java VERDICT sequence mismatch:\n" + run.stdout[-4000:])
        lines = run.stdout.splitlines()
        for marker in (
            "corpus: " + str(len(PASS_ITEMS) + len(REFUSE_ITEMS)) + " upstream shapes agree",
            "slice5 vocabulary and gate agree on both sides",
            "-D/-U flag legs agree with the oracle command line",
            "E2E multi-module and include legs REFUSED with via attribution",
            "Slice5ThCppCheck: all legs green",
        ):
            self.assertIn(marker, lines, "missing leg marker: " + marker)


class NativeOracleThCpp5(unittest.TestCase):
    """Positive (+): Slice 5 TH+CPP fixtures execute under the pinned 9.14 oracle.

    Declaration builders, a quoted declaration, cross-module
    environment queries, nested/cross-module typed splices, and a
    ``#define``-fed splice compile and run natively with byte-exact
    stdout, across an ``#ifdef``/``#if`` boundary the gate
    classifies. No mocks, no stubs: the real pinned GHC expands the
    real ``HsSyn`` splices after its own CPP.
    """

    def test_real_th_cpp_fixtures_compile_and_run_natively(self) -> None:
        ghc = _pinned_ghc()
        if ghc is None:
            self.skipTest("no pinned compiler available; native oracle deferred")
        with tempfile.TemporaryDirectory(prefix="pureth-slice5-oracle-") as tmp:
            work = Path(tmp)
            (work / "S5Gen.hs").write_text(S5_GEN_HS, encoding="utf-8")
            (work / "S5Data.hs").write_text(S5_DATA_HS, encoding="utf-8")
            (work / "S5Use.hs").write_text(S5_USE_HS, encoding="utf-8")
            (work / "Main.hs").write_text(S5_MAIN_HS, encoding="utf-8")
            binary = work / "th-cpp-oracle5"
            build = subprocess.run(
                [str(ghc), "--make", "-XCPP", "-XTemplateHaskell",
                 "-O1", "Main.hs", "-o", str(binary)],
                cwd=str(work), capture_output=True, text=True, timeout=600)
            self.assertEqual(build.returncode, 0,
                             "native TH+CPP build failed:\n" + build.stderr[-4000:])
            run = subprocess.run(
                [str(binary)], capture_output=True, text=True, timeout=120)
        self.assertEqual(run.returncode, 0,
                         "native TH+CPP run failed:\n" + run.stderr[-4000:])
        self.assertEqual(run.stdout.splitlines(), S5_ORACLE_EXPECTED,
                         "native TH+CPP output mismatch")


class FrontendExportThCpp5(unittest.TestCase):
    """Positive (+): the real frontend exports Slice 5 TH+CPP fixtures to JSTG.

    Runs the built ``ghc-jvm-frontend`` (the pinned-GHC oracle export)
    over the same native-oracle fixtures and asserts every module
    yields a ``.jstg.json`` document. Skips loudly when the frontend
    binary is absent (``make frontend`` provides it).
    """

    def test_frontend_exports_th_cpp_fixtures_to_jstg(self) -> None:
        ghc = _pinned_ghc()
        frontend = ROOT / ".build" / "frontend" / "bin" / "ghc-jvm-frontend"
        if ghc is None:
            self.skipTest("no pinned compiler available; frontend export deferred")
        if not frontend.is_file():
            self.skipTest("no frontend binary under .build; run make frontend first")
        try:
            libdir = subprocess.run(
                [str(ghc), "--print-libdir"],
                capture_output=True, text=True, timeout=60)
        except (OSError, subprocess.SubprocessError):
            self.skipTest("cannot probe pinned GHC libdir")
        if libdir.returncode != 0 or not libdir.stdout.strip():
            self.skipTest("cannot probe pinned GHC libdir")
        with tempfile.TemporaryDirectory(prefix="pureth-slice5-export-") as tmp:
            work = Path(tmp)
            (work / "S5Gen.hs").write_text(S5_GEN_HS, encoding="utf-8")
            (work / "S5Data.hs").write_text(S5_DATA_HS, encoding="utf-8")
            (work / "S5Use.hs").write_text(S5_USE_HS, encoding="utf-8")
            (work / "S5Main.hs").write_text(
                S5_MAIN_HS.replace("module Main where", "module S5Main where"),
                encoding="utf-8")
            out = work / "jstg"
            out.mkdir()
            export = subprocess.run(
                [str(frontend), "--ghc-libdir", libdir.stdout.strip(),
                 "--jstg-out", str(out), "-XCPP", "-XTemplateHaskell", "S5Main.hs"],
                cwd=str(work), capture_output=True, text=True, timeout=600)
            self.assertEqual(export.returncode, 0,
                             "frontend export failed:\n" + export.stderr[-4000:])
            for module in ("S5Gen", "S5Data", "S5Use", "S5Main"):
                self.assertTrue((out / (module + ".jstg.json")).is_file(),
                                "missing JSTG document for " + module)


class HookLint5(unittest.TestCase):
    def test_hook_files_are_lint_clean(self) -> None:
        import importlib.util as _ilu

        spec = _ilu.spec_from_file_location(
            "lint_ghc_quality_slice5", str(ROOT / "scripts/lint_ghc_quality.py"))
        assert spec is not None and spec.loader is not None
        mod = _ilu.module_from_spec(spec)
        spec.loader.exec_module(mod)
        # Seam-inclusive roots, like the Slice 4 lint leg: the
        # cross-file Note references resolve against the files that
        # define them, so only genuine Slice 5 findings can remain.
        findings, _ = mod.lint_roots([
            ROOT / "frontend/src/GhcJvm/Frontend/PhaseHooks.hs",
            ROOT / "jvm/compiler/src/ghcjvm/compiler/driver/DriverPhaseHooks.java",
            ROOT / "jvm/compiler/src/ghcjvm/compiler/driver/DriverPipeline.java",
            HS_HOOK,
            JAVA_HOOK,
        ])
        self.assertEqual(findings, [], "lint findings on the hook files: %r" % (findings,))


if __name__ == "__main__":
    unittest.main()


