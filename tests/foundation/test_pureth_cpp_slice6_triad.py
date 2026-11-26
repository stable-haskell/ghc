# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""INV-QUAL-007 triad for Slice 6: quasiquote directions, sandboxed
``qAddDependentFile`` / ``qAddTopDecls``, and header-``#define``
threading across dependent modules, against the pinned GHC 9.14 oracle.

Extends the ``-XCPP`` + ``-XTemplateHaskell`` gate (``pureThSpliceHook`` /
``PureThPhaseHook.evaluateSource``) from the Slice 5 file-local shapes to
the upstream ``testsuite/tests/th/`` dependency and quasiquote idioms the
in-tree pipeline must carry: a real ``QuasiQuoter`` used in expression
*and* pattern position (the upstream ``TH_quasiquote`` shape, with the
``quoteFile`` pairing of a file read with ``addDependentFile`` as the
threat model), ``qReify``-family queries, ``qAddDependentFile``,
``qAddTopDecls``, and multi-module ``#include`` + TH splice ordering.

The Hermetic split is load-bearing and stated up front:

* The real ``QuasiQuoter`` in the oracle fixtures (``S6QQ.qqUpper`` with
  distinct ``quoteExp`` / ``quotePat`` / ``quoteType`` / ``quoteDec``)
  runs natively. The hermetic gate conservatively allows only the
  blessed pure set (``sql``, ``regex``, ``uri``, ``fmt``); a custom
  quoter name still fails closed, because an unknown quoter may run
  arbitrary ``IO`` at compile time. The in-tree evaluator mirrors both
  directions for the blessed set (``expandQuasiQuoter`` /
  ``expandQuasiPat``).
* ``qAddTopDecls`` is pure declaration metadata and passes everywhere,
  exactly as the oracle shows: the added declarations join the module
  interface and are visible to *importing* modules (``extra6`` is
  exported from ``S6Use`` and used in ``Main``), never to later code
  in the *same* module (the oracle rejects same-module use with
  ``not in scope``; the negative leg below pins the gate side of the
  analogous confusion is unnecessary because the gate never sees
  scope, only effects).
* ``qAddDependentFile`` registers a build-graph edge without reading:
  an application to an in-sandbox relative literal passes; absolute,
  parent-escaping, empty, drive-qualified, and non-literal arguments
  fail closed under ``CatFileIO``. Raw file reads (``readFile`` and
  friends) always fail closed, in or out of the sandbox.

Regression: Slice 5 classified each file's own text only, so a header
that ``#define``d an impure macro fed to a splice in the including file
passed every gate while the oracle textually includes the header and
compiles the impurity. The exact reproducer below (``Top6.hs``
``#include``-ing ``m6bad.h`` with ``#define BAD6 runIO`` feeding
``$(BAD6 getLine)``) passed the Slice 5 unit verdict and now refuses:
the header-blind ``evaluateSource`` primitive still passes that text
(documented, by design -- it cannot see the header), while the
header-threaded verdict (``threadHeaderDefines`` +
``findImpurityWithEnvDefines`` / ``evaluateFileWithHeaders``) and the
real driver gate (``beforeFrontend`` over real files) refuse with
``CatRunIO``. A pure header changes no verdict, and reversed inclusion
order decides the threaded environment deterministically.

Positive (+): pure quasiquote shapes in both positions, sandboxed
dependency registrations, ``qAddTopDecls``, header-fed *pure* macros,
inactive branches, and cross-module ``qReifyInstances`` /
``qLocation`` / ``qLookupName`` / nested typed splices pass
deterministically on both sides with no subprocess, no socket, and no
``iserv``; the same shapes execute for real under the pinned 9.14
oracle (``S6_ORACLE_EXPECTED`` below, byte-exact); the real frontend
exports every fixture module to JSTG; and a header-fed pure-macro
program additionally runs on the JVM when installed pipeline resources
are present.

Negative (-): active-branch ``runIO`` / ``qRunIO``, out-of-sandbox and
non-literal ``qAddDependentFile``, ``readFile`` of an absolute path,
unknown quasiquoters, the header-fed impure macro (threaded verdict
and driver refusal), and the carry-over empty-splice / unclosed-quasi
refusals fail closed deterministically (Haskell ``Left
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

# (label, module name, source): pure Slice 6 shapes, all must pass the
# header-blind unit verdict on both sides. The header-fed pure macro
# row passes here because the macro name is unknown to the unit scan;
# the threaded legs below pin that the threaded verdict agrees.
PASS_ITEMS: list[tuple[str, str, str]] = [
    ("helper-free", "Helper",
     "module Helper where\nmkTwo :: Int\nmkTwo = 1 + 2\n"),
    ("qq-exp-sql", "QqExpSql",
     "module QqExpSql where\nval = [sql|select 1|]\n"),
    ("qq-exp-regex", "QqExpRegex",
     "module QqExpRegex where\nval = [regex|a+b|]\n"),
    ("qq-pat-fmt", "QqPatFmt",
     "module QqPatFmt where\nf [fmt|{x}|] = 1\nf _ = 0\n"),
    ("qq-pat-uri", "QqPatUri",
     "module QqPatUri where\ng [uri|https://x|] = True\ng _ = False\n"),
    ("quoteexp-word", "QuoteExpWord",
     "module QuoteExpWord where\nimport Language.Haskell.TH\n"
     "mk = quoteExp\nval = $(litE (integerL 1))\n"),
    ("quotepat-word", "QuotePatWord",
     "module QuotePatWord where\nimport Language.Haskell.TH\n"
     "mk = quotePat\nval = $(litE (integerL 1))\n"),
    ("topdecls-pure", "TopDeclsPure",
     "module TopDeclsPure where\nimport Language.Haskell.TH\n"
     "mk = qAddTopDecls []\nval = $(litE (integerL 3))\n"),
    ("dep-sandboxed", "DepSandboxed",
     "module DepSandboxed where\nimport Language.Haskell.TH\n"
     "setup = qAddDependentFile \"data/vals.txt\"\nval = $(litE (integerL 4))\n"),
    ("dep-sandboxed-nested", "DepNested",
     "module DepNested where\nimport Language.Haskell.TH\n"
     "setup = Q.qAddDependentFile \"a/b/c.h\"\nval = $(litE (integerL 4))\n"),
    ("cpp-header-pure", "HeaderPure",
     "{-# LANGUAGE CPP #-}\n{-# LANGUAGE TemplateHaskell #-}\n"
     "module HeaderPure where\nimport Language.Haskell.TH\n"
     "#include \"pure6.h\"\nval :: Int\nval = $(PURE6_LIT)\n"),
    ("cpp-inactive-ifdef", "InactiveIfdef6",
     "{-# LANGUAGE CPP #-}\n{-# LANGUAGE TemplateHaskell #-}\n"
     "module InactiveIfdef6 where\nimport Language.Haskell.TH\n"
     "#ifdef NEVER_DEFINED_S6\nbad = $(runIO getLine)\n#endif\n"
     "good :: Int\ngood = $(litE (integerL 41))\n"),
    ("cpp-macro-splice", "MacroSplice6",
     "{-# LANGUAGE CPP #-}\n{-# LANGUAGE TemplateHaskell #-}\n"
     "module MacroSplice6 where\nimport Language.Haskell.TH\n"
     "#define GEN6 litE (integerL 41)\nval :: Int\nval = $(GEN6)\n"),
    ("reify-instances-q", "ReifyQInst6",
     "module ReifyQInst6 where\nnInst = $(do ds <- qReifyInstances ''Show [ConT ''Int]\n"
     " return (LitE (IntegerL 1)))\n"),
    ("nested-typed-splice", "NestSplice6",
     "module NestSplice6 where\nx = $$(f $$(g 1))\n"),
    ("boundary-qrunio", "BoundaryQRun6",
     "module BoundaryQRun6 where\nx = $(myqRunIO 1)\n"),
    ("boundary-runio-suffix", "BoundaryRunSfx6",
     "module BoundaryRunSfx6 where\nx = $(runIOU 1)\n"),
]

# (label, module name, source, banned token, category): impure or
# out-of-sandbox shapes, all refused at the header-blind unit level.
# The header-fed impure macro is NOT here (it passes header-blind by
# design); the regression legs pin its threaded and driver refusals.
REFUSE_ITEMS: list[tuple[str, str, str, str, str]] = [
    ("bad-runio", "BadRunIO6",
     "module BadRunIO6 where\nx = $(runIO getLine)\n",
     "runIO", "CatRunIO"),
    ("bad-qrunio", "BadQRunIO6",
     "module BadQRunIO6 where\nx = $(qRunIO getLine)\n",
     "qRunIO", "CatRunIO"),
    ("bad-dep-absolute", "BadDepAbs",
     "module BadDepAbs where\nimport Language.Haskell.TH\n"
     "setup = qAddDependentFile \"/etc/passwd\"\nval = $(litE (integerL 1))\n",
     "qAddDependentFile", "CatFileIO"),
    ("bad-dep-parent", "BadDepParent",
     "module BadDepParent where\nimport Language.Haskell.TH\n"
     "setup = qAddDependentFile \"../escape.txt\"\nval = $(litE (integerL 1))\n",
     "qAddDependentFile", "CatFileIO"),
    ("bad-dep-empty", "BadDepEmpty",
     "module BadDepEmpty where\nimport Language.Haskell.TH\n"
     "setup = qAddDependentFile \"\"\nval = $(litE (integerL 1))\n",
     "qAddDependentFile", "CatFileIO"),
    ("bad-dep-nonlit", "BadDepNonLit",
     "module BadDepNonLit where\nimport Language.Haskell.TH\n"
     "setup = qAddDependentFile depFile\nval = $(litE (integerL 1))\n",
     "qAddDependentFile", "CatFileIO"),
    ("bad-readfile-abs", "BadReadAbs",
     "module BadReadAbs where\ncontent = $(readFile \"/etc/passwd\")\n",
     "readFile", "CatFileIO"),
    ("bad-unknown-qq", "BadUnknownQq",
     "module BadUnknownQq where\nq = [evil|select 1|]\n",
     "quasiquoter evil", "CatRunIO"),
    ("bad-empty-splice", "BadEmpty6",
     "module BadEmpty6 where\nx = $( )\n",
     "empty splice", "CatRunIO"),
    ("bad-unclosed-qq", "BadUnclosed6",
     "module BadUnclosed6 where\nq = [sql|select 1\n",
     "unclosed quasiquoter", "CatRunIO"),
]

EXPECTED_VERDICTS = (
    [("VERDICT " + label + " PASS") for label, _, _ in PASS_ITEMS]
    + [("VERDICT " + label + " REFUSE") for label, _, _, _, _ in REFUSE_ITEMS]
)

MARKER_FREE_LABELS = ("helper-free",)

# The header-fed impure macro: the exact Slice 5 gap reproducer.
# ``Top6.hs`` text alone is header-blind pure (``BAD6`` is an unknown
# identifier); threaded with ``M6BAD_H`` it expands to ``runIO`` and
# must refuse. ``M6PURE_H`` proves a pure header changes no verdict.
TOP6_HS = """{-# LANGUAGE CPP #-}
{-# LANGUAGE TemplateHaskell #-}
module Top6 where
import Language.Haskell.TH
#include "m6bad.h"
val6 = $(BAD6 getLine)
"""

M6BAD_H = "#define BAD6 runIO\n"

M6PURE_H = "#define PURE6_LIT litE (integerL 6)\n"

TOP6_PURE_HS = """{-# LANGUAGE CPP #-}
{-# LANGUAGE TemplateHaskell #-}
module Top6Pure where
import Language.Haskell.TH
#include "m6pure.h"
val6pure = $(PURE6_LIT)
"""

# Real TH+CPP fixtures executed by the pinned 9.14 oracle (native leg)
# and exported by the real frontend. S6QQ is a genuine QuasiQuoter
# with all four directions (the upstream TH_quasiquote shape):
# quoteExp upper-cases, quotePat matches the literal body. S6Gen
# provides the declaration builders, the environment queries, and
# addExtra, which pairs qAddDependentFile (the upstream quoteFile
# threat model: a dependency edge with no read) with qAddTopDecls;
# the added extra6 is exported for importing modules (same-module use
# is rejected by the oracle itself -- verified during fixture
# development). S6Data carries everything across an #ifdef/#if
# boundary plus an #include-fed macro (FED6); S6Use splices across
# the module boundary, including quasiquotes in both positions.
S6_QQ_HS = """{-# LANGUAGE TemplateHaskell #-}
module S6QQ (qqUpper, qqFortyTwo) where
import Data.Char (toUpper)
import Language.Haskell.TH
import Language.Haskell.TH.Quote
qqUpper :: QuasiQuoter
qqUpper = QuasiQuoter
  { quoteExp = litE . stringL . map toUpper
  , quotePat = return . LitP . StringL
  , quoteType = \\_ -> fail "qqUpper has no type quotes"
  , quoteDec = \\_ -> return []
  }
qqFortyTwo :: Code Q Int
qqFortyTwo = [|| 21 * 2 ||]
"""

S6_GEN_HS = """{-# LANGUAGE TemplateHaskell #-}
module S6Gen (Empty6, genAnswer, genColor, countEmpty, locBaseExp, lookupAnswer, quoteDecs, addExtra, qqFortyTwo) where
import Language.Haskell.TH
import Language.Haskell.TH.Syntax (Quasi(..))
import System.FilePath (takeFileName)
import S6QQ (qqFortyTwo)
class Empty6 a
genAnswer :: Q Exp
genAnswer = litE (integerL 41)
genColor :: Q [Dec]
genColor = sequence
  [ dataD (cxt []) (mkName "Color6") [] Nothing
      [normalC (mkName "Red6") [], normalC (mkName "Blue6") []]
      [derivClause Nothing [conT ''Show, conT ''Eq]]
  , instanceD (cxt []) (appT (conT ''Empty6) (conT ''Int)) []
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
  mn <- qLookupName False "answer6val"
  case mn of
    Just n -> return (VarE n)
    Nothing -> fail "lookupAnswer: answer6val not in scope"
quoteDecs :: Q [Dec]
quoteDecs = [d| quotedFn :: Int; quotedFn = 6 |]
addExtra :: Q [Dec]
addExtra = do
  qAddDependentFile "data/vals.txt"
  extra <- [d| extra6 :: Int; extra6 = 6 |]
  qAddTopDecls extra
  return []
"""

S6_DEFS_H = "#define FED6 litE (integerL 40)\n#define PURE6_LIT litE (integerL 6)\n"

S6_DATA_HS = """{-# LANGUAGE CPP #-}
{-# LANGUAGE TemplateHaskell #-}
module S6Data where
import Language.Haskell.TH
import S6Gen
#include "s6defs.h"
#ifdef NEVER_DEFINED_S6
badInactive = $(runIO getLine)
#endif
#if 0
deadBranch = $(runIO getLine)
#else
liveBranch :: Int
liveBranch = $(FED6)
#endif
$(genColor)
$(quoteDecs)
answer6val :: Int
answer6val = 40
"""

S6_USE_HS = """{-# LANGUAGE CPP #-}
{-# LANGUAGE QuasiQuotes #-}
{-# LANGUAGE TemplateHaskell #-}
module S6Use (nEmpty6, locBase6, answer6, typedNest6, qqVal6, macroFed6, upper6, isHello6, extra6) where
import Language.Haskell.TH
import S6Gen
import S6QQ (qqUpper)
import S6Data (answer6val)
#define DOUBLE6 litE (integerL 2)
nEmpty6 :: Int
nEmpty6 = $(countEmpty ''Empty6)
locBase6 :: String
locBase6 = $(locBaseExp)
answer6 :: Int
answer6 = $(lookupAnswer)
typedNest6 :: Int
typedNest6 = $$( [|| 1 + 2 ||] )
qqVal6 :: Int
qqVal6 = $$(qqFortyTwo)
macroFed6 :: Int
macroFed6 = $(DOUBLE6)
upper6 :: String
upper6 = [qqUpper|hello|]
isHello6 :: String -> Bool
isHello6 [qqUpper|HELLO|] = True
isHello6 _ = False
$(addExtra)
"""

S6_MAIN_HS = """module Main where
import S6Data (Color6(..), liveBranch, answer6val, quotedFn)
import S6Use (nEmpty6, locBase6, answer6, typedNest6, qqVal6, macroFed6, upper6, isHello6, extra6)
main :: IO ()
main = do
  print nEmpty6
  putStrLn locBase6
  print answer6
  print typedNest6
  print qqVal6
  print macroFed6
  print liveBranch
  print upper6
  print (isHello6 "HELLO")
  print (isHello6 "other")
  print (extra6 + 1)
  print (Red6 == Red6)
  print quotedFn
"""

S6_VALS_TXT = "7\n"

S6_ORACLE_EXPECTED = ["1", "S6Use.hs", "40", "3", "42", "2", "40",
                      '"HELLO"', "True", "False", "7", "True", "6"]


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
        "-- Discriminator for Slice 6, generated into scratch; never committed.",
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
    # The header-fed regression pair, embedded for the threaded legs.
    lines.append("top_bad :: String")
    lines.append("top_bad = " + '"' + _hs_escape(TOP6_HS) + '"')
    lines.append("header_bad :: String")
    lines.append("header_bad = " + '"' + _hs_escape(M6BAD_H) + '"')
    lines.append("header_pure :: String")
    lines.append("header_pure = " + '"' + _hs_escape(M6PURE_H) + '"')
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
        "  check \"directives seen\" (hasCppDirectives src_cpp_header_pure)",
        "  check \"plain has no directives\" (not (hasCppDirectives src_helper_free))",
        "  check \"imports parsed\"",
        "    (importedModules \"module A where\\nimport qualified Data.Map as M\\nimport B.C\\n-- import Commented\\n\" == [\"Data.Map\", \"B.C\"])",
        "  check \"includes parsed\"",
        "    (includedFiles \"#include \\\"leaf.h\\\"\\n#include <sys.h>\\n\"",
        "      == [\"leaf.h\", \"sys.h\"])",
        "  check \"quasi directions named\"",
        "    (pureQuasiDirections == [\"quoteExp\", \"quotePat\"])",
        "  check \"top decls named\" (pureTopDecls == [\"qAddTopDecls\"])",
        "  check \"sandbox table\"",
        "    (map isSandboxedDepPath",
        "      [\"data/vals.txt\", \"a/b/c.h\", \"./x.txt\",",
        "       \"/etc/passwd\", \"../evil.txt\", \"a/../b.txt\", \"\", \"C:evil.txt\"]",
        "      == [True, True, True, False, False, False, False, False])",
        "  check \"strip blanks sandboxed\"",
        "    (stripSandboxedDeps \"qAddDependentFile \\\"a.txt\\\"\"",
        "      == replicate 25 ' ')",
        "  check \"strip keeps absolute\"",
        "    (stripSandboxedDeps \"qAddDependentFile \\\"/x\\\"\"",
        "      == \"qAddDependentFile \\\"/x\\\"\")",
        "  check \"strip keeps identifier prefix\"",
        "    (stripSandboxedDeps \"myqAddDependentFile \\\"a\\\"\"",
        "      == \"myqAddDependentFile \\\"a\\\"\")",
        "  check \"header-blind unit passes (regression: Slice 5 gap)\"",
        "    (findImpurityWithDefines [] top_bad == Nothing)",
        "  check \"threaded header defines name the macro\"",
        "    (threadHeaderDefines [] [header_bad] == [(\"BAD6\", Just \"runIO\")])",
        "  check \"threaded verdict refuses the macro-fed splice\"",
        "    (case findImpurityWithEnvDefines (threadHeaderDefines [] [header_bad]) top_bad of",
        "      Just hit -> hitCategory hit == \"CatRunIO\" && hitSymbol hit == \"runIO\"",
        "      Nothing -> False)",
        "  check \"threaded verdict deterministic\"",
        "    (findImpurityWithEnvDefines (threadHeaderDefines [] [header_bad]) top_bad",
        "      == findImpurityWithEnvDefines (threadHeaderDefines [] [header_bad]) top_bad)",
        "  check \"pure header threads to nothing impure\"",
        "    (findImpurityWithEnvDefines (threadHeaderDefines [] [header_pure]) top_bad",
        "      == Nothing)",
        "  check \"inclusion order decides the environment\"",
        "    (let hA = \"#define A6 1\\n\"",
        "         hB = \"#ifdef A6\\n#define B6 runIO\\n#else\\n#define B6 litE (integerL 1)\\n#endif\\n\"",
        "         topB = \"module M where\\nv = $(B6 getLine)\\n\"",
        "     in findImpurityWithEnvDefines (threadHeaderDefines [] [hA, hB]) topB /= Nothing",
        "       && findImpurityWithEnvDefines (threadHeaderDefines [] [hB, hA]) topB == Nothing)",
        "  putStrLn \"regression: header-fed impure macros refuse once threaded\"",
    ]
    for label, mod, _src in PASS_ITEMS:
        if label in MARKER_FREE_LABELS:
            lines.append("  expectFree \"" + label + "\" \"" + mod
                         + "\" src_" + _hs_id(label))
        else:
            lines.append("  expectPure \"" + label + "\" \"" + mod
                         + "\" src_" + _hs_id(label))
    lines.append("  putStrLn \"positive: Slice 6 quasiquote/dependency shapes pass deterministically\"")
    for label, mod, _src, tok, cat in REFUSE_ITEMS:
        lines.append("  expectRefused \"" + label + "\" \"" + mod + "\" \""
                     + _hs_escape(tok) + "\" \"" + cat + "\" src_" + _hs_id(label))
    lines.append("  putStrLn \"negative: sandboxed escapes and impure shapes refuse fail-closed\"")
    lines.append("  putStrLn \"Slice6SpliceCheck: all legs green\"")
    return "\n".join(lines) + "\n"


def _verdicts_of(output: str) -> list[str]:
    return [line for line in output.splitlines() if line.startswith("VERDICT ")]


class HaskellSlice6Gate(unittest.TestCase):
    def test_hook_module_compiles_clean_under_strict_flags(self) -> None:
        """Regression: the Slice 6 hook stays warning-clean under the strict set."""
        ghc = _pinned_ghc()
        if ghc is None:
            self.skipTest("no pinned compiler available; hook compile deferred")
        self.assertTrue(HS_HOOK.is_file(), "hook module missing")
        with tempfile.TemporaryDirectory(prefix="pureth-slice6-obj-") as tmp:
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
        with tempfile.TemporaryDirectory(prefix="pureth-slice6-check-") as tmp:
            check_src = Path(tmp) / "Slice6SpliceCheck.hs"
            check_src.write_text(_hs_check_program(), encoding="utf-8")
            binary = Path(tmp) / "slice6-splice-check"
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
            "regression: header-fed impure macros refuse once threaded",
            "positive: Slice 6 quasiquote/dependency shapes pass deterministically",
            "negative: sandboxed escapes and impure shapes refuse fail-closed",
            "Slice6SpliceCheck: all legs green",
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
    top6 = _java_escape(TOP6_HS)
    top6pure = _java_escape(TOP6_PURE_HS)
    bad6 = _java_escape(M6BAD_H)
    pure6 = _java_escape(M6PURE_H)
    return """// SPDX-License-Identifier: Apache-2.0
// Discriminator for Slice 6, generated into scratch; never committed.
package ghcjvm.compiler.driver;

import ghcjvm.compiler.SourceDriver;
import java.nio.charset.StandardCharsets;
import java.nio.file.Files;
import java.nio.file.Path;
import java.time.Duration;
import java.util.List;
import java.util.Objects;
import java.util.Optional;

/** Upstream quasiquote/dependency corpus check for {@link PureThPhaseHook}, Slice 6 shapes. */
public final class Slice6ThCppCheck {
  private Slice6ThCppCheck() {}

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
    slice6Extras();
    threadedDriverLegs(Path.of(args[0]));
    fullPipeline(Path.of(args[0]));
    System.out.println("Slice6ThCppCheck: all legs green");
  }

  private static void slice6Extras() {
    assertTrue(PureThPhaseHook.pureQuasiDirectionsForCheck().equals(
        List.of("quoteExp", "quotePat")),
        "quasi directions named");
    assertTrue(PureThPhaseHook.pureTopDeclsForCheck().equals(
        List.of("qAddTopDecls")),
        "top decls named");
    assertTrue(PureThPhaseHook.isSandboxedDepPath("data/vals.txt"),
        "relative dep sandboxed");
    assertTrue(PureThPhaseHook.isSandboxedDepPath("a/b/c.h"),
        "nested dep sandboxed");
    assertTrue(!PureThPhaseHook.isSandboxedDepPath("/etc/passwd"),
        "absolute dep escapes");
    assertTrue(!PureThPhaseHook.isSandboxedDepPath("../escape.txt"),
        "parent dep escapes");
    assertTrue(!PureThPhaseHook.isSandboxedDepPath("a/../b.txt"),
        "inner parent dep escapes");
    assertTrue(!PureThPhaseHook.isSandboxedDepPath(""),
        "empty dep escapes");
    assertTrue(!PureThPhaseHook.isSandboxedDepPath("C:evil.txt"),
        "drive dep escapes");
    StringBuilder blanks = new StringBuilder();
    for (int i = 0; i < 25; i++) {
      blanks.append(' ');
    }
    assertTrue(PureThPhaseHook.stripSandboxedDeps(
        "qAddDependentFile \\"a.txt\\"").equals(blanks.toString()),
        "strip blanks sandboxed");
    assertTrue(PureThPhaseHook.stripSandboxedDeps(
        "qAddDependentFile \\"/x\\"").equals("qAddDependentFile \\"/x\\""),
        "strip keeps absolute");
    assertTrue(PureThPhaseHook.stripSandboxedDeps(
        "myqAddDependentFile \\"a\\"").equals("myqAddDependentFile \\"a\\""),
        "strip keeps identifier prefix");
    assertTrue(PureThPhaseHook.cppDirectiveWordsForCheck().contains("include"),
        "directive vocabulary covers include");
    PureThPhaseHook.CppDefineEnv empty = new PureThPhaseHook.CppDefineEnv();
    PureThPhaseHook.CppDefineEnv badEnv =
        PureThPhaseHook.headerDefinesOf(empty, "#define BAD6 runIO\\n");
    assertTrue(badEnv.isDefined("BAD6"), "threaded macro defined");
    assertTrue(PureThPhaseHook.evaluateSourceWithEnv(
        "M", "module M where\\nv = $(BAD6 getLine)\\n", badEnv, "").isPresent(),
        "threaded macro-fed splice refuses");
    assertTrue(PureThPhaseHook.evaluateSourceWithEnv(
        "M", "module M where\\nv = $(BAD6 getLine)\\n", empty, "").isEmpty(),
        "header-blind unit passes (regression: Slice 5 gap)");
    PureThPhaseHook.CppDefineEnv pureEnv =
        PureThPhaseHook.headerDefinesOf(empty, \"""" + pure6 + """\");
    assertTrue(PureThPhaseHook.evaluateSourceWithEnv(
        "M", "module M where\\nv = $(BAD6 getLine)\\n", pureEnv, "").isEmpty(),
        "pure header threads to nothing impure");
    String hA = "#define A6 1\\n";
    String hB = "#ifdef A6\\n#define B6 runIO\\n#else\\n#define B6 litE (integerL 1)\\n#endif\\n";
    String topB = "module M where\\nv = $(B6 getLine)\\n";
    PureThPhaseHook.CppDefineEnv envAB = PureThPhaseHook.headerDefinesOf(
        PureThPhaseHook.headerDefinesOf(empty, hA), hB);
    assertTrue(PureThPhaseHook.evaluateSourceWithEnv("M", topB, envAB, "").isPresent(),
        "ordered threading refuses the macro-fed splice");
    PureThPhaseHook.CppDefineEnv envBA = PureThPhaseHook.headerDefinesOf(
        PureThPhaseHook.headerDefinesOf(empty, hB), hA);
    assertTrue(PureThPhaseHook.evaluateSourceWithEnv("M", topB, envBA, "").isEmpty(),
        "reversed inclusion order decides the environment");
    PureThPhaseHook.CppDefineEnv threadedEmpty =
        PureThPhaseHook.threadHeaderDefines(empty, Path.of("."), topB, List.of());
    assertTrue(threadedEmpty != null, "threading total on header-free units");
    System.out.println("slice6 vocabulary, sandbox, and threading agree on both sides");
  }

  private static void threadedDriverLegs(Path scratch) throws Exception {
    Path dir = scratch.resolve("threaded");
    Files.createDirectories(dir);
    String topBad = \"""" + top6 + """\";
    String topPure = \"""" + top6pure + """\";
    assertTrue(PureThPhaseHook.evaluateSource("Top6", topBad).isEmpty(),
        "header-blind primitive passes the macro-fed top (documents the Slice 5 gap)");
    Files.write(dir.resolve("m6bad.h"),
        \"""" + bad6 + """\".getBytes(StandardCharsets.UTF_8));
    Files.write(dir.resolve("Top6.hs"), topBad.getBytes(StandardCharsets.UTF_8));
    SourceDriver.Request bad = new SourceDriver.Request(
        "Top6.hs",
        dir.toAbsolutePath(),
        dir.resolve("bad-out.jar").toAbsolutePath(),
        "-O1",
        Duration.ofSeconds(60),
        false,
        false,
        false,
        false,
        false,
        List.of("-XCPP"));
    SourceDriver.Result refused =
        DriverPipeline.run(bad, PureThPhaseHook.hooks());
    assertEquals(SourceDriver.Status.REFUSED, refused.status(),
        "header-fed impure macro REFUSED");
    assertEquals(3, refused.exitCode(), "refusal exit");
    assertTrue(refused.message().contains("[beforeFrontend]"), "stage named");
    assertTrue(refused.message().contains("Top6"), "module named");
    assertTrue(refused.message().contains("CatRunIO"), "category named");
    assertTrue(refused.message().contains("runIO"), "macro expansion judged");
    assertTrue(refused.message().contains("no iserv"), "hermetic named");
    assertTrue(!refused.message().contains("(via "), "direct attribution, no via");
    assertTrue(Files.notExists(dir.resolve("bad-out.jar")), "no artifact");
    Files.write(dir.resolve("m6bad2.h"),
        "#define BAD2 runIO\\n".getBytes(StandardCharsets.UTF_8));
    Files.write(dir.resolve("Helper6.hs"),
        ("module Helper6 where\\nimport Language.Haskell.TH\\n"
            + "#include \\"m6bad2.h\\"\\nval6h = $(BAD2 getLine)\\n")
            .getBytes(StandardCharsets.UTF_8));
    Files.write(dir.resolve("Top6b.hs"),
        ("module Top6b where\\nimport Helper6\\nval6b = 1\\n")
            .getBytes(StandardCharsets.UTF_8));
    SourceDriver.Request via = new SourceDriver.Request(
        "Top6b.hs",
        dir.toAbsolutePath(),
        dir.resolve("via-out.jar").toAbsolutePath(),
        "-O1",
        Duration.ofSeconds(60),
        false,
        false,
        false,
        false,
        false,
        List.of("-XCPP", "-XTemplateHaskell"));
    SourceDriver.Result viaRefused =
        DriverPipeline.run(via, PureThPhaseHook.hooks());
    assertEquals(SourceDriver.Status.REFUSED, viaRefused.status(),
        "helper header-fed impurity REFUSED");
    assertTrue(viaRefused.message().contains("via Top6b"), "via attribution");
    assertTrue(viaRefused.message().contains("CatRunIO"), "category named");
    Files.write(dir.resolve("m6pure.h"),
        \"""" + pure6 + """\".getBytes(StandardCharsets.UTF_8));
    Files.write(dir.resolve("Top6c.hs"), topPure.getBytes(StandardCharsets.UTF_8));
    SourceDriver.Request pure = new SourceDriver.Request(
        "Top6c.hs",
        dir.toAbsolutePath(),
        dir.resolve("pure-out.jar").toAbsolutePath(),
        "-O1",
        Duration.ofSeconds(60),
        false,
        false,
        false,
        false,
        false,
        List.of("-XCPP"));
    assertTrue(
        DriverPipeline.checkHook("beforeFrontend",
            () -> PureThPhaseHook.hooks().beforeFrontend(
                new DriverPhaseHooks.FrontendStageContext(pure))).isEmpty(),
        "pure header passes the threaded gate");
    System.out.println("E2E header threading REFUSED with direct and via attribution");
  }

  private static void fullPipeline(Path scratch) throws Exception {
    try {
      Resources.discover();
    } catch (Exception e) {
      System.out.println("FULL PIPELINE SKIPPED: " + e.getMessage());
      return;
    }
    Path dir = scratch.resolve("jvm-header-macro");
    Files.createDirectories(dir);
    Files.write(dir.resolve("defs6.h"),
        "#define ANSWER6P litE (integerL 41)\\n".getBytes(StandardCharsets.UTF_8));
    String prog = "{-# LANGUAGE CPP #-}\\n"
        + "{-# LANGUAGE TemplateHaskell #-}\\n"
        + "module Main where\\n"
        + "import Language.Haskell.TH\\n"
        + "#include \\"defs6.h\\"\\n"
        + "two :: Int\\n"
        + "two = $(ANSWER6P)\\n"
        + "main :: IO ()\\n"
        + "main = print (two + 1)\\n";
    Files.write(dir.resolve("Main.hs"), prog.getBytes(StandardCharsets.UTF_8));
    Path out = dir.resolve("header-macro-out.jar");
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
    System.out.println("FULL PIPELINE HEADER MACRO ON JVM: 42");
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


class JavaSlice6Gate(unittest.TestCase):
    def test_hook_source_is_hermetic_and_additive(self) -> None:
        """The Slice 6 gate never spawns processes or sockets and stays opt-in."""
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
                      "pureEnvQueries", "pureQuasiDirections", "pureTopDecls",
                      "isSandboxedDepPath", "stripSandboxedDeps",
                      "headerDefinesOf", "threadHeaderDefines",
                      "evaluateFileWithHeaders", "cppDirectiveWordsForCheck",
                      "MAX_SIBLING_FILES", "MAX_THREADED_HEADERS", "via ",
                      "qRunIO", "qAddDependentFile", "qAddTopDecls",
                      "quoteExp", "quotePat", "no iserv"):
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
        # Slice 6 cross-reference: the Java mirror points at the Note
        # that defines the quasiquote/header shapes in the Haskell
        # hook.
        self.assertIn("See Note [PureTH Slice 6 quasiquote directions and\n * header defines]",
                      hook,
                      "Java mirror must reference the Slice 6 Note")
        self.assertIn("Note [PureTH Slice 6 quasiquote directions and header defines]",
                      HS_HOOK.read_text(encoding="utf-8"),
                      "Haskell hook must define the Slice 6 Note")

    def test_check_runs_green(self) -> None:
        """Live run of the Slice 6 discriminator; skips loudly without JDK 25."""
        jdk = _java_home()
        if jdk is None:
            self.skipTest("no JDK 25 on PATH: Java hook run deferred to a JDK gate")
        javac = str(jdk / "bin" / "javac")
        java = str(jdk / "bin" / "java")
        classpath = ":".join([str(ROOT / ".build" / d) for d in
                              ("jvm/rts", "jvm/compiler", "jvm/validator")])
        with tempfile.TemporaryDirectory(prefix="pureth-slice6-classes-") as tmp:
            main_out = Path(tmp) / "main"
            test_out = Path(tmp) / "test"
            main_out.mkdir()
            test_out.mkdir()
            harness = Path(tmp) / "Slice6ThCppCheck.java"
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
                             "hook compile failed:\\n" + compile_main.stderr[-4000:])
            compile_test = subprocess.run(
                [javac, "--release", "25", "-Xlint:all", "-Werror",
                 "-cp", str(main_out) + ":" + classpath,
                 "-d", str(test_out), str(harness)],
                capture_output=True, text=True, timeout=300)
            self.assertEqual(compile_test.returncode, 0,
                             "check compile failed:\\n" + compile_test.stderr[-4000:])
            scratch = Path(tmp) / "e2e"
            scratch.mkdir()
            run = subprocess.run(
                [java, "-Xmx1g",
                 "-cp", str(test_out) + ":" + str(main_out) + ":" + classpath,
                 "ghcjvm.compiler.driver.Slice6ThCppCheck", str(scratch)],
                capture_output=True, text=True, timeout=1200)
        self.assertEqual(run.returncode, 0,
                         "Java check failed:\\n" + run.stderr[-4000:])
        self.assertEqual(_verdicts_of(run.stdout), EXPECTED_VERDICTS,
                         "Java VERDICT sequence mismatch:\\n" + run.stdout[-4000:])
        lines = run.stdout.splitlines()
        for marker in (
            "corpus: " + str(len(PASS_ITEMS) + len(REFUSE_ITEMS)) + " upstream shapes agree",
            "slice6 vocabulary, sandbox, and threading agree on both sides",
            "E2E header threading REFUSED with direct and via attribution",
            "Slice6ThCppCheck: all legs green",
        ):
            self.assertIn(marker, lines, "missing leg marker: " + marker)


class NativeOracleThCpp6(unittest.TestCase):
    """Positive (+): Slice 6 quasiquote/dependency fixtures run natively.

    A genuine four-direction ``QuasiQuoter`` (expression *and* pattern
    positions), ``qReifyInstances`` / ``qLocation`` / ``qLookupName``,
    ``qAddDependentFile`` + ``qAddTopDecls`` (exported for importing
    modules, as the oracle requires), nested/cross-module typed
    splices, and ``#define``- plus ``#include``-fed splices compile and
    run natively with byte-exact stdout, across ``#ifdef`` / ``#if``
    boundaries the gate classifies. No mocks, no stubs: the real
    pinned GHC expands the real ``HsSyn`` splices after its own CPP.
    """

    def test_real_th_cpp_fixtures_compile_and_run_natively(self) -> None:
        ghc = _pinned_ghc()
        if ghc is None:
            self.skipTest("no pinned compiler available; native oracle deferred")
        with tempfile.TemporaryDirectory(prefix="pureth-slice6-oracle-") as tmp:
            work = Path(tmp)
            (work / "S6QQ.hs").write_text(S6_QQ_HS, encoding="utf-8")
            (work / "S6Gen.hs").write_text(S6_GEN_HS, encoding="utf-8")
            (work / "s6defs.h").write_text(S6_DEFS_H, encoding="utf-8")
            (work / "S6Data.hs").write_text(S6_DATA_HS, encoding="utf-8")
            (work / "S6Use.hs").write_text(S6_USE_HS, encoding="utf-8")
            (work / "Main.hs").write_text(S6_MAIN_HS, encoding="utf-8")
            (work / "data").mkdir()
            (work / "data" / "vals.txt").write_text(S6_VALS_TXT, encoding="utf-8")
            binary = work / "th-cpp-oracle6"
            build = subprocess.run(
                [str(ghc), "--make", "-XCPP", "-XQuasiQuotes", "-XTemplateHaskell",
                 "-O1", "Main.hs", "-o", str(binary)],
                cwd=str(work), capture_output=True, text=True, timeout=600)
            self.assertEqual(build.returncode, 0,
                             "native TH+CPP build failed:\n" + build.stderr[-4000:])
            run = subprocess.run(
                [str(binary)], capture_output=True, text=True, timeout=120)
        self.assertEqual(run.returncode, 0,
                         "native TH+CPP run failed:\n" + run.stderr[-4000:])
        self.assertEqual(run.stdout.splitlines(), S6_ORACLE_EXPECTED,
                         "native TH+CPP output mismatch")


class FrontendExportThCpp6(unittest.TestCase):
    """Positive (+): the real frontend exports Slice 6 fixtures to JSTG.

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
        with tempfile.TemporaryDirectory(prefix="pureth-slice6-export-") as tmp:
            work = Path(tmp)
            (work / "S6QQ.hs").write_text(S6_QQ_HS, encoding="utf-8")
            (work / "S6Gen.hs").write_text(S6_GEN_HS, encoding="utf-8")
            (work / "s6defs.h").write_text(S6_DEFS_H, encoding="utf-8")
            (work / "S6Data.hs").write_text(S6_DATA_HS, encoding="utf-8")
            (work / "S6Use.hs").write_text(S6_USE_HS, encoding="utf-8")
            (work / "S6Main.hs").write_text(
                S6_MAIN_HS.replace("module Main where", "module S6Main where"),
                encoding="utf-8")
            (work / "data").mkdir()
            (work / "data" / "vals.txt").write_text(S6_VALS_TXT, encoding="utf-8")
            out = work / "jstg"
            out.mkdir()
            export = subprocess.run(
                [str(frontend), "--ghc-libdir", libdir.stdout.strip(),
                 "--jstg-out", str(out), "-XCPP", "-XQuasiQuotes",
                 "-XTemplateHaskell", "S6Main.hs"],
                cwd=str(work), capture_output=True, text=True, timeout=600)
            self.assertEqual(export.returncode, 0,
                             "frontend export failed:\n" + export.stderr[-4000:])
            for module in ("S6QQ", "S6Gen", "S6Data", "S6Use", "S6Main"):
                self.assertTrue((out / (module + ".jstg.json")).is_file(),
                                "missing JSTG document for " + module)


class HookLint6(unittest.TestCase):
    def test_hook_files_are_lint_clean(self) -> None:
        import importlib.util as _ilu

        spec = _ilu.spec_from_file_location(
            "lint_ghc_quality_slice6", str(ROOT / "scripts/lint_ghc_quality.py"))
        assert spec is not None and spec.loader is not None
        mod = _ilu.module_from_spec(spec)
        spec.loader.exec_module(mod)
        # Seam-inclusive roots, like the Slice 5 lint leg: the
        # cross-file Note references resolve against the files that
        # define them, so only genuine Slice 6 findings can remain.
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
