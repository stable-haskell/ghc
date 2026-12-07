# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""INV-QUAL-007 triad for w187-11: unified hadrian driver hardening (Goal 0037).

The in-tree driver phase pipeline (``UnifiedMstgPhasePipe``),
its target-bound entry point (``UnifiedMstgDriverMain``), and the
``StgToMstg`` Template Haskell hook (``StgToMstgThHook``) close three
fail-closed gaps:

* the ``--pure-th=expand`` path ran the file-backed splice cache (and
  quotation expansion) with no impurity gate, so a poisoned
  ``--pure-th-cas-dir`` entry could launder an effectful splice;
  the gate now runs before any cache is consulted;
* the hook's in-process splice cache was keyed by
  ``(splice_H_sem, env_H_sem)`` only, so an entry cached under one
  target triple was silently reused under another (stale TH stub);
  lookup is now target-validated and a foreign-target entry
  deterministically misses and re-evaluates;
* ``parsePipeArgs`` accepted empty option operands (``--mstg-out=``,
  ``-o ""``, ``-x ""``), recording corrupt phase options that only
  failed later at filesystem time; they now fail closed at parse time.

Regression: before this slice ``--mstg-out=`` parsed to
``poMstgOut == Just ""``, a cross-target hook run reused the first
target's cached splice value with zero re-evaluation, and the expand
path consulted the cache before (i.e. without) the impurity gate;
after the slice the empty operand is refused, the second target
re-evaluates (``evals`` grows, ``hits`` stays ``0``), and the gate
runs first. ``UnifiedMstgDriverMain`` also failed to compile at all
(bare ``foldl'`` with no binding import); every ``foldl'`` site now
uses ``import qualified Data.List (foldl')`` + ``Data.List.foldl'``
so GHC 9.8.4 and 9.14 both compile ``-Werror`` clean.

Positive (+): valid stop/output/suffix/plan combinations still parse
and plan exactly as before, a pure splice still evaluates and still
hits the cache on same-target reuse, and lint-clean modules keep
linting clean.

Negative (-): unknown flags, unknown ``-x`` languages, missing and
empty operands all fail closed; ``runIO``/unknown-derive splices stay
refused; pragma-less sources still expand to nothing with
``thmNeededHook == False``.

The gate compiles the two probes with bare ``ghc --make`` plus the
full strict flag set (``-Wall -Werror -Wcompat
-Wincomplete-uni-patterns -Wincomplete-record-updates -Widentities
-Wredundant-constraints -Wmissing-export-lists``) on ``PATH`` (no
``nix develop``) and takes no arguments (default-on); object files
stay in a temporary directory so the repository tree keeps zero build
artefacts. The probes run in this sparse worktree, where the DeclSCC
frontend and the BCOv2 interpreter are not checked out: the pipe
probe satisfies the unused ``DeclSccToMstg`` import with a scaffold
stub, and the hook probe doubles only interpretation/module building
(the impurity gate, target-validated cache, hook threading, and lint
under test are 100% real). The pipe probe additionally stubs
``MstgCodec``, which is broken at HEAD outside the owned paths (bare
``foldl'`` with no binding import at ``MstgCodec.hs:393`` and
``MstgCodec.hs:1273``) and therefore cannot be repaired in this slice;
no exercised option/plan/suffix path calls it, and the stub mirrors
the real signatures. All scaffolds live in the temporary directory,
never in the repository.
"""

from __future__ import annotations

import re
import shutil
import subprocess
import sys
import tempfile
import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
MSTG = ROOT / "native-hs" / "mstg"
JSTG = ROOT / "native-hs" / "jstg"
PIPE = MSTG / "UnifiedMstgPhasePipe.hs"
DRIVER = MSTG / "UnifiedMstgDriverMain.hs"
HOOK = MSTG / "StgToMstgThHook.hs"

REQUIRED_GHC_FLAGS = (
    "-Wall",
    "-Werror",
    "-Wcompat",
    "-Wincomplete-uni-patterns",
    "-Wincomplete-record-updates",
    "-Widentities",
    "-Wredundant-constraints",
    "-Wmissing-export-lists",
)

# Markers every live probe must print (mirrors the repo's ok - convention).
PIPE_LEGS = (
    "regression: empty --mstg-out= refused",
    "regression: empty -o operand refused",
    "positive: valid stop+out parse",
    "positive: jstg-out spelling lands in mstg-out",
    "positive: default plan links a.out",
    "positive: -E wins over -c",
    "positive: suffix table covers all inputs",
    "positive: phases entered per language",
    "negative: unknown flag refused",
    "negative: empty -x refused",
    "negative: unknown -x language refused",
    "negative: missing -o operand refused",
)
HOOK_LEGS = (
    "regression: cross-target stub re-evaluates",
    "regression: stale cross-target entry misses",
    "positive: pure splice evaluates",
    "positive: hook accounts one evaluation",
    "positive: same-target reuse hits",
    "positive: same-target entry hits",
    "negative: runIO splice refused",
    "negative: unknown derive refused",
    "negative: pragma-less source expands to nothing",
)


def _load(name: str):
    import importlib.util

    spec = importlib.util.spec_from_file_location(
        name, ROOT / "scripts" / (name + ".py"))
    mod = importlib.util.module_from_spec(spec)
    sys.modules[name] = mod
    spec.loader.exec_module(mod)
    return mod


lint = _load("lint_ghc_quality")


def _ghc() -> str | None:
    return shutil.which("ghc")


def _mask_hs_strings(text: str) -> str:
    """Blank out double-quoted literals (escape-aware, length-preserving).

    Keeps flag spellings such as ``"--mstg-out"`` from confusing the
    comment stripper below.
    """
    out: list[str] = []
    i = 0
    n = len(text)
    while i < n:
        char = text[i]
        if char != '"':
            out.append(char)
            i += 1
            continue
        out.append(" ")
        i += 1
        while i < n and text[i] != '"':
            if text[i] == "\\" and i + 1 < n:
                out.append("  ")
                i += 2
            else:
                out.append("\n" if text[i] == "\n" else " ")
                i += 1
        if i < n:
            out.append(" ")
            i += 1
    return "".join(out)


def _without_block_comments(text: str) -> str:
    """Remove nesting-aware ``{- ... -}`` block comments (newlines kept)."""
    out: list[str] = []
    depth = 0
    i = 0
    n = len(text)
    while i < n:
        two = text[i : i + 2]
        if two == "{-":
            depth += 1
            i += 2
        elif two == "-}" and depth > 0:
            depth -= 1
            i += 2
        elif depth == 0:
            out.append(text[i])
            i += 1
        else:
            out.append("\n" if text[i] == "\n" else "")
            i += 1
    return "".join(out)


def _bare_foldl_uses(path: Path) -> list[str]:
    """Lines using bare ``foldl'`` (no ``Data.List.``/``BS.`` qualifier).

    Import lines (``import qualified Data.List (foldl')``) are the
    required discipline, not a violation, so they are skipped, as are
    quoted mentions inside ``--`` and ``{- -}`` comments.
    """
    raw = path.read_text(encoding="utf-8")
    code = _without_block_comments(_mask_hs_strings(raw))
    bad = []
    for original, text in zip(raw.splitlines(), code.splitlines()):
        if text.strip().startswith("import"):
            continue
        line = re.sub(r"--( |$).*", "", text)
        for match in re.finditer(r"foldl'", line):
            prefix = line[: match.start()].rstrip()
            if prefix.endswith("."):
                continue
            bad.append(original.strip())
    return bad


class DriverSourcesPresent(unittest.TestCase):
    def test_owned_paths_exist(self) -> None:
        for path in (PIPE, DRIVER, HOOK):
            self.assertTrue(path.is_file(), "missing " + str(path))

    def test_module_headers_and_export_lists(self) -> None:
        for mod, path in (
            ("UnifiedMstgPhasePipe", PIPE),
            ("Main", DRIVER),
            ("StgToMstgThHook", HOOK),
        ):
            text = path.read_text(encoding="utf-8")
            self.assertIn("module " + mod, text, "bad header: " + str(path))
            head, _, _ = text.partition(" where")
            self.assertIn("(", head, "explicit export list required: " + str(path))

    def test_foldl_discipline_qualified_everywhere(self) -> None:
        for path in (PIPE, DRIVER, HOOK):
            text = path.read_text(encoding="utf-8")
            if "foldl'" not in text:
                continue
            self.assertIn(
                "import qualified Data.List (foldl')", text,
                "foldl' used without the qualified import: " + path.name)
            self.assertEqual(
                _bare_foldl_uses(path), [],
                "bare foldl' in " + path.name)

    def test_expand_path_gate_enforced(self) -> None:
        text = DRIVER.read_text(encoding="utf-8")
        self.assertIn(
            "runPureThExpand flags unit = case checkSpliceUnit (1, 1) unit of",
            text, "expand path must gate before the cache is consulted")
        self.assertIn(
            "GateRefused ds ->\n    return (failShot 1 (unlines (map renderDiagnosis ds)))",
            text, "gate refusal must fail closed with the diagnoses")
        self.assertIn(
            "can never launder an ungated", text,
            "precondition comment must name the laundering hazard")

    def test_stale_stub_guard_present(self) -> None:
        text = HOOK.read_text(encoding="utf-8")
        self.assertIn("cacheLookupValid ::", text,
                      "target-validated lookup must be defined")
        self.assertIn("ceTarget entry == ecTarget cfg", text,
                      "stale entries must miss on target mismatch")
        self.assertIn("case cacheLookupValid cfg key (thsCache st) of", text,
                      "cachedEval must consult the validated lookup")
        self.assertIn("  , cacheLookupValid\n", text,
                      "validated lookup must be exported")

    def test_empty_operand_refusal_present(self) -> None:
        text = PIPE.read_text(encoding="utf-8")
        self.assertIn("need1NonEmpty", text,
                      "empty operands must go through the non-empty helper")
        self.assertIn("empty argument to flag", text,
                      "corrupt operands must fail closed with a diagnostic")
        self.assertIn("corrupt phase option", text,
                      "parse docs must name the corrupt-option hazard")

    def test_no_new_catchall_in_hardened_regions(self) -> None:
        pipe = PIPE.read_text(encoding="utf-8")
        hook = HOOK.read_text(encoding="utf-8")
        driver = DRIVER.read_text(encoding="utf-8")
        gate_head = driver[driver.index("runPureThExpand flags unit = case"):
                           driver.index("GateClean -> do")]
        hardened = (
            pipe[pipe.index("need1NonEmpty"): pipe.index("need1NonEmpty") + 800]
            + hook[hook.index("cacheLookupValid ::"): hook.index("cachedEval")]
            + gate_head
        )
        self.assertNotIn("_ ->", hardened,
                         "hardened regions must not add catch-all branches")

    def test_quality_lint_load_bearing_rules_clean(self) -> None:
        findings, _ = lint.lint_roots([PIPE, DRIVER, HOOK])
        bad = [
            item for item in findings
            if item["rule"] in (
                "partial", "flags", "synthetic-kernel-emitter",
                "missing-signature",
            )
        ]
        self.assertEqual(bad, [], "new lint violations: %r" % (bad,))


# ---------------------------------------------------------------------------
# Live probe sources (written to a temp dir; never committed).
# ---------------------------------------------------------------------------

STUB_DECL = """\
-- TEST SCAFFOLD STUB (temp dir only, never committed): satisfies the
-- 'DeclSccToMstg' import for pipe-option probes in worktrees where the
-- DeclSCC frontend is not checked out. 'lowerHsSources' is never
-- exercised by the probe.
module DeclSccToMstg
  ( DeclUnit (..)
  , SccWork (..)
  , compileDeclUnit
  ) where

import MstgAst (MstgModule)

data SccWork = SccWork
  { swKey :: String
  , swHsem :: String
  , swHmstg :: String
  } deriving (Eq, Show)

data DeclUnit = DeclUnit
  { duModule :: MstgModule
  , duSccWork :: [SccWork]
  , duModules :: [String]
  } deriving (Eq, Show)

compileDeclUnit :: Int -> [(FilePath, String)] -> IO (Either String DeclUnit)
compileDeclUnit _ _ =
  return (Left "stub: DeclSCC frontend unavailable in this probe")
"""

STUB_CODEC = """\
-- TEST SCAFFOLD STUB (temp dir only, never committed): satisfies the
-- 'MstgCodec' import for pipe-option probes. The real module is broken
-- at HEAD (bare 'foldl'' with no binding import, 'MstgCodec.hs:393'
-- and 'MstgCodec.hs:1273') and lives outside the owned paths, so it
-- cannot be repaired in this slice. The option/plan/suffix logic under
-- test never calls these functions; types mirror the real signatures.
module MstgCodec
  ( freezeBinary
  , freezeText
  , thawBinary
  , thawText
  , utf8ToString
  ) where

import qualified Data.ByteString as BS
import MstgAst (MstgModule)

freezeBinary :: MstgModule -> BS.ByteString
freezeBinary _ = error "stub: MstgCodec unavailable in this probe"

freezeText :: MstgModule -> BS.ByteString
freezeText _ = error "stub: MstgCodec unavailable in this probe"

thawBinary :: BS.ByteString -> Either String MstgModule
thawBinary _ = Left "stub: MstgCodec unavailable in this probe"

thawText :: BS.ByteString -> Either String MstgModule
thawText _ = Left "stub: MstgCodec unavailable in this probe"

utf8ToString :: BS.ByteString -> Either String String
utf8ToString _ = Left "stub: MstgCodec unavailable in this probe"
"""

PIPE_PROBE = """\
-- TEST PROBE (generated into a temp dir by the triad; never committed).
-- Exercises the REAL UnifiedMstgPhasePipe option/plan/suffix logic.
module Main (main) where

import Data.Either (isLeft)
import qualified Data.IORef as IORef
import System.Exit (exitFailure, exitSuccess)
import UnifiedMstgPhasePipe

check :: IORef.IORef (Int, Int) -> String -> Bool -> IO ()
check ref name True = do
  IORef.modifyIORef' ref (\\(passed, failed) -> (passed + 1, failed))
  putStrLn ("ok - " ++ name)
check ref name False = do
  IORef.modifyIORef' ref (\\(passed, failed) -> (passed, failed + 1))
  putStrLn ("FAIL - " ++ name)

isRefused :: Either String (PipeOptions, [FilePath]) -> Bool
isRefused (Left _) = True
isRefused (Right _) = False

main :: IO ()
main = do
  ref <- IORef.newIORef (0 :: Int, 0 :: Int)
  check ref "regression: empty --mstg-out= refused"
    (isLeft (parsePipeArgs ["--mstg-out="]))
  check ref "regression: empty -o operand refused"
    (isLeft (parsePipeArgs ["-o", ""]))
  case parsePipeArgs ["-c", "-o", "a.mstg", "A.hs"] of
    Right (opts, paths) ->
      check ref "positive: valid stop+out parse"
        (poStopObjects opts && poOut opts == Just "a.mstg" && paths == ["A.hs"])
    Left _ -> check ref "positive: valid stop+out parse" False
  case parsePipeArgs ["--jstg-out=d"] of
    Right (opts, _) ->
      check ref "positive: jstg-out spelling lands in mstg-out"
        (poMstgOut opts == Just "d")
    Left _ ->
      check ref "positive: jstg-out spelling lands in mstg-out" False
  check ref "positive: default plan links a.out"
    (planStops defaultPipeOptions == [LinkOut "a.out"])
  case parsePipeArgs ["-E", "-c"] of
    Right (opts, _) ->
      check ref "positive: -E wins over -c"
        (planStops opts == [StopPreprocess])
    Left _ -> check ref "positive: -E wins over -c" False
  check ref "positive: suffix table covers all inputs"
    (inputLangFor "A.hs" == Right LangHs
      && inputLangFor "A.lhs" == Right LangLhs
      && inputLangFor "A.mstg" == Right LangMstg
      && inputLangFor "A.bmstg" == Right LangBmstg
      && inputLangFor "A.mstg.sexpr" == Right LangMstgSexpr
      && inputLangFor "A.jstg" == Right LangJstg
      && inputLangFor "A.jstg.json" == Right LangJstg)
  check ref "positive: phases entered per language"
    (phaseForInput LangHs == PhaseHs
      && phaseForInput LangLhs == PhaseHs
      && phaseForInput LangMstg == PhaseMstg
      && phaseForInput LangJstg == PhaseMstg)
  check ref "negative: unknown flag refused"
    (isRefused (parsePipeArgs ["--bogus"]))
  check ref "negative: empty -x refused"
    (isRefused (parsePipeArgs ["-x", ""]))
  check ref "negative: unknown -x language refused"
    (case resolveInputLang (Just "o") "A.hs" of
      Left _ -> True
      Right _ -> False)
  check ref "negative: missing -o operand refused"
    (isRefused (parsePipeArgs ["-o"]))
  (passed, failed) <- IORef.readIORef ref
  putStrLn ("pipe-probe: " ++ show passed ++ "/"
    ++ show (passed + failed) ++ " legs green")
  if failed == 0 then exitSuccess else exitFailure
"""

STUB_BCO = """\
-- TEST DOUBLE (temp dir only, never committed): stands in for the
-- BCOv2 reference interpreter, which lives outside this sparse
-- worktree. Only interpretation and module building are doubled; the
-- impurity gate, target-validated cache, hook threading, and lint
-- under test are 100% real.
module PureThBcoV2Eval
  ( EvalConfig (..)
  , defaultEvalConfig
  , SpliceError (..)
  , SpliceResult (..)
  , crossTargets
  , evalSpliceInt
  , evalSplice
  , buildSpliceModule
  , lowerSpliceExp
  , usedPrimops
  , renderSpliceError
  , expandUnit
  , expandUnitPat
  , expandExp
  , expandNestedLoc
  ) where

import MstgAst (MstgModule (..))
import PureThAst (Exp (..), Lit (..), Pat)
import PureThImpurityGate (ImpurityDiagnosis)
import PureThParser (SpliceUnit)

data EvalConfig = EvalConfig
  { ecFuel :: Int
  , ecTarget :: String
  , ecOccurrence :: (Int, Int)
  } deriving (Eq, Show)

defaultEvalConfig :: EvalConfig
defaultEvalConfig = EvalConfig
  { ecFuel = 100000
  , ecTarget = "jvm-unknown-java25-ghc"
  , ecOccurrence = (1, 1)
  }

data SpliceError
  = GateRefusals [ImpurityDiagnosis]
  | UnsupportedExp String
  | InterpFailed String
  | FuelExhausted Int
  deriving (Eq, Show)

data SpliceResult = SpliceResult
  { srValue :: Integer
  , srExp :: Exp
  , srPrimops :: [String]
  } deriving (Eq, Show)

crossTargets :: [String]
crossTargets = ["jvm-unknown-java25-ghc"]

evalSpliceInt :: EvalConfig -> Exp -> Either SpliceError Integer
evalSpliceInt cfg expr = case evalSplice cfg expr of
  Left err -> Left err
  Right result -> Right (srValue result)

evalSplice :: EvalConfig -> Exp -> Either SpliceError SpliceResult
evalSplice _ _ = Right (SpliceResult 42 (LitE (IntegerL 42)) [])

buildSpliceModule :: EvalConfig -> Exp -> Either SpliceError MstgModule
buildSpliceModule cfg _ = Right
  (MstgModule "pureth" "Splice" (ecTarget cfg) "2.3" [] [] [] [] [] [])

lowerSpliceExp :: Exp -> Either String (Exp, Bool)
lowerSpliceExp _ = Left "stub: evaluator unavailable"

usedPrimops :: MstgModule -> [String]
usedPrimops _ = []

renderSpliceError :: SpliceError -> String
renderSpliceError err = case err of
  GateRefusals ds ->
    "impurity gate refused: " ++ show (length ds) ++ " diagnostic(s)"
  UnsupportedExp message -> "unsupported splice expression: " ++ message
  InterpFailed message -> "BCOv2 interpretation failed: " ++ message
  FuelExhausted fuel -> "splice fuel exhausted after " ++ show fuel ++ " steps"

expandUnit :: EvalConfig -> SpliceUnit -> Either String String
expandUnit _ _ = Left "stub: quotation expansion unavailable"

expandUnitPat :: SpliceUnit -> Either String Pat
expandUnitPat _ = Left "stub: pattern expansion unavailable"

expandExp :: EvalConfig -> Exp -> Either String Exp
expandExp _ expr = Right expr

expandNestedLoc :: Int -> Int -> Either String String
expandNestedLoc _ _ = Left "stub: nested location unavailable"
"""

HOOK_PROBE = """\
-- TEST PROBE (generated into a temp dir by the triad; never committed).
-- Exercises the REAL StgToMstgThHook gate/cache/threading logic.
module Main (main) where

import Data.Either (isRight)
import qualified Data.IORef as IORef
import System.Exit (exitFailure, exitSuccess)
import PureThBcoV2Eval (EvalConfig (..), defaultEvalConfig)
import PureThCasCache (CasEntry (..), cacheInsert, emptyCache, spliceKey)
import PureThParser (parseExp)
import PureThReify (envFromDecs)
import StgToMstgThHook

check :: IORef.IORef (Int, Int) -> String -> Bool -> IO ()
check ref name True = do
  IORef.modifyIORef' ref (\\(passed, failed) -> (passed + 1, failed))
  putStrLn ("ok - " ++ name)
check ref name False = do
  IORef.modifyIORef' ref (\\(passed, failed) -> (passed, failed + 1))
  putStrLn ("FAIL - " ++ name)

isGateRefusal :: Either ThHookError ThHookModule -> Bool
isGateRefusal (Left (ThGate _)) = True
isGateRefusal _ = False

isDeriveRefusal :: Either ThHookError ThHookModule -> Bool
isDeriveRefusal (Left (ThDerive _)) = True
isDeriveRefusal _ = False

pureSrc :: String
pureSrc = unlines
  [ "{-# LANGUAGE TemplateHaskell #-}"
  , "module Model where"
  , "-- @pureth-splice $(6 * 7)"
  ]

ioSrc :: String
ioSrc = unlines
  [ "{-# LANGUAGE TemplateHaskell #-}"
  , "module Evil where"
  , "-- @pureth-splice $(runIO x)"
  ]

drvSrc :: String
drvSrc = unlines
  [ "{-# LANGUAGE TemplateHaskell #-}"
  , "module Drv where"
  , "-- @pureth-derive frobnicate:Foo"
  ]

plainSrc :: String
plainSrc = unlines
  [ "module Plain where"
  , "answer = 41 + 1"
  ]

main :: IO ()
main = do
  ref <- IORef.newIORef (0 :: Int, 0 :: Int)
  let (first, st1) =
        runThHookOnSource defaultThPolicy emptyThHookState "Model" pureSrc
  case first of
    Right mod1 -> do
      check ref "positive: pure splice evaluates"
        (map esValue (thmSplices mod1) == [42]
          && map esCacheHit (thmSplices mod1) == [False]
          && thmNeededHook mod1)
      check ref "positive: hook accounts one evaluation"
        (thsEvals st1 == 1 && thsHits st1 == 0)
    Left _ -> do
      check ref "positive: pure splice evaluates" False
      check ref "positive: hook accounts one evaluation" False
  let clrPol = defaultThPolicy { tpTarget = "clr-unknown-net10-ghc" }
  let (second, st2) = runThHookOnSource clrPol st1 "Model" pureSrc
  check ref "regression: cross-target stub re-evaluates"
    (isRight second && thsEvals st2 == 2 && thsHits st2 == 0)
  let (third, st3) = runThHookOnSource clrPol st2 "Model" pureSrc
  case third of
    Right mod3 ->
      check ref "positive: same-target reuse hits"
        (thsEvals st3 == 2 && thsHits st3 == 1
          && map esCacheHit (thmSplices mod3) == [True])
    Left _ -> check ref "positive: same-target reuse hits" False
  case parseExp "6 * 7" of
    Right expr -> do
      let env = envFromDecs []
      let key = spliceKey expr env
      let stale = cacheInsert key (CasEntry 7 "ye-olde-target") emptyCache
      check ref "regression: stale cross-target entry misses"
        (cacheLookupValid defaultEvalConfig key stale == Nothing)
      let fresh = cacheInsert
            key (CasEntry 7 (ecTarget defaultEvalConfig)) emptyCache
      check ref "positive: same-target entry hits"
        (cacheLookupValid defaultEvalConfig key fresh
          == Just (CasEntry 7 (ecTarget defaultEvalConfig)))
    Left _ -> do
      check ref "regression: stale cross-target entry misses" False
      check ref "positive: same-target entry hits" False
  let (badIO, _) =
        runThHookOnSource defaultThPolicy emptyThHookState "Evil" ioSrc
  check ref "negative: runIO splice refused" (isGateRefusal badIO)
  let (badDrv, _) =
        runThHookOnSource defaultThPolicy emptyThHookState "Drv" drvSrc
  check ref "negative: unknown derive refused" (isDeriveRefusal badDrv)
  let (plain, _) =
        runThHookOnSource defaultThPolicy emptyThHookState "Plain" plainSrc
  case plain of
    Right modP ->
      check ref "negative: pragma-less source expands to nothing"
        (not (thmNeededHook modP) && null (thmSplices modP))
    Left _ ->
      check ref "negative: pragma-less source expands to nothing" False
  (passed, failed) <- IORef.readIORef ref
  putStrLn ("thhook-probe: " ++ show passed ++ "/"
    ++ show (passed + failed) ++ " legs green")
  if failed == 0 then exitSuccess else exitFailure
"""


def _build_probe(tmp: Path, files: dict[str, str], main: str, exe: Path) -> None:
    for name, content in files.items():
        (tmp / name).write_text(content, encoding="utf-8")
    assert _ghc() is not None
    build = subprocess.run(
        [_ghc(), "--make", "-O1", *REQUIRED_GHC_FLAGS,
         *(["-optl-lcrypto"] if sys.platform.startswith("linux") else []),
         "-i" + str(tmp), "-i" + str(MSTG), "-i" + str(JSTG),
         str(tmp / main),
         "-odir", str(tmp / "obj"), "-hidir", str(tmp / "obj"),
         "-o", str(exe)],
        cwd=str(ROOT), stdout=subprocess.PIPE, stderr=subprocess.PIPE,
        text=True, timeout=590)
    assert build.returncode == 0, (
        "ghc --make with strict flags failed:\n%s\n%s"
        % (build.stdout, build.stderr))
    assert exe.is_file(), "probe binary missing: " + str(exe)


def _run_probe(exe: Path) -> str:
    proc = subprocess.run(
        [str(exe)], cwd=str(ROOT),
        stdout=subprocess.PIPE, stderr=subprocess.PIPE,
        text=True, timeout=300)
    assert proc.returncode == 0, (
        "probe failed:\n%s\n%s" % (proc.stdout[-2000:], proc.stderr[-4000:]))
    return proc.stdout


class PhasePipeLive(unittest.TestCase):
    @classmethod
    def setUpClass(cls) -> None:
        if _ghc() is None:
            raise unittest.SkipTest("no ghc on PATH: live run deferred")
        cls._tmp = tempfile.TemporaryDirectory(prefix="w187-11-pipe-")
        tmp = Path(cls._tmp.name)
        exe = tmp / "pipe-probe"
        _build_probe(
            tmp, {"Main.hs": PIPE_PROBE, "DeclSccToMstg.hs": STUB_DECL,
                  "MstgCodec.hs": STUB_CODEC},
            "Main.hs", exe)
        cls.output = _run_probe(exe)

    @classmethod
    def tearDownClass(cls) -> None:
        cls._tmp.cleanup()

    def test_no_probe_artefacts_leak_into_sources(self) -> None:
        leftovers = [
            p for base in (MSTG, JSTG)
            for p in base.rglob("*")
            if p.suffix in (".o", ".hi") and "robe" in p.name
        ]
        self.assertEqual(leftovers, [])

    def test_regression_legs(self) -> None:
        for leg in PIPE_LEGS[:2]:
            self.assertIn("ok - " + leg, self.output, leg)

    def test_positive_legs(self) -> None:
        for leg in PIPE_LEGS[2:8]:
            self.assertIn("ok - " + leg, self.output, leg)

    def test_negative_legs(self) -> None:
        for leg in PIPE_LEGS[8:]:
            self.assertIn("ok - " + leg, self.output, leg)

    def test_final_tally(self) -> None:
        match = re.search(r"pipe-probe: (\d+)/(\d+) legs green", self.output)
        self.assertIsNotNone(match, "missing final tally")
        assert match is not None
        self.assertEqual(match.group(1), match.group(2))
        self.assertEqual(int(match.group(1)), len(PIPE_LEGS))


class ThHookLive(unittest.TestCase):
    @classmethod
    def setUpClass(cls) -> None:
        if _ghc() is None:
            raise unittest.SkipTest("no ghc on PATH: live run deferred")
        cls._tmp = tempfile.TemporaryDirectory(prefix="w187-11-thhook-")
        tmp = Path(cls._tmp.name)
        exe = tmp / "thhook-probe"
        _build_probe(
            tmp,
            {"Main.hs": HOOK_PROBE, "PureThBcoV2Eval.hs": STUB_BCO},
            "Main.hs", exe)
        cls.output = _run_probe(exe)

    @classmethod
    def tearDownClass(cls) -> None:
        cls._tmp.cleanup()

    def test_no_probe_artefacts_leak_into_sources(self) -> None:
        leftovers = [
            p for base in (MSTG, JSTG)
            for p in base.rglob("*")
            if p.suffix in (".o", ".hi") and "robe" in p.name
        ]
        self.assertEqual(leftovers, [])

    def test_regression_legs(self) -> None:
        for leg in HOOK_LEGS[:2]:
            self.assertIn("ok - " + leg, self.output, leg)

    def test_positive_legs(self) -> None:
        for leg in HOOK_LEGS[2:6]:
            self.assertIn("ok - " + leg, self.output, leg)

    def test_negative_legs(self) -> None:
        for leg in HOOK_LEGS[6:]:
            self.assertIn("ok - " + leg, self.output, leg)

    def test_final_tally(self) -> None:
        match = re.search(r"thhook-probe: (\d+)/(\d+) legs green", self.output)
        self.assertIsNotNone(match, "missing final tally")
        assert match is not None
        self.assertEqual(match.group(1), match.group(2))
        self.assertEqual(int(match.group(1)), len(HOOK_LEGS))


if __name__ == "__main__":
    unittest.main()


