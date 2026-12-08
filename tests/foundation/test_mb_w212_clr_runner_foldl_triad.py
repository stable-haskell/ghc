#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""INV-QUAL-007 triad: w212 CLR runner foldl' port + total Prelude (INV-QUAL-004).

Owned modules only (never ClrLiveBenchCorpus, ClrLiveKernels*,
CilSimOracle, PeCliVerifier, ClrIlcPipeline, ClrAotSingleCapOpt,
GhcClrRtsGen, JstgToCil):

* ``ClrLiveRunner.hs``, ``ClrNofibHarness.hs``, ``ClrNofibLiveExe.hs``,
  ``ClrPerfJsonEmitter.hs``, ``ClrTelemetryProfiler.hs``.

Defect (fixed in this slice): bare ``foldl'`` in all five modules
(Prelude partial-import discipline, GHC 9.8 vs 9.14 ``-Wall -Werror``
divergence) plus partial oracle-program calls (``head`` in the
``rpnEval`` native oracle, ``maximum`` in the ``fannkuch`` native
oracle).

Fix: host code goes through
``import qualified Data.List (foldl')`` + ``Data.List.foldl'``;
``rpnEval`` oracle uses ``case foldl ... of [v] -> v; _ -> 0``
(matching ``rpnRef``); ``fannkuch`` oracle uses a total ``maxList``
(``maxList (x:xs) = foldl max x xs; maxList [] = 0``) with an
identical ``16`` value.

Triad layout:

* regression: exact new shapes (qualified folds, total oracle
  helpers, preserved arity/entry diagnostics) that fail on the
  pre-fix tree, plus a strict ``-Wall -Werror`` build of all five
  modules with tempdir ``-hidir``/``-odir``/``-outputdir`` and zero
  ``.hi``/``.o`` under ``native-hs/``;
* positive (+): runner statistics/JSON/summary behavior, harness
  lookups/report, live-exe entry/const builders, emitter totals and
  documents, profiler counts;
* negative (-): fail-closed refusal of malformed timed output,
  empty/NaN/infinite/negative samples, bad ratios/cells, arity and
  entry duplicates, missing/ambiguous resolutions and lookups.
"""
from __future__ import annotations

import os
import re
import shutil
import subprocess
import tempfile
import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
CLR = ROOT / "native-hs" / "clr"

OWNED = [
    "ClrLiveRunner.hs",
    "ClrNofibHarness.hs",
    "ClrNofibLiveExe.hs",
    "ClrPerfJsonEmitter.hs",
    "ClrTelemetryProfiler.hs",
]

FOLD_MODULES = list(OWNED)

PARTIAL = re.compile(
    r"(?<![\w'])(?:head|tail|init|last|fromJust)\b"
    r"|(?<![\w'])read\b"
    r"|\s!!\s"
)


def strip_noise(src: str) -> str:
    """Drop block comments, string literals, then line comments."""
    src = re.sub(r"\{-.*?-?\}", "", src, flags=re.S)
    out = []
    for line in src.splitlines():
        line = re.sub(r'"(?:\\.|[^"\\])*"', '""', line)
        line = re.sub(r"--.*$", "", line)
        out.append(line)
    return "\n".join(out)


def find_ghc() -> str:
    """Pinned GHC if present, else any matching nix store GHC, else PATH."""
    env = os.environ.get("PINNED_GHC", "")
    if env and Path(env).is_file():
        return env
    default = (
        "/nix/store/yvg3dxx4hl7dn6r0m4vxzvgdw80zngyi-"
        "ghc-jvm-native-oracle-9.14/bin/ghc"
    )
    if Path(default).is_file():
        return default
    store = Path("/nix/store")
    if store.is_dir():
        cands = sorted(store.glob("*ghc-jvm-native-oracle-9.14/bin/ghc"))
        for cand in cands:
            if cand.is_file():
                return str(cand)
    return "ghc"


NIX_GHC = find_ghc()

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
INCLUDES = [
    "-inative-hs/codegen",
    "-inative-hs/clr",
    "-inative-hs/mstg",
    "-inative-hs/jstg",
]

EXPECTED = [
    "r-mean-nan",
    "r-count-if",
    "r-samples-ok",
    "r-nofib-counts",
    "r-sortnub",
    "r-rpn-oracle-src",
    "r-fannkuch-oracle-src",
    "r-buildconsts-arity-msg",
    "r-findentry-missing",
    "p-mean",
    "p-ratio",
    "p-parse-timed",
    "p-equnlines",
    "p-json",
    "p-json-cell",
    "p-json-docs",
    "p-nofib-report",
    "p-live-exe",
    "p-emitter",
    "p-emitter-doc",
    "p-profiler",
    "p-profiler-names",
    "p-nofib-lookup",
    "p-nofib-lookup-cats",
    "n-parse-missing",
    "n-parse-nonint",
    "n-parse-no-timing",
    "n-samples-bad",
    "n-ratio-bad",
    "n-validate-bad",
    "n-exe-bad",
    "n-exe-dup",
    "n-entry-resolve",
    "n-lookup-missing",
]


def run(
    cmd: list[str], env: dict[str, str], timeout: int
) -> subprocess.CompletedProcess[str]:
    return subprocess.run(
        cmd,
        cwd=str(ROOT),
        env=env,
        text=True,
        stdout=subprocess.PIPE,
        stderr=subprocess.STDOUT,
        timeout=timeout,
    )


def base_env() -> dict[str, str]:
    env = dict(os.environ)
    ghc_dir = str(Path(NIX_GHC).parent)
    if Path(ghc_dir).is_dir():
        env["PATH"] = ghc_dir + ":" + env.get("PATH", "")
    return env


PROBE = r"""module Main (main) where

import CilAst (CilType (..), CilTypeDef (..))
import CilSimOracle (OracleValue (..))
import ClrLiveRunner
  ( BenchCellOut (..)
  , Json (..)
  , benchCellJson
  , checkSamplesB3
  , classifyRatio
  , countIfB3
  , eqUnlinesB9
  , itersPerRun
  , jsonEscape
  , meanNs
  , meanNsB9
  , meanNsChecked
  , parseTimedOutput
  , ratioChecked
  , ratioOf
  , renderJson
  , renderNofibSummary
  , validateBenchCell
  , NofibOut (..)
  , nofibResultJson
  , nofibOkStatus
  )
import ClrNofibHarness
  ( NofibKernel (..)
  , expectedNofibValue
  , findKernelB10
  , nofibKernelCategories
  , nofibKernelClass
  , nofibKernelNames
  , nofibKernels
  , nofibReportJsonB10
  , reportCountsB3
  , sortNubB9
  )
import ClrNofibLiveExe (buildConstsB3, findEntryB3, liveAppName)
import ClrPerfJsonEmitter
  ( DotnetInfo (..)
  , TotalsB11 (..)
  , intercalateB11
  , jsonEscapeB11
  , renderDashboardPreview
  , renderDotnet
  , renderFullReport
  , renderTotals
  , totalsB11
  )
import ClrTelemetryProfiler
  ( NodeCounts (..)
  , PassLevel (..)
  , addNodes
  , bodyCensusB3
  , cilSimOracleMode
  , countBothB10
  , countSubB10
  , executionModeFor
  , heapAllocSites
  , liveDotnetMode
  , passLevelName
  , passLevelVariant
  , resolveEntryB3
  , zeroNodes
  )
import Data.Either (isLeft)
import Data.IORef (IORef, modifyIORef', newIORef, readIORef)
import Data.List (isInfixOf)
import qualified Data.ByteString as BS
import System.Exit (exitFailure)
import System.IO
  (BufferMode (LineBuffering), hPutStrLn, hSetBuffering, stderr, stdout)

report :: IORef Int -> String -> Bool -> String -> IO ()
report ref name ok detail = do
  modifyIORef' ref (\n -> if ok then n else n + 1)
  putStrLn ("W212 " ++ name ++ " " ++ (if ok then "PASS " else "FAIL ")
    ++ take 160 detail)

expectEq
  :: (Eq a, Show a)
  => IORef Int -> String -> a -> a -> IO ()
expectEq ref name want got
  | want == got = report ref name True (show got)
  | otherwise =
      report ref name False ("want " ++ show want ++ " got " ++ show got)

expectLeft :: IORef Int -> String -> Either String a -> IO ()
expectLeft ref name got = case got of
  Left err -> report ref name True (take 120 err)
  Right _ -> report ref name False "want Left, got Right"

expectLeftSub
  :: IORef Int -> String -> String -> Either String a -> IO ()
expectLeftSub ref name sub got = case got of
  Left err
    | sub `isInfixOf` err -> report ref name True err
    | otherwise ->
        report ref name False ("missing " ++ show sub ++ " in: " ++ err)
  Right _ -> report ref name False "want Left, got Right"

mkAscii :: String -> BS.ByteString
mkAscii = BS.pack . map (fromIntegral . fromEnum)

goodCell :: BenchCellOut
goodCell = BenchCellOut
  { bcoBenchmark = "rfib"
  , bcoVariant = "opt0"
  , bcoWarm = True
  , bcoBlocks = 5
  , bcoNativeNs = 10.0
  , bcoTargetNs = 20.0
  , bcoRatio = 2.0
  , bcoClassification = "regression"
  , bcoOracleStatus = "ok"
  , bcoExtra = []
  }

timedOk :: String
timedOk = "hello\n---TIMING---\n42\n7\n8\n"

main :: IO ()
main = do
  hSetBuffering stdout LineBuffering
  ref <- newIORef (0 :: Int)
  -- -- regression: exact new shapes -------------------------
  report ref "r-mean-nan"
    (isNaN (meanNs []) && isNaN (meanNsB9 []))
    ("meanNs []=" ++ show (meanNs ([] :: [Double])))
  expectEq ref "r-count-if" (2, 0)
    (countIfB3 even ([1, 2, 3, 4] :: [Int]), countIfB3 even ([] :: [Int]))
  expectEq ref "r-samples-ok" (Right ()) (checkSamplesB3 [1.0, 2.0])
  expectEq ref "r-nofib-counts" (0, 0) (reportCountsB3 [])
  expectEq ref "r-sortnub" [1, 2, 3] (sortNubB9 ([3, 1, 2, 1] :: [Int]))
  case findKernelB10 "rpnEval" nofibKernels of
    Nothing -> report ref "r-rpn-oracle-src" False "rpnEval missing"
    Just k ->
      report ref "r-rpn-oracle-src"
        ( "case foldl step" `isInfixOf` nkNativeSrc k
          && not ("head (foldl" `isInfixOf` nkNativeSrc k))
        (take 80 (nkNativeSrc k))
  case findKernelB10 "fannkuch" nofibKernels of
    Nothing -> report ref "r-fannkuch-oracle-src" False "fannkuch missing"
    Just k ->
      report ref "r-fannkuch-oracle-src"
        ( "maxList" `isInfixOf` nkNativeSrc k
          && not ("maximum (map" `isInfixOf` nkNativeSrc k))
        (take 80 (nkNativeSrc k))
  expectLeftSub ref "r-buildconsts-arity-msg" "argument count"
    (buildConstsB3 [("x", TInt32)] [] "k")
  expectLeftSub ref "r-findentry-missing" "no unique entry"
    (findEntryB3 [] "anything")
  -- -- positive ---------------------------------------------
  expectEq ref "p-mean" (2.0, Right 3.0)
    (meanNs [1.0, 2.0, 3.0], meanNsChecked [2.0, 4.0])
  expectEq ref "p-ratio"
    (Right 2.0, 2.0, ("regression", "improvement", "inconclusive"))
    ( ratioChecked 10.0 20.0, ratioOf 10.0 20.0
    , (classifyRatio 2.0, classifyRatio 0.5, classifyRatio 1.0))
  case parseTimedOutput timedOk of
    Right (oracle, acc, dts) ->
      report ref "p-parse-timed"
        (oracle == ["hello"] && acc == 42 && dts == [7, 8]
          && itersPerRun == 5)
        (show (oracle, acc, dts))
    Left err -> report ref "p-parse-timed" False err
  expectEq ref "p-equnlines" (True, False)
    (eqUnlinesB9 ["a"] "a\n", eqUnlinesB9 ["a"] "b\n")
  expectEq ref "p-json"
    ("hi", "null", "[\"x\",null]")
    ( jsonEscape "hi"
    , renderJson (JNum (0 / 0))
    , renderJson (JArr [JStr "x", JNull]))
  case validateBenchCell goodCell of
    Right c ->
      report ref "p-json-cell" True (show (bcoRatio c))
    Left err -> report ref "p-json-cell" False err
  report ref "p-json-docs"
    ( "\"rfib\"" `isInfixOf` renderJson (benchCellJson goodCell)
      && nofibOkStatus `isInfixOf`
        renderJson (nofibResultJson (NofibOut "k" "c" True 1.0 []))
      && "results" `isInfixOf`
        renderNofibSummary "h" "d" "t"
          [NofibOut "k" "imaginary" True 1.0 []])
    "bench/nofib json"
  expectEq ref "p-nofib-report" True
    ( "\"total\":0" `isInfixOf` nofibReportJsonB10 []
      && "\"kernels\":[]" `isInfixOf` nofibReportJsonB10 [])
  case nofibKernels of
    [] -> report ref "p-live-exe" False "no kernels"
    (k : _) -> do
      let appOk = "nofib-live-" `isInfixOf` liveAppName k
      entryRes <- case nofibKernelClass k of
        Left err -> return (Left err)
        Right td -> return (findEntryB3 (tdMethods td) (nkName k))
      constRes <- return (buildConstsB3 [("x", TInt32)] [5] "k")
      report ref "p-live-exe"
        ( appOk && not (isLeft entryRes) && not (isLeft constRes))
        (liveAppName k ++ " " ++ show (fmap length constRes))
  expectEq ref "p-emitter"
    ( "\"a\"", "a,b", TotalsB11 0 0 0 0 0 0 0 0 0 0)
    ( jsonEscapeB11 "a" ""
    , intercalateB11 "," ["a", "b"] ""
    , totalsB11 [])
  report ref "p-emitter-doc"
    ( "kernels" `isInfixOf` renderTotals []
      && "clr-bench-runner" `isInfixOf`
        renderFullReport "m" True Nothing []
      && "cells" `isInfixOf` renderDashboardPreview "m" False []
      && "live_kernel_exec" `isInfixOf`
        renderDotnet (DotnetInfo "dotnet" "10.0"))
    "emitter docs"
  expectEq ref "p-profiler"
    (2, (1, 1), (0, 0, 0, 0, 0), 0, (cilSimOracleMode, liveDotnetMode))
    ( countSubB10 (mkAscii "aa") (mkAscii "aaaa")
    , countBothB10 (mkAscii "aa") (mkAscii "zz") (mkAscii "aazz")
    , bodyCensusB3 []
    , heapAllocSites zeroNodes
    , (executionModeFor Nothing, executionModeFor (Just "/usr/bin/dotnet")))
  expectEq ref "p-profiler-names"
    ("0-pass (-O0)", "opt6", 1)
    (passLevelName Opt0, passLevelVariant Opt6
    , ncCon (addNodes zeroNodes zeroNodes {ncCon = 1}))
  report ref "p-nofib-lookup"
    ( case findKernelB10 "rpnEval" nofibKernels of
        Just k -> nkName k == "rpnEval"
          && expectedNofibValue "rpnEval" == Just (VInt 33)
        Nothing -> False)
    "rpnEval lookup"
  report ref "p-nofib-lookup-cats"
    ( not (null nofibKernelNames)
      && nofibKernelCategories == sortNubB9 nofibKernelCategories)
    (show (length nofibKernelNames))
  -- -- negative ---------------------------------------------
  expectLeft ref "n-parse-missing" (parseTimedOutput "hello\n")
  expectLeft ref "n-parse-nonint"
    (parseTimedOutput "o\n---TIMING---\nzz\n1\n")
  expectLeft ref "n-parse-no-timing"
    (parseTimedOutput "o\n---TIMING---\n42\n")
  report ref "n-samples-bad"
    ( isLeft (checkSamplesB3 [0 / 0])
      && isLeft (checkSamplesB3 [1 / 0])
      && isLeft (checkSamplesB3 [-1.0])
      && isLeft (meanNsChecked ([] :: [Double])))
    "nan/inf/neg/empty"
  report ref "n-ratio-bad"
    ( isLeft (ratioChecked 0 5)
      && isLeft (ratioChecked 5 (-1))
      && isLeft (ratioChecked (0 / 0) 1)
      && isLeft (ratioChecked (1 / 0) 1))
    "zero/neg/nan/inf"
  report ref "n-validate-bad"
    ( isLeft (validateBenchCell goodCell {bcoBlocks = 0})
      && isLeft (validateBenchCell goodCell {bcoOracleStatus = ""})
      && isLeft
        (validateBenchCell goodCell {bcoRatio = 999.0}))
    "blocks/oracle/ratio"
  report ref "n-exe-bad"
    ( isLeft (buildConstsB3 [("x", TInt32), ("y", TInt32)] [1] "k")
      && isLeft (buildConstsB3 [] [1] "k"))
    "arity"
  case nofibKernels of
    [] -> report ref "n-exe-dup" False "no kernels"
    (k : _) -> case nofibKernelClass k of
      Left err -> report ref "n-exe-dup" False err
      Right td -> case tdMethods td of
        [] -> report ref "n-exe-dup" False "no methods"
        (m : _) ->
          report ref "n-exe-dup"
            (isLeft (findEntryB3 [m, m] (nkName k)))
            "dup entry"
  report ref "n-entry-resolve"
    ( isLeft (resolveEntryB3 [] "foo" :: Either String String)
      && isLeft
        (resolveEntryB3
          [("FooBar", 0x06000001), ("xxfoobarxx", 0x06000001)]
          "foo" :: Either String String))
    "missing/ambiguous"
  report ref "n-lookup-missing"
    ( case findKernelB10 "no-such-kernel" nofibKernels of
        Nothing -> expectedNofibValue "no-such-kernel" == Nothing
        Just _ -> False)
    "missing lookup"
  fails <- readIORef ref
  putStrLn ("W212 SUMMARY failures=" ++ show fails)
  if fails /= 0
    then hPutStrLn stderr "w212-clr-runner-foldl-probe: FAILURES" >> exitFailure
    else return ()
"""


def owned_text(name: str) -> str:
    return (CLR / name).read_text(encoding="utf-8")


class SourcePinsTest(unittest.TestCase):
    """Regression: qualified folds and zero partial calls in owned code."""

    def test_qualified_foldl_import_where_used(self) -> None:
        for name in FOLD_MODULES:
            text = owned_text(name)
            self.assertIn(
                "import qualified Data.List (foldl')", text,
                "qualified foldl' import missing in " + name)
            self.assertIn(
                "Data.List.foldl'", text,
                "qualified foldl' use missing in " + name)

    def test_no_unqualified_foldl_import(self) -> None:
        for name in OWNED:
            text = owned_text(name)
            self.assertNotRegex(
                text, r"(?m)^import Data\.List \(.*foldl'",
                "unqualified foldl' import in " + name)

    def test_no_bare_foldl_in_code(self) -> None:
        for name in OWNED:
            clean = strip_noise(owned_text(name))
            stripped = clean.replace("Data.List.foldl'", "")
            for i, line in enumerate(stripped.splitlines(), 1):
                if line.strip().startswith("import"):
                    continue
                self.assertNotIn(
                    "foldl'", line, "bare foldl' at %s:%d" % (name, i))

    def test_zero_partial_calls_in_code(self) -> None:
        for name in OWNED:
            clean = strip_noise(owned_text(name))
            self.assertEqual(
                PARTIAL.findall(clean), [],
                "partial Prelude call in " + name)

    def test_oracle_total_helpers_present(self) -> None:
        text = owned_text("ClrNofibHarness.hs")
        self.assertIn("maxList (x : xs) = foldl max x xs", text)
        self.assertIn("maxList [] = 0", text)
        self.assertIn("maxList (map flipsCount", text)
        self.assertIn("case foldl step", text)
        self.assertNotIn("head (foldl", strip_noise(text))
        self.assertNotIn("maximum (map", strip_noise(text))

    def test_entry_arity_diagnostic_preserved(self) -> None:
        self.assertIn("no unique entry method",
                      owned_text("ClrNofibLiveExe.hs"))
        self.assertIn("argument count for",
                      owned_text("ClrNofibLiveExe.hs"))


class StrictBuildProbeTest(unittest.TestCase):
    """Strict build plus runtime + / - / regression triad."""

    @classmethod
    def setUpClass(cls) -> None:
        tmp = Path(tempfile.mkdtemp(prefix="w212-clr-runner-foldl-"))
        cls.tmp = tmp
        (tmp / "obj").mkdir(parents=True)
        (tmp / "bin").mkdir(parents=True)
        probe = tmp / "W212ClrRunnerFoldlProbe.hs"
        probe.write_text(PROBE, encoding="utf-8")
        env = base_env()
        cls.env = env
        cls.probe_bin = tmp / "bin" / "w212-clr-runner-foldl-probe"
        obj = str(tmp / "obj")
        cls.build_proc = run(
            [NIX_GHC, "--make", "-j2", *STRICT_FLAGS,
             *INCLUDES,
             "-i" + str(tmp), str(probe),
             "-hidir", obj, "-odir", obj, "-outputdir", obj,
             "-o", str(cls.probe_bin)],
            env,
            timeout=1500,
        )
        if cls.build_proc.returncode == 0:
            cls.probe_proc = run([str(cls.probe_bin)], env, timeout=600)
            cls.probe_output = cls.probe_proc.stdout
        else:
            cls.probe_proc = None
            cls.probe_output = ""

    def test_regression_strict_probe_build_clean(self) -> None:
        self.assertEqual(
            self.build_proc.returncode,
            0,
            msg="strict -Wall -Werror build of the w212 slice failed:\n"
            + self.build_proc.stdout[-4000:],
        )

    def test_regression_probe_zero_failures(self) -> None:
        """Failing-first reproducer: every new total shape must hold."""
        self.assertIsNotNone(self.probe_proc, msg="strict build failed first")
        assert self.probe_proc is not None
        self.assertEqual(
            self.probe_proc.returncode,
            0,
            msg="w212 clr-runner-foldl probe reported failures:\n"
            + self.probe_output[-4000:],
        )
        self.assertIn("W212 SUMMARY failures=0", self.probe_output)

    def test_regression_all_cases_present(self) -> None:
        """No case may silently disappear from the probe."""
        self.assertIsNotNone(self.probe_proc, msg="strict build failed first")
        for name in EXPECTED:
            with self.subTest(case=name):
                self.assertIn(
                    f"W212 {name} PASS", self.probe_output,
                    msg=f"probe case missing or failing: {name}\n"
                    + self.probe_output[-2000:],
                )

    def test_regression_cases_pass(self) -> None:
        self.assertIsNotNone(self.probe_proc, msg="strict build failed first")
        for name in [n for n in EXPECTED if n.startswith("r-")]:
            with self.subTest(case=name):
                self.assertIn(f"W212 {name} PASS", self.probe_output)

    def test_no_stray_build_products_in_repo(self) -> None:
        """Tempdir hidir/odir/outputdir: zero .hi/.o under native-hs/."""
        strays = []
        for root, _, files in os.walk(ROOT / "native-hs"):
            for f in files:
                if f.endswith(".hi") or f.endswith(".o"):
                    strays.append(os.path.join(root, f))
        self.assertEqual(strays, [])

    def test_positive_cases_pass(self) -> None:
        self.assertIsNotNone(self.probe_proc, msg="strict build failed first")
        for name in [n for n in EXPECTED if n.startswith("p-")]:
            with self.subTest(case=name):
                self.assertIn(f"W212 {name} PASS", self.probe_output)

    def test_negative_cases_refused(self) -> None:
        self.assertIsNotNone(self.probe_proc, msg="strict build failed first")
        for name in [n for n in EXPECTED if n.startswith("n-")]:
            with self.subTest(case=name):
                self.assertIn(f"W212 {name} PASS", self.probe_output)

    def test_negative_no_fail_lines(self) -> None:
        self.assertIsNotNone(self.probe_proc, msg="strict build failed first")
        self.assertNotIn(" FAIL", self.probe_output)


if __name__ == "__main__":
    unittest.main()


