# SPDX-License-Identifier: Apache-2.0
"""INV-QUAL-007 triad for the perf/native-llvm-rem-b3 slice.

Defect (all in ``native-hs/llvm/``, all reachable from host-side
corpus/runner/harness builders over scaled inputs):

* triple ``filter``/``length`` traversals: ``countCasts`` (runner and
  harness) and ``castCounts`` (bench suite) scanned the disassembly
  lines three times; ``mean``/``timeBinary``/geomean swept sample
  lists two to three times (``sum``/``length``/``map``);
* left-nested ``(++)`` report splices: ``evidenceLine`` (18
  fragments), ``kernelCell``/``benchReport``, ``renderResult``/
  ``renderReport`` rebuilt every row per field;
* ``concat``/``mapM`` directory walks built an intermediate
  list-of-lists in ``walkFiles`` (twice);
* repeated per-line work: ``definesGlobal`` rebuilt the
  ``"@name ="`` prefix per line; ``genArgs``/``linkArgs`` chained
  ``(++)`` over argument chunks;
* repeated linear probes: no O(1)/O(log N) census or lookup existed
  for campaign cells, kernels, or NoFib programs.

Fix (see Note [B3 LLVM Corpus Perf] in
``LlvmPhaseBExpandedRunner``): one strict ``foldl'`` carrying all
counters (counts, means, geomean, census); ``ShowS`` difference-list
pipelines materialized once (``evidenceLine``, ``kernelCell``,
``benchReport``, ``renderResult``, ``renderReport``, ``castsJson``);
difference-list ``walkFiles``; hoisted ``definesGlobal`` prefix;
``appendB3`` chunk splices; strict single-pass ``Map``/``Set``
indexes (``workItemIndexB3``, ``nofibProgIndexB3``, ``kernelIndexB3``,
``progIndexB3``) plus census trios. No new flags; every emitted
byte is unchanged.

INV-QUAL-007 triad mapping (legs live in
``PerfNativeLlvmRemB3Check`` plus the two ``Main``-module probes
below, which compile the real ``Main`` sources under renamed module
headers because two ``module Main`` units cannot link into one
check binary):

* regression: quadratic spellings are gone from the tree while fix
  markers are present; the check censes every cell/program/item and
  pins ``evidenceLine`` to byte-exact goldens; probes pin
  ``kernelCell``/``benchReport``/``renderResult``/``renderReport``
  goldens;
* positive (+): valid lookups resolve through every new index, the
  4x scaling leg stays under a linear budget, and every owned file
  (plus the check) still compiles ``-Wall -Werror``;
* negative (-): unknown names miss, empty inputs fail closed
  (``NaN`` means, zero casts, empty walks), declaration-only and
  ``external`` lines never count as definitions.
"""

from __future__ import annotations

import os
import shutil
import subprocess
import tempfile
import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
LLVM_DIR = ROOT / "native-hs" / "llvm"
CHECK = LLVM_DIR / "PerfNativeLlvmRemB3Check.hs"
CBITS = LLVM_DIR / "cbits" / "wo60_clock.c"

OWNED = [
    Path("native-hs/llvm/LlvmBitcodeAst.hs"),
    Path("native-hs/llvm/LlvmPhaseBExpandedCorpus.hs"),
    Path("native-hs/llvm/LlvmPhaseBExpandedCorpus2.hs"),
    Path("native-hs/llvm/LlvmPhaseBExpandedCorpus3.hs"),
    Path("native-hs/llvm/LlvmPhaseBExpandedRunner.hs"),
    Path("native-hs/llvm/LlvmPhaseBNofibSuite.hs"),
    Path("native-hs/llvm/MstgLlvmBenchSuite.hs"),
    Path("native-hs/llvm/MstgLlvmNofibHarness.hs"),
]
NEW_FILES = [
    Path("native-hs/llvm/PerfNativeLlvmRemB3Check.hs"),
    Path("tests/bench/test_perf_native_llvm_rem_b3_triad.py"),
]
ALLOWED = frozenset(OWNED + NEW_FILES)

# Quadratic/multi-pass spellings: absent from the fixed tree. Each
# entry is (relative path, exact substring).
DEFECT_SHAPES = (
    ("native-hs/llvm/LlvmPhaseBExpandedRunner.hs",
     'length (filter (has "ptrtoint")'),
    ("native-hs/llvm/LlvmPhaseBExpandedRunner.hs",
     'showTriple (a, b, c) = "[" ++ show a'),
    ("native-hs/llvm/MstgLlvmBenchSuite.hs",
     "count needle = length (filter"),
    ("native-hs/llvm/MstgLlvmBenchSuite.hs",
     "fmap concat (mapM (walkEntry dir) entries)"),
    ("native-hs/llvm/MstgLlvmBenchSuite.hs",
     "sum dts / fromIntegral (length dts)"),
    ("native-hs/llvm/MstgLlvmBenchSuite.hs",
     '"got_casts\\":" ++ castsJson (krGotCasts kr)'),
    ("native-hs/llvm/MstgLlvmNofibHarness.hs",
     'ptrtoints = length (filter (has "ptrtoint")'),
    ("native-hs/llvm/MstgLlvmNofibHarness.hs",
     "fmap concat (mapM (walkEntry dir) entries)"),
    ("native-hs/llvm/MstgLlvmNofibHarness.hs",
     'concat [["--from-jstg-mod"'),
    ("native-hs/llvm/MstgLlvmNofibHarness.hs",
     "mean xs = sum xs / fromIntegral (length xs)"),
    ("native-hs/llvm/MstgLlvmNofibHarness.hs",
     "foldr total (0, 0, 0) counts"),
    ("native-hs/llvm/MstgLlvmNofibHarness.hs",
     'jsonStr "benchmark" ++ ": " ++ jsonStr (rBench r)'),
)

# Fix markers every green tree must carry.
FIX_MARKERS = (
    ("native-hs/llvm/LlvmPhaseBExpandedRunner.hs",
     "Note [B3 LLVM Corpus Perf]"),
    ("native-hs/llvm/LlvmPhaseBExpandedRunner.hs", "appendB3"),
    ("native-hs/llvm/LlvmPhaseBExpandedRunner.hs", "workItemIndexB3"),
    ("native-hs/llvm/LlvmPhaseBExpandedRunner.hs",
     "countCasts ll = foldl'"),
    ("native-hs/llvm/LlvmPhaseBExpandedRunner.hs",
     "evidenceLine wi be = pipeline"),
    ("native-hs/llvm/LlvmPhaseBExpandedCorpus.hs", "benchCellCountB3"),
    ("native-hs/llvm/LlvmPhaseBExpandedCorpus.hs", "benchCellNameSetB3"),
    ("native-hs/llvm/LlvmPhaseBExpandedCorpus.hs", "memberBenchB3"),
    ("native-hs/llvm/LlvmPhaseBNofibSuite.hs", "nofibProgIndexB3"),
    ("native-hs/llvm/LlvmPhaseBNofibSuite.hs", "lookupNofibB3"),
    ("native-hs/llvm/MstgLlvmBenchSuite.hs", "meanOf"),
    ("native-hs/llvm/MstgLlvmBenchSuite.hs", "kernelIndexB3"),
    ("native-hs/llvm/MstgLlvmBenchSuite.hs", "castCounts ll = foldl'"),
    ("native-hs/llvm/MstgLlvmNofibHarness.hs", "meanB3"),
    ("native-hs/llvm/MstgLlvmNofibHarness.hs", "geoMeanB3"),
    ("native-hs/llvm/MstgLlvmNofibHarness.hs", "progIndexB3"),
    ("native-hs/llvm/MstgLlvmNofibHarness.hs", "countCasts ll = foldl'"),
)

# Name-based routing the slice must not add (INV-QUAL-006: zero
# benchmark special-casing). Scoped to added lines of the .hs
# sources so pre-existing call sites never fail this gate.
ROUTING_PATTERNS = (
    'kBench ==',
    'bcBench ==',
    'npName ==',
    'pBench ==',
    'rBench ==',
    '== "tak"',
    '== "fib"',
    '== "rfib"',
)

# Toggle/env mechanisms the slice must not add (no new flags).
MECHANISM_TOKENS = (
    "getEnv",
    "lookupEnv",
    "getArgs",
    "getOpt",
    "System.Environment",
    "setEnv",
)

PINNED_GHC_DEFAULT = (
    "/nix/store/cl4yyabnr48mw07ysydiq00lm7605sjk-ghc-9.14.1/bin/ghc"
)

BUILD_FLAGS = [
    "--make", "-O1", "-Wall", "-Werror", "-Wincomplete-patterns",
    "-threaded", "-rtsopts",
]


def resolve_ghc() -> str | None:
    """Pinned ``$GHC`` first, then ``PATH``; ``None`` when absent."""
    for cand in (os.environ.get("GHC"), PINNED_GHC_DEFAULT):
        if cand and os.path.isfile(cand) and os.access(cand, os.X_OK):
            return cand
    found = shutil.which("ghc")
    return found


PROBE_BENCH_SRC = r"""module Main (main) where

import BenchProbe
  ( Kernel (..)
  , KernelResult (..)
  , Timed (..)
  , benchReport
  , castCounts
  , castsJson
  , joinWith
  , kernelCell
  , kernelCountB3
  , kernelIndexB3
  , kernels
  , lookupKernelB3
  , meanOf
  , walkEntry
  , walkFiles
  )

import Data.List (isInfixOf)
import qualified Data.Map.Strict as Map
import System.Directory (createDirectoryIfMissing, listDirectory)
import System.Exit (exitFailure, exitSuccess)
import System.FilePath ((</>))
import System.IO (hPutStrLn, stderr)

-- | Independent reference: the pre-fix three-pass spelling.
refCounts :: String -> (Int, Int, Int)
refCounts ll =
  (count "ptrtoint", count "inttoptr", length (filter isPtrBitcast lns))
  where
    lns = lines ll
    count needle = length (filter (needle `isInfixOf`) lns)
    isPtrBitcast l = "bitcast" `isInfixOf` l && "ptr" `isInfixOf` l

-- | Independent reference: the pre-fix two-pass mean.
refMean :: [Double] -> Double
refMean xs = sum xs / fromIntegral (length xs)

-- | Independent reference: the pre-fix concat/mapM walk.
refWalk :: FilePath -> IO [FilePath]
refWalk dir = do
  entries <- listDirectory dir
  fmap concat (mapM (walkEntry dir) entries)

sameDouble :: Double -> Double -> Bool
sameDouble a b
  | isNaN a && isNaN b = True
  | otherwise = a == b

type Check = (String, Bool)

runChecks :: String -> [Check] -> IO Bool
runChecks tag checks = do
  let bad = [n | (n, ok) <- checks, not ok]
  if null bad
    then do
      putStrLn ("PASS " ++ tag ++ " (" ++ show (length checks) ++ " asserts)")
      return True
    else do
      putStrLn ("FAIL " ++ tag ++ " (" ++ show (length bad) ++ "/"
        ++ show (length checks) ++ ")")
      mapM_ (hPutStrLn stderr . ("  failed: " ++)) (take 10 bad)
      return False

fixtureDis :: String
fixtureDis = unlines
  [ "define i64 @f() {"
  , "  %x = ptrtoint ptr %p to i64"
  , "  %y = inttoptr i64 %x to ptr"
  , "  %z = bitcast ptr %p to ptr"
  , "  %w = bitcast i32 1 to i32 2"
  , "  %v = add i64 %x, 1"
  , "  ret i64 %v"
  , "}"
  ]

goldenKernelCell :: String
goldenKernelCell = "    {\"benchmark\":\"collatz\",\"variant\":\"default\",\"mode\":\"warm-jit\",\"runtime\":\"llvm_phaseb\",\"blocks\":3,\"native_blocks\":3,\"jvm_blocks\":3,\"native_mean_ns\":1000000.0,\"jvm_mean_ns\":3000000.0,\"llvm_mean_ns\":3000000.0,\"ratio\":3.0,\"classification\":\"regression\",\"fat_mean_ns\":2000000.0,\"fat_ratio\":2.0,\"got_mean_ns\":3000000.0,\"got_ratio\":3.0,\"got_vs_fat\":1.5,\"fat_casts\":[0,0,0],\"got_casts\":[1,0,1]}"

goldenBenchReport :: String
goldenBenchReport = "{\n\"tool\":\"mstg-llvm-bench-suite\",\n\"backend\":\"llvm_phaseb\",\n\"pipelines\":[\"ghc-o2-baseline\",\"phaseb-fat-slot\",\"phaseb-got\"],\n\"cells\":[\n" ++ goldenKernelCell ++ "\n]\n}\n"

main :: IO ()
main = do
  let kr = case kernels of
        [] -> error "BenchProbeSelf: no kernels"
        (k : _) -> KernelResult k (Timed 1.0 "out\n")
          (Timed 2.0 "out\n") (Timed 3.0 "out\n") (0, 0, 0) (1, 0, 1)
      stems = [kStem k | k <- kernels]
      tree = "/tmp/remb3-walktree-bench"
  createDirectoryIfMissing True (tree </> "sub" </> "deep")
  writeFile (tree </> "a.hs") "a"
  writeFile (tree </> "sub" </> "b.hs") "b"
  writeFile (tree </> "sub" </> "deep" </> "c.hs") "c"
  got <- walkFiles tree
  ref <- refWalk tree
  ok1 <- runChecks "bench-regression"
    [ ("kernel count 8", kernelCountB3 == 8)
    , ("kernels length agrees", length kernels == kernelCountB3)
    , ("castsJson zeros", castsJson (0, 0, 0) == "[0,0,0]")
    , ("castsJson triple", castsJson (3, 1, 2) == "[3,1,2]")
    , ("kernelCell golden", kernelCell kr 3 == goldenKernelCell)
    , ("benchReport golden", benchReport [kr] 3 == goldenBenchReport)
    , ("castCounts golden", castCounts "define i64 @f() {\n  %x = ptrtoint ptr %p to i64\n}\n" == (1, 0, 0))
    , ("joinWith golden", joinWith ", " ["a", "b"] == "a, b")
    ]
  ok2 <- runChecks "bench-positive"
    [ ("lookup fib", case lookupKernelB3 "fib" of
        Just k -> kBench k == "fib" && kVariant k == "default"
        Nothing -> False)
    , ("index size", Map.size kernelIndexB3 == length kernels)
    , ("every stem resolves",
        all (\s -> case lookupKernelB3 s of
          Just k -> kStem k == s
          Nothing -> False) stems)
    , ("meanOf basic", meanOf [1.0, 2.0, 3.0] == 2.0)
    , ("walkFiles order", got == ref)
    ]
  ok3 <- runChecks "bench-negative"
    [ ("lookup miss", case lookupKernelB3 "no-such-kernel" of
        Nothing -> True
        Just _ -> False)
    , ("meanOf empty NaN", isNaN (meanOf []))
    , ("castCounts empty", castCounts "" == (0, 0, 0))
    , ("castCounts i64 clean", castCounts "  %x = add i64 1, 2\n" == (0, 0, 0))
    ]
  ok4 <- runChecks "bench-parity"
    [ ("castCounts parity", castCounts fixtureDis == refCounts fixtureDis)
    , ("meanOf parity", sameDouble (meanOf [0.1, 0.2, 0.3]) (refMean [0.1, 0.2, 0.3]))
    , ("meanOf empty parity", sameDouble (meanOf []) (refMean []))
    ]
  if ok1 && ok2 && ok3 && ok4 then exitSuccess else exitFailure
"""

PROBE_HARNESS_SRC = r"""module Main (main) where

import HarnessProbe
  ( ProgResult (..)
  , Program (..)
  , allPrograms
  , countCasts
  , definesGlobal
  , geoMeanB3
  , lookupProgB3
  , meanB3
  , memberProgB3
  , progCountB3
  , progIndexB3
  , progNameSetB3
  , renderReport
  , renderResult
  , walkEntry
  , walkFiles
  )

import Data.List (isInfixOf)
import qualified Data.Map.Strict as Map
import qualified Data.Set as Set
import System.Directory (createDirectoryIfMissing, listDirectory)
import System.Exit (exitFailure, exitSuccess)
import System.FilePath ((</>))
import System.IO (hPutStrLn, stderr)

-- | Independent reference: the pre-fix three-pass spelling.
refCounts :: String -> (Int, Int, Int)
refCounts ll = (count "ptrtoint", count "inttoptr", countBitcast)
  where
    lns = lines ll
    count needle = length (filter (needle `isInfixOf`) lns)
    countBitcast =
      length (filter (\l -> "bitcast" `isInfixOf` l && "ptr" `isInfixOf` l) lns)

-- | Independent reference: the pre-fix two-pass mean.
refMean :: [Double] -> Double
refMean xs = sum xs / fromIntegral (length xs)

-- | Independent reference: the pre-fix three-pass geomean.
refGeo :: [Double] -> Double
refGeo [] = 0
refGeo rs = exp (sum (map log rs) / fromIntegral (length rs))

-- | Independent reference: the pre-fix concat/mapM walk.
refWalk :: FilePath -> IO [FilePath]
refWalk dir = do
  entries <- listDirectory dir
  fmap concat (mapM (walkEntry dir) entries)

sameDouble :: Double -> Double -> Bool
sameDouble a b
  | isNaN a && isNaN b = True
  | otherwise = a == b

type Check = (String, Bool)

runChecks :: String -> [Check] -> IO Bool
runChecks tag checks = do
  let bad = [n | (n, ok) <- checks, not ok]
  if null bad
    then do
      putStrLn ("PASS " ++ tag ++ " (" ++ show (length checks) ++ " asserts)")
      return True
    else do
      putStrLn ("FAIL " ++ tag ++ " (" ++ show (length bad) ++ "/"
        ++ show (length checks) ++ ")")
      mapM_ (hPutStrLn stderr . ("  failed: " ++)) (take 10 bad)
      return False

fixtureDis :: String
fixtureDis = unlines
  [ "define i64 @f() {"
  , "  %x = ptrtoint ptr %p to i64"
  , "  %y = inttoptr i64 %x to ptr"
  , "  %z = bitcast ptr %p to ptr"
  , "  ret i64 0"
  , "}"
  ]

fixtureGot :: String
fixtureGot = unlines
  [ "; ModuleID = 'Main'"
  , "declare ptr @llvm.memcpy.p0.p0.i64(ptr, ptr, i64, i1)"
  , "@__ghc_entry_got = internal global [2 x ptr] zeroinitializer"
  , "  @__ghc_info_table = internal global [1 x i64] zeroinitializer"
  , "external global i64 @sneaky"
  ]

goldenRenderResult :: String
goldenRenderResult = "{\"benchmark\": \"rfib\", \"category\": \"imaginary\", \"ok\": true, \"status\": \"ok (byte-identical)\", \"native_ms\": 1.5, \"llvm_ms\": 1.6, \"ratio_jvm_native\": 1.0666666666666667}"

goldenRenderReport :: String
goldenRenderReport = "{\"host\": \"host0\", \"backend\": \"llvm_phaseb\", \"results\": [" ++ goldenRenderResult ++ "]}"

main :: IO ()
main = do
  let r = ProgResult "rfib" "imaginary" True "ok (byte-identical)" 1.5 1.6
        1.0666666666666667
      names = [pBench p | p <- allPrograms]
      tree = "/tmp/remb3-walktree-harness"
  createDirectoryIfMissing True (tree </> "sub" </> "deep")
  writeFile (tree </> "a.hs") "a"
  writeFile (tree </> "sub" </> "b.hs") "b"
  writeFile (tree </> "sub" </> "deep" </> "c.hs") "c"
  got <- walkFiles tree
  ref <- refWalk tree
  ok1 <- runChecks "harness-regression"
    [ ("program count 12", progCountB3 == 12)
    , ("programs length agrees", length allPrograms == progCountB3)
    , ("names distinct", Set.size progNameSetB3 == 12)
    , ("renderResult golden", renderResult r == goldenRenderResult)
    , ("renderReport golden", renderReport "host0" [r] == goldenRenderReport)
    , ("countCasts triple", countCasts fixtureDis == (1, 1, 1))
    , ("definesGlobal got", definesGlobal fixtureGot "__ghc_entry_got")
    , ("definesGlobal info", definesGlobal fixtureGot "__ghc_info_table")
    ]
  ok2 <- runChecks "harness-positive"
    [ ("lookup rfib", case lookupProgB3 "rfib" of
        Just p -> pBench p == "rfib"
        Nothing -> False)
    , ("index size", Map.size progIndexB3 == length allPrograms)
    , ("every name resolves",
        all (\n -> case lookupProgB3 n of
          Just p -> pBench p == n
          Nothing -> False) names)
    , ("memberProg rfib", memberProgB3 "rfib")
    , ("meanB3 basic", meanB3 [2.0, 4.0] == 3.0)
    , ("geoMeanB3 basic", geoMeanB3 [1.0, 4.0] == 2.0)
    , ("walkFiles order", got == ref)
    ]
  ok3 <- runChecks "harness-negative"
    [ ("lookup miss", case lookupProgB3 "no-such-prog" of
        Nothing -> True
        Just _ -> False)
    , ("memberProg miss", not (memberProgB3 "no-such-prog"))
    , ("meanB3 empty NaN", isNaN (meanB3 []))
    , ("geoMeanB3 empty zero", geoMeanB3 [] == 0)
    , ("countCasts empty", countCasts "" == (0, 0, 0))
    , ("definesGlobal declare-only",
        not (definesGlobal fixtureGot "llvm.memcpy.p0.p0.i64"))
    , ("definesGlobal external", not (definesGlobal fixtureGot "sneaky"))
    , ("definesGlobal empty", not (definesGlobal "" "x"))
    ]
  ok4 <- runChecks "harness-parity"
    [ ("countCasts parity", countCasts fixtureDis == refCounts fixtureDis)
    , ("meanB3 parity", sameDouble (meanB3 [0.1, 0.2, 0.3]) (refMean [0.1, 0.2, 0.3]))
    , ("meanB3 empty parity", sameDouble (meanB3 []) (refMean []))
    , ("geoMeanB3 parity",
        sameDouble (geoMeanB3 [1.0, 2.0, 4.0]) (refGeo [1.0, 2.0, 4.0]))
    , ("geoMeanB3 empty parity", geoMeanB3 [] == refGeo [])
    ]
  if ok1 && ok2 && ok3 && ok4 then exitSuccess else exitFailure
"""


def _run(cmd: list[str], cwd: Path, timeout_s: int = 600) -> subprocess.CompletedProcess[str]:
    return subprocess.run(
        [str(c) for c in cmd],
        cwd=str(cwd),
        capture_output=True,
        text=True,
        timeout=timeout_s,
    )


class RemB3Triad(unittest.TestCase):
    """INV-QUAL-007 triad for the rem-b3 single-pass slice."""

    @classmethod
    def setUpClass(cls) -> None:
        ghc = resolve_ghc()
        if ghc is None:
            raise unittest.SkipTest("no GHC available (set $GHC)")
        cls.ghc = ghc
        cls.work = Path(tempfile.mkdtemp(prefix="remb3-triad-"))
        (cls.work / "obj").mkdir()
        (cls.work / "bin").mkdir()
        # Renamed copies of the two `module Main` units: two `Main`
        # modules cannot link into one binary, so the probes compile
        # the real sources under probe names (one-line header swap).
        for src, mod in (
            (LLVM_DIR / "MstgLlvmBenchSuite.hs", "BenchProbe"),
            (LLVM_DIR / "MstgLlvmNofibHarness.hs", "HarnessProbe"),
        ):
            text = src.read_text()
            header = "module Main\n"
            assert text.count(header) == 1, src
            (cls.work / f"{mod}.hs").write_text(
                text.replace(header, f"module {mod}\n", 1)
            )
        (cls.work / "ProbeBench.hs").write_text(PROBE_BENCH_SRC)
        (cls.work / "ProbeHarness.hs").write_text(PROBE_HARNESS_SRC)
        inc = [f"-i{LLVM_DIR}", f"-i{cls.work}"]
        cls.check_bin = cls.work / "bin" / "remb3-check"
        build = _run(
            [ghc, *BUILD_FLAGS, *inc, str(CHECK), str(CBITS),
             "-outputdir", str(cls.work / "obj"),
             "-o", str(cls.check_bin)],
            ROOT,
        )
        assert build.returncode == 0, (
            "check build failed:\n" + build.stdout + "\n" + build.stderr
        )
        run = _run([cls.check_bin], ROOT)
        cls.check_out = run.stdout + run.stderr
        cls.check_rc = run.returncode
        cls.probe_out: dict[str, str] = {}
        cls.probe_rc: dict[str, int] = {}
        for name, probe in (("bench", "ProbeBench"), ("harness", "ProbeHarness")):
            obj = cls.work / f"obj-{name}"
            obj.mkdir()
            bld = _run(
                [ghc, *BUILD_FLAGS, *inc, str(cls.work / f"{probe}.hs"),
                 "-outputdir", str(obj),
                 "-o", str(cls.work / "bin" / probe)],
                ROOT,
            )
            assert bld.returncode == 0, (
                f"{name} probe build failed:\n" + bld.stdout + "\n" + bld.stderr
            )
            pr = _run([cls.work / "bin" / probe], ROOT)
            cls.probe_out[name] = pr.stdout + pr.stderr
            cls.probe_rc[name] = pr.returncode

    # -- regression ----------------------------------------------------
    def test_regression_source_shapes(self) -> None:
        """Quadratic spellings are gone; fix markers are present."""
        for rel, snippet in DEFECT_SHAPES:
            text = (ROOT / rel).read_text()
            self.assertNotIn(
                snippet, text, f"quadratic shape survives in {rel}"
            )
        for rel, marker in FIX_MARKERS:
            text = (ROOT / rel).read_text()
            self.assertIn(marker, text, f"fix marker missing in {rel}")
        self.assertTrue(CHECK.is_file())
        # Pre-fix parent still carries at least one defect spelling
        # (the exact failing-first shape); best-effort when history
        # is available.
        try:
            parent = _run(
                ["git", "rev-parse", "HEAD~1"], ROOT
            ).stdout.strip()
            shown = _run(
                ["git", "show", f"{parent}:native-hs/llvm/MstgLlvmNofibHarness.hs"],
                ROOT,
            )
            if shown.returncode == 0:
                self.assertIn(
                    "ptrtoints = length (filter", shown.stdout,
                    "parent lacks the pre-fix defect shape",
                )
        except (OSError, IndexError):
            self.skipTest("no git history available")

    def test_regression_scope_guard(self) -> None:
        """Only owned files may differ under the scoped paths."""
        res = _run(
            ["git", "status", "--porcelain", "--untracked-files=no",
             "--", "jvm", "native-hs", "scripts", "tests"],
            ROOT,
        )
        self.assertEqual(res.returncode, 0, res.stderr)
        for line in res.stdout.splitlines():
            path = line[3:].strip().split(" -> ")[-1]
            self.assertIn(
                Path(path), ALLOWED, f"out-of-scope modification: {line}"
            )

    def test_regression_check_binary(self) -> None:
        self.assertEqual(self.check_rc, 0, self.check_out)
        self.assertIn("failed=0", self.check_out)
        for leg in (
            "regression census",
            "regression goldens",
            "regression index agreement",
            "positive lookups",
            "positive scaling",
            "negative fail-closed",
        ):
            self.assertIn(f"Pass: {leg}", self.check_out)

    # -- positive (+) ---------------------------------------------------
    def test_positive_warning_clean(self) -> None:
        """Every owned file plus the check compiles -Wall -Werror."""
        for rel in [*OWNED, *NEW_FILES]:
            if rel.suffix != ".hs":
                continue
            if rel.name == "PerfNativeLlvmRemB3Check.hs":
                continue  # built in setUpClass with the same flags
            res = _run(
                [self.ghc, "-Wall", "-Werror", "-Wincomplete-patterns",
                 "-fno-code", "--make", f"-i{LLVM_DIR}", str(ROOT / rel),
                 "-outputdir", str(self.work / "obj")],
                ROOT,
            )
            self.assertEqual(res.returncode, 0, f"{rel}:\n{res.stderr}")

    def test_positive_probes(self) -> None:
        for name in ("bench", "harness"):
            self.assertEqual(self.probe_rc[name], 0, self.probe_out[name])
            for leg in ("regression", "positive", "negative", "parity"):
                self.assertIn(f"PASS {name}-{leg}", self.probe_out[name])
            self.assertNotIn("FAIL", self.probe_out[name])

    def test_positive_scaling_budget(self) -> None:
        """4x fixture stays within the linear budget (ratio < 8)."""
        self.assertIn("positive scaling", self.check_out)
        line = next(
            ln for ln in self.check_out.splitlines() if "ratio=" in ln
        )
        ratio = float(line.split("ratio=")[1].split()[0])
        self.assertLess(ratio, 8.0)

    def test_positive_no_new_mechanisms(self) -> None:
        """Added .hs lines add no flags/env toggles or routing."""
        try:
            diff = _run(
                ["git", "diff", "HEAD~1", "HEAD", "--", "native-hs"],
                ROOT,
            )
            if diff.returncode != 0 or not diff.stdout.strip():
                self.skipTest("no HEAD~1 diff available")
            per_file: dict[str, list[str]] = {}
            current = ""
            for ln in diff.stdout.splitlines():
                if ln.startswith("+++ b/"):
                    current = ln[len("+++ b/"):]
                    per_file[current] = []
                elif ln.startswith("+") and not ln.startswith("+++"):
                    per_file.setdefault(current, []).append(ln[1:])
        except OSError:
            self.skipTest("no git history available")
        for path, added in per_file.items():
            is_check = path.endswith("Check.hs")
            for line in added:
                # Routing bans apply to product code only; the check
                # itself asserts on named fixtures by design.
                if not is_check:
                    for pat in ROUTING_PATTERNS:
                        self.assertNotIn(pat, line, f"routing added: {line}")
                for tok in MECHANISM_TOKENS:
                    self.assertNotIn(tok, line, f"mechanism added: {line}")

    # -- negative (-) ----------------------------------------------------
    def test_negative_fail_closed(self) -> None:
        """Misses and empty inputs fail closed, never crash."""
        self.assertIn("Pass: negative fail-closed", self.check_out)
        for name in ("bench", "harness"):
            self.assertIn(f"PASS {name}-negative", self.probe_out[name])

    def test_negative_refusal_strings_stable(self) -> None:
        """Error/exit strings keep their exact legacy bytes."""
        harness = (LLVM_DIR / "MstgLlvmNofibHarness.hs").read_text()
        for needle in (
            '"MstgLlvmNofibHarness: internal: expected one module"',
            '"unknown flag: "',
            '"--blocks needs a positive integer"',
        ):
            self.assertIn(needle, harness)


if __name__ == "__main__":
    unittest.main(verbosity=2)
