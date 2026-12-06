-- SPDX-License-Identifier: Apache-2.0
-- Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
-- | Self-contained verification for the @perf/native-llvm-rem-b3@ slice:
-- Haskell O(N log N) single-pass optimization of the remainder of the
-- LLVM Phase B corpus/runner/harness hot paths under @native-hs/llvm/@.
--
-- The slice keeps every emitted byte identical while moving the
-- remaining multi-pass host code to strict single-pass builders
-- (see Note [B3 LLVM Corpus Perf] in 'LlvmPhaseBExpandedRunner';
-- INV-QUAL-006: no benchmark-name special-casing, no new flags):
--
-- * 'LlvmPhaseBExpandedRunner': 'countCasts' (three 'filter' passes
--   become one strict 'foldl''), 'evidenceLine' (left-nested @(++)@
--   becomes one 'ShowS' pipeline via 'jstrS'), 'allWorkItems' joins
--   (left-nested @(++)@ becomes 'appendB3'), plus 'workItemCountB3',
--   'workItemIndexB3' and 'lookupWorkB3'.
-- * 'LlvmPhaseBExpandedCorpus': 'benchCellCountB3',
--   'benchCellNameSetB3' and 'memberBenchB3' shared by all three
--   corpus slices.
-- * 'LlvmPhaseBNofibSuite': 'nofibProgCountB3',
--   'nofibProgNameSetB3', 'memberNofibB3', 'nofibProgIndexB3' and
--   'lookupNofibB3'.
-- * 'MstgLlvmBenchSuite' (behavior pinned via source goldens and the
--   triad probe; @Main@ modules cannot be imported twice): single
--   pass 'castCounts', difference-list 'walkFiles', single-pass
--   'meanOf', and 'ShowS' 'castsJson'\/'kernelCell'\/'benchReport',
--   plus 'kernelIndexB3'\/'lookupKernelB3'.
-- * 'MstgLlvmNofibHarness' (same probe coverage): single-pass
--   'countCasts', difference-list 'walkFiles', hoisted
--   'definesGlobal' prefix, 'ShowS'
--   'renderResult'\/'renderReport', 'appendB3' 'genArgs' splices,
--   single-pass 'meanB3'\/'geoMeanB3', strict triple sums, plus
--   'progIndexB3'\/'lookupProgB3'.
--
-- Every leg prints @Pass@\/@FAIL@ with evidence; the binary exits
-- nonzero on any @FAIL@. Leg coverage follows the INV-QUAL-007
-- triad: regression pins (exact cell counts, golden JSON lines,
-- index\/census agreement), positive pins (valid lookups, scaled
-- single-pass behavior), and negative pins (lookup misses,
-- zero-cast text, empty inputs fail closed deterministically).
--
-- Build (artifacts stay outside the worktree):
--
-- @
-- $GHC --make -O1 -Wall -Werror -Wincomplete-patterns -threaded -rtsopts \\
--   -inative-hs\/llvm \\
--   native-hs\/llvm\/PerfNativeLlvmRemB3Check.hs \\
--   native-hs\/llvm\/cbits\/wo60_clock.c \\
--   -outputdir \<work>\/obj -o \<work>\/perf-native-llvm-rem-b3-check
-- \<work>\/perf-native-llvm-rem-b3-check
-- @
module Main (main) where

import LlvmBitcodeAst (LlvmModule (..), indexList, lastMay, snocView)
import LlvmPhaseBExpandedCorpus
  ( benchCellCountB3
  , benchCellNameSetB3
  , benchCells
  , memberBenchB3
  )
import LlvmPhaseBExpandedCorpus2 (benchCells2)
import LlvmPhaseBExpandedCorpus3 (benchCells3)
import LlvmPhaseBExpandedRunner
  ( BuildEvidence (..)
  , WorkItem (..)
  , allWorkItems
  , appendB3
  , countCasts
  , evidenceLine
  , lookupWorkB3
  , workItemCountB3
  , workItemIndexB3
  )
import LlvmPhaseBNofibSuite
  ( NofibProg (..)
  , lookupNofibB3
  , memberNofibB3
  , nofibProgCountB3
  , nofibProgIndexB3
  , nofibProgNameSetB3
  , nofibProgs
  )

import Data.List (sort)
import qualified Data.Map.Strict as Map
import Data.Maybe (isNothing)
import qualified Data.Set as Set
import Data.Time.Clock (diffUTCTime, getCurrentTime)
import System.Exit (exitFailure, exitSuccess)
import System.IO (BufferMode (LineBuffering), hSetBuffering, stdout)
import Text.Printf (printf)

-- ---------------------------------------------------------------------------
-- * Harness
-- ---------------------------------------------------------------------------

-- | One named assertion: the label plus whether it holds.
type Check = (String, Bool)

-- | Work-item identity triple (the index key).
triple :: WorkItem -> (String, String, String)
triple wi = (wiKind wi, wiKey wi, wiVariant wi)

-- | Run one leg, printing a verdict line with exact counts.
-- Returns @(asserts, failures)@.
runLeg :: String -> [Check] -> IO (Int, Int)
runLeg name checks = do
  let failed = [n | (n, ok) <- checks, not ok]
  if null failed
    then putStrLn ("Pass: " ++ name ++ " -- asserts=" ++ show (length checks) ++ " failed=0")
    else do
      putStrLn ("FAIL: " ++ name ++ " -- asserts=" ++ show (length checks)
        ++ " failed=" ++ show (length failed))
      mapM_ (putStrLn . ("  failed: " ++)) (take 10 failed)
  return (length checks, length failed)

-- | Time an IO action in seconds.
timeIt :: IO a -> IO (a, Double)
timeIt act = do
  t0 <- getCurrentTime
  r <- act
  t1 <- getCurrentTime
  return (r, realToFrac (diffUTCTime t1 t0))

-- ---------------------------------------------------------------------------
-- * Regression legs: exact pins that must hold before and after
-- ---------------------------------------------------------------------------

-- | Cell census: 12 + 12 + 15 cells, 12 NoFib programs, 51 items.
regressionCensus :: [Check]
regressionCensus =
  [ ("corpus1 count", benchCellCountB3 benchCells == 12)
  , ("corpus2 count", benchCellCountB3 benchCells2 == 12)
  , ("corpus3 count", benchCellCountB3 benchCells3 == 15)
  , ("nofib count", nofibProgCountB3 == 12)
  , ("nofib length agrees", length nofibProgs == nofibProgCountB3)
  , ("work items 39+12", workItemCountB3 == 51)
  , ("work items length agrees", length allWorkItems == workItemCountB3)
  , ("corpus1 names distinct",
      Set.size (benchCellNameSetB3 benchCells) == 12)
  , ("corpus2 names distinct",
      Set.size (benchCellNameSetB3 benchCells2) == 12)
  , ("corpus3 names distinct",
      Set.size (benchCellNameSetB3 benchCells3) == 15)
  , ("nofib names distinct",
      Set.size nofibProgNameSetB3 == 12)
  ]

-- | Golden 'evidenceLine': byte-exact JSON for a fixed fixture.
goldenEvidence :: String
goldenEvidence =
  "{\"kind\":\"bench\",\"key\":\"fib\",\"variant\":\"default\","
  ++ "\"lint_raw\":0,\"lint_pipe\":0,\"proto_agree\":3,\"proto_total\":3,"
  ++ "\"raw_casts\":[0,0,0],\"pipe_casts\":[0,0,0],"
  ++ "\"opt_raw\":0,\"opt_pipe\":0,\"parity\":true,"
  ++ "\"native_bytes\":7,\"llvm_bytes\":9}"

fixtureEvidence :: BuildEvidence
fixtureEvidence = BuildEvidence
  { beKey = "fib"
  , beLintRaw = 0
  , beLintPipe = 0
  , beProtoAgree = 3
  , beProtoTotal = 3
  , beRawCasts = (0, 0, 0)
  , bePipeCasts = (0, 0, 0)
  , beOptRaw = 0
  , beOptPipe = 0
  , beParity = True
  , beNativeBytes = 7
  , beLlvmBytes = 9
  }

fixtureWorkItem :: WorkItem
fixtureWorkItem =
  WorkItem "bench" "fib" "default" "bench" "o" emptyModule
  where
    emptyModule = LlvmModule "" "" "" [] [] [] False

goldenEvidenceNoParity :: String
goldenEvidenceNoParity =
  "{\"kind\":\"bench\",\"key\":\"fib\",\"variant\":\"default\","
  ++ "\"lint_raw\":0,\"lint_pipe\":0,\"proto_agree\":3,\"proto_total\":3,"
  ++ "\"raw_casts\":[0,0,0],\"pipe_casts\":[0,0,0],"
  ++ "\"opt_raw\":0,\"opt_pipe\":0,\"parity\":false,"
  ++ "\"native_bytes\":7,\"llvm_bytes\":9}"

regressionGoldens :: [Check]
regressionGoldens =
  [ ("evidenceLine golden", evidenceLine fixtureWorkItem fixtureEvidence == goldenEvidence)
  , ("evidenceLine parity false",
      evidenceLine fixtureWorkItem (fixtureEvidence { beParity = False })
        == goldenEvidenceNoParity)
  , ("countCasts zeros", countCasts "define i64 @f() {\n  ret i64 0\n}\n" == (0, 0, 0))
  , ("countCasts triple",
      countCasts (unlines
        [ "%x = ptrtoint ptr %p to i64"
        , "%y = inttoptr i64 %x to ptr"
        , "%z = bitcast ptr %p to ptr"
        , "ret i64 0"
        ]) == (1, 1, 1))
  , ("countCasts empty", countCasts "" == (0, 0, 0))
  , ("appendB3 order", appendB3 [["a", "b"], [], ["c"]] == ["a", "b", "c"])
  , ("appendB3 empty", appendB3 ([] :: [[Int]]) == [])
  ]

-- | Index agreement: every list element resolves through the index
-- to itself, and sizes match.
regressionIndexAgreement :: [Check]
regressionIndexAgreement =
  [ ("runner index size", Map.size workItemIndexB3 == length allWorkItems)
  , ("runner every item resolves",
      all (\wi -> fmap triple (lookupWorkB3 (wiKind wi) (wiKey wi) (wiVariant wi))
             == Just (triple wi))
        allWorkItems)
  , ("runner index agrees with list",
      sort [triple wi | wi <- allWorkItems]
        == sort [k | (k, _) <- Map.toAscList workItemIndexB3])
  , ("nofib index size", Map.size nofibProgIndexB3 == length nofibProgs)
  , ("nofib every program resolves",
      all (\p -> fmap npName (lookupNofibB3 (npName p)) == Just (npName p))
        nofibProgs)
  , ("memberBench corpus1 fib",
      memberBenchB3 (benchCellNameSetB3 benchCells) "fib" "default")
  , ("memberBench corpus2 carry",
      memberBenchB3 (benchCellNameSetB3 benchCells2) "carry-overflow" "default")
  , ("memberBench corpus3 json",
      memberBenchB3 (benchCellNameSetB3 benchCells3) "json-parse-render" "default")
  , ("memberNofib rfib", memberNofibB3 "rfib")
  , ("bitcode lastMay", lastMay [1 :: Int, 2, 3] == Just 3)
  , ("bitcode lastMay empty", lastMay ([] :: [Int]) == Nothing)
  , ("bitcode indexList", indexList ["a", "b"] 1 == Just "b")
  , ("bitcode indexList oob", indexList ["a"] 5 == (Nothing :: Maybe String))
  , ("bitcode snocView", snocView [1 :: Int, 2] == Just ([1], 2))
  ]

-- ---------------------------------------------------------------------------
-- * Positive legs: valid inputs behave, scaling stays linear
-- ---------------------------------------------------------------------------

positiveLookups :: [Check]
positiveLookups =
  [ ("lookup bench tak", case lookupWorkB3 "bench" "tak" "default" of
      Just wi -> wiKey wi == "tak"
      Nothing -> False)
  , ("lookup nofib tak", case lookupWorkB3 "nofib" "tak" "default" of
      Just wi -> wiCategory wi == "imaginary"
      Nothing -> False)
  , ("lookup nofib suite queens", case lookupNofibB3 "queens" of
      Just p -> npCategory p == "imaginary"
      Nothing -> False)
  , ("lookup benchCells corpus2 non-empty",
      not (null benchCells2) && benchCellCountB3 benchCells2 > 0)
  ]

-- | 4x-scaled 'countCasts' fixture stays within a linear budget
-- (ratio below 8: linear work quadruples, quadratic grows ~16x).
scalingLeg :: IO (Int, Int)
scalingLeg = do
  let line1 = "%x1 = ptrtoint ptr %p to i64"
      line2 = "%y1 = inttoptr i64 %x1 to ptr"
      line3 = "%z1 = bitcast ptr %p to ptr"
      line4 = "  %w = add i64 %a, 1"
      mk n = unlines (concat (replicate n [line1, line2, line3, line4]))
      tiny = mk 250
      big = mk 1000
  (_, t1) <- timeIt $ do
    let c = countCasts tiny
    c `seq` return c
  (_, t2) <- timeIt $ do
    let c = countCasts big
    c `seq` return c
  let ratio = if t1 <= 0 then 999 else t2 / t1
  printf "scaling: tiny=%.4fs big=%.4fs ratio=%.2f\n" t1 t2 (ratio :: Double)
  runLeg "positive scaling (4x fixture, ratio<8)" [("ratio below 8", ratio < 8)]

-- ---------------------------------------------------------------------------
-- * Negative legs: misses and empty inputs fail closed
-- ---------------------------------------------------------------------------

negativeLegs :: [Check]
negativeLegs =
  [ ("lookup unknown triple", isNothing (lookupWorkB3 "bench" "nope" "default"))
  , ("lookup unknown kind", isNothing (lookupWorkB3 "kernel" "tak" "default"))
  , ("lookup nofib unknown", isNothing (lookupNofibB3 "no-such-prog"))
  , ("memberBench miss",
      not (memberBenchB3 (benchCellNameSetB3 benchCells) "fib" "nope"))
  , ("memberNofib miss", not (memberNofibB3 "no-such-prog"))
  , ("countCasts no false positive on i64",
      countCasts "  %x = add i64 1, 2\n  ret i64 %x\n" == (0, 0, 0))
  , ("countCasts declare is not bitcast line",
      countCasts "declare ptr @llvm.memcpy.p0.p0.i64(ptr, ptr, i64, i1)\n" == (0, 0, 0))
  , ("snocView empty fails closed", snocView ([] :: [Int]) == Nothing)
  , ("indexList negative fails closed",
      indexList ["a"] (-1) == (Nothing :: Maybe String))
  ]

-- ---------------------------------------------------------------------------
-- * Main
-- ---------------------------------------------------------------------------

main :: IO ()
main = do
  hSetBuffering stdout LineBuffering
  (a1, f1) <- runLeg "regression census" regressionCensus
  (a2, f2) <- runLeg "regression goldens" regressionGoldens
  (a3, f3) <- runLeg "regression index agreement" regressionIndexAgreement
  (a4, f4) <- runLeg "positive lookups" positiveLookups
  (a5, f5) <- scalingLeg
  (a6, f6) <- runLeg "negative fail-closed" negativeLegs
  let total = a1 + a2 + a3 + a4 + a5 + a6
      failed = f1 + f2 + f3 + f4 + f5 + f6
  putStrLn ("TOTAL asserts=" ++ show total ++ " failed=" ++ show failed)
  if failed == 0 then exitSuccess else exitFailure
