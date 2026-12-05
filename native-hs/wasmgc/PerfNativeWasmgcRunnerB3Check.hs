-- SPDX-License-Identifier: Apache-2.0
-- | Self-contained verification for the @perf/native-wasmgc-runner-b3@
-- slice: O(N log N) runner/corpus/sim optimization over the thirteen
-- owned @native-hs/wasmgc@ corpus, sim and runner modules.
--
-- The slice keeps every rendered byte, lookup outcome, refusal string
-- and campaign semantic identical while moving the hot paths from
-- quadratic @(++)@/'intercalate'/list-comprehension scans and
-- 'elem'/(@++@) worklists to 'ShowS' difference lists, strict
-- 'Map.Map'/'Set.Set' single passes and O(1) cons-cell probes
-- (See Note [B3 WasmGC Runner Perf] in 'WasmGcLiveJson';
-- INV-QUAL-006: no benchmark, symbol or constant special-casing
-- anywhere in this section):
--
-- * 'WasmGcLiveJson': 'ShowS' renderers ('escapeJsonB3',
--   'renderBenchCellB3', 'renderBenchSummaryB3', 'renderNofibResultB3',
--   'renderNofibPayloadB3', 'renderBenchCellLiveB3',
--   'renderBenchSummaryLiveB3', 'renderNofibResultLiveB3',
--   'renderNofibPayloadLiveB3'), byte-identical to the legacy
--   @(++)@/'intercalate' renderers;
-- * 'WasmGcLiveWasiEmitter': Builder framers ('blkB3', 'lopB3',
--   'eifB3', 'mkLocB3', 'assembleB3'), byte-identical to the legacy
--   framers;
-- * 'WasmGcPhase2Sim': 'Set'-based supertype closure
--   ('supersClosureSetB3', 'heapMatchesB3'), single-lookup
--   'lookupTB3' and single-pass 'spliceStackB3';
-- * 'WasmGcSimOracle': 'Set'-based closure ('supersClosureSetB3',
--   'heapMatchesB3'), single-lookup 'lookupTB3', 'Set'-based
--   'dupSectionsB3' and single-pass 'concatSegsB3';
-- * 'WasmGcArraySimd': Builder 'encodeVecB3' ('encodeVecBytesB3'),
--   'canonVecTableB3', 'checkPrimopTableB3';
-- * 'WasmGcLiveRunner': 'Map' index ('kernelIndexB3',
--   'kernelByProgramNameB3'), strict 'meanDoubleB3', single-scan
--   'parseLiveStdoutB3', single-cons 'interleavePairsB3';
-- * 'WasmGcBenchCorpus'/'WasmGcLiveNofibCorpus'/'WasmGcPrograms':
--   'Map' indexes ('kernelIndexB3', 'nofibIndexB3',
--   'programIndexB3') with identical probes;
-- * 'WasmGcLiveBenchCorpus': 'ShowS' 'cellIdB3' and 'Map'
--   ('cellIndexB3', 'cellByLiveNameB3');
-- * 'WasmGcBenchRun': O(1) 'needsLinkB3' link-path decision;
-- * 'WasmGcBenchMain'/'WasmGcLiveMain': 'ShowS' JSON and note
--   rendering ('jsonStringB3', 'rowJsonB3', 'rowsJsonB3' and
--   'countNoteB3'; the two @Main@ modules are compiled and smoked by
--   the pytest triad since a second @Main@ cannot be linked here).
--
-- Every leg prints @ok ...@/@FAIL ...@/evidence lines; the binary
-- exits nonzero on any @FAIL@.
--
-- Run (pinned GHC 9.14, warning-clean):
--
-- > ghc --make -O0 -Wall -Werror -Wincomplete-patterns -threaded -rtsopts \
-- >   -hide-all-packages -package base -package bytestring \
-- >   -package containers -package directory -package filepath \
-- >   -package process -package time \
-- >   -inative-hs/wasmgc -inative-hs/mstg -inative-hs/jstg \
-- >   -main-is Main native-hs/wasmgc/PerfNativeWasmgcRunnerB3Check.hs \
-- >   -outputdir <work>/obj -o <work>/perf-native-wasmgc-runner-b3-check
module Main (main) where

import Data.IORef (IORef, modifyIORef', newIORef, readIORef)
import Data.List (isInfixOf)
import Data.Word (Word8, Word32)
import System.Exit (exitFailure, exitSuccess)
import System.IO (BufferMode (LineBuffering), hSetBuffering, stdout)

import qualified Data.ByteString as BS
import qualified Data.IntMap.Strict as IntMap
import qualified Data.Map.Strict as Map
import qualified Data.Set as Set

import WasmGcArraySimd
  ( SimdVec (..)
  , SimdWidth (..)
  , VecArith (..)
  , canonVecTable
  , canonVecTableB3
  , checkPrimopTable
  , checkPrimopTableB3
  , encodeVec
  , encodeVecBytesB3
  )
import WasmGcAst
  ( CompositeType (..)
  , FuncType (..)
  , HeapType (..)
  , RefType (..)
  , SubType (..)
  )
import WasmGcBenchCorpus
  ( BenchKernel (..)
  , benchCorpus
  , kernelByName
  , kernelByNameB3
  , kernelIndexB3
  )
import WasmGcBenchRun (needsLinkB3)
import WasmGcLiveBenchCorpus
  ( LiveBenchCell (..)
  , cellByLiveNameB3
  , cellId
  , cellIdB3
  , liveBenchCells
  )
import WasmGcLiveJson
  ( BenchLiveCell (..)
  , BenchMeasured (..)
  , NofibLiveResult (..)
  , NofibMeasured (..)
  , escapeJson
  , escapeJsonB3
  , renderBenchCell
  , renderBenchCellB3
  , renderBenchCellLive
  , renderBenchCellLiveB3
  , renderBenchSummary
  , renderBenchSummaryB3
  , renderBenchSummaryLive
  , renderBenchSummaryLiveB3
  , renderNofibPayload
  , renderNofibPayloadB3
  , renderNofibPayloadLive
  , renderNofibPayloadLiveB3
  , renderNofibResult
  , renderNofibResultB3
  , renderNofibResultLive
  , renderNofibResultLiveB3
  )
import WasmGcLiveNofibCorpus
  ( LiveNofibKernel (..)
  , liveNofibKernels
  , nofibIndexB3
  , nofibKernelByName
  , nofibKernelByNameB3
  )
import WasmGcLiveRunner
  ( allKernels
  , interleavePairsB3
  , kernelByProgramName
  , kernelByProgramNameB3
  , meanDouble
  , meanDoubleB3
  , parseLiveStdout
  , parseLiveStdoutB3
  )
import WasmGcLiveWasiEmitter
  ( assemble
  , assembleB3
  , blk
  , blkB3
  , eif
  , eifB3
  , liveKernelProgramName
  , lop
  , lopB3
  , mkLoc
  , mkLocB3
  )
import WasmGcPrograms
  ( WasmProgram (..)
  , canonicalPrograms
  , programByNameB3
  , programIndexB3
  )
import qualified WasmGcPhase2Sim as P2
import qualified WasmGcSimOracle as SO

-- ---------------------------------------------------------------------------
-- Tally harness
-- ---------------------------------------------------------------------------

data Tallies = Tallies !Int !Int

bumpPass :: IORef Tallies -> IO ()
bumpPass ref = modifyIORef' ref (\(Tallies p f) -> Tallies (p + 1) f)

bumpFail :: IORef Tallies -> IO ()
bumpFail ref = modifyIORef' ref (\(Tallies p f) -> Tallies p (f + 1))

check :: IORef Tallies -> String -> Bool -> IO ()
check ref name True = bumpPass ref >> putStrLn ("ok " ++ name)
check ref name False = bumpFail ref >> putStrLn ("FAIL " ++ name)

checkEq :: (Eq a, Show a) => IORef Tallies -> String -> a -> a -> IO ()
checkEq ref name want got =
  if want == got
    then bumpPass ref >> putStrLn ("ok " ++ name)
    else bumpFail ref >> putStrLn ("FAIL " ++ name ++ " want=" ++ show want ++ " got=" ++ show got)

-- ---------------------------------------------------------------------------
-- Shared fixtures
-- ---------------------------------------------------------------------------

sampleBench :: BenchMeasured
sampleBench =
  BenchMeasured
    { bmBenchmark = "collatz"
    , bmVariant = "default"
    , bmNativeMeanNs = 1500.5
    , bmTargetMeanNs = 1600.25
    , bmRatio = 1.06683
    , bmCiLo = 1.05
    , bmCiHi = 1.08
    , bmBlocks = 5
    }

trickyBench :: BenchMeasured
trickyBench =
  sampleBench
    { bmBenchmark = "a\"b\\c\nd\x01e"
    , bmVariant = ""
    , bmNativeMeanNs = 0 / 0
    , bmTargetMeanNs = 1 / 0
    , bmRatio = -1 / 0
    }

sampleNofib :: NofibMeasured
sampleNofib =
  NofibMeasured
    { nmBenchmark = "tak"
    , nmCategory = "spectral"
    , nmNativeMs = 12.5
    , nmTargetMs = 25.0
    , nmRatio = 2.0
    }

sampleLiveCell :: BenchLiveCell
sampleLiveCell =
  BenchLiveCell
    { blcBenchmark = "collatz"
    , blcVariant = "default"
    , blcMode = "warm-jit"
    , blcRuntime = "wasmgc_wasmtime47"
    , blcBlocks = 5
    , blcNativeBlocks = 5
    , blcJvmBlocks = 5
    , blcNativeMeanNs = 100.0
    , blcTargetMeanNs = 120.0
    , blcRatio = 1.2
    }

sampleLiveNofib :: NofibLiveResult
sampleLiveNofib =
  NofibLiveResult
    { nlrBenchmark = "tak"
    , nlrCategory = "spectral"
    , nlrNativeMeanS = 1.5
    , nlrTargetMeanS = 3.0
    , nlrRatio = 2.0
    }

-- ---------------------------------------------------------------------------
-- Agreement legs: JSON renderers (WasmGcLiveJson)
-- ---------------------------------------------------------------------------

agreementJson :: IORef Tallies -> IO ()
agreementJson ref = do
  checkEq ref "A1 renderBenchCellB3 agrees on the sample" (renderBenchCell "rt" sampleBench True) (renderBenchCellB3 "rt" sampleBench True)
  checkEq ref "A2 renderBenchCellB3 agrees on cold mode" (renderBenchCell "rt" sampleBench False) (renderBenchCellB3 "rt" sampleBench False)
  checkEq ref "A3 renderBenchCellB3 agrees on tricky escapes" (renderBenchCell "r\"t" trickyBench True) (renderBenchCellB3 "r\"t" trickyBench True)
  checkEq ref "A4 renderBenchSummaryB3 agrees on empty cells" (renderBenchSummary "rt" "h" []) (renderBenchSummaryB3 "rt" "h" [])
  checkEq
    ref
    "A5 renderBenchSummaryB3 agrees on three cells"
    (renderBenchSummary "rt" "h" [renderBenchCell "rt" sampleBench True, renderBenchCell "rt" sampleBench False, renderBenchCell "rt" trickyBench True])
    (renderBenchSummaryB3 "rt" "h" [renderBenchCellB3 "rt" sampleBench True, renderBenchCellB3 "rt" sampleBench False, renderBenchCellB3 "rt" trickyBench True])
  checkEq ref "A6 renderNofibResultB3 agrees on the sample" (renderNofibResult sampleNofib) (renderNofibResultB3 sampleNofib)
  checkEq ref "A7 renderNofibPayloadB3 agrees on empty" (renderNofibPayload "h" [] []) (renderNofibPayloadB3 "h" [] [])
  checkEq
    ref
    "A8 renderNofibPayloadB3 agrees with mixed ratios"
    (renderNofibPayload "h" ["{\"a\":1}"] [1.5, 0 / 0, 1 / 0, -1.0, 2.5])
    (renderNofibPayloadB3 "h" ["{\"a\":1}"] [1.5, 0 / 0, 1 / 0, -1.0, 2.5])
  checkEq ref "A9 renderBenchCellLiveB3 agrees on the sample" (renderBenchCellLive sampleLiveCell) (renderBenchCellLiveB3 sampleLiveCell)
  checkEq ref "A10 renderBenchSummaryLiveB3 agrees on empty" (renderBenchSummaryLive "h" []) (renderBenchSummaryLiveB3 "h" [])
  checkEq
    ref
    "A11 renderBenchSummaryLiveB3 agrees on two cells"
    (renderBenchSummaryLive "h" [renderBenchCellLive sampleLiveCell, renderBenchCellLive sampleLiveCell])
    (renderBenchSummaryLiveB3 "h" [renderBenchCellLiveB3 sampleLiveCell, renderBenchCellLiveB3 sampleLiveCell])
  checkEq ref "A12 renderNofibResultLiveB3 agrees on the sample" (renderNofibResultLive sampleLiveNofib) (renderNofibResultLiveB3 sampleLiveNofib)
  checkEq ref "A13 renderNofibPayloadLiveB3 agrees on empty" (renderNofibPayloadLive "h" []) (renderNofibPayloadLiveB3 "h" [])
  checkEq
    ref
    "A14 renderNofibPayloadLiveB3 agrees on two results"
    (renderNofibPayloadLive "h" [renderNofibResultLive sampleLiveNofib, renderNofibResultLive sampleLiveNofib])
    (renderNofibPayloadLiveB3 "h" [renderNofibResultLiveB3 sampleLiveNofib, renderNofibResultLiveB3 sampleLiveNofib])
  checkEq ref "A15 escapeJsonB3 agrees on control chars" (escapeJson "a\"b\\c\nd\re\tf\x01\x7fg") (escapeJsonB3 "a\"b\\c\nd\re\tf\x01\x7fg" "")
  checkEq ref "A15b escapeJsonB3 agrees on empty" (escapeJson "") (escapeJsonB3 "" "")

-- ---------------------------------------------------------------------------
-- Agreement legs: WASI emitter framers (WasmGcLiveWasiEmitter)
-- ---------------------------------------------------------------------------

vecSamples :: [SimdVec]
vecSamples =
  [ VecSplat W32x4
  , VecLoad 2 16
  , VecStore 2 32
  , VecShuffle (replicate 16 0)
  , VecOp VAdd W32x4
  , VecOp VMul WF64x2
  ]

scaledVecs :: [SimdVec]
scaledVecs = take 2000 (cycle vecSamples)

agreementEmitter :: IORef Tallies -> IO ()
agreementEmitter ref = do
  checkEq ref "A16 encodeVecBytesB3 agrees on samples" (map encodeVec vecSamples) (map encodeVecBytesB3 vecSamples)
  checkEq ref "A17 encodeVecBytesB3 agrees on the scaled corpus" (map encodeVec scaledVecs) (map encodeVecBytesB3 scaledVecs)
  checkEq ref "A18 canonVecTableB3 agrees on samples" (canonVecTable vecSamples) (canonVecTableB3 vecSamples)
  checkEq ref "A19 canonVecTableB3 agrees on the scaled corpus" (canonVecTable scaledVecs) (canonVecTableB3 scaledVecs)
  checkEq ref "A20 checkPrimopTableB3 agrees" checkPrimopTable checkPrimopTableB3
  checkEq ref "A21 blkB3 agrees" (blk [0x7F] [[0x41, 0x00], [0x1A]]) (blkB3 [0x7F] [[0x41, 0x00], [0x1A]])
  checkEq ref "A22 lopB3 agrees" (lop [0x40] [[0x03, 0x40], [0x0C, 0x00]]) (lopB3 [0x40] [[0x03, 0x40], [0x0C, 0x00]])
  checkEq ref "A23 eifB3 agrees with else" (eif [0x7F] [[0x41, 0x01]] [[0x41, 0x02]]) (eifB3 [0x7F] [[0x41, 0x01]] [[0x41, 0x02]])
  checkEq ref "A24 eifB3 agrees without else" (eif [0x40] [[0x01]] []) (eifB3 [0x40] [[0x01]] [])
  checkEq ref "A25 mkLocB3 agrees on plain locals" (mkLoc [0x7F, 0x7E, 0x7F]) (mkLocB3 [0x7F, 0x7E, 0x7F])
  checkEq ref "A26 mkLocB3 agrees on the 0x63 pair path" (mkLoc [0x7F, 0x63, 0x05, 0x7E]) (mkLocB3 [0x7F, 0x63, 0x05, 0x7E])
  checkEq ref "A27 mkLocB3 agrees on empty" (mkLoc []) (mkLocB3 [])
  checkEq ref "A28 mkLocB3 agrees on 500 locals" (mkLoc (take 500 (cycle [0x7F, 0x7E, 0x63, 0x05]))) (mkLocB3 (take 500 (cycle [0x7F, 0x7E, 0x63, 0x05])))
  checkEq
    ref
    "A29 assembleB3 agrees without table"
    (assemble [[0x60, 0x00, 0x01, 0x7F]] [(0, [0x7F], [0x41, 0x00])] False 0)
    (assembleB3 [[0x60, 0x00, 0x01, 0x7F]] [(0, [0x7F], [0x41, 0x00])] False 0)
  checkEq
    ref
    "A30 assembleB3 agrees with table"
    (assemble [[0x60, 0x00, 0x01, 0x7F], [0x60, 0x01, 0x7E, 0x01, 0x7E]] [(0, [0x7F], [0x41, 0x00]), (1, [0x7E], [0x20, 0x00])] True 5)
    (assembleB3 [[0x60, 0x00, 0x01, 0x7F], [0x60, 0x01, 0x7E, 0x01, 0x7E]] [(0, [0x7F], [0x41, 0x00]), (1, [0x7E], [0x20, 0x00])] True 5)

-- ---------------------------------------------------------------------------
-- Agreement legs: phase-2 sim and oracle (WasmGcPhase2Sim/WasmGcSimOracle)
-- ---------------------------------------------------------------------------

-- | Three-deep chain plus a diamond: index 3 sits below 1 and 2, both
-- below 0.
testTypes :: [SubType]
testTypes =
  [ SubType True [] (CT_Func (FuncType [] []))
  , SubType True [0] (CT_Func (FuncType [] []))
  , SubType True [0] (CT_Func (FuncType [] []))
  , SubType True [1, 2] (CT_Func (FuncType [] []))
  ]

-- | Two-node subtype cycle for the self-reachability boundary.
cycTypes :: [SubType]
cycTypes =
  [ SubType True [1] (CT_Func (FuncType [] []))
  , SubType True [0] (CT_Func (FuncType [] []))
  ]

mkP2Interp :: P2.Interp
mkP2Interp =
  P2.Interp
    { P2.iStack = []
    , P2.iLocals = IntMap.empty
    , P2.iLabels = []
    , P2.iGlobals = IntMap.empty
    , P2.iGlobMut = IntMap.empty
    , P2.iHeapStruct = IntMap.fromList [(3, (1, [])), (4, (2, []))]
    , P2.iHeapArray = IntMap.fromList [(5, (3, []))]
    , P2.iNext = 6
    , P2.iSteps = 0
    , P2.iDepth = 0
    , P2.iMaxDepth = 0
    , P2.iForces = 0
    , P2.iAllocs = 0
    , P2.iTails = 0
    , P2.iTailRefs = 0
    , P2.iTypes = testTypes
    , P2.iFuncs = IntMap.singleton 7 (P2.FuncDef 1 (FuncType [] []) [] [] "f")
    , P2.iMaxDepthCap = 100
    , P2.iFuel = 1000
    }

mkSOInterp :: SO.Interp
mkSOInterp =
  SO.Interp
    { SO.iStack = []
    , SO.iLocals = IntMap.empty
    , SO.iLabels = []
    , SO.iGlobals = IntMap.empty
    , SO.iGlobMut = IntMap.empty
    , SO.iHeap = SO.Heap (IntMap.fromList [(3, (1, [])), (4, (2, []))]) (IntMap.fromList [(5, (3, []))])
    , SO.iNext = 6
    , SO.iSteps = 0
    , SO.iDepth = 0
    , SO.iMaxDepth = 0
    , SO.iForces = 0
    , SO.iTypes = testTypes
    , SO.iFuncs = IntMap.singleton 7 (SO.FuncDef 1 (FuncType [] []) [] [] "f")
    , SO.iNames = IntMap.empty
    , SO.iNImports = 0
    }

p2RefCases :: [(String, P2.RefV, RefType)]
p2RefCases =
  [ ("null", P2.RNull, RefType True HT_Any)
  , ("i31-any", P2.RI31 42, RefType True HT_Any)
  , ("i31-eq", P2.RI31 (-7), RefType True HT_Eq)
  , ("i31-struct", P2.RI31 1, RefType True HT_Struct)
  , ("struct-any", P2.RStruct 3, RefType True HT_Any)
  , ("struct-struct", P2.RStruct 3, RefType True HT_Struct)
  , ("struct-array", P2.RStruct 3, RefType True HT_Array)
  , ("struct-var-hit", P2.RStruct 3, RefType True (HT_Var 0))
  , ("struct-var-miss", P2.RStruct 4, RefType True (HT_Var 1))
  , ("array-array", P2.RArray 5, RefType True HT_Array)
  , ("array-var-hit", P2.RArray 5, RefType True (HT_Var 1))
  , ("func-func", P2.RFunc 7, RefType True HT_Func)
  , ("func-var-hit", P2.RFunc 7, RefType True (HT_Var 0))
  , ("func-var-miss", P2.RFunc 7, RefType True (HT_Var 2))
  , ("func-unknown", P2.RFunc 99, RefType True (HT_Var 0))
  , ("missing-struct", P2.RStruct 99, RefType True HT_Any)
  ]

soRefCases :: [(String, SO.RefV, RefType)]
soRefCases =
  [ ("null", SO.RNull, RefType True HT_Any)
  , ("i31-any", SO.RI31 42, RefType True HT_Any)
  , ("i31-eq", SO.RI31 (-7), RefType True HT_Eq)
  , ("i31-struct", SO.RI31 1, RefType True HT_Struct)
  , ("struct-any", SO.RStruct 3, RefType True HT_Any)
  , ("struct-struct", SO.RStruct 3, RefType True HT_Struct)
  , ("struct-array", SO.RStruct 3, RefType True HT_Array)
  , ("struct-var-hit", SO.RStruct 3, RefType True (HT_Var 0))
  , ("struct-var-miss", SO.RStruct 4, RefType True (HT_Var 1))
  , ("array-array", SO.RArray 5, RefType True HT_Array)
  , ("array-var-hit", SO.RArray 5, RefType True (HT_Var 1))
  , ("func-func", SO.RFunc 7, RefType True HT_Func)
  , ("func-var-hit", SO.RFunc 7, RefType True (HT_Var 0))
  , ("func-var-miss", SO.RFunc 7, RefType True (HT_Var 2))
  , ("func-unknown", SO.RFunc 99, RefType True (HT_Var 0))
  , ("extern", SO.RExtern (SO.RI31 1), RefType True HT_Extern)
  , ("extern-any", SO.RExtern (SO.RI31 1), RefType True HT_Any)
  , ("missing-struct", SO.RStruct 99, RefType True HT_Any)
  ]

legacySupersSet :: [Word32] -> Set.Set Word32
legacySupersSet = Set.fromList

agreementSim :: IORef Tallies -> IO ()
agreementSim ref = do
  checkEq ref "A31 lookupTB3 agrees in range" (P2.lookupT mkP2Interp 2) (P2.lookupTB3 mkP2Interp 2)
  checkEq ref "A31b lookupTB3 agrees at index 0" (P2.lookupT mkP2Interp 0) (P2.lookupTB3 mkP2Interp 0)
  checkEq ref "A32 lookupTB3 agrees out of range" (P2.lookupT mkP2Interp 99) (P2.lookupTB3 mkP2Interp 99)
  checkEq ref "A32b lookup refusal string is pinned" (Left "phase2-sim: unknown type 99" :: Either String SubType) (P2.lookupTB3 mkP2Interp 99)
  checkEq
    ref
    "A33 supersClosureSetB3 matches the legacy set"
    (legacySupersSet (P2.supersClosure mkP2Interp 3))
    (P2.supersClosureSetB3 mkP2Interp 3)
  checkEq ref "A33b closure set is pinned" (legacySupersSet [3, 1, 2, 0]) (P2.supersClosureSetB3 mkP2Interp 3)
  checkEq
    ref
    "A34 supersClosureSetB3 matches the legacy leaf"
    (legacySupersSet (P2.supersClosure mkP2Interp 0))
    (P2.supersClosureSetB3 mkP2Interp 0)
  checkEq
    ref
    "A35 heapMatchesB3 equals the legacy matrix"
    (map (\(_, v, rt) -> P2.heapMatches mkP2Interp v rt) p2RefCases)
    (map (\(_, v, rt) -> P2.heapMatchesB3 mkP2Interp v rt) p2RefCases)
  checkEq
    ref
    "A37 spliceStackB3 agrees on middle drops"
    (take 2 (map P2.VI32 [0 .. 9]) ++ drop 7 (map P2.VI32 [0 .. 9]))
    (P2.spliceStackB3 (map P2.VI32 [0 .. 9]) 2 7)
  checkEq
    ref
    "A38 spliceStackB3 agrees on empty and full keeps"
    ([take 0 ([] :: [P2.Val]) ++ drop 0 [], take 5 (map P2.VI32 [1 .. 5]) ++ drop 5 (map P2.VI32 [1 .. 5])])
    ([P2.spliceStackB3 [] 0 0, P2.spliceStackB3 (map P2.VI32 [1 .. 5]) 5 5])

agreementOracle :: IORef Tallies -> IO ()
agreementOracle ref = do
  checkEq ref "A39 lookupTB3 agrees in range" (SO.lookupT mkSOInterp 1) (SO.lookupTB3 mkSOInterp 1)
  checkEq ref "A40 lookupTB3 agrees out of range" (SO.lookupT mkSOInterp 42) (SO.lookupTB3 mkSOInterp 42)
  checkEq ref "A40b lookup refusal string is pinned" (Left "unknown type 42" :: Either String SubType) (SO.lookupTB3 mkSOInterp 42)
  checkEq
    ref
    "A41 supersClosureSetB3 matches the legacy set"
    (legacySupersSet (SO.supersClosure testTypes 3))
    (SO.supersClosureSetB3 testTypes 3)
  checkEq ref "A41b closure set is pinned" (legacySupersSet [1, 2, 0]) (SO.supersClosureSetB3 testTypes 3)
  checkEq
    ref
    "A41c closure agrees on a 2-cycle (self reachable)"
    (legacySupersSet (SO.supersClosure cycTypes 0))
    (SO.supersClosureSetB3 cycTypes 0)
  checkEq
    ref
    "A42 supersClosureSetB3 matches the legacy leaf"
    (legacySupersSet (SO.supersClosure testTypes 0))
    (SO.supersClosureSetB3 testTypes 0)
  checkEq
    ref
    "A43 heapMatchesB3 equals the legacy matrix"
    (map (\(_, v, rt) -> SO.heapMatches mkSOInterp v rt) soRefCases)
    (map (\(_, v, rt) -> SO.heapMatchesB3 mkSOInterp v rt) soRefCases)
  checkEq ref "A44 dupSectionsB3 accepts fresh ids" (Right (Set.fromList [1, 2]) :: Either String (Set.Set Word8)) (SO.dupSectionsB3 Set.empty [1, 2])
  checkEq ref "A45 dupSectionsB3 exempts custom section 0" (Right (Set.fromList [1]) :: Either String (Set.Set Word8)) (SO.dupSectionsB3 Set.empty [0, 1, 0])
  checkEq ref "A46 dupSectionsB3 refuses duplicates" (Left "duplicate section" :: Either String (Set.Set Word8)) (SO.dupSectionsB3 Set.empty [1, 2, 1])
  checkEq ref "A47 concatSegsB3 agrees with concat" (concat [[1, 2], [], [3], [4, 5]] :: [Word32]) (SO.concatSegsB3 [[1, 2], [], [3], [4, 5]])
  check
    ref
    "A48 corrupt bytes fail closed"
    (case SO.runWasmBytes BS.empty [0 :: Integer] of
      Left _ -> True
      Right _ -> False)
  check
    ref
    "A49 truncated magic fails closed"
    (case SO.runWasmBytes (BS.pack [0, 0x61, 0x73]) [0 :: Integer] of
      Left _ -> True
      Right _ -> False)

-- ---------------------------------------------------------------------------
-- Agreement legs: runner and corpus indexes (WasmGcLiveRunner et al.)
-- ---------------------------------------------------------------------------

agreementRunner :: IORef Tallies -> IO ()
agreementRunner ref = do
  checkEq ref "A50 meanDoubleB3 agrees on empty" (meanDouble []) (meanDoubleB3 [])
  checkEq ref "A51 meanDoubleB3 agrees on samples" (meanDouble [1.5, 2.5, 3.0 :: Double]) (meanDoubleB3 [1.5, 2.5, 3.0])
  checkEq ref "A52 meanDoubleB3 agrees on 10000 blocks" (meanDouble [1.0 .. 10000.0 :: Double]) (meanDoubleB3 [1.0 .. 10000.0])
  checkEq ref "A53 parseLiveStdoutB3 agrees on unix lines" (parseLiveStdout "R\n1\n2\n3\n4\n5\n") (parseLiveStdoutB3 "R\n1\n2\n3\n4\n5\n")
  checkEq ref "A54 parseLiveStdoutB3 agrees on CRLF" (parseLiveStdout "R\r\n1\r\n2\r\n3\r\n4\r\n5\r\n") (parseLiveStdoutB3 "R\r\n1\r\n2\r\n3\r\n4\r\n5\r\n")
  checkEq ref "A55 parseLiveStdoutB3 agrees on short input" (parseLiveStdout "R\n1\n2\n") (parseLiveStdoutB3 "R\n1\n2\n")
  checkEq ref "A56 parseLiveStdoutB3 agrees on garbage" (parseLiveStdout "nope\nx\ny\n") (parseLiveStdoutB3 "nope\nx\ny\n")
  checkEq
    ref
    "A57 interleavePairsB3 agrees"
    (concatMap (\(w, c) -> [w, c]) [("w1", "c1"), ("w2", "c2")] :: [String])
    (interleavePairsB3 [("w1", "c1"), ("w2", "c2")])
  checkEq
    ref
    "A58 interleavePairsB3 agrees on 500 pairs"
    (concatMap (\(w, c) -> [w, c]) (zip (map show [1 .. 500 :: Int]) (map show [501 .. 1000 :: Int])) :: [String])
    (interleavePairsB3 (zip (map show [1 .. 500 :: Int]) (map show [501 .. 1000 :: Int])))
  checkEq
    ref
    "A59 kernelByProgramNameB3 agrees on every kernel"
    (map (kernelByProgramName . liveKernelProgramName) allKernels)
    (map (kernelByProgramNameB3 . liveKernelProgramName) allKernels)
  checkEq ref "A60 kernelByProgramNameB3 agrees on missing" (kernelByProgramName "no:such") (kernelByProgramNameB3 "no:such")
  checkEq ref "A61 kernelByProgramNameB3 agrees on empty" (kernelByProgramName "") (kernelByProgramNameB3 "")
  checkEq
    ref
    "A62 cellIdB3 agrees on every cell"
    (map cellId liveBenchCells)
    (map cellIdB3 liveBenchCells)
  checkEq
    ref
    "A63 cellByLiveNameB3 agrees with the legacy scan"
    (map (\c -> case [d | d <- liveBenchCells, lbcLiveName d == lbcLiveName c] of
      (d : _) -> Just d
      [] -> Nothing) liveBenchCells)
    (map (cellByLiveNameB3 . lbcLiveName) liveBenchCells)
  checkEq ref "A64 cellByLiveNameB3 agrees on missing" (cellByLiveNameB3 "no:such") Nothing
  checkEq
    ref
    "A65 kernelByNameB3 agrees on every kernel"
    (map (kernelByName . bkName) benchCorpus)
    (map (kernelByNameB3 . bkName) benchCorpus)
  checkEq ref "A66 kernelByNameB3 agrees on missing" (kernelByName "nope") (kernelByNameB3 "nope")
  checkEq
    ref
    "A67 nofibKernelByNameB3 agrees on every kernel"
    (map (nofibKernelByName . lnkBenchmark) liveNofibKernels)
    (map (nofibKernelByNameB3 . lnkBenchmark) liveNofibKernels)
  checkEq ref "A68 nofibKernelByNameB3 agrees on missing" (nofibKernelByName "nope") (nofibKernelByNameB3 "nope")
  checkEq
    ref
    "A69 programByNameB3 agrees with the linear scan"
    (map (\p -> case [q | q <- canonicalPrograms, wpName q == wpName p] of
      (q : _) -> Just q
      [] -> Nothing) canonicalPrograms)
    (map (programByNameB3 . wpName) canonicalPrograms)
  checkEq ref "A70 programByNameB3 agrees on missing" (programByNameB3 "nope") Nothing
  checkEq
    ref
    "A71 needsLinkB3 agrees on every corpus kernel"
    (map (\k -> length (bkModules k) > 1) benchCorpus)
    (map needsLinkB3 benchCorpus)

-- ---------------------------------------------------------------------------
-- Positive (+) and negative (-) legs
-- ---------------------------------------------------------------------------

positiveLegs :: IORef Tallies -> IO ()
positiveLegs ref = do
  checkEq
    ref
    "P1 bench cell rendering is deterministic"
    (renderBenchCellB3 "rt" sampleBench True)
    (renderBenchCellB3 "rt" sampleBench True)
  checkEq
    ref
    "P2 scaled vec table keeps dense first-occurrence order"
    (fst (canonVecTableB3 scaledVecs))
    (fst (canonVecTable scaledVecs))
  check
    ref
    "P3 kernel indexes cover every kernel"
    (Map.size kernelIndexB3 == length benchCorpus && Map.size nofibIndexB3 == length liveNofibKernels)
  check
    ref
    "P4 every live cell resolves through the B3 index"
    (all (\c -> cellByLiveNameB3 (lbcLiveName c) == Just c) liveBenchCells)
  check
    ref
    "P5 every live kernel resolves through the B3 index"
    (all (\k -> kernelByProgramNameB3 (liveKernelProgramName k) == Just k) allKernels)
  checkEq ref "P6 empty mean stays 0" (0 :: Double) (meanDoubleB3 [])
  checkEq
    ref
    "P7 program index covers the corpus"
    (length canonicalPrograms)
    (Map.size programIndexB3)

negativeLegs :: IORef Tallies -> IO ()
negativeLegs ref = do
  check
    ref
    "N1 non-finite means render as 0 in B3 cells"
    ("\"native_mean_ns\":0" `isInfixOf` renderBenchCellB3 "rt" trickyBench True)
  check
    ref
    "N2 infinite target renders as 0 in B3 live cells"
    ("\"jvm_mean_ns\":0" `isInfixOf` renderBenchCellLiveB3 sampleLiveCell {blcTargetMeanNs = 1 / 0})
  check
    ref
    "N3 garbage stdout is refused"
    (parseLiveStdoutB3 "ok\nnot-a-number\n1\n2\n3\n4\n" == Nothing)
  check
    ref
    "N4 short stdout is refused"
    (parseLiveStdoutB3 "only-one-line" == Nothing)
  check
    ref
    "N5 unknown kernel names miss"
    (kernelByProgramNameB3 "bogus:kernel" == Nothing && kernelByNameB3 "bogus" == Nothing && nofibKernelByNameB3 "bogus" == Nothing && programByNameB3 "bogus" == Nothing)
  check
    ref
    "N6 unknown type lookups refuse with pinned strings"
    (P2.lookupTB3 mkP2Interp 99 == P2.lookupT mkP2Interp 99 && SO.lookupTB3 mkSOInterp 1000 == Left "unknown type 1000")
  check
    ref
    "N7 duplicate ids in a pre-seeded set refuse"
    (SO.dupSectionsB3 (Set.singleton 4) [4] == (Left "duplicate section" :: Either String (Set.Set Word8)))

-- ---------------------------------------------------------------------------
-- Entry point
-- ---------------------------------------------------------------------------

main :: IO ()
main = do
  hSetBuffering stdout LineBuffering
  ref <- newIORef (Tallies 0 0)
  agreementJson ref
  agreementEmitter ref
  agreementSim ref
  agreementOracle ref
  agreementRunner ref
  positiveLegs ref
  negativeLegs ref
  tf <- readIORef ref
  case tf of
    Tallies p f -> do
      putStrLn ("B3CHECK pass=" ++ show p ++ " fail=" ++ show f)
      if f == 0 then exitSuccess else exitFailure
