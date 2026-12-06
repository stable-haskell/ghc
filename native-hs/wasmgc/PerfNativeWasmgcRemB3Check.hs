-- SPDX-License-Identifier: Apache-2.0
-- | Self-contained verification for the @perf/native-wasmgc-rem-b3@
-- slice: O(N log N) single-pass remainder over the nine owned
-- @native-hs/wasmgc@ corpus, sim, runner and emitter modules.
--
-- The slice keeps every rendered byte, lookup outcome, refusal string
-- and campaign semantic identical while moving the remaining hot
-- paths from quadratic @(++)@/'filter'+'lines' double passes,
-- list-comprehension scans and 'length'/(@!!@) probes to single-pass
-- 'ShowS'/'BB.Builder' framers, strict 'Map.Map'/'Set.Set' probes and
-- one-traversal stack splices (See Note [B3 WasmGC Runner Perf] in
-- 'WasmGcLiveJson'; INV-QUAL-006: no benchmark, symbol or constant
-- special-casing anywhere in this section):
--
-- * 'WasmGcLiveRunner': every shipping call site now routes through
--   its B3 twin ('requireKernel'/'cellKernel'/'nofibKernelOf' probe
--   'kernelByProgramNameB3', 'mustParse' scans via
--   'parseLiveStdoutB3', campaign means fold via 'meanDoubleB3',
--   'runBenchCampaign' interleaves via 'interleavePairsB3', the
--   constant-stack probe resolves its cell via 'cellByLiveNameB3',
--   both first-line reads scan via the new 'firstLineOfB3');
-- * 'WasmGcPhase2Sim': subtype probes route through 'lookupTB3',
--   casts/struct guards match through
--   'heapMatchesB3'/'supersClosureSetB3', finishes drain through the
--   new single-pass 'takeTopB3', and block exits splice through the
--   new 'truncateStackB3';
-- * 'WasmGcLiveWasiEmitter': the new 'stdModB3' frames a whole
--   standard module through 'assembleB3', and the 'assembleB3' code
--   section renders each body through one 'BB.Builder' (no (@++@)).
--
-- Every leg prints @ok ...@/@FAIL ...@/evidence lines; the binary
-- exits nonzero on any @FAIL@. Output is byte-deterministic across
-- runs and RTS modes.
--
-- Run (pinned GHC 9.14, warning-clean):
--
-- > ghc --make -O0 -Wall -Werror -Wincomplete-patterns -threaded -rtsopts \
-- >   -hide-all-packages -package base -package bytestring \
-- >   -package containers -package directory -package filepath \
-- >   -package process -package time \
-- >   -inative-hs/wasmgc -inative-hs/mstg -inative-hs/jstg \
-- >   -main-is Main native-hs/wasmgc/PerfNativeWasmgcRemB3Check.hs \
-- >   -outputdir <work>/obj -o <work>/perf-native-wasmgc-rem-b3-check
module Main (main) where

import Data.IORef (IORef, modifyIORef', newIORef, readIORef)
import Data.Word (Word8, Word32)
import System.Exit (exitFailure, exitSuccess)
import System.IO (BufferMode (LineBuffering), hSetBuffering, stdout)

import qualified Data.ByteString as BS
import qualified Data.IntMap.Strict as IntMap
import qualified Data.Set as Set

import WasmGcAst
  ( CompositeType (..)
  , FuncType (..)
  , HeapType (..)
  , RefType (..)
  , SubType (..)
  )
import WasmGcLiveBenchCorpus
  ( LiveBenchCell (..)
  , cellByLiveNameB3
  , liveBenchCells
  )
import WasmGcLiveNofibCorpus
  ( LiveNofibKernel (..)
  , liveNofibKernels
  )
import WasmGcLiveRunner
  ( allKernels
  , cellKernel
  , firstLineOf
  , firstLineOfB3
  , interleavePairsB3
  , kernelByProgramName
  , kernelByProgramNameB3
  , meanDouble
  , meanDoubleB3
  , nofibKernelOf
  , parseLiveStdout
  , parseLiveStdoutB3
  )
import WasmGcLiveWasiEmitter
  ( LiveKernel (..)
  , hasReturnCall
  , liveKernelProgramName
  , liveProgram
  , stdMod
  , stdModB3
  )
import qualified WasmGcPhase2Sim as P2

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
-- Runner legs: first-line scan, stdout parse, means, interleave, probes
-- ---------------------------------------------------------------------------

legacyCellKernel :: LiveBenchCell -> Maybe LiveKernel
legacyCellKernel c =
  case [k | k <- allKernels, liveKernelProgramName k == lbcLiveName c] of
    (k : _) -> Just k
    [] -> Nothing

legacyNofibKernel :: LiveNofibKernel -> Maybe LiveKernel
legacyNofibKernel k =
  case [j | j <- allKernels, liveKernelProgramName j == lnkLiveName k] of
    (j : _) -> Just j
    [] -> Nothing

agreementRunner :: IORef Tallies -> IO ()
agreementRunner ref = do
  checkEq ref "R1 firstLineOfB3 agrees on unix lines" (firstLineOf "78\n1\n2\n") (firstLineOfB3 "78\n1\n2\n")
  checkEq ref "R2 firstLineOfB3 agrees on CRLF" (firstLineOf "78\r\n1\r\n") (firstLineOfB3 "78\r\n1\r\n")
  checkEq ref "R3 firstLineOfB3 agrees without trailing newline" (firstLineOf "78") (firstLineOfB3 "78")
  checkEq ref "R4 firstLineOfB3 misses on empty input" (Nothing :: Maybe String) (firstLineOfB3 "")
  checkEq ref "R5 firstLineOfB3 agrees on a leading newline" (firstLineOf "\nrest\n") (firstLineOfB3 "\nrest\n")
  checkEq
    ref
    "R6 firstLineOfB3 agrees on a 200KB single-line blob"
    (firstLineOf (replicate 200000 'a'))
    (firstLineOfB3 (replicate 200000 'a'))
  checkEq
    ref
    "R7 parseLiveStdoutB3 agrees on unix and CRLF samples"
    (map parseLiveStdout ["78\n1\n2\n3\n4\n5\n", "78\r\n1\r\n2\r\n3\r\n4\r\n5\r\n"])
    (map parseLiveStdoutB3 ["78\n1\n2\n3\n4\n5\n", "78\r\n1\r\n2\r\n3\r\n4\r\n5\r\n"])
  checkEq ref "R8 parseLiveStdoutB3 refuses short input" (Nothing :: Maybe (String, [Double])) (parseLiveStdoutB3 "78\n1\n2\n")
  checkEq
    ref
    "R9 parseLiveStdoutB3 refuses garbage times"
    (parseLiveStdout "78\na\nb\nc\nd\ne\n")
    (parseLiveStdoutB3 "78\na\nb\nc\nd\ne\n")
  checkEq
    ref
    "R10 meanDoubleB3 agrees on samples and empty"
    (map meanDouble [[], [1.5, 2.5, 3.0]])
    (map meanDoubleB3 [[], [1.5, 2.5, 3.0]])
  checkEq
    ref
    "R11 meanDoubleB3 agrees on 8000 blocks"
    (meanDouble (map fromIntegral [1 .. 8000 :: Int]))
    (meanDoubleB3 (map fromIntegral [1 .. 8000 :: Int]))
  checkEq
    ref
    "R12 interleavePairsB3 agrees on three pairs"
    (concatMap (\(w, c) -> [w, c]) [("w1", "c1"), ("w2", "c2"), ("w3", "c3")])
    (interleavePairsB3 [("w1", "c1"), ("w2", "c2"), ("w3", "c3")])
  checkEq
    ref
    "R13 interleavePairsB3 agrees on 2000 pairs"
    (concatMap (\(w, c) -> [w, c]) bigPairs)
    (interleavePairsB3 bigPairs)
  checkEq
    ref
    "R14 kernelByProgramNameB3 agrees on every kernel"
    (map (kernelByProgramName . liveKernelProgramName) allKernels)
    (map (kernelByProgramNameB3 . liveKernelProgramName) allKernels)
  checkEq
    ref
    "R15 kernelByProgramNameB3 misses unknown and empty"
    ([Nothing, Nothing] :: [Maybe LiveKernel])
    [kernelByProgramNameB3 "no:such:kernel", kernelByProgramNameB3 ""]
  checkEq
    ref
    "R16 cellKernel equals the legacy scan on every cell"
    (map legacyCellKernel liveBenchCells)
    (map cellKernel liveBenchCells)
  checkEq
    ref
    "R17 nofibKernelOf equals the legacy scan on every kernel"
    (map legacyNofibKernel liveNofibKernels)
    (map nofibKernelOf liveNofibKernels)
  checkEq ref "R18 cellByLiveNameB3 misses unknown" Nothing (cellByLiveNameB3 "no:such:cell")
  where
    bigPairs :: [(String, String)]
    bigPairs = [("w" ++ show i, "c" ++ show i) | i <- [1 .. 2000 :: Int]]

-- ---------------------------------------------------------------------------
-- Sim legs: single-pass stack drains, Set matches, single-lookup probes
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

-- | A strict @n@-deep subtype chain (index @i@ below @i - 1@).
deepTypes :: Int -> [SubType]
deepTypes n =
  [ SubType True (if i == 0 then [] else [fromIntegral (i - 1)]) (CT_Func (FuncType [] []))
  | i <- [0 .. n - 1]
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

withStack :: [P2.Val] -> P2.Interp
withStack s = mkP2Interp {P2.iStack = s}

p2RefCases :: [(String, P2.RefV, RefType)]
p2RefCases =
  [ ("null", P2.RNull, RefType True HT_Any)
  , ("i31-any", P2.RI31 42, RefType True HT_Any)
  , ("struct-struct", P2.RStruct 3, RefType True HT_Struct)
  , ("struct-array", P2.RStruct 3, RefType True HT_Array)
  , ("struct-var-hit", P2.RStruct 3, RefType True (HT_Var 0))
  , ("struct-var-miss", P2.RStruct 4, RefType True (HT_Var 1))
  , ("array-array", P2.RArray 5, RefType True HT_Array)
  , ("array-var-hit", P2.RArray 5, RefType True (HT_Var 1))
  , ("func-func", P2.RFunc 7, RefType True HT_Func)
  , ("func-var-hit", P2.RFunc 7, RefType True (HT_Var 0))
  , ("func-var-miss", P2.RFunc 7, RefType True (HT_Var 2))
  , ("missing-struct", P2.RStruct 99, RefType True HT_Any)
  ]

agreementSim :: IORef Tallies -> IO ()
agreementSim ref = do
  checkEq
    ref
    "S1 takeTopB3 agrees on an exact take"
    (P2.takeTop 2 (withStack (map P2.VI64 [1 .. 3])))
    (P2.takeTopB3 2 (withStack (map P2.VI64 [1 .. 3])))
  checkEq
    ref
    "S2 takeTopB3 agrees on an empty take"
    (P2.takeTop 0 (withStack (map P2.VI64 [1 .. 3])))
    (P2.takeTopB3 0 (withStack (map P2.VI64 [1 .. 3])))
  checkEq
    ref
    "S3 takeTopB3 refuses underflow with the pinned string"
    (Left "phase2-sim: stack underflow" :: Either String [P2.Val])
    (P2.takeTopB3 5 (withStack (map P2.VI64 [1, 2])))
  checkEq
    ref
    "S4 takeTopB3 agrees on a 5000-deep stack"
    (P2.takeTop 5000 (withStack (map P2.VI64 [1 .. 5000])))
    (P2.takeTopB3 5000 (withStack (map P2.VI64 [1 .. 5000])))
  checkEq
    ref
    "S5 truncateStackB3 agrees on a middle drop"
    (P2.truncateStack (withStack (map P2.VI32 [0 .. 9])) 2 7)
    (P2.truncateStackB3 (withStack (map P2.VI32 [0 .. 9])) 2 7)
  checkEq
    ref
    "S6 truncateStackB3 agrees on empty and full keeps"
    ([P2.truncateStack (withStack []) 0 0, P2.truncateStack (withStack (map P2.VI32 [1 .. 5])) 5 5])
    ([P2.truncateStackB3 (withStack []) 0 0, P2.truncateStackB3 (withStack (map P2.VI32 [1 .. 5])) 5 5])
  checkEq
    ref
    "S7 truncateStackB3 refuses underflow with the pinned string"
    (Left "phase2-sim: stack underflow" :: Either String P2.Interp)
    (P2.truncateStackB3 (withStack (map P2.VI32 [1 .. 5])) 3 4)
  checkEq
    ref
    "S8 heapMatchesB3 equals the legacy matrix"
    (map (\(_, v, rt) -> P2.heapMatches mkP2Interp v rt) p2RefCases)
    (map (\(_, v, rt) -> P2.heapMatchesB3 mkP2Interp v rt) p2RefCases)
  checkEq
    ref
    "S9 supersClosureSetB3 matches legacy on a diamond and a 3000-deep chain"
    (Set.fromList (P2.supersClosure mkP2Interp 3), Set.fromList (P2.supersClosure deepInterp 2999))
    (P2.supersClosureSetB3 mkP2Interp 3, P2.supersClosureSetB3 deepInterp 2999)
  checkEq ref "S9b closure set is pinned" (Set.fromList [3, 1, 2, 0 :: Word32]) (P2.supersClosureSetB3 mkP2Interp 3)
  checkEq ref "S10 lookupTB3 agrees in range" (P2.lookupT mkP2Interp 2) (P2.lookupTB3 mkP2Interp 2)
  checkEq
    ref
    "S10b lookup refusal string is pinned"
    (Left "phase2-sim: unknown type 99" :: Either String SubType)
    (P2.lookupTB3 mkP2Interp 99)
  where
    deepInterp :: P2.Interp
    deepInterp = mkP2Interp {P2.iTypes = deepTypes 3000}

-- ---------------------------------------------------------------------------
-- Emitter legs: whole-module framing and code-section Builder pass
-- ---------------------------------------------------------------------------

tK1Sample :: [Word8]
tK1Sample = [0x60, 0x00, 0x01, 0x7E]

tH1Sample :: [Word8]
tH1Sample = [0x60, 0x01, 0x7E, 0x01, 0x7E]

agreementEmitter :: IORef Tallies -> IO ()
agreementEmitter ref = do
  checkEq
    ref
    "E1 stdModB3 agrees on arity 1 without table"
    (stdMod tK1Sample [] [0x42, 0x01, 0x0B] [0x7E] [] 1 Nothing [])
    (stdModB3 tK1Sample [] [0x42, 0x01, 0x0B] [0x7E] [] 1 Nothing [])
  checkEq
    ref
    "E2 stdModB3 agrees on arity 2 with entry params"
    (stdMod tK1Sample [] [0x20, 0x00, 0x0B] [0x7E, 0x7E, 0x7F, 0x7E, 0x7E] [] 2 Nothing [0x42, 0x00, 0x42, 0x01])
    (stdModB3 tK1Sample [] [0x20, 0x00, 0x0B] [0x7E, 0x7E, 0x7F, 0x7E, 0x7E] [] 2 Nothing [0x42, 0x00, 0x42, 0x01])
  checkEq
    ref
    "E3 stdModB3 agrees with table and helpers"
    (stdMod tK1Sample [tH1Sample] [0x20, 0x00, 0x10, 0x05, 0x0B] [] [(5, [], [0x20, 0x00, 0x0B])] 1 (Just 5) [])
    (stdModB3 tK1Sample [tH1Sample] [0x20, 0x00, 0x10, 0x05, 0x0B] [] [(5, [], [0x20, 0x00, 0x0B])] 1 (Just 5) [])
  checkEq
    ref
    "E4 stdModB3 agrees on an empty kernel body"
    (stdMod tK1Sample [] [] [] [] 1 Nothing [])
    (stdModB3 tK1Sample [] [] [] [] 1 Nothing [])
  checkEq
    ref
    "E5 whole-module framing agrees on 200 functions"
    (stdMod tK1Sample [] [0x41, 0x00, 0x0B] [0x7F] (take 196 (cycle [(5, [0x7E], [0x20, 0x00, 0x0B])])) 1 Nothing [])
    (stdModB3 tK1Sample [] [0x41, 0x00, 0x0B] [0x7F] (take 196 (cycle [(5, [0x7E], [0x20, 0x00, 0x0B])])) 1 Nothing [])
  check
    ref
    "E6 every live kernel starts with the wasm magic prefix"
    (all ((== BS.pack [0, 0x61, 0x73, 0x6D]) . BS.take 4 . liveProgram) ([minBound .. maxBound] :: [LiveKernel]))
  check
    ref
    "E7 both tail-sum kernels carry return_call"
    (hasReturnCall (liveProgram LKTailSum) && hasReturnCall (liveProgram LKIntTailSum))

-- ---------------------------------------------------------------------------
-- Main
-- ---------------------------------------------------------------------------

main :: IO ()
main = do
  hSetBuffering stdout LineBuffering
  ref <- newIORef (Tallies 0 0)
  agreementRunner ref
  agreementSim ref
  agreementEmitter ref
  Tallies p f <- readIORef ref
  putStrLn ("B3CHECK pass=" ++ show p ++ " fail=" ++ show f)
  if f == 0 then exitSuccess else exitFailure
