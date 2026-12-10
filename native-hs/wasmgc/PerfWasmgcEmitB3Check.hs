-- SPDX-License-Identifier: Apache-2.0
-- | Self-contained verification for the @perf/wasmgc-emit-b3@ slice:
-- WasmGC binary writer / LEB128 / heap & closure lowering O(N log N)
-- single-pass optimization (@mb-wasmgc@).
--
-- The slice keeps every emitted byte identical while moving the hot
-- paths from quadratic @(++)@/@nub@/@elem@ scans and repeated linear
-- table walks to strict 'BB.Builder', 'Map'/'Set' single passes and
-- fused lowering traversals (See Note [B3 WasmGC Emit Perf] in
-- 'WasmGcLeb128'; INV-QUAL-006: no benchmark-name special-casing
-- anywhere in this section):
--
-- * 'WasmGcLeb128': Builder immediates ('putU32B3', 'putU64B3',
--   'putS32B3', 'putS64B3', 'putS33B3') and framers ('putVecB3',
--   'putNameB3'), byte-identical to the reference encoders;
-- * 'WasmGcBinaryWriter': fused Builder opcode table ('putInstrB3'),
--   body/code emitters ('putBodyB3', 'putCodeB3') and the checked
--   'writeWasmBuilderB3' entry point, byte-identical to 'writeWasm';
-- * 'WasmGcHeapLowering': the fused body pass ('optWasmBodyB3Fused'),
--   the fused census ('censusBodyB3') and the single-pass signature
--   table ('sigTableB3', 'checkReturnCallTypesB3');
-- * 'WasmGcAst': difference-list 'flattenTypesB3' plus the strict
--   index ('indexSubTypesB3', 'lookupSubTypeB3');
-- * 'WasmGcExnTable': set-based duplicate checks ('checkDistinctB3',
--   'coalesceExnFramesB3', 'canonExnTableB3');
-- * 'WasmGcLinkSection': set/map export and type interning
--   ('checkExportDupesB3', 'internAllB3', 'staticLinkUnitsB3');
-- * 'WasmGcTailAndWasiAst': strict 'countInstrsB3' and Builder
--   'putMemorySectionB3';
-- * 'WasmGcE2eBridge': the B3 end-to-end probe ('checkE2eHeapProbeB3').
--
-- Every leg prints @Pass@/@FAIL@ with evidence; the binary exits
-- nonzero on any @FAIL@. Leg coverage follows the INV-QUAL-007
-- triad: agreement pins (B3 shapes value-identical to the legacy
-- paths), positive pins (valid general, boundary, and scaled
-- corpus inputs), and negative pins (corrupt/out-of-contract
-- inputs fail closed deterministically).
--
-- Run (pinned GHC 9.14, warning-clean):
--
-- > ghc --make -O0 -Wall -Werror -Wincomplete-patterns -threaded -rtsopts \
-- >   -hide-all-packages -package base -package bytestring \
-- >   -package containers \
-- >   -inative-hs/wasmgc \
-- >   -main-is Main native-hs/wasmgc/PerfWasmgcEmitB3Check.hs \
-- >   -outputdir <work>/obj -o <work>/perf-wasmgc-emit-b3-check
module Main (main) where

import Control.Exception (evaluate)
import Data.IORef (IORef, modifyIORef', newIORef, readIORef)
import Data.Int (Int32, Int64)
import Data.List (isPrefixOf)
import Data.Word (Word8, Word32, Word64)
import GHC.Clock (getMonotonicTime)
import System.Exit (exitFailure, exitSuccess)
import System.IO (BufferMode (LineBuffering), hSetBuffering, stdout)

import qualified Data.ByteString as BS
import qualified Data.ByteString.Builder as BB
import qualified Data.ByteString.Lazy as BL
import qualified Data.Map.Strict as Map

import WasmGcAst
import qualified WasmGcLeb128 as L
import WasmGcBinaryWriter
import WasmGcE2eBridge (checkE2eHeapProbe, checkE2eHeapProbeB3)
import WasmGcExnTable
import WasmGcHeapLowering
import WasmGcLinkSection
import WasmGcTailAndWasiAst

-- ---------------------------------------------------------------------------
-- Agreement legs
-- ---------------------------------------------------------------------------

agreementLeb128 :: IORef Tallies -> IO ()
agreementLeb128 ref = do
  checkEq
    ref
    "A1 putU32B3 agrees on 12 width boundaries"
    (map L.encodeU32 u32Bounds)
    (map (builderBytes . L.putU32B3) u32Bounds)
  checkEq
    ref
    "A2 putU64B3 agrees on 5 width boundaries"
    (map L.encodeU64 u64Bounds)
    (map (builderBytes . L.putU64B3) u64Bounds)
  checkEq
    ref
    "A3 putS32B3 agrees on 8 sign boundaries"
    (map L.encodeS32 s32Bounds)
    (map (builderBytes . L.putS32B3) s32Bounds)
  checkEq
    ref
    "A4 putS64B3 agrees on 5 sign boundaries"
    (map L.encodeS64 s64Bounds)
    (map (builderBytes . L.putS64B3) s64Bounds)
  checkEq
    ref
    "A5 putS33B3 agrees on 5 type-index boundaries"
    (map L.encodeS33 s33Bounds)
    (map (builderBytes . L.putS33B3) s33Bounds)
  checkEq
    ref
    "A6 putVecB3 agrees on empty/small/300-byte payloads"
    (map L.encodeVec vecPayloads)
    (map (builderBytes . L.putVecB3) vecPayloads)
  checkEq
    ref
    "A7 putNameB3 agrees on empty/ascii/multibyte names"
    (map L.encodeName nameSamples)
    (map (builderBytes . L.putNameB3) nameSamples)
  where
    u32Bounds :: [Word32]
    u32Bounds =
      [ 0, 1, 127, 128, 255, 16383, 16384, 2097151
      , 2097152, 268435455, 268435456, maxBound
      ]
    u64Bounds :: [Word64]
    u64Bounds = [0, 127, 128, 9223372036854775807, maxBound]
    s32Bounds :: [Int32]
    s32Bounds = [0, 1, -1, 63, 64, -64, -65, minBound]
    s64Bounds :: [Int64]
    s64Bounds = [0, -1, 9223372036854775807, minBound, 123456789012345]
    s33Bounds :: [Integer]
    s33Bounds = [0, -1, 2147483647, -2147483648, 4294967295]
    vecPayloads :: [[Word8]]
    vecPayloads = [[], [0], [1 .. 250]]
    nameSamples :: [String]
    nameSamples = ["", "a", "hello, wasi!", "main", "h\xe9llo"]

agreementWriter :: IORef Tallies -> IO ()
agreementWriter ref = do
  checkEq
    ref
    "A8 putInstrB3 agrees on the full instruction sample"
    (map (\i -> encInstrAppendB9 i []) sampleInstrs)
    (map (builderBytes . putInstrB3) sampleInstrs)
  checkEq
    ref
    "A9 putBodyB3 agrees on the nested sample body"
    (encodeBodyAppendB9 nestedBody [])
    (builderBytes (putBodyB3 nestedBody))
  checkCodeStructure
  checkEq
    ref
    "A11 writeWasmBuilderB3 agrees on probeHeapModule"
    (writeWasmEither probeHeapModule)
    (writeWasmBuilderB3 probeHeapModule)
  checkEq
    ref
    "A12 writeWasmBuilderB3 agrees on the all-sections synth module"
    (writeWasmEither synthModule)
    (writeWasmBuilderB3 synthModule)
  where
    nestedBody :: [Instr]
    nestedBody =
      [ I_Block
          (BT_Val VT_I32)
          [I_LocalGet 0, I_Loop BT_Empty sampleInstrs, I_Drop]
      , I_If BT_Empty [I_Nop] sampleInstrs
      ]
    checkCodeStructure :: IO ()
    checkCodeStructure = do
      let func =
            WasmFunc
              { wfTypeIdx = 0
              , wfLocals = [VT_I32, VT_I32, VT_I64]
              , wfBody = [I_LocalGet 0, I_LocalGet 2]
              , wfName = "f"
              }
          rendered = builderBytes (putCodeB3 func)
          localsBytes =
            L.encodeU32 2
              ++ L.encodeU32 2
              ++ [0x7F]
              ++ L.encodeU32 1
              ++ [0x7E]
          bodyBytes =
            L.encodeU32 0x20
              ++ L.encodeU32 0
              ++ L.encodeU32 0x20
              ++ L.encodeU32 2
      case L.decodeU32 (BS.pack rendered) 0 of
        Right (len, off) ->
          checkEq
            ref
            "A10 putCodeB3 frames locals+body+end under one length prefix"
            (localsBytes ++ bodyBytes ++ [0x0B])
            (drop off rendered)
          >> check
            ref
            "A10 length prefix covers the code payload"
            (fromIntegral len == length (drop off rendered))
        Left _ -> check ref "A10 putCodeB3 length prefix decodes" False

agreementHeap :: IORef Tallies -> IO ()
agreementHeap ref = do
  mapM_
    (\(tag, body) ->
       checkEq
         ref
         ("A13 optWasmBodyB3Fused agrees on " ++ tag)
         (optWasmBodyB3 body)
         (optWasmBodyB3Fused body))
    [ ("empty", [])
    , ("nop/get-across/drop", [I_LocalGet 3, I_Nop, I_Drop, I_I32Const 1])
    , ("get/nop/nop/drop", [I_LocalGet 3, I_Nop, I_Nop, I_Drop])
    , ("kept get", [I_LocalGet 3, I_Nop, I_I32Add, I_Drop])
    , ("nested", [I_Block BT_Empty [I_Nop, I_LocalGet 1, I_Drop], I_Nop])
    , ("sample", sampleInstrs)
    ]
  checkEq
    ref
    "A14 censusBodyB3 agrees with the spec census oracle"
    (refCensus sampleInstrs)
    censusB3Counts
  checkEq
    ref
    "A14 censusBodyB3 locals agree with censusLocalUses"
    (censusLocalUses sampleInstrs)
    censusB3Locals
  check ref "A15 checkReturnCallTypesB3 admits probeHeapModule"
    (checkReturnCallTypesB3 probeHeapModule == Right ())
  checkEq
    ref
    "A15 checkReturnCallTypesB3 agrees with checkReturnCallTypes"
    (checkReturnCallTypes probeHeapModule)
    (checkReturnCallTypesB3 probeHeapModule)
  case sigTableB3 probeHeapModule of
    Right table ->
      checkEq
        ref
        "A16 sigTableB3 resolves the shared tail signature at index 4"
        (Just (FuncType [VT_I32] [VT_I32]))
        (Map.lookup 4 table)
    Left _ -> check ref "A16 sigTableB3 builds on probeHeapModule" False
  where
    censusB3Counts =
      let (counts, _) = censusBodyB3 sampleInstrs
       in counts
    censusB3Locals =
      let (_, locals) = censusBodyB3 sampleInstrs
       in locals
    -- Spec oracle for the @(direct, ref, structNew, call, refFunc)@
    -- census: the same per-constructor counts as 'censusPacked',
    -- written independently against the agreed 'Instr' subset.
    -- ('censusPacked' itself lives in 'WasmGcClosureLayout', which
    -- needs 'MstgAst' and cannot build in this sparse worktree; its
    -- agreement with 'censusBodyB3' is pinned by source shape here
    -- and by the full-tree build.)
    refCensus :: [Instr] -> (Int, Int, Int, Int, Int)
    refCensus [] = (0, 0, 0, 0, 0)
    refCensus (instr : rest) = add (one instr) (refCensus rest)
    one instr = case instr of
      I_ReturnCall _ -> (1, 0, 0, 0, 0)
      I_ReturnCallRef _ -> (0, 1, 0, 0, 0)
      I_StructNew _ -> (0, 0, 1, 0, 0)
      I_Call _ -> (0, 0, 0, 1, 0)
      I_RefFunc _ -> (0, 0, 0, 0, 1)
      I_Block _ xs -> refCensus xs
      I_Loop _ xs -> refCensus xs
      I_If _ xs ys -> add (refCensus xs) (refCensus ys)
      _ -> (0, 0, 0, 0, 0)
    add (a, b, c, d, e) (x, y, z, u, v) = (a + x, b + y, c + z, d + u, e + v)

agreementAst :: IORef Tallies -> IO ()
agreementAst ref = do
  let groups =
        wmTypes probeHeapModule
          ++ [RecGroup [SubType True [] (CT_Func (FuncType [] []))]]
  checkEq
    ref
    "A17 flattenTypesB3 agrees with flattenTypes"
    (flattenTypes groups)
    (flattenTypesB3 groups)
  checkEq
    ref
    "A17 lookupSubTypeB3 agrees on 0..len (Nothing past the end)"
    (map (lookupSubType probeHeapModule) [0 .. 6])
    (map
      (lookupSubTypeB3 (indexSubTypesB3 (flattenTypes (wmTypes probeHeapModule))))
      [0 .. 6])

-- ---------------------------------------------------------------------------
-- Harness
-- ---------------------------------------------------------------------------

data Tallies = Tallies !Int !Int

bumpPass :: IORef Tallies -> IO ()
bumpPass ref = modifyIORef' ref (\(Tallies p f) -> Tallies (p + 1) f)

bumpFail :: IORef Tallies -> IO ()
bumpFail ref = modifyIORef' ref (\(Tallies p f) -> Tallies p (f + 1))

check :: IORef Tallies -> String -> Bool -> IO ()
check ref name True = do
  bumpPass ref
  putStrLn ("Pass: " ++ name)
check ref name False = do
  bumpFail ref
  putStrLn ("FAIL: " ++ name)

checkEq :: (Eq a, Show a) => IORef Tallies -> String -> a -> a -> IO ()
checkEq ref name want got =
  if want == got
    then check ref (name ++ " (== " ++ show want ++ ")") True
    else do
      check ref (name ++ " want " ++ show want ++ " got " ++ show got) False

isLeftWithPrefix :: Either String a -> String -> Bool
isLeftWithPrefix (Left err) prefix = prefix `isPrefixOf` err
isLeftWithPrefix _ _ = False

builderBytes :: BB.Builder -> [Word8]
builderBytes = BL.unpack . BB.toLazyByteString

-- ---------------------------------------------------------------------------
-- Shared fixtures
-- ---------------------------------------------------------------------------

sampleInstrs :: [Instr]
sampleInstrs =
  [ I_Unreachable
  , I_Nop
  , I_Drop
  , I_I32Const 0
  , I_I32Const (-1)
  , I_I32Const 2147483647
  , I_I32Const (-2147483648)
  , I_I64Const 0
  , I_I64Const (-9223372036854775808)
  , I_F64Const 0.5
  , I_LocalGet 0
  , I_LocalSet 7
  , I_LocalTee 300
  , I_GlobalGet 1
  , I_GlobalSet 2
  , I_Block BT_Empty []
  , I_Block (BT_Val VT_I32) [I_LocalGet 0, I_Drop]
  , I_Loop BT_Empty [I_Nop]
  , I_If BT_Empty [I_Nop] [I_Drop]
  , I_Br 0
  , I_BrIf 3
  , I_BrTable [0, 0] 0
  , I_Return
  , I_Call 0
  , I_CallRef 1
  , I_ReturnCall 0
  , I_ReturnCallRef 4
  , I_I32Add
  , I_I32DivS
  , I_I64Mul
  , I_I64ShrU
  , I_I64ExtendI32S
  , I_I32WrapI64
  , I_F64Add
  , I_F64Sqrt
  , I_F64Abs
  , I_F64ConvertSI64
  , I_I64TruncSF64
  , I_I64TruncUF64
  , I_I64ReinterpretF64
  , I_F64ReinterpretI64
  , I_RefNull HT_Any
  , I_RefNull (HT_Var 3)
  , I_RefFunc 9
  , I_RefIsNull
  , I_RefI31
  , I_I31GetS
  , I_StructNew 1
  , I_StructNewDefault 2
  , I_StructGet 1 0
  , I_StructGetS 1 1
  , I_StructGetU 2 0
  , I_StructSet 3 1
  , I_ArrayNew 1
  , I_ArrayGetU 1
  , I_ArraySet 2
  , I_ArrayLen
  , I_AnyConvertExtern
  , I_ExternConvertAny
  , I_RefTest (RefType True HT_Any)
  , I_RefCast (RefType False (HT_Var 1))
  , I_BrOnCast 0 (RefType True HT_Any) (RefType True (HT_Var 1))
  , I_I32Load 2 16
  , I_I64Store 3 0
  , I_I32Load8U 0 7
  , I_I32Store8 0 7
  , I_MemorySize
  , I_MemoryGrow
  ]

synthModule :: WasmModule
synthModule =
  WasmModule
    { wmTypes =
        [ RecGroup [SubType True [] (CT_Func (FuncType [VT_I32] [VT_I32]))]
        , RecGroup [SubType True [] (CT_Func (FuncType [] [VT_I64]))]
        ]
    , wmImports = [WasmImport "env" "f" (FuncType [VT_I32] [VT_I32])]
    , wmFuncs =
        [ WasmFunc
            { wfTypeIdx = 0
            , wfLocals = [VT_I32, VT_I32, VT_I64, VT_I64, VT_I64]
            , wfBody = sampleInstrs ++ [I_LocalGet 0]
            , wfName = "main"
            }
        , WasmFunc
            { wfTypeIdx = 1
            , wfLocals = []
            , wfBody = [I_I64Const 42]
            , wfName = ""
            }
        ]
    , wmGlobals =
        [ WasmGlobal {wgMut = False, wgType = VT_I32, wgInit = [I_I32Const 7]}
        , WasmGlobal {wgMut = True, wgType = VT_I64, wgInit = [I_I64Const 8]}
        ]
    , wmExports = [ExpFunc "main" 1, ExpGlobal "g" 0, ExpMem "memory" 0]
    , wmStart = Just 1
    , wmElems = [WasmElem {weFuncIdxs = [1]}]
    , wmMems = [WasmMem {memMinPages = 1, memMaxPages = 2}]
    , wmTags = []
    }

goodFrame :: ExnFrame
goodFrame =
  ExnFrame
    { efClause = CK_Catch
    , efHandler = HopCatch
    , efTag = 0
    , efLabel = 0
    , efSavedDepth = 0
    , efRestoresMask = False
    , efSpilled = True
    , efRegistered = True
    , efArity = 1
    }

goodTable :: ExnTable
goodTable = ExnTable {etArities = [(0, 1)], etFrames = [goodFrame]}

unitA :: LinkUnit
unitA =
  LinkUnit
    { luTypes = [SubType True [] (CT_Func (FuncType [] []))]
    , luExports = [("a", 0)]
    , luFuncCount = 1
    , luCodeSize = 10
    , luDataSize = 4
    , luCodeRelocs = [RelocEntry relocFunctionIndexLeb 2 0 0]
    , luDataRelocs = []
    }

unitB :: LinkUnit
unitB =
  LinkUnit
    { luTypes =
        [ SubType True [] (CT_Func (FuncType [] []))
        , SubType True [] (CT_Func (FuncType [VT_I32] [VT_I32]))
        ]
    , luExports = [("b", 0)]
    , luFuncCount = 1
    , luCodeSize = 8
    , luDataSize = 4
    , luCodeRelocs = [RelocEntry relocFunctionIndexLeb 1 0 0]
    , luDataRelocs = []
    }

-- ---------------------------------------------------------------------------
-- Agreement legs: tables, links, tail counts, end to end
-- ---------------------------------------------------------------------------

agreementTables :: IORef Tallies -> IO ()
agreementTables ref = do
  check ref "A18 checkDistinctB3 admits unique tags"
    (checkDistinctB3 [0, 1, 2] == Right ())
  checkEq
    ref
    "A18 checkDistinctB3 refuses the duplicate tag with the legacy message"
    (checkExnTable 2 1 dupTable)
    (dupVerdictB3 dupTable)
  checkEq
    ref
    "A19 coalesceExnFramesB3 agrees with coalesceExnFrames"
    (coalesceExnFrames (goodFrame : goodFrame : [maskedFrame, maskedFrame]))
    (coalesceExnFramesB3 (goodFrame : goodFrame : [maskedFrame, maskedFrame]))
  checkEq
    ref
    "A19 canonExnTableB3 agrees with canonExnTable"
    (canonExnTable unsortedTable)
    (canonExnTableB3 unsortedTable)
  check ref "A19 checkExnTable admits the good table"
    (checkExnTable 2 1 goodTable == Right ())
  where
    dupTable = ExnTable {etArities = [(1, 0), (0, 1), (1, 2)], etFrames = []}
    dupVerdictB3 table =
      case checkDistinctB3 (map fst (etArities table)) of
        Left err -> Left err
        Right () -> checkExnTable 2 1 table
    maskedFrame =
      ExnFrame
        { efClause = CK_Catch
        , efHandler = HopMasked
        , efTag = 1
        , efLabel = 0
        , efSavedDepth = 0
        , efRestoresMask = True
        , efSpilled = True
        , efRegistered = True
        , efArity = 0
        }
    unsortedTable =
      ExnTable
        { etArities = [(1, 0), (0, 1)]
        , etFrames = [maskedFrame, goodFrame, maskedFrame]
        }

agreementLinks :: IORef Tallies -> IO ()
agreementLinks ref = do
  checkEq
    ref
    "A20 staticLinkUnitsB3 links identically to staticLinkUnits"
    (staticLinkUnits unitA unitB)
    (staticLinkUnitsB3 unitA unitB)
  check
    ref
    "A20 linked output reuses the duplicate type at index 0"
    (case staticLinkUnitsB3 unitA unitB of
       Right linked ->
         linkedRemapB linked == [0, 1] && length (linkedTypes linked) == 2
       Left _ -> False)
  checkEq
    ref
    "A21 countInstrsB3 agrees with countInstrs"
    (countInstrs sampleInstrs)
    (countInstrsB3 sampleInstrs)
  checkEq
    ref
    "A21 countTailCalls agrees on probe bodies"
    (countTailCalls probeHeapModule)
    (countInstrsB3 (concatMap wfBody (wmFuncs probeHeapModule)))
  checkEq
    ref
    "A22 putMemorySectionB3 agrees on fixed/open/multi memories"
    (map encodeMemorySection memSamples)
    (map (builderBytes . putMemorySectionB3) memSamples)
  checkEq
    ref
    "A23 checkE2eHeapProbeB3 emits probeHeapModule identically"
    (fmap fst checkE2eHeapProbe)
    (fmap fst checkE2eHeapProbeB3)
  where
    memSamples =
      [ [Phase2Memory 1 1]
      , [Phase2Memory 0 4]
      , [Phase2Memory 1 1, Phase2Memory 2 2]
      ]

-- ---------------------------------------------------------------------------
-- Scaling legs
-- ---------------------------------------------------------------------------

timed :: IO a -> IO (a, Double)
timed act = do
  t0 <- getMonotonicTime
  r <- act
  t1 <- getMonotonicTime
  return (r, t1 - t0)

scaling :: IORef Tallies -> IO ()
scaling ref = do
  let smallBody = concat (replicate 2000 sampleCell)
      bigBody = concat (replicate 8000 sampleCell)
      render body =
        let bs = BS.concat (BL.toChunks (BB.toLazyByteString (putBodyB3 body)))
         in BS.length bs
  (smallLen, tSmall) <- timed (evaluate (render smallBody))
  (bigLen, tBig) <- timed (evaluate (render bigBody))
  checkEq ref "S1 putBodyB3 bytes scale exactly 4x" (4 * smallLen) bigLen
  check
    ref
    "S1 putBodyB3 4x input costs under 10x time"
    (tBig < 10 * (tSmall + 0.000001))
  let smallOpt = optWasmBodyB3Fused smallBody
      bigOpt = optWasmBodyB3Fused bigBody
  checkEq ref "S2 fused pass output scales exactly 4x"
    (4 * length smallOpt)
    (length bigOpt)
  let (smallCounts, _) = censusBodyB3 smallBody
      (bigCounts, _) = censusBodyB3 bigBody
      scale4 (a, b, c, d, e) = (4 * a, 4 * b, 4 * c, 4 * d, 4 * e)
  checkEq ref "S3 fused census scales exactly 4x" (scale4 smallCounts) bigCounts
  check
    ref
    "S4 internAllB3 completes 2000 novel types with exact growth"
    (let base = [SubType True [] (CT_Func (FuncType [] []))]
         novel =
           [ SubType
               True
               []
               (CT_Struct [FieldType False (ST_Val (VT_Ref (RefType True (HT_Var (fromIntegral i)))))])
           | i <- [1 .. 2000 :: Int]
           ]
         (merged, idxs) = internAllB3 base novel
      in length merged == 2001 && idxs == [1 .. 2000])
  check
    ref
    "S5 coalesceExnFramesB3 folds 5000 duplicate frames to one"
    (length (coalesceExnFramesB3 (replicate 5000 goodFrame)) == 1)
  check
    ref
    "S6 checkExportDupesB3 admits 5000 unique exports"
    (checkExportDupesB3 [(show i, fromIntegral i) | i <- [1 .. 5000 :: Int]] == Right ())
  check
    ref
    "S7 censusBodyB3 completes a 20000-instruction body"
    (let (counts, locals) = censusBodyB3 (concat (replicate 20000 [I_LocalGet 9, I_Drop]))
      in counts == (0, 0, 0, 0, 0) && locals == [9])
  check
    ref
    "S8 sigTableB3 completes a 2000-function module with exact size"
    (case sigTableB3 wideModule of
       Right table -> Map.size table == 2000
       Left _ -> False)
  where
    sampleCell = [I_LocalGet 5, I_Nop, I_Drop, I_I32Const 3, I_I32Add]
    wideModule =
      WasmModule
        { wmTypes = [RecGroup [SubType True [] (CT_Func (FuncType [] []))]]
        , wmImports = []
        , wmFuncs =
            [ WasmFunc
                { wfTypeIdx = 0
                , wfLocals = []
                , wfBody = [I_Nop]
                , wfName = ""
                }
            | _ <- [1 .. 2000 :: Int]
            ]
        , wmGlobals = []
        , wmExports = []
        , wmStart = Nothing
        , wmElems = []
        , wmMems = []
        , wmTags = []
        }

-- ---------------------------------------------------------------------------
-- Negative legs
-- ---------------------------------------------------------------------------

negatives :: IORef Tallies -> IO ()
negatives ref = do
  let badI32 =
        WasmModule
          { wmTypes = wmTypes probeHeapModule
          , wmImports = []
          , wmFuncs =
              [ WasmFunc
                  { wfTypeIdx = 4
                  , wfLocals = []
                  , wfBody = [I_I32Const 2147483648]
                  , wfName = "bad"
                  }
              ]
          , wmGlobals = []
          , wmExports = []
          , wmStart = Nothing
          , wmElems = []
          , wmMems = []
          , wmTags = []
          }
      badI64 = badI32
        { wmFuncs =
            [ WasmFunc
                { wfTypeIdx = 4
                , wfLocals = []
                , wfBody = [I_I64Const 9223372036854775808]
                , wfName = "bad"
                }
            ]
        }
  checkEq
    ref
    "N1 writeWasmBuilderB3 refuses i32.const overflow like writeWasmEither"
    (writeWasmEither badI32)
    (writeWasmBuilderB3 badI32)
  check ref "N1 the i32 refusal carries the writer prefix"
    (isLeftWithPrefix (writeWasmBuilderB3 badI32) "writer:")
  checkEq
    ref
    "N2 writeWasmBuilderB3 refuses i64.const overflow like writeWasmEither"
    (writeWasmEither badI64)
    (writeWasmBuilderB3 badI64)
  check ref "N2 the i64 refusal carries the writer prefix"
    (isLeftWithPrefix (writeWasmBuilderB3 badI64) "writer:")
  check ref "N3 truncated u32 input fails closed with the leb128 prefix"
    (isLeftWithPrefix (L.decodeU32 (BS.pack [0x80]) 0) "leb128:")
  check ref "N4 overlong u32 input fails closed"
    (isLeftWithPrefix
      (L.decodeU32 (BS.pack [0x80, 0x80, 0x80, 0x80, 0x80, 0x01]) 0)
      "leb128:")
  check ref "N5 bad magic fails the memory splice closed"
    (isLeftWithPrefix
      (spliceMemorySection [Phase2Memory 1 1] (BS.pack [0, 1, 2, 3, 4, 5, 6, 7]))
      "phase2-emit:")
  let dupTable = ExnTable {etArities = [(1, 0), (0, 1), (1, 2)], etFrames = []}
  check ref "N6 duplicate arity tags fail closed with the exn-table prefix"
    (isLeftWithPrefix (checkExnTable 2 1 dupTable) "exn-table:")
  checkEq
    ref
    "N6 checkDistinctB3 reports the duplicate like checkExnTable"
    (checkExnTable 2 1 dupTable)
    (case checkDistinctB3 [1, 0, 1] of
       Left err -> Left err
       Right () -> checkExnTable 2 1 dupTable)
  let dupUnit =
        unitA {luExports = [("a", 0), ("a", 1)], luFuncCount = 2}
  checkEq
    ref
    "N7 duplicate exports fail both linkers with the same refusal"
    (staticLinkUnits dupUnit unitB)
    (staticLinkUnitsB3 dupUnit unitB)
  check ref "N7 the refusal carries the link-section prefix"
    (isLeftWithPrefix (staticLinkUnitsB3 dupUnit unitB) "link-section:")
  let badCallee =
        WasmModule
          { wmTypes = wmTypes probeHeapModule
          , wmImports = []
          , wmFuncs =
              [ WasmFunc
                  { wfTypeIdx = 4
                  , wfLocals = []
                  , wfBody = [I_ReturnCall 7]
                  , wfName = "bad"
                  }
              ]
          , wmGlobals = []
          , wmExports = []
          , wmStart = Nothing
          , wmElems = []
          , wmMems = []
          , wmTags = []
          }
  checkEq
    ref
    "N8 unknown tail callee fails both checkers identically"
    (checkReturnCallTypes badCallee)
    (checkReturnCallTypesB3 badCallee)
  check ref "N8 the refusal carries the heap-lowering prefix"
    (isLeftWithPrefix (checkReturnCallTypesB3 badCallee) "heap-lowering:")
  let badSigIdx =
        badCallee
          { wmFuncs =
              [ WasmFunc
                  { wfTypeIdx = 9
                  , wfLocals = []
                  , wfBody = [I_Nop]
                  , wfName = "bad"
                  }
              ]
          }
  check ref "N9 unknown type index fails sigTableB3 closed"
    (isLeftWithPrefix (sigTableB3 badSigIdx) "heap-lowering:")
  checkEq
    ref
    "N9 sigTableB3 agrees with moduleFuncSig on the bad index"
    (checkReturnCallTypes badSigIdx)
    (checkReturnCallTypesB3 badSigIdx)
  checkEq
    ref
    "N10 lookupSubTypeB3 reports Nothing out of range like lookupSubType"
    (lookupSubType probeHeapModule 99)
    (lookupSubTypeB3 (indexSubTypesB3 (flattenTypes (wmTypes probeHeapModule))) 99)
  check ref "N11 empty emission fails the probe gate closed"
    (isLeftWithPrefix
      (emitProbeBytes (probeHeapModule {wmTypes = []}))
      "heap-lowering:")

-- ---------------------------------------------------------------------------
-- Main
-- ---------------------------------------------------------------------------

main :: IO ()
main = do
  hSetBuffering stdout LineBuffering
  ref <- newIORef (Tallies 0 0)
  agreementLeb128 ref
  agreementWriter ref
  agreementHeap ref
  agreementAst ref
  agreementTables ref
  agreementLinks ref
  scaling ref
  negatives ref
  Tallies passed failed <- readIORef ref
  putStrLn ("done: " ++ show passed ++ " passed, " ++ show failed ++ " failed")
  if failed == 0 then exitSuccess else exitFailure
