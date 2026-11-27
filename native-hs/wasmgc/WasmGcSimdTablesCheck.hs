-- SPDX-License-Identifier: Apache-2.0
-- | Batch 31 Slot 5C (Class M) retained-author acceptance check for
-- the WasmGC module-section and SIMD encoding slice.
--
-- Drives ONLY the pure section\/SIMD encoding ('WasmGcSimdTables')
-- over hand-built global\/elem\/data\/SIMD fixtures -- no live
-- runtimes or hand-coded benchmark emitters (INV-TEST-004 scope
-- discipline) -- and asserts the INV-QUAL-007 @+@ \/ @-@ \/
-- regression triad in one @exit 0 on 0 failures@ binary:
--
-- * regression (exact failing-first goldens): the canonical two-global
--   section (@const i32 = 7@, @var i64 = 3@), the canonical active
--   table-0 element segment (@offset 16@, funcs @[2, 5]@), the
--   canonical active memory-0 data segment (@offset 64@, @"hi"@), and
--   the canonical eight-instruction SIMD stream (@v128.const@, lane
--   extract\/replace, three adds) all encode to byte-pinned goldens;
--   any encoder drift fails the run;
-- * positive (@+@): section round-trips, the initializer typing
--   table (@ref.null@\/@ref.func@\/@global.get@\/@struct.new_default@
--   result shapes), multi-byte-LEB128 add sub-opcode forms, and
--   probe-module assembly;
-- * negative (@-@): truncated payloads, bad mutability bytes, bad
--   heap bytes, forward\/self\/mutable init captures, type
--   mismatches, bad segment flags, out-of-range table\/function\/
--   memory indices, data overflows, out-of-range lane indices,
--   unknown SIMD sub-opcodes, and truncated segment headers all fail
--   closed with a @simd-tables:@ refusal and zero crashes.
--
-- External validators (@wasm-tools validate@, @wasmtime compile@) run
-- against an assembled probe module when present on @PATH@ and report
-- @SKIP@ otherwise; they are informational and never counted.
module Main (main) where

import Data.IORef (IORef, modifyIORef', newIORef, readIORef)
import Data.List (isPrefixOf)
import Data.Word (Word8)
import System.Directory (findExecutable, getTemporaryDirectory, removeFile)
import System.Exit (exitFailure, exitSuccess)
import System.FilePath ((</>))
import System.Process (readProcessWithExitCode)

import qualified Data.ByteString as BS
import Data.ByteString (ByteString)

import WasmGcAst (FuncType (..), HeapType (..), RefType (..), ValType (..))
import WasmGcSimdTables

-- ---------------------------------------------------------------------------
-- Harness
-- ---------------------------------------------------------------------------

-- | Record one named result; failures print to stdout and fail the run.
-- The @class\/name@ label names the INV-QUAL-007 triad leg explicitly.
report :: IORef Int -> IORef Int -> String -> Bool -> IO ()
report passRef failRef name ok =
  if ok
    then do
      modifyIORef' passRef (1 +)
      putStrLn ("PASS " ++ name)
    else do
      modifyIORef' failRef (1 +)
      putStrLn ("FAIL " ++ name)

-- | Assert every refusal in a batch carries the @simd-tables:@
-- prefix; any @Right@ value fails the check.
refusedAll
  :: IORef Int -> IORef Int -> String -> [Either String ()] -> IO ()
refusedAll passRef failRef name results =
  report passRef failRef name (all isRefusal results)
  where
    isRefusal (Left err) = "simd-tables:" `isPrefixOf` err
    isRefusal (Right _) = False

-- | Forget a successful value; keeps heterogeneous refusal batches at
-- a uniform type without weakening the refusal under test.
asUnit :: Either String a -> Either String ()
asUnit (Left err) = Left err
asUnit (Right _) = Right ()

-- ---------------------------------------------------------------------------
-- Fixtures
-- ---------------------------------------------------------------------------

-- | Ambient scope: 4 types, 8 functions, two imported immutable
-- globals (@i32@ at 0, @i64@ at 1).
fixtureEnv :: GlobalEnv
fixtureEnv = GlobalEnv 4 8 [(VT_I32, GConst), (VT_I64, GConst)]

-- | Ambient scope with a mutable second import (mutable-capture
-- probe only).
fixtureMutEnv :: GlobalEnv
fixtureMutEnv = GlobalEnv 4 8 [(VT_I32, GConst), (VT_I64, GVar)]

-- | The canonical globals: @const i32 = 7@ and @var i64 = 3@.
fixtureGlobals :: [GlobalDef]
fixtureGlobals =
  [ GlobalDef GConst VT_I32 (GiI32 7)
  , GlobalDef GVar VT_I64 (GiI64 3)
  ]

-- | The canonical element segment: active into table 0 at offset 16,
-- covering functions 2 and 5.
fixtureElems :: [ElemSeg]
fixtureElems = [ElemSeg (ElemActive 0 (GiI32 16)) [2, 5]]

-- | The canonical data segment: active into memory 0 at offset 64
-- with bytes @"hi"@.
fixtureDatas :: [DataSeg]
fixtureDatas = [DataSeg (DataActive 0 (GiI32 64)) (BS.pack [0x68, 0x69])]

-- | The canonical SIMD stream: @v128.const@, three lane extracts,
-- one lane replace, and the three lane-width adds.
fixtureSimd :: [SimdInstr]
fixtureSimd =
  [ SimdConst [1 .. 16]
  , SimdLanes (I8x16ExtractS 3)
  , SimdLanes (I8x16Replace 15)
  , SimdLanes (I64x2Extract 1)
  , SimdLanes (F64x2Replace 1)
  , SimdArith I8x16Add
  , SimdArith I64x2Add
  , SimdArith F64x2Add
  ]

-- | Byte-pinned golden global section for 'fixtureGlobals'.
goldenGlobalHex :: String
goldenGlobalHex = "060b027f0041070b7e0142030b"

-- | Byte-pinned golden element section for 'fixtureElems'.
goldenElemHex :: String
goldenElemHex = "0908010041100b020205"

-- | Byte-pinned golden data section for 'fixtureDatas'.  Note the
-- offset @64@ encodes as signed LEB128 @C0 00@ (the sign bit must
-- stay clear), not the single byte @40@.
goldenDataHex :: String
goldenDataHex = "0b09010041c0000b026869"

-- | Byte-pinned golden SIMD stream for 'fixtureSimd'.
goldenSimdHex :: String
goldenSimdHex =
  "fd0c0102030405060708090a0b0c0d0e0f10"
    ++ "fd1503fd170ffd1d01fd2201fd6efdce01fdf001"

-- | Decode a hex string to bytes.  A dangling nibble maps to zero so
-- the function stays total (goldens are even-length valid hex).
fromHex :: String -> [Word8]
fromHex [] = []
fromHex (hi : lo : rest) = (hexVal hi * 16 + hexVal lo) : fromHex rest
fromHex [_] = [0]

-- | Decode one hex digit; anything outside @[0-9a-fA-F]@ maps to
-- zero so the function stays total.
hexVal :: Char -> Word8
hexVal ch
  | ch >= '0' && ch <= '9' = fromIntegral (fromEnum ch - fromEnum '0')
  | ch >= 'a' && ch <= 'f' = fromIntegral (10 + fromEnum ch - fromEnum 'a')
  | ch >= 'A' && ch <= 'F' = fromIntegral (10 + fromEnum ch - fromEnum 'A')
  | otherwise = 0

-- ---------------------------------------------------------------------------
-- Main triad
-- ---------------------------------------------------------------------------

main :: IO ()
main = do
  passRef <- newIORef 0
  failRef <- newIORef 0
  let step name ok = report passRef failRef name ok
      denyBatch name results = refusedAll passRef failRef name results
      goldenGlobal = BS.pack (fromHex goldenGlobalHex)
      goldenElem = BS.pack (fromHex goldenElemHex)
      goldenData = BS.pack (fromHex goldenDataHex)
      goldenSimd = BS.pack (fromHex goldenSimdHex)

  -- Regression: byte-pinned goldens.
  step "regression/golden-global-section"
    (encodeGlobalSection fixtureGlobals == goldenGlobal)
  step "regression/golden-elem-section"
    (encodeElemSection fixtureElems == goldenElem)
  step "regression/golden-data-section"
    (encodeDataSection fixtureDatas == goldenData)
  step "regression/golden-simd-bytes"
    (BS.pack (concatMap encodeSimd fixtureSimd) == goldenSimd)

  -- Positive: sections decode back to the fixtures.
  step "positive/global-roundtrip"
    (decodeGlobalSection fixtureEnv goldenGlobal == Right fixtureGlobals)
  step "positive/elem-data-roundtrip"
    ( decodeElemSection fixtureEnv 8 1 goldenElem == Right fixtureElems
        && decodeDataSection fixtureEnv 1 65536 goldenData == Right fixtureDatas
        && checkElemSeg fixtureEnv 8 1 (headElem fixtureElems) == Right ()
        && checkDataSeg fixtureEnv 1 65536 (headData fixtureDatas) == Right ()
    )

  -- Positive: the SIMD stream decodes back and every instruction
  -- re-checks clean.
  step "positive/simd-roundtrip"
    ( decodeSimdAll goldenSimd == Right fixtureSimd
        && all okSimd fixtureSimd
    )

  -- Positive: the initializer typing table.
  step "positive/init-type-table" initTypeTableOk

  -- Positive: the add sub-opcode forms, including the multi-byte
  -- LEB128 encodings of 206 and 240.
  step "positive/subop-forms" subopFormsOk

  -- Positive: the probe module assembles with the right magic,
  -- version, and ascending section order.
  step "positive/probe-assembles" probeAssemblesOk

  -- Negative: truncated payloads fail closed.
  denyBatch "negative/truncated-payload"
    (truncRefusals goldenGlobal goldenElem goldenData goldenSimd)

  -- Negative: bad mutability bytes and missing end opcodes fail
  -- closed.
  denyBatch "negative/bad-mut-byte" badMutBytes

  -- Negative: bad heap bytes and out-of-range concrete heaps fail
  -- closed.
  denyBatch "negative/bad-heap-byte" badHeapBytes

  -- Negative: forward references, self references, mutable captures,
  -- and type mismatches fail closed.
  denyBatch "negative/init-cycle" badInitCycles

  -- Negative: bad segment flags, out-of-range indices, non-i32
  -- offsets, data overflows, and truncated byte vectors fail closed.
  denyBatch "negative/bad-elem-data" badElemData

  -- Negative: out-of-range lanes, unknown sub-opcodes, wrong
  -- prefixes, and truncated lanes fail closed.
  denyBatch "negative/bad-lane" badLanes

  -- Negative: cross-section bytes and garbage fail closed.
  denyBatch "negative/bad-section-id"
    (badSectionIds goldenGlobal goldenElem goldenData)

  probeExternal

  passed <- readIORef passRef
  failed <- readIORef failRef
  putStrLn ("simd-tables: " ++ show passed ++ "/" ++ show (passed + failed) ++ " passed")
  if failed == 0 then exitSuccess else exitFailure

-- | The first element fixture (the list is a singleton by
-- construction).
headElem :: [ElemSeg] -> ElemSeg
headElem (seg : _) = seg
headElem [] = ElemSeg ElemDeclarative []

-- | The first data fixture (the list is a singleton by
-- construction).
headData :: [DataSeg] -> DataSeg
headData (seg : _) = seg
headData [] = DataSeg DataPassive BS.empty

-- | Every canonical SIMD instruction re-checks clean.
okSimd :: SimdInstr -> Bool
okSimd instr = checkSimd instr == Right ()

-- | The initializer typing table: numerics by opcode, @ref.null@ as
-- the nullable heap shape, @ref.func@ as non-null @funcref@,
-- @global.get@ as the known global's type, and @struct.new_default@
-- as the non-null concrete type.
initTypeTableOk :: Bool
initTypeTableOk =
  initType fixtureEnv (GiI32 7) == Right VT_I32
    && initType fixtureEnv (GiI64 3) == Right VT_I64
    && initType fixtureEnv (GiF64 0.5) == Right VT_F64
    && initType fixtureEnv (GiRefNull HT_Func)
      == Right (VT_Ref (RefType True HT_Func))
    && initType fixtureEnv (GiRefNull (HT_Var 2))
      == Right (VT_Ref (RefType True (HT_Var 2)))
    && initType fixtureEnv (GiRefFunc 3)
      == Right (VT_Ref (RefType False HT_Func))
    && initType fixtureEnv (GiGlobalGet 0) == Right VT_I32
    && initType fixtureEnv (GiGlobalGet 1) == Right VT_I64
    && initType fixtureEnv (GiStructNewDefault 2)
      == Right (VT_Ref (RefType False (HT_Var 2)))
    && checkGlobalDef fixtureEnv
      (GlobalDef GConst VT_I32 (GiGlobalGet 0)) == Right ()
    && checkGlobals fixtureEnv fixtureGlobals
      == Right [(VT_I32, GConst), (VT_I64, GConst), (VT_I32, GConst), (VT_I64, GVar)]

-- | The three adds encode to their oracle-confirmed sub-opcode forms
-- and decode back; the lane ops agree on their shapes.
subopFormsOk :: Bool
subopFormsOk =
  encodeSimd (SimdArith I8x16Add) == [0xFD, 0x6E]
    && encodeSimd (SimdArith I64x2Add) == [0xFD, 0xCE, 0x01]
    && encodeSimd (SimdArith F64x2Add) == [0xFD, 0xF0, 0x01]
    && decodeSimdAt (BS.pack [0xFD, 0x6E]) 0 == Right (SimdArith I8x16Add, 2)
    && decodeSimdAt (BS.pack [0xFD, 0xCE, 0x01]) 0
      == Right (SimdArith I64x2Add, 3)
    && decodeSimdAt (BS.pack [0xFD, 0xF0, 0x01]) 0
      == Right (SimdArith F64x2Add, 3)
    && encodeSimd (SimdLanes (I8x16ExtractS 0)) == [0xFD, 0x15, 0x00]
    && encodeSimd (SimdLanes (I8x16ExtractU 15)) == [0xFD, 0x16, 0x0F]
    && encodeSimd (SimdLanes (I64x2Replace 1)) == [0xFD, 0x1E, 0x01]
    && encodeSimd (SimdLanes (F64x2Extract 1)) == [0xFD, 0x21, 0x01]

-- | The probe module assembles: magic, version, and the type,
-- function, memory, global, element, code, and data sections in
-- ascending order; globals outside the environment are refused.
probeAssemblesOk :: Bool
probeAssemblesOk = case assembleSimdProbe [FuncType [] []] fixtureGlobals of
  Right bytes ->
    BS.take 8 bytes == BS.pack [0x00, 0x61, 0x73, 0x6D, 0x01, 0x00, 0x00, 0x00]
      && BS.index bytes 8 == 0x01
      && globalSectionId `elem` BS.unpack (BS.drop 8 bytes)
      && elemSectionId `elem` BS.unpack (BS.drop 8 bytes)
      && dataSectionId `elem` BS.unpack (BS.drop 8 bytes)
      && ascendingSections bytes
      && case assembleSimdProbe [FuncType [] []]
            [GlobalDef GConst VT_I32 (GiRefFunc 40)] of
        Left err -> "simd-tables:" `isPrefixOf` err
        Right _ -> False
  Left _ -> False
  where
    -- Section ids after the 8-byte header appear in ascending order.
    ascendingSections bytes =
      sectionIds bytes == [1, 3, 5, 6, 9, 10, 11]
    sectionIds bytes = go 8
      where
        go pos
          | pos >= BS.length bytes = []
          | otherwise = BS.index bytes pos : go (pos + sectionLen bytes pos)
        sectionLen whole pos = case decodeLen whole (pos + 1) of
          Just (len, next) -> (next - pos) + len
          Nothing -> BS.length whole
    decodeLen :: ByteString -> Int -> Maybe (Int, Int)
    decodeLen whole pos = goLen pos 0 0
      where
        goLen :: Int -> Int -> Int -> Maybe (Int, Int)
        goLen p shift acc
          | p >= BS.length whole = Nothing
          | otherwise =
              let byte = BS.index whole p
                  accNext = acc + fromIntegral (byte `mod` 128) * 2 ^ shift
               in if byte < 128
                    then Just (accNext, p + 1)
                    else goLen (p + 1) (shift + 7) accNext

-- | Cut points for the truncation probe: empty, 1-byte, mid-header,
-- mid-body, and all-but-last inputs.
truncCuts :: ByteString -> [Int]
truncCuts golden =
  [0, 1, 2, 3, BS.length golden `div` 2, BS.length golden - 1]

-- | Every truncation cut of the golden sections and stream, plus
-- empty inputs, a wrong section id, and one trailing garbage byte,
-- is refused.
truncRefusals
  :: ByteString -> ByteString -> ByteString -> ByteString
  -> [Either String ()]
truncRefusals goldenGlobal goldenElem goldenData goldenSimd =
  [asUnit (decodeGlobalSection fixtureEnv (BS.take cut goldenGlobal)) | cut <- truncCuts goldenGlobal]
    ++ [asUnit (decodeGlobalSection fixtureEnv BS.empty)]
    ++ [asUnit (decodeGlobalSection fixtureEnv (BS.pack [0x09, 0x01, 0x00]))]
    ++ [asUnit (decodeElemSection fixtureEnv 8 1 (BS.take cut goldenElem)) | cut <- truncCuts goldenElem]
    ++ [asUnit (decodeDataSection fixtureEnv 1 65536 (BS.take cut goldenData)) | cut <- truncCuts goldenData]
    ++ [asUnit (decodeSimdAt (BS.take cut goldenSimd) 0) | cut <- [0, 1, 2, 3, 4, 5]]
    ++ [ asUnit (decodeSimdAt (BS.pack [0xFD, 0x0C, 0x01, 0x02]) 0)
       , asUnit (decodeGlobalSection fixtureEnv (goldenGlobal `BS.append` BS.pack [0x00]))
       ]

-- | Mutability bytes outside @0x00@\/@0x01@ and missing end opcodes
-- fail closed.
badMutBytes :: [Either String ()]
badMutBytes =
  [ asUnit (decodeGlobalSection fixtureEnv (BS.pack [0x06, 0x06, 0x01, 0x7F, 0x02, 0x41, 0x07, 0x0B]))
  , asUnit (decodeGlobalSection fixtureEnv (BS.pack [0x06, 0x05, 0x01, 0x7F, 0x00, 0x41, 0x07]))
  ]

-- | Exception-heap shapes in @ref.null@, out-of-range concrete heap
-- indices, bad global valtype bytes, and concrete reference types
-- past the visible prefix all fail closed.
badHeapBytes :: [Either String ()]
badHeapBytes =
  [ asUnit (decodeGlobalSection fixtureEnv (BS.pack [0x06, 0x06, 0x01, 0x70, 0x00, 0xD0, 0x69, 0x0B]))
  , asUnit (decodeGlobalSection fixtureEnv (BS.pack [0x06, 0x06, 0x01, 0x70, 0x00, 0xD0, 0x28, 0x0B]))
  , asUnit (decodeGlobalSection fixtureEnv (BS.pack [0x06, 0x06, 0x01, 0x69, 0x00, 0x41, 0x07, 0x0B]))
  , asUnit (decodeGlobalSection fixtureEnv (BS.pack [0x06, 0x07, 0x01, 0x63, 0x28, 0x00, 0x41, 0x07, 0x0B]))
  ]

-- | Forward references, self references, mutable captures, and
-- init\/declared type mismatches fail closed.
badInitCycles :: [Either String ()]
badInitCycles =
  [ asUnit (decodeGlobalSection fixtureEnv (BS.pack [0x06, 0x0B, 0x02, 0x7F, 0x00, 0x41, 0x01, 0x0B, 0x7F, 0x00, 0x23, 0x03, 0x0B]))
  , asUnit (decodeGlobalSection fixtureEnv (BS.pack [0x06, 0x06, 0x01, 0x7F, 0x00, 0x23, 0x02, 0x0B]))
  , asUnit (decodeGlobalSection fixtureMutEnv (BS.pack [0x06, 0x06, 0x01, 0x7E, 0x00, 0x23, 0x01, 0x0B]))
  , asUnit (decodeGlobalSection fixtureEnv (BS.pack [0x06, 0x06, 0x01, 0x7F, 0x00, 0x42, 0x03, 0x0B]))
  , asUnit (checkGlobalDef fixtureMutEnv (GlobalDef GConst VT_I64 (GiGlobalGet 1)))
  , asUnit (initType fixtureEnv (GiRefFunc 40))
  , asUnit (initType fixtureEnv (GiStructNewDefault 40))
  , asUnit (initType fixtureEnv (GiGlobalGet 9))
  ]

-- | Bad segment flags, out-of-range indices, non-@i32@ offsets, data
-- overflows, and truncated byte vectors fail closed.
badElemData :: [Either String ()]
badElemData =
  [ asUnit (decodeElemSection fixtureEnv 8 1 (BS.pack [0x09, 0x02, 0x01, 0x04]))
  , asUnit (decodeElemSection fixtureEnv 8 1 (BS.pack [0x09, 0x02, 0x01, 0xFF]))
  , asUnit (decodeElemSection fixtureEnv 8 1 (BS.pack [0x09, 0x07, 0x01, 0x00, 0x41, 0x00, 0x0B, 0x01, 0x28]))
  , asUnit (decodeElemSection fixtureEnv 8 1 (BS.pack [0x09, 0x09, 0x01, 0x02, 0x05, 0x41, 0x00, 0x0B, 0x00, 0x01, 0x02]))
  , asUnit (decodeElemSection fixtureEnv 8 1 (BS.pack [0x09, 0x05, 0x01, 0x01, 0x01, 0x01, 0x02]))
  , asUnit (decodeElemSection fixtureEnv 8 1 (BS.pack [0x09, 0x07, 0x01, 0x00, 0x42, 0x00, 0x0B, 0x01, 0x02]))
  , asUnit (decodeDataSection fixtureEnv 1 65536 (BS.pack [0x0B, 0x08, 0x01, 0x02, 0x03, 0x41, 0x00, 0x0B, 0x01, 0x41]))
  , asUnit (decodeDataSection fixtureEnv 1 65536 (BS.pack [0x0B, 0x0A, 0x01, 0x00, 0x41, 0xFF, 0xFF, 0x03, 0x0B, 0x02, 0x68, 0x69]))
  , asUnit (decodeDataSection fixtureEnv 1 65536 (BS.pack [0x0B, 0x07, 0x01, 0x00, 0x41, 0x7F, 0x0B, 0x01, 0x41]))
  , asUnit (decodeDataSection fixtureEnv 1 65536 (BS.pack [0x0B, 0x08, 0x01, 0x00, 0x41, 0x00, 0x0B, 0x04, 0x41]))
  , asUnit (decodeDataSection fixtureEnv 1 65536 (BS.pack [0x0B, 0x02, 0x01, 0x03]))
  , asUnit (checkDataSeg fixtureEnv 1 4 (DataSeg (DataActive 0 (GiI32 3)) (BS.pack [0x68, 0x69])))
  ]

-- | Out-of-range lane indices, unknown sub-opcodes, wrong prefixes,
-- truncated immediates, and short @v128.const@ values fail closed.
badLanes :: [Either String ()]
badLanes =
  [ asUnit (decodeSimdAt (BS.pack [0xFD, 0x15, 0x10]) 0)
  , asUnit (decodeSimdAt (BS.pack [0xFD, 0x1D, 0x02]) 0)
  , asUnit (decodeSimdAt (BS.pack [0xFD, 0x22, 0x02]) 0)
  , asUnit (decodeSimdAt (BS.pack [0xFD, 0x63]) 0)
  , asUnit (decodeSimdAt (BS.pack [0xFC, 0x15, 0x00]) 0)
  , asUnit (decodeSimdAt (BS.pack [0xFD, 0x0C, 0x01, 0x02]) 0)
  , asUnit (decodeSimdAt (BS.pack [0xFD]) 0)
  , asUnit (decodeSimdAt BS.empty 0)
  , asUnit (checkSimd (SimdConst [0x00]))
  , asUnit (checkSimd (SimdLanes (I8x16ExtractS 16)))
  , asUnit (decodeSimdAll (BS.pack [0xFD, 0x6E, 0x00]))
  ]

-- | Cross-section bytes (a global decoder fed element bytes and so
-- on) plus bare garbage fail closed.
badSectionIds :: ByteString -> ByteString -> ByteString -> [Either String ()]
badSectionIds goldenGlobal goldenElem goldenData =
  [ asUnit (decodeGlobalSection fixtureEnv goldenElem)
  , asUnit (decodeElemSection fixtureEnv 8 1 goldenData)
  , asUnit (decodeDataSection fixtureEnv 1 65536 goldenGlobal)
  , asUnit (decodeGlobalSection fixtureEnv (BS.pack [0x06]))
  , asUnit (decodeElemSection fixtureEnv 8 1 (BS.pack [0x06, 0x01, 0x00]))
  ]

-- ---------------------------------------------------------------------------
-- External validators (informational only)
-- ---------------------------------------------------------------------------

-- | Run @wasm-tools validate@ and @wasmtime compile@ against the
-- probe module when present on @PATH@; report @SKIP@ otherwise.
probeExternal :: IO ()
probeExternal = case assembleSimdProbe [FuncType [] []] fixtureGlobals of
  Left err -> putStrLn ("INFO external/probe-assemble: FAIL (" ++ err ++ ")")
  Right bytes -> do
    tmp <- getTemporaryDirectory
    let modPath = tmp </> "simd-tables-probe.wasm"
        outPath = tmp </> "simd-tables-probe.cwasm"
    BS.writeFile modPath bytes
    probeTool "wasm-tools" ["validate", modPath]
    probeTool "wasmtime" ["compile", modPath, "-o", outPath]
    removeFile modPath
    hasWasmtime <- findExecutable "wasmtime"
    case hasWasmtime of
      Nothing -> return ()
      Just _ -> removeFile outPath

-- | Run one external validator, reporting @PASS@\/@FAIL@\/@SKIP@ as
-- an informational @INFO@ line that never affects the triad tally.
probeTool :: String -> [String] -> IO ()
probeTool name args = do
  found <- findExecutable name
  case found of
    Nothing -> putStrLn ("INFO external/" ++ name ++ ": SKIP (not on PATH)")
    Just bin -> do
      (code, _out, _err) <- readProcessWithExitCode bin args ""
      putStrLn ("INFO external/" ++ name ++ ": " ++ show code ++ " (informational)")
