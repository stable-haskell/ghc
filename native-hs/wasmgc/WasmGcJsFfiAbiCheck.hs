-- SPDX-License-Identifier: Apache-2.0
-- | Batch 30 Slot 5A (Class M) retained-author acceptance check for the
-- canonical WasmGC JSFFI/WASI import-export ABI boundary slice.
--
-- Drives ONLY the pure boundary encoding ('WasmGcAbiImport') over
-- hand-built 'AbiImport'\/'AbiExport' fixtures plus the ambient WASI
-- signature table -- no live Node.js, Wasmtime, or hand-coded
-- benchmark emitters (INV-TEST-004 scope discipline) -- and asserts
-- the INV-QUAL-007 @+@ \/ @-@ \/ regression triad in one
-- @exit 0 on 0 failures@ binary:
--
-- * regression (exact failing-first goldens): the canonical import
--   section (@wasi_snapshot_preview1.fd_write@ plus @js.log@) and
--   export section (@run@ func, @callbackTable@ table) encode to
--   byte-pinned goldens; any encoder drift fails the run;
-- * positive (@+@): valid @externref@ pin-then-escape crossings,
--   @i31ref@ boundary round-trips, in-range @funcref@ table slots,
--   the WASI Preview 1 stdio\/clock\/exit and Preview 2 clock\/exit
--   envelope contracts, and deterministic section re-serialization;
-- * negative (@-@): unpinned @externref@ escape, out-of-range @i31@
--   values and payloads, invalid table indices, duplicate export
--   names, truncated import descriptors, non-envelope WASI imports,
--   and out-of-range fd\/exit codes all fail closed with an
--   @abi-import:@ refusal and zero crashes.
--
-- External validators (@wasm-tools validate@, @wasmtime compile@) run
-- against an assembled minimal module (type section plus the golden
-- import\/export sections) when present on @PATH@ and report @SKIP@
-- otherwise; they are informational and never counted.
module Main (main) where

import Control.Monad (when)
import Data.Int (Int32)
import Data.IORef (IORef, modifyIORef', newIORef, readIORef)
import Data.List (isPrefixOf)
import Data.Word (Word8, Word32)
import System.Directory (doesFileExist, findExecutable, getTemporaryDirectory, removeFile)
import System.Exit (exitFailure, exitSuccess)
import System.FilePath ((</>))
import System.Process (readProcessWithExitCode)

import qualified Data.ByteString as BS
import Data.ByteString (ByteString)

import WasmGcAbiImport
import WasmGcAst (FuncType (..), HeapType (..), RefType (..), ValType (..))
import qualified WasmGcLeb128 as L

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

-- | Assert every refusal in a batch carries the @abi-import:@ prefix;
-- any @Right@ value fails the check.
refusedAll
  :: IORef Int -> IORef Int -> String -> [Either String ()] -> IO ()
refusedAll passRef failRef name results =
  report passRef failRef name (all isRefusal results)
  where
    isRefusal (Left err) = "abi-import:" `isPrefixOf` err
    isRefusal (Right _) = False

-- | Forget a successful value; keeps heterogeneous refusal batches at
-- a uniform type without weakening the refusal under test.
asUnit :: Either String a -> Either String ()
asUnit (Left err) = Left err
asUnit (Right _) = Right ()

-- ---------------------------------------------------------------------------
-- Fixtures
-- ---------------------------------------------------------------------------

-- | Ambient signature table: 0 @fd_write@, 1 @js.log@, 2 @proc_exit@,
-- 3 Preview 2 @now@, 4 @fd_read@, 5 @clock_time_get@,
-- 6 @clock_res_get@, 7 Preview 2 monotonic @now@, 8 @get-stdout@,
-- 9 Preview 2 @exit@.
fixtureSigs :: [FuncType]
fixtureSigs =
  [ FuncType [VT_I32, VT_I32, VT_I32, VT_I32] [VT_I32]
  , FuncType [VT_Ref (RefType True HT_Extern)] [VT_I32]
  , FuncType [VT_I32] []
  , FuncType [] [VT_I64, VT_I32]
  , FuncType [VT_I32, VT_I32, VT_I32, VT_I32] [VT_I32]
  , FuncType [VT_I32, VT_I64, VT_I32] [VT_I32]
  , FuncType [VT_I32, VT_I32] [VT_I32]
  , FuncType [] [VT_I64]
  , FuncType [] [VT_I32]
  , FuncType [VT_I32] []
  ]

-- | The canonical regression import list: the WASI stdout import plus
-- one @externref@-taking JS host import.
fixtureImports :: [AbiImport]
fixtureImports =
  [ AbiImport wasiP1Module "fd_write" (DescFunc 0)
  , AbiImport "js" "log" (DescFunc 1)
  ]

-- | The canonical regression export list: one function, one table.
fixtureExports :: [AbiExport]
fixtureExports =
  [ AbiExport "run" EkFunc 2
  , AbiExport "callbackTable" EkTable 0
  ]

-- | Ambient module counts for export validation: 3 funcs (2 imports
-- plus one defined), 1 table, 0 memories, 0 globals.
fixtureCounts :: ExternCounts
fixtureCounts = ExternCounts 3 1 0 0

-- | Byte-pinned golden import section for 'fixtureImports'.
goldenImportHex :: String
goldenImportHex = "022c0216776173695f736e617073686f745f70726576696577310866645f77726974650000026a73036c6f670001"

-- | Byte-pinned golden export section for 'fixtureExports'.
goldenExportHex :: String
goldenExportHex = "0717020372756e00020d63616c6c6261636b5461626c650100"

-- | Total fixture-signature indexing replacing partial ('!!'): the
-- fixture table is a fixed ten-entry literal, so indices @0@..@9@
-- always resolve and anything else misses.
fixtureSigAt :: Int -> Maybe FuncType
fixtureSigAt n = go n fixtureSigs
  where
    go :: Int -> [FuncType] -> Maybe FuncType
    go 0 (s : _) = Just s
    go k (_ : rest) | k > 0 = go (k - 1) rest
    go _ _ = Nothing

-- | The two probe-module signatures: the first two fixture entries.
-- Total: a short table yields the entries present, so the emitted
-- count always matches the payload.
probeTypeSigs :: [FuncType]
probeTypeSigs = case fixtureSigs of
  (s0 : s1 : _) -> [s0, s1]
  _ -> []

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
      goldenImport = BS.pack (fromHex goldenImportHex)
      goldenExport = BS.pack (fromHex goldenExportHex)

  -- Regression: byte-pinned golden sections.
  step "regression/golden-import-section"
    (encodeImportSection fixtureImports == goldenImport)
  step "regression/golden-export-section"
    (encodeExportSection fixtureExports == goldenExport)

  -- Positive: pinned externref crossings round-trip; release is
  -- observed through the surviving sibling handle.
  step "positive/externref-pin-escape" pinEscapeOk

  -- Positive: i31 boundary values round-trip exactly, including the
  -- exact payloads at both range edges.
  step "positive/i31-boundary-roundtrip"
    ( all roundTrips [-1073741824, -1073741823, -1, 0, 1, 42, 1073741822, 1073741823]
        && boxI31 (-1073741824) == Right 0x40000000
        && boxI31 1073741823 == Right 0x3FFFFFFF
        && boxI31 (-1) == Right 0x7FFFFFFF
    )

  -- Positive: in-range funcref table slots validate.
  step "positive/functable-valid-slot" tableSlotsOk

  -- Positive: the WASI Preview 1 stdio/clock/exit envelope accepts
  -- every allowlisted import with its exact signature, stdio fds, and
  -- exit codes.
  step "positive/wasi-p1-stdio-clock-exit" wasiP1Ok

  -- Positive: the WASI Preview 2 clock/exit envelope accepts the
  -- allowlisted core-module interfaces.
  step "positive/wasi-p2-clock-exit" wasiP2Ok

  -- Positive: sections decode back to the fixtures, exports validate
  -- against the ambient counts, function types encode canonically,
  -- and section order permutations serialize identically.
  step "positive/deterministic-reserialization" deterministicOk

  -- Negative: externref crossings without a live pin fail closed.
  denyBatch "negative/unpinned-externref-escape" unpinnedEscapes

  -- Negative: out-of-range i31 values and payloads fail closed.
  denyBatch "negative/i31-out-of-range" i31Overflows

  -- Negative: invalid table indices and descriptors fail closed.
  denyBatch "negative/invalid-table-index" badTableSlots

  -- Negative: duplicate export names and out-of-range targets fail.
  denyBatch "negative/duplicate-export-name" badExports

  -- Negative: truncated import/export bytes fail closed; a trailing
  -- garbage byte after a golden section fails closed too.
  denyBatch "negative/truncated-import-descriptor" (truncRefusals goldenImport goldenExport)

  -- Negative: non-envelope WASI imports fail closed.
  denyBatch "negative/non-envelope-import" nonEnvelopeImports

  -- Negative: out-of-range fd and exit code arguments fail closed.
  denyBatch "negative/fd-exit-range" badFdExits

  probeExternal goldenImport goldenExport

  passed <- readIORef passRef
  failed <- readIORef failRef
  putStrLn ("jsffi-abi: " ++ show passed ++ "/" ++ show (passed + failed) ++ " passed")
  if failed == 0 then exitSuccess else exitFailure

-- | Pinned handles cross; the surviving sibling still crosses after
-- its sibling is released.
pinEscapeOk :: Bool
pinEscapeOk = case unpinHandle table2 handle0 of
  Right table3 ->
    escapeExternRef table2 handle0 == Right ()
      && escapeExternRef table2 handle1 == Right ()
      && escapeExternRef table3 handle1 == Right ()
  Left _ -> False
  where
    (table1, handle0) = pinHandle emptyPinTable
    (table2, handle1) = pinHandle table1

-- | Exact i31 round-trip for one boundary value.
roundTrips :: Int32 -> Bool
roundTrips val = case boxI31 val of
  Right payload -> unboxI31 payload == Right val
  Left _ -> False

-- | In-range funcref slots validate against bounded and fixed tables.
tableSlotsOk :: Bool
tableSlotsOk =
  case mkTableDesc (RefType True HT_Func) 4 (Just 8) of
    Right bounded ->
      tableBound bounded == 8
        && tableSlotOk bounded 0 == Right ()
        && tableSlotOk bounded 3 == Right ()
        && tableSlotOk bounded 7 == Right ()
        && case mkTableDesc (RefType True HT_Extern) 2 Nothing of
          Right fixed ->
            tableBound fixed == 2 && tableSlotOk fixed 1 == Right ()
          Left _ -> False
    Left _ -> False

-- | Every Preview 1 allowlisted import validates with its exact
-- signature, alongside the stdio fd and exit code ranges.
wasiP1Ok :: Bool
wasiP1Ok =
  checkWasiEnvelope fixtureSigs (AbiImport wasiP1Module "fd_write" (DescFunc 0)) == Right WasiP1
    && checkWasiEnvelope fixtureSigs (AbiImport wasiP1Module "fd_read" (DescFunc 4)) == Right WasiP1
    && checkWasiEnvelope fixtureSigs (AbiImport wasiP1Module "clock_time_get" (DescFunc 5)) == Right WasiP1
    && checkWasiEnvelope fixtureSigs (AbiImport wasiP1Module "clock_res_get" (DescFunc 6)) == Right WasiP1
    && checkWasiEnvelope fixtureSigs (AbiImport wasiP1Module "proc_exit" (DescFunc 2)) == Right WasiP1
    && checkFdArg 0 == Right ()
    && checkFdArg 1 == Right ()
    && checkFdArg 2 == Right ()
    && checkExitCode 0 == Right ()
    && checkExitCode 1 == Right ()
    && checkExitCode 255 == Right ()

-- | Every Preview 2 allowlisted core-module import validates.
wasiP2Ok :: Bool
wasiP2Ok =
  checkWasiEnvelope fixtureSigs (AbiImport "wasi:clocks/wall-clock@0.2.0" "now" (DescFunc 3)) == Right WasiP2
    && checkWasiEnvelope fixtureSigs (AbiImport "wasi:clocks/monotonic-clock@0.2.0" "now" (DescFunc 7)) == Right WasiP2
    && checkWasiEnvelope fixtureSigs (AbiImport "wasi:cli/stdout@0.2.0" "get-stdout" (DescFunc 8)) == Right WasiP2
    && checkWasiEnvelope fixtureSigs (AbiImport "wasi:cli/exit@0.2.0" "exit" (DescFunc 9)) == Right WasiP2

-- | Sections decode back to the fixtures, exports validate, function
-- types encode canonically, and fragment permutations serialize to
-- identical bytes that deserialize to the same fragments.
deterministicOk :: Bool
deterministicOk =
  decodeImportSection (encodeImportSection fixtureImports) == Right fixtureImports
    && decodeExportSection (encodeExportSection fixtureExports) == Right fixtureExports
    && validateExports fixtureCounts fixtureExports == Right ()
    && (encodeFuncType <$> fixtureSigAt 0)
      == Just [0x60, 0x04, 0x7F, 0x7F, 0x7F, 0x7F, 0x01, 0x7F]
    && serializeSections frags == serializeSections (reverse frags)
    && deserializeSections (serializeSections frags) == Right frags
  where
    frags =
      [ (2, BS.unpack (encodeImportSection fixtureImports))
      , (7, BS.unpack (encodeExportSection fixtureExports))
      ]

-- | Unpinned escapes: never-pinned id, post-release id, unpin of an
-- unknown id, and double release.
unpinnedEscapes :: [Either String ()]
unpinnedEscapes =
  [ asUnit (escapeExternRef emptyPinTable handle0)
  , asUnit (escapeExternRef table1 handle1)
  ]
    ++ released
  where
    (table1, handle0) = pinHandle emptyPinTable
    (table2, handle1) = pinHandle table1
    released = case unpinHandle table2 handle0 of
      Right table3 ->
        [ asUnit (escapeExternRef table3 handle0)
        , asUnit (unpinHandle table3 handle0)
        ]
      Left _ -> [Left "harness: release of a pinned handle failed"]

-- | Out-of-range i31 values (both edges plus the 'Int32' extremes)
-- and out-of-range payloads.
i31Overflows :: [Either String ()]
i31Overflows =
  [ asUnit (boxI31 1073741824)
  , asUnit (boxI31 (-1073741825))
  , asUnit (boxI31 (maxBound :: Int32))
  , asUnit (boxI31 (minBound :: Int32))
  , asUnit (unboxI31 0x80000000)
  , asUnit (unboxI31 0xFFFFFFFF)
  ]

-- | Invalid table slots and descriptors: index at the bound, past
-- the bound, at a fixed-table bound, inverted limits, and a struct
-- element type.
badTableSlots :: [Either String ()]
badTableSlots = case mkTableDesc (RefType True HT_Func) 4 (Just 8) of
  Right bounded ->
    [ asUnit (tableSlotOk bounded 8)
    , asUnit (tableSlotOk bounded 100)
    ]
      ++ fixedRefusals
      ++ [ asUnit (mkTableDesc (RefType True HT_Func) 9 (Just 8))
         , asUnit (mkTableDesc (RefType True HT_Struct) 0 (Just 4))
         ]
  Left _ -> [Left "harness: valid table descriptor refused"]
  where
    fixedRefusals = case mkTableDesc (RefType True HT_Extern) 4 Nothing of
      Right fixed -> [asUnit (tableSlotOk fixed 4)]
      Left _ -> [Right ()]

-- | Duplicate export names and out-of-range export targets.
badExports :: [Either String ()]
badExports =
  [ asUnit (validateExports fixtureCounts (fixtureExports ++ [AbiExport "run" EkFunc 0]))
  , asUnit (validateExports fixtureCounts [AbiExport "extra" EkFunc 9])
  , asUnit (validateExports fixtureCounts [AbiExport "ghost" EkTable 3])
  ]

-- | Cut points for the truncation probe: empty, 1-byte, mid-header,
-- mid-body, and all-but-last inputs.
truncCuts :: ByteString -> [Int]
truncCuts golden =
  [0, 1, 2, 3, BS.length golden `div` 2, BS.length golden - 1]

-- | Every truncation cut of the golden sections, plus empty inputs,
-- the wrong section id, and one trailing garbage byte, is refused.
truncRefusals :: ByteString -> ByteString -> [Either String ()]
truncRefusals goldenImport goldenExport =
  [asUnit (decodeImportSection (BS.take cut goldenImport)) | cut <- truncCuts goldenImport]
    ++ [asUnit (decodeImportSection BS.empty)]
    ++ [asUnit (decodeExportSection (BS.take cut goldenExport)) | cut <- truncCuts goldenExport]
    ++ [ asUnit (decodeExportSection BS.empty)
       , asUnit (decodeImportSection goldenExport)
       , asUnit (decodeImportSection (goldenImport `BS.append` BS.pack [0x00]))
       , asUnit (decodeExportSection (goldenExport `BS.append` BS.pack [0xFF]))
       ]

-- | Non-envelope imports: a non-allowlisted Preview 1 syscall, a
-- plain host import, a signature mismatch, a table import through the
-- func-only envelope, an unknown Preview 2 interface, and an
-- out-of-range type index.
nonEnvelopeImports :: [Either String ()]
nonEnvelopeImports =
  [ asUnit (checkWasiEnvelope fixtureSigs (AbiImport wasiP1Module "path_open" (DescFunc 0)))
  , asUnit (checkWasiEnvelope fixtureSigs (AbiImport "js" "log" (DescFunc 1)))
  , asUnit (checkWasiEnvelope fixtureSigs (AbiImport wasiP1Module "fd_write" (DescFunc 1)))
  , asUnit (checkWasiEnvelope fixtureSigs (AbiImport wasiP1Module "fd_write" (DescTable (TableDesc (RefType True HT_Func) 0 (Just 1)))))
  , asUnit (checkWasiEnvelope fixtureSigs (AbiImport "wasi:cli/terminal@0.2.0" "get-terminal" (DescFunc 8)))
  , asUnit (checkWasiEnvelope fixtureSigs (AbiImport wasiP1Module "fd_write" (DescFunc 40)))
  ]

-- | Out-of-range fd and exit code arguments.
badFdExits :: [Either String ()]
badFdExits =
  [ asUnit (checkFdArg 3)
  , asUnit (checkFdArg 100)
  , asUnit (checkExitCode 256)
  , asUnit (checkExitCode (maxBound :: Word32))
  ]

-- ---------------------------------------------------------------------------
-- External validators (informational only)
-- ---------------------------------------------------------------------------

-- | Assemble the minimal module for external validation: magic,
-- version, the type section for the fixture signatures, then the
-- golden import and export sections.  The @logged@ export re-exports
-- the @js.log@ host import (function index 1).
probeModuleBytes :: ByteString -> ByteString -> ByteString
probeModuleBytes goldenImport goldenExport = BS.pack bytes
  where
    typePayload =
      L.encodeU32 (fromIntegral (length probeTypeSigs))
        ++ concatMap encodeFuncType probeTypeSigs
    exportPayload = BS.unpack goldenExport
    bytes =
      [0x00, 0x61, 0x73, 0x6D, 0x01, 0x00, 0x00, 0x00]
        ++ [0x01]
        ++ L.encodeU32 (fromIntegral (length typePayload))
        ++ typePayload
        ++ BS.unpack goldenImport
        ++ exportPayload

-- | Run @wasm-tools validate@ and @wasmtime compile@ against the
-- probe module when present on @PATH@; report @SKIP@ otherwise.
probeExternal :: ByteString -> ByteString -> IO ()
probeExternal goldenImport goldenExport = do
  tmp <- getTemporaryDirectory
  let modPath = tmp </> "jsffi-abi-probe.wasm"
      outPath = tmp </> "jsffi-abi-probe.cwasm"
  BS.writeFile modPath (probeModuleBytes goldenImport goldenExport)
  probeTool "wasm-tools" ["validate", modPath]
  probeTool "wasmtime" ["compile", modPath, "-o", outPath]
  removeFile modPath
  exists <- doesFileExist outPath
  when exists (removeFile outPath)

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
