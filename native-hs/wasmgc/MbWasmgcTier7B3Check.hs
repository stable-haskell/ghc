-- SPDX-License-Identifier: Apache-2.0
-- | Batch B3 (Class M) retained-author acceptance check for the
-- @mb-wasmgc-tier7-b3@ (@mstg-multibackend@) slice.
--
-- Drives ONLY the four owned Tier-7 B3 optimization helpers plus the
-- previously-pinned probe emitters -- no live runtimes and no
-- hand-coded benchmark kernels (INV-TEST-004 scope discipline) -- and
-- asserts the INV-QUAL-007 @+@ \/ @-@ \/ regression triad in one
-- @exit 0 on 0 failures@ binary:
--
-- * regression (exact failing-first goldens): the 16-fold splat
--   lane golden, the uniform-splat recognition golden, the
--   splat-chain collapse golden, the self-copy elimination golden,
--   the vector descriptor table golden, the SIMD descriptor table
--   golden, the global table dedup golden, the dispatch arm
--   canonicalization golden, the try-table canonicalization
--   golden, the live-bitmap golden, and the safepoint table
--   canonicalization golden;
-- * positive (@+@): every canonicalization is idempotent, canon
--   survivors re-admit, bitmap decode inverts encode onto the
--   canonical slots, remap rewriting round-trips, and all three
--   probe modules assemble;
-- * negative (@-@): out-of-range live slots, duplicate live slots,
--   overlong bitmaps, non-minimal bitmaps, uncovered remap
--   indices, duplicate poll loop ids, and duplicate frame ids all
--   fail closed with the owning slice prefix and zero crashes;
-- * external validators (@wasm-tools validate@, @wasmtime compile@)
--   run over the three probes (array-SIMD, SIMD sections, exn tags)
--   when present on @PATH@ or the Nix store and report @SKIP@
--   otherwise.
module Main (main) where

import Control.Exception (SomeException, try)
import Data.IORef (IORef, modifyIORef', newIORef, readIORef)
import Data.List (isInfixOf, isPrefixOf, sort)
import Data.Word (Word32)
import qualified Data.ByteString as BS
import System.Directory
  ( createDirectoryIfMissing
  , doesFileExist
  , findExecutable
  , getTemporaryDirectory
  , listDirectory
  )
import System.Exit (ExitCode (..), exitFailure, exitSuccess)
import System.FilePath ((</>))
import System.Process (readProcessWithExitCode)

import WasmGcArraySimd
import WasmGcAst (FuncType (..), ValType (..))
import WasmGcExnDispatch
import WasmGcRtsSafepoint
import WasmGcSimdTables

-- ---------------------------------------------------------------------------
-- Harness
-- ---------------------------------------------------------------------------

-- | Record one named regression result.
reportReg :: IORef Int -> IORef Int -> String -> Bool -> IO ()
reportReg passRef failRef name ok =
  if ok
    then modifyIORef' passRef (1 +) >> putStrLn ("PASS regression/" ++ name)
    else modifyIORef' failRef (1 +) >> putStrLn ("FAIL regression/" ++ name)

-- | Record one named positive result.
reportPos :: IORef Int -> IORef Int -> String -> Bool -> IO ()
reportPos passRef failRef name ok =
  if ok
    then modifyIORef' passRef (1 +) >> putStrLn ("PASS positive/" ++ name)
    else modifyIORef' failRef (1 +) >> putStrLn ("FAIL positive/" ++ name)

-- | Record one named negative result.
reportNeg :: IORef Int -> IORef Int -> String -> Bool -> IO ()
reportNeg passRef failRef name ok =
  if ok
    then modifyIORef' passRef (1 +) >> putStrLn ("PASS negative/" ++ name)
    else modifyIORef' failRef (1 +) >> putStrLn ("FAIL negative/" ++ name)

-- | True on @Left@ carrying the expected slice prefix; any @Right@
-- fails the negative leg.
isRefusal :: String -> Either String a -> Bool
isRefusal prefix result =
  case result of
    Left err -> prefix `isPrefixOf` err
    Right _ -> False

-- | Forget a successful value; keeps heterogeneous refusal batches at
-- a uniform type without weakening the refusal under test.
asUnit :: Either String a -> Either String ()
asUnit (Left err) = Left err
asUnit (Right _) = Right ()

-- | True on @Right@; the uniform success predicate for legs whose
-- error text is asserted elsewhere.
isRight :: Either String a -> Bool
isRight (Right _) = True
isRight (Left _) = False

-- ---------------------------------------------------------------------------
-- Fixtures
-- ---------------------------------------------------------------------------

-- | The canonical vector worklist: a splat, its exact duplicate, the
-- identity shuffle, and one lane-width add.
fixtureVecs :: [SimdVec]
fixtureVecs =
  [ VecSplat W32x4
  , VecSplat W32x4
  , VecShuffle identityShuffleMask
  , VecOp VAdd W32x4
  ]

-- | The canonical SIMD descriptor list: a uniform const, its exact
-- duplicate, and one lane-width add.
fixtureSimd :: [SimdInstr]
fixtureSimd =
  [ SimdConst (replicate 16 0x07)
  , SimdConst (replicate 16 0x07)
  , SimdArith I8x16Add
  ]

-- | The canonical globals: @const i32 = 7@ twice plus @var i64 =
-- 3@, so dedup drops position 1 onto position 0.
fixtureGlobals :: [GlobalDef]
fixtureGlobals =
  [ GlobalDef GConst VT_I32 (GiI32 7)
  , GlobalDef GConst VT_I32 (GiI32 7)
  , GlobalDef GVar VT_I64 (GiI64 3)
  ]

-- | The canonical dispatch: arms to types 5 (label 0), 5 (label 0
-- duplicate), and 7 (label 2, the fallthrough: trivial), with
-- fallthrough label 2.
fixtureDispatch :: CastDispatch
fixtureDispatch = CastDispatch
  { cdScrutinee = 3
  , cdArms =
      [ CastArm 5 0
      , CastArm 5 0
      , CastArm 7 2
      , CastArm 7 1
      ]
  , cdFallthrough = 2
  }

-- | The canonical uncanonical catch vector: a duplicate @catch 0 ->
-- 0@ plus a dead tail past the first @catch_all 1@.
fixtureCatches :: [CatchClause]
fixtureCatches =
  [ CatchTag 0 0
  , CatchTag 0 0
  , CatchAll 1
  , CatchTag 1 2
  ]

-- | The canonical try table over the uncanonical catch vector.
fixtureTry :: TryTable
fixtureTry = TryTable TryNoResult fixtureCatches

-- | The canonical uncanonical polls: loop ids out of order.
fixturePolls :: [PollPoint]
fixturePolls = [PollPoint 1 2048, PollPoint 0 1024]

-- | The canonical uncanonical frames: frame ids out of order with
-- unsorted live slots.
fixtureFrames :: [StackFrame]
fixtureFrames =
  [ StackFrame 1 FrCatch [3] 0x01 True
  , StackFrame 0 FrUpdate [2, 1] 0x00 True
  ]

-- | The canonical uncanonical safepoint table.
fixtureTable :: SafepointTable
fixtureTable = SafepointTable fixturePolls fixtureFrames

-- | Ambient bounds for the dispatch checks: 8 types, 3 labels, 2
-- tags.
fixtureTypeCount :: Word32
fixtureTypeCount = 8

fixtureLabelBound :: Word32
fixtureLabelBound = 3

fixtureTagCount :: Word32
fixtureTagCount = 2

-- | A same-buffer same-offset copy of length 4.
selfCopy :: CopySpec
selfCopy = CopySpec True 8 8 2 2 4

-- | A zero-length copy.
emptyCopy :: CopySpec
emptyCopy = CopySpec True 8 8 0 4 0

-- | A genuine forward copy of length 4.
liveCopy :: CopySpec
liveCopy = CopySpec True 8 8 0 4 4

-- ---------------------------------------------------------------------------
-- Regression legs (exact failing-first goldens for the new B3 helpers)
-- ---------------------------------------------------------------------------

runRegressions :: IORef Int -> IORef Int -> IO ()
runRegressions passRef failRef = do
  reportReg passRef failRef "splat-lanes"
    (splatConstLanes 0xAB == replicate 16 0xAB)
  reportReg passRef failRef "splat-recognize"
    ( isSplatConst (replicate 16 0x07) == Just 0x07
        && isSplatConst [0 .. 15] == Nothing
        && isSplatConst [1, 1, 1] == Nothing
        && isZeroLanes (replicate 16 0) == True
        && isZeroLanes (replicate 16 0x07) == False
    )
  reportReg passRef failRef "splat-chain"
    ( simplifySplatChain [VecSplat W32x4, VecSplat W32x4, VecOp VAdd W32x4]
        == [VecSplat W32x4, VecOp VAdd W32x4]
        && simplifySplatChain [VecSplat W32x4, VecSplat W64x2]
          == [VecSplat W32x4, VecSplat W64x2]
    )
  reportReg passRef failRef "copy-self"
    ( simplifyCopySelf emptyCopy == Nothing
        && simplifyCopySelf selfCopy == Nothing
        && simplifyCopySelf liveCopy == Just liveCopy
    )
  reportReg passRef failRef "vec-table"
    ( canonVecTable [VecSplat W32x4, VecSplat W32x4, VecOp VAdd W32x4]
        == ([VecSplat W32x4, VecOp VAdd W32x4], [0, 0, 1])
    )
  reportReg passRef failRef "simd-table"
    ( canonSimdTable fixtureSimd
        == ([SimdConst (replicate 16 0x07), SimdArith I8x16Add], [0, 0, 1])
        && isUniformConst (SimdConst (replicate 16 0x07)) == True
        && isZeroConst (SimdConst (replicate 16 0)) == True
        && isZeroConst (SimdConst (replicate 16 0x07)) == False
    )
  reportReg passRef failRef "global-table"
    ( canonGlobalTable fixtureGlobals
        == ( [ GlobalDef GConst VT_I32 (GiI32 7)
             , GlobalDef GVar VT_I64 (GiI64 3)
             ]
           , [0, 0, 1]
           )
    )
  reportReg passRef failRef "cast-canon"
    ( canonCastDispatch fixtureDispatch
        == CastDispatch 3 [CastArm 5 0, CastArm 7 1] 2
        && isTrivialArm (CastArm 7 2) 2 == True
        && isTrivialArm (CastArm 7 1) 2 == False
    )
  reportReg passRef failRef "try-canon"
    ( canonTryTable fixtureTry
        == TryTable TryNoResult [CatchTag 0 0, CatchAll 1]
    )
  reportReg passRef failRef "live-bitmap"
    ( encodeLiveBitmap [1, 2] == Right [0x06]
        && encodeLiveBitmap [] == Right []
        && decodeLiveBitmap [0x06] == Right [1, 2]
        && canonLiveSlots [2, 1] == Right [1, 2]
    )
  reportReg passRef failRef "safepoint-canon"
    ( canonSafepointTable fixtureTable
        == Right
          (SafepointTable
            [PollPoint 0 1024, PollPoint 1 2048]
            [ StackFrame 0 FrUpdate [1, 2] 0x00 True
            , StackFrame 1 FrCatch [3] 0x01 True
            ])
    )

-- ---------------------------------------------------------------------------
-- Positive legs (valid general inputs)
-- ---------------------------------------------------------------------------

runPositives :: IORef Int -> IORef Int -> IO ()
runPositives passRef failRef = do
  reportPos passRef failRef "vec-idempotent"
    ( simplifyVecs (simplifyVecs fixtureVecs)
        == simplifyVecs fixtureVecs
        && simplifySplatChain (simplifySplatChain fixtureVecs)
          == simplifySplatChain fixtureVecs
        && simplifyCopy (liveCopy) == Just liveCopy
        && simplifyCopySelf liveCopy == Just liveCopy
    )
  reportPos passRef failRef "vec-table-idempotent"
    (let (uniq, remap) = canonVecTable fixtureVecs
     in canonVecTable uniq == (uniq, [0 .. length uniq - 1])
          && length remap == length fixtureVecs
          && all (\idx -> idx >= 0 && idx < length uniq) remap
    )
  reportPos passRef failRef "vec-survivors-admit"
    (let (uniq, _) = canonVecTable fixtureVecs
     in all isRight (map (asUnit . checkVec) uniq)
          && all isRight (map (asUnit . checkVec) (simplifyVecs fixtureVecs))
    )
  reportPos passRef failRef "simd-table-idempotent"
    (let (uniq, remap) = canonSimdTable fixtureSimd
     in canonSimdTable uniq == (uniq, [0 .. length uniq - 1])
          && length remap == length fixtureSimd
          && all isRight (map (asUnit . checkSimd) uniq)
    )
  reportPos passRef failRef "global-table-idempotent"
    (let (uniq, remap) = canonGlobalTable fixtureGlobals
         env = GlobalEnv 4 1 []
     in canonGlobalTable uniq == (uniq, [0 .. length uniq - 1])
          && all isRight (map (checkGlobalDef env) uniq)
          && remapGlobalInit remap (GiGlobalGet 1) == Right (GiGlobalGet 0)
          && remapGlobalInit remap (GiI32 7) == Right (GiI32 7)
          && remapGlobalInit remap (GiStructNewDefault 2)
            == Right (GiStructNewDefault 2)
    )
  reportPos passRef failRef "dispatch-idempotent"
    ( canonCastDispatch (canonCastDispatch fixtureDispatch)
        == canonCastDispatch fixtureDispatch
        && canonTryTable (canonTryTable fixtureTry)
          == canonTryTable fixtureTry
        && checkTryTable fixtureTypeCount fixtureTagCount fixtureLabelBound
            (canonTryTable fixtureTry)
          == Right ()
        && checkCastDispatch fixtureTypeCount fixtureLabelBound
            (canonCastDispatch fixtureDispatch)
          == Right ()
    )
  reportPos passRef failRef "bitmap-roundtrip"
    ( decodeLiveBitmap [0x06, 0x21]
        == Right [1, 2, 8, 13]
        && (decodeLiveBitmap [0x06, 0x21] >>= encodeLiveBitmap)
          == Right [0x06, 0x21]
        && (canonLiveSlots [9, 1, 8] >>= encodeLiveBitmap)
          == Right [0x02, 0x03]
    )
  reportPos passRef failRef "safepoint-canon-idempotent"
    ( case canonSafepointTable fixtureTable of
        Left _ -> False
        Right canon ->
          canonSafepointTable canon == Right canon
            && all isRight (map (asUnit . checkStackFrame) (stFrames canon))
    )
  reportPos passRef failRef "probes-assemble"
    ( BS.length assembleArraySimdProbe > 8
        && isRight (assembleSimdProbe [FuncType [] []] [])
        && isRight
          (assembleExnProbe
            [FuncType [] [], FuncType [VT_I32] []]
            [ExnTag 0, ExnTag 1])
    )

-- ---------------------------------------------------------------------------
-- Negative legs (corrupt and out-of-contract inputs fail closed)
-- ---------------------------------------------------------------------------

-- | Assert every refusal in a batch carries the expected slice
-- prefix; any @Right@ value fails the check.
negBatch
  :: IORef Int -> IORef Int -> String -> String -> [Either String ()]
  -> IO ()
negBatch passRef failRef name prefix results =
  reportNeg passRef failRef name (all (isRefusal prefix) results)

runNegatives :: IORef Int -> IORef Int -> IO ()
runNegatives passRef failRef = do
  negBatch passRef failRef "slot-out-of-range" "rts-safepoint:"
    [ asUnit (checkLiveSlots [5000])
    , asUnit (canonLiveSlots [0, 4096])
    , asUnit (encodeLiveBitmap [maxLiveSlot + 1])
    ]
  negBatch passRef failRef "slot-duplicate" "rts-safepoint:"
    [ asUnit (checkLiveSlots [3, 3])
    , asUnit (canonLiveSlots [1, 2, 1])
    , asUnit (encodeLiveBitmap [7, 7])
    ]
  negBatch passRef failRef "bitmap-refusals" "rts-safepoint:"
    [ asUnit (decodeLiveBitmap (replicate 513 0))
    , asUnit (decodeLiveBitmap [0x06, 0x00])
    , asUnit (decodeLiveBitmap [0x00])
    ]
  negBatch passRef failRef "table-duplicates" "rts-safepoint:"
    [ asUnit
        (canonSafepointTable
          (SafepointTable [PollPoint 0 1, PollPoint 0 2] []))
    , asUnit
        (canonSafepointTable (SafepointTable [] dupFrames))
    , asUnit
        (canonSafepointTable
          (SafepointTable [] [StackFrame 0 FrUpdate [4, 4] 0x00 True]))
    ]
  negBatch passRef failRef "remap-out-of-range" "simd-tables:"
    [ asUnit (remapGlobalInit [0, 0, 1] (GiGlobalGet 9))
    , asUnit (remapGlobalInit [] (GiGlobalGet 0))
    ]
  negBatch passRef failRef "array-shape-refusals" "array-simd:"
    [ asUnit (checkVec (VecShuffle (replicate 16 32)))
    , asUnit (checkVec (VecShuffle [0 .. 14]))
    , asUnit (checkVec (VecLoad 5 0))
    ]

-- | One duplicate frame fixture: frame 0 twice with one live slot.
dupFrames :: [StackFrame]
dupFrames =
  [ StackFrame 0 FrUpdate [1] 0x00 True
  , StackFrame 0 FrUpdate [1] 0x00 True
  ]

-- ---------------------------------------------------------------------------
-- External validators
-- ---------------------------------------------------------------------------

-- | Resolve one validator binary: @PATH@ first, then the Nix store
-- (entries shaped @<hash>-<tool>-<version>@ with the binary under
-- @bin/@).  Returns 'Nothing' off a Nix machine without the tool.
resolveValidator :: String -> IO (Maybe FilePath)
resolveValidator tool = do
  found <- findExecutable tool
  case found of
    Just path -> pure (Just path)
    Nothing -> searchNixStore tool

-- | Scan @/nix/store@ for one validator binary, tolerating machines
-- without a store.
searchNixStore :: String -> IO (Maybe FilePath)
searchNixStore tool = do
  entries <- try (listDirectory "/nix/store") :: IO (Either SomeException [FilePath])
  case entries of
    Left _ -> pure Nothing
    Right names -> firstExisting (sort names)
  where
    firstExisting :: [FilePath] -> IO (Maybe FilePath)
    firstExisting [] = pure Nothing
    firstExisting (entry : rest) = do
      let cand = "/nix/store" </> entry </> "bin" </> tool
      if ("-" ++ tool ++ "-") `isInfixOf` entry
        then do
          exists <- doesFileExist cand
          if exists then pure (Just cand) else firstExisting rest
        else firstExisting rest

-- | Run one external validator over one probe file: @PASS@ on exit 0,
-- @FAIL@ (counted) otherwise.
runExternal :: IORef Int -> FilePath -> [String] -> String -> IO ()
runExternal failRef exe args tag = do
  outcome <-
    try (readProcessWithExitCode exe args "")
      :: IO (Either SomeException (ExitCode, String, String))
  case outcome of
    Left _ -> do
      modifyIORef' failRef (1 +)
      putStrLn ("INFO external/" ++ tag ++ ": FAIL (could not execute)")
    Right (code, _, err) ->
      case code of
        ExitSuccess -> putStrLn ("INFO external/" ++ tag ++ ": PASS")
        _ -> do
          modifyIORef' failRef (1 +)
          putStrLn ("INFO external/" ++ tag ++ ": FAIL " ++ take 160 err)

-- | Validate the Tier-7 probe modules with every available
-- independent validator.
runExternalProbes :: IORef Int -> IORef Int -> IO ()
runExternalProbes posRef failRef = do
  tmpDir <- getTemporaryDirectory
  let probeDir = tmpDir </> "mb-wasmgc-tier7-b3"
  createDirectoryIfMissing True probeDir
  let arrayPath = probeDir </> "array-simd-probe.wasm"
      simdPath = probeDir </> "simd-probe.wasm"
      exnPath = probeDir </> "exn-probe.wasm"
      arrayCwasm = probeDir </> "array-simd-probe.cwasm"
      simdCwasm = probeDir </> "simd-probe.cwasm"
      exnCwasm = probeDir </> "exn-probe.cwasm"
  BS.writeFile arrayPath assembleArraySimdProbe
  reportPos posRef failRef "array-probe-assemble"
    (BS.take 4 assembleArraySimdProbe == BS.pack [0x00, 0x61, 0x73, 0x6D])
  case assembleSimdProbe [FuncType [] []] [] of
    Left _ -> reportPos posRef failRef "simd-probe-assemble" False
    Right bytes -> do
      BS.writeFile simdPath bytes
      reportPos posRef failRef "simd-probe-assemble" True
  case assembleExnProbe [FuncType [] [], FuncType [VT_I32] []]
         [ExnTag 0, ExnTag 1] of
    Left _ -> reportPos posRef failRef "exn-probe-assemble" False
    Right bytes -> do
      BS.writeFile exnPath bytes
      reportPos posRef failRef "exn-probe-assemble" True
  wasmTools <- resolveValidator "wasm-tools"
  case wasmTools of
    Nothing ->
      putStrLn "INFO external/wasm-tools: SKIP (not on PATH or Nix store)"
    Just exe -> do
      runExternal failRef exe ["validate", arrayPath]
        "wasm-tools-validate/array-simd-probe"
      runExternal failRef exe ["validate", simdPath]
        "wasm-tools-validate/simd-probe"
      runExternal failRef exe ["validate", exnPath]
        "wasm-tools-validate/exn-probe"
  wasmtime <- resolveValidator "wasmtime"
  case wasmtime of
    Nothing ->
      putStrLn "INFO external/wasmtime: SKIP (not on PATH or Nix store)"
    Just exe -> do
      runExternal failRef exe ["compile", arrayPath, "-o", arrayCwasm]
        "wasmtime-compile/array-simd-probe"
      runExternal failRef exe ["compile", simdPath, "-o", simdCwasm]
        "wasmtime-compile/simd-probe"
      runExternal failRef exe ["compile", exnPath, "-o", exnCwasm]
        "wasmtime-compile/exn-probe"

-- ---------------------------------------------------------------------------
-- Main
-- ---------------------------------------------------------------------------

-- | Run the full triad and exit nonzero on any failure.
main :: IO ()
main = do
  regRef <- newIORef (0 :: Int)
  posRef <- newIORef (0 :: Int)
  negRef <- newIORef (0 :: Int)
  failRef <- newIORef (0 :: Int)
  runRegressions regRef failRef
  runPositives posRef failRef
  runNegatives negRef failRef
  runExternalProbes posRef failRef
  reg <- readIORef regRef
  pos <- readIORef posRef
  neg <- readIORef negRef
  failures <- readIORef failRef
  putStrLn
    ("Pass: mb-wasmgc-tier7-b3 -- regressions="
      ++ show reg
      ++ " positives="
      ++ show pos
      ++ " negatives="
      ++ show neg)
  if failures == 0 then exitSuccess else exitFailure
