-- SPDX-License-Identifier: Apache-2.0
-- | Batch B3 (Class M) retained-author acceptance check for the
-- @mb-wasmgc-tier5-b3@ (@mstg-multibackend@) slice.
--
-- Drives ONLY the four owned B3 optimisation helpers plus the
-- previously-pinned probe emitters -- no live runtimes and no
-- hand-coded benchmark kernels (INV-TEST-004 scope discipline) -- and
-- asserts the INV-QUAL-007 @+@ \/ @-@ \/ regression triad in one
-- @exit 0 on 0 failures@ binary:
--
-- * regression (exact failing-first goldens): the canonical section
--   frame plan (misordered frames with an empty payload plan to the
--   exact canonical order, custom section trailing), the no-op cast
--   elimination census (@(0,1),(1,1),(2,2),(0,2)@ keeps @(0,1),(0,2)@
--   with census @(2,2)@), the SIMD peephole (identity shuffle drops,
--   blend shuffle stays, zero-length copy eliminates), the catch
--   coalescing golden (duplicates drop, the tail past the first
--   catch-all drops), and the pinned heap-probe emission length
--   (@243@ bytes: the 'planSections' rewiring is byte-identical);
-- * positive (@+@): array\/vector stream round-trips, kept cast edges
--   re-admitting under 'checkBrOnCastEdge', coalesced catches
--   re-admitting under 'checkTryTable', tag\/throw\/try_table\/br_on_cast
--   round-trips, @i31ref@ boundary round-trips, idempotence of all
--   four helpers, determinism of the rewired writer, and the external
--   validators (@wasmtime compile@, @wasm-tools validate@, @wasmtime
--   run --invoke f == 44@) over the array\/SIMD and exception probes
--   when present on @PATH@ (or the Nix store), @SKIP@ otherwise;
-- * negative (@-@): truncated\/bad-sub-opcode array streams,
--   out-of-range shuffle lanes and memarg alignment, negative and
--   overrunning copy bounds, element-width mismatches, unguarded
--   dereferences, raw references into scalar stores, invalid
--   @br_on_cast@ flags, bad catch kinds\/tags\/labels, @throw@ tag
--   indices past the tag count, corrupted tag sections, cast
--   subtyping violations, @i31ref@ overflow, and out-of-range
--   @i32.const@ literals all fail closed with the owning slice
--   prefix and zero crashes.
--
-- The heap probe is validated structurally only: its @stgDispatch@
-- block carries a pre-existing block-result mismatch the external
-- validators refuse (out of scope for this slice, reported as
-- @SKIP@ with the reason, never counted).
module Main (main) where

import Control.Exception (SomeException, try)
import Control.Monad (unless)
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
import WasmGcAst
  ( FuncType (..)
  , Instr (..)
  , ValType (..)
  , WasmFunc (..)
  , WasmModule (..)
  , flattenTypes
  )
import WasmGcBinaryWriter
import WasmGcExnDispatch
import WasmGcHeapLowering
import WasmGcVerifier (verifyWasmGcBytes, verifyWasmModule)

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

-- ---------------------------------------------------------------------------
-- Fixtures
-- ---------------------------------------------------------------------------

-- | The pinned heap-probe emission length: the 'planSections'
-- rewiring of 'writeWasm' must stay byte-identical.
goldenHeapProbeLen :: Int
goldenHeapProbeLen = 243

-- | The canonical seven-op array fixture: one of each array
-- instruction against the packed-@i8@ fixture type.
fixtureArrays :: [ArrayOp]
fixtureArrays =
  [ ArrNewDefault 1
  , ArrGet 1
  , ArrGetS 1
  , ArrGetU 1
  , ArrSet 1
  , ArrLen
  , ArrCopy 1 1
  ]

-- | The canonical vector fixture: arithmetic plus splat on all three
-- lane widths, one even\/odd blend shuffle, and one aligned @v128@
-- memory round-trip pair.
fixtureVecs :: [SimdVec]
fixtureVecs =
  [ VecOp VAdd W32x4
  , VecOp VSub W32x4
  , VecOp VMul W32x4
  , VecOp VAdd W64x2
  , VecOp VSub W64x2
  , VecOp VMul W64x2
  , VecOp VAdd WF64x2
  , VecOp VSub WF64x2
  , VecOp VMul WF64x2
  , VecSplat W32x4
  , VecSplat W64x2
  , VecSplat WF64x2
  , VecShuffle [0, 16, 1, 17, 2, 18, 3, 19, 4, 20, 5, 21, 6, 22, 7, 23]
  , VecLoad 2 0
  , VecStore 2 0
  ]

-- | The canonical no-op cast worklist: two live narrowing edges plus
-- two reflexive no-ops.
fixtureEdges :: [(Word32, Word32)]
fixtureEdges = [(0, 1), (1, 1), (2, 2), (0, 2)]

-- | The canonical catch fixture: a duplicate plus an unreachable tail
-- past the first catch-all.
fixtureCatches :: [CatchClause]
fixtureCatches = [CatchTag 0 0, CatchTag 0 0, CatchAll 1, CatchTag 1 2]

-- ---------------------------------------------------------------------------
-- Regression legs (exact failing-first goldens)
-- ---------------------------------------------------------------------------

runRegressions :: IORef Int -> IORef Int -> IO ()
runRegressions passRef failRef = do
  reportReg passRef failRef "sections-plan"
    (planSections [(10, [1]), (1, [2]), (7, []), (0, [3]), (3, [4])]
      == [(1, [2]), (3, [4]), (10, [1]), (0, [3])])
  reportReg passRef failRef "sections-canonical"
    (isCanonicalOrder [(1, [9]), (3, [9]), (0, [9])]
      && not (isCanonicalOrder [(3, [9]), (1, [9])])
      && not (isCanonicalOrder [(1, [9]), (7, [])]))
  reportReg passRef failRef "sections-idempotent"
    (planSections (planSections [(0, [1]), (5, []), (2, [3]), (2, [4])])
      == planSections [(0, [1]), (5, []), (2, [3]), (2, [4])])
  reportReg passRef failRef "casts-eliminate"
    (eliminateNoopCastEdges fixtureEdges == [(0, 1), (0, 2)])
  reportReg passRef failRef "casts-census"
    (censusNoopCastEdges fixtureEdges == (2, 2))
  reportReg passRef failRef "casts-noop-predicate"
    (isNoopCastEdge 1 1 && not (isNoopCastEdge 0 1))
  reportReg passRef failRef "vecs-simplify"
    (simplifyVecs [VecOp VAdd W32x4, VecShuffle identityShuffleMask, VecLoad 2 0]
      == [VecOp VAdd W32x4, VecLoad 2 0])
  reportReg passRef failRef "vecs-identity-predicate"
    (isIdentityShuffle identityShuffleMask
      && not (isIdentityShuffle [0, 16, 1, 17, 2, 18, 3, 19, 4, 20, 5, 21, 6, 22, 7, 23]))
  reportReg passRef failRef "copy-eliminate"
    (simplifyCopy (CopySpec True 4 4 0 0 0) == Nothing
      && simplifyCopy (CopySpec True 4 4 0 2 2)
        == Just (CopySpec True 4 4 0 2 2))
  reportReg passRef failRef "catches-coalesce"
    (coalesceCatches fixtureCatches == [CatchTag 0 0, CatchAll 1])
  case emitProbeBytes probeHeapModule of
    Left _ ->
      reportReg passRef failRef "writer-identity" False
    Right (bytes, _) -> do
      reportReg passRef failRef "writer-identity"
        (BS.length bytes == goldenHeapProbeLen
          && writeWasm probeHeapModule == writeWasm probeHeapModule)
      reportReg passRef failRef "writer-structural"
        (isRight (verifyWasmModule probeHeapModule)
          && isRight (verifyWasmGcBytes (writeWasm probeHeapModule)))

-- | True on @Right@; the uniform success predicate for legs whose
-- error text is asserted elsewhere.
isRight :: Either String a -> Bool
isRight (Right _) = True
isRight (Left _) = False

-- ---------------------------------------------------------------------------
-- Positive legs (valid general and boundary inputs)
-- ---------------------------------------------------------------------------

runPositives :: IORef Int -> IORef Int -> IO ()
runPositives passRef failRef = do
  reportPos passRef failRef "array-roundtrip"
    (decodeArrayOpAll (BS.pack (concatMap encodeArrayOp fixtureArrays))
      == Right fixtureArrays)
  reportPos passRef failRef "vec-roundtrip"
    (decodeVecAll (BS.pack (concatMap encodeVec fixtureVecs))
      == Right fixtureVecs)
  reportPos passRef failRef "casts-readmit"
    (all isRight
      [ checkBrOnCastEdge flat src tgt
      | (src, tgt) <- eliminateNoopCastEdges fixtureEdges
      ])
  reportPos passRef failRef "casts-subset"
    (all (`elem` fixtureEdges) (eliminateNoopCastEdges fixtureEdges))
  reportPos passRef failRef "casts-idempotent"
    (eliminateNoopCastEdges (eliminateNoopCastEdges fixtureEdges)
      == eliminateNoopCastEdges fixtureEdges)
  reportPos passRef failRef "vecs-idempotent"
    (simplifyVecs (simplifyVecs fixtureVecs) == simplifyVecs fixtureVecs)
  reportPos passRef failRef "vecs-blend-kept"
    (VecShuffle [0, 16, 1, 17, 2, 18, 3, 19, 4, 20, 5, 21, 6, 22, 7, 23]
      `elem` simplifyVecs fixtureVecs)
  reportPos passRef failRef "catches-readmit"
    (isRight
      (checkTryTable 8 2 4
        (TryTable TryNoResult (coalesceCatches fixtureCatches))))
  reportPos passRef failRef "catches-idempotent"
    (coalesceCatches (coalesceCatches fixtureCatches)
      == coalesceCatches fixtureCatches)
  reportPos passRef failRef "catches-subset"
    (all (`elem` fixtureCatches) (coalesceCatches fixtureCatches))
  reportPos passRef failRef "primop-table"
    (isRight checkPrimopTable)
  reportPos passRef failRef "tag-roundtrip"
    (decodeTagSection 2 (encodeTagSection [ExnTag 0, ExnTag 1])
      == Right [ExnTag 0, ExnTag 1])
  reportPos passRef failRef "throw-roundtrip"
    (case decodeThrowAt 2 (BS.pack (encodeThrow 1)) 0 of
      Right (tag, _) -> tag == 1
      Left _ -> False)
  reportPos passRef failRef "trytable-roundtrip"
    (case decodeTryTableAt 8 2 4
            (BS.pack (encodeTryTable (TryTable TryNoResult [CatchTag 0 0, CatchAll 1]))) 0 of
      Right (tt, _) -> tt == TryTable TryNoResult [CatchTag 0 0, CatchAll 1]
      Left _ -> False)
  reportPos passRef failRef "broncast-roundtrip"
    (case decodeBrOnCastAt 4 2
            (BS.pack (encodeBrOnCast 0 (ExnRef True (EH_Var 0)) (ExnRef True (EH_Var 1)))) 0 of
      Right (label, _, _, isFail, _) -> label == 0 && not isFail
      Left _ -> False)
  reportPos passRef failRef "i31-roundtrip"
    (case boxI31 (i31UpperBound - 1) of
      Right w -> unboxI31 w == i31UpperBound - 1
      Left _ -> False)
  where
    flat = flattenTypes [closureRecGroup]

-- ---------------------------------------------------------------------------
-- Negative legs (corrupt and out-of-contract inputs fail closed)
-- ---------------------------------------------------------------------------

-- | A module carrying one out-of-range @i32.const@ literal, which the
-- checked writer must refuse instead of wrapping.
badConstModule :: WasmModule
badConstModule =
  WasmModule
    { wmTypes = [closureRecGroup]
    , wmImports = []
    , wmFuncs = [WasmFunc 4 [] [I_I32Const (2 ^ (40 :: Int))] "bad"]
    , wmGlobals = []
    , wmExports = []
    , wmStart = Nothing
    , wmElems = []
    , wmMems = []
    , wmTags = []
    }

runNegatives :: IORef Int -> IORef Int -> IO ()
runNegatives passRef failRef = do
  reportNeg passRef failRef "array-truncated"
    (isRefusal "array-simd:" (asUnit (decodeArrayOpAll (BS.pack [0xFB]))))
  reportNeg passRef failRef "array-badsub"
    (isRefusal "array-simd:"
      (asUnit (decodeArrayOpAll (BS.pack [0xFB, 0x7F]))))
  reportNeg passRef failRef "vec-badlane"
    (isRefusal "array-simd:"
      (asUnit (decodeVecAll (BS.pack (encodeVec (VecShuffle (replicate 16 32)))))))
  reportNeg passRef failRef "vec-badalign"
    (isRefusal "array-simd:"
      (asUnit (decodeVecAll (BS.pack [0xFD, 0x0B, 0x05, 0x00]))))
  reportNeg passRef failRef "copy-negative"
    (isRefusal "array-simd:"
      (asUnit (checkArrayCopyBounds (CopySpec True 4 4 0 0 (-1)))))
  reportNeg passRef failRef "copy-overrun"
    (isRefusal "array-simd:"
      (asUnit (checkArrayCopyBounds (CopySpec True 4 4 3 0 2))))
  reportNeg passRef failRef "copy-width"
    (isRefusal "array-simd:" (asUnit (checkCopyWidths ArrW8 ArrW64)))
  reportNeg passRef failRef "access-unguarded"
    (isRefusal "array-simd:"
      (asUnit (checkArrayAccess Unguarded (ArrGet 0))))
  reportNeg passRef failRef "store-leak"
    (isRefusal "array-simd:" (asUnit (checkStoreVal ArrW8 ValRef)))
  reportNeg passRef failRef "brcast-flags"
    (isRefusal "exn-dispatch:"
      (asUnit
        (decodeBrOnCastAt 4 4 (BS.pack [0xFB, 0x18, 0xFF, 0x00, 0x6E, 0x6E]) 0)))
  reportNeg passRef failRef "catch-kind"
    (isRefusal "exn-dispatch:"
      (asUnit (decodeCatchClauseAt 2 4 (BS.pack [0x07, 0x00, 0x00]) 0)))
  reportNeg passRef failRef "throw-tag"
    (isRefusal "exn-dispatch:"
      (asUnit (decodeThrowAt 2 (BS.pack [0x08, 0x05]) 0)))
  reportNeg passRef failRef "trytable-label"
    (isRefusal "exn-dispatch:"
      (asUnit
        (checkTryTable 8 2 1 (TryTable TryNoResult [CatchAll 5]))))
  reportNeg passRef failRef "tag-attr"
    (isRefusal "exn-dispatch:"
      (asUnit (decodeTagSection 2 (BS.pack [13, 3, 1, 0x01, 0]))))
  reportNeg passRef failRef "cast-violation"
    (isRefusal "heap-lowering:"
      (asUnit (checkBrOnCastEdge (flattenTypes [closureRecGroup]) 1 0)))
  reportNeg passRef failRef "i31-overflow"
    (isRefusal "heap-lowering:" (asUnit (boxI31 i31UpperBound)))
  reportNeg passRef failRef "writer-const"
    (isRefusal "writer:" (asUnit (writeWasmEither badConstModule)))

-- ---------------------------------------------------------------------------
-- External validators (independent oracles, INV-QUAL-002)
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

-- | Differential execution: @wasmtime run --invoke f@ over the
-- array\/SIMD probe must print the pinned oracle value 'probeExpected'
-- (@44@).  Absence of @wasmtime@ reports @SKIP@, never a pass.
runExecProbe :: IORef Int -> FilePath -> FilePath -> IO ()
runExecProbe failRef wasmtime probePath = do
  outcome <-
    try (readProcessWithExitCode wasmtime ["run", "--invoke", probeFuncName, probePath] "")
      :: IO (Either SomeException (ExitCode, String, String))
  case outcome of
    Left _ -> do
      modifyIORef' failRef (1 +)
      putStrLn "INFO exec/array-simd-probe: FAIL (could not execute)"
    Right (code, out, err) ->
      if code == ExitSuccess && show probeExpected `elem` lines out
        then
          putStrLn
            ("INFO exec/array-simd-probe: PASS result=" ++ show probeExpected)
        else do
          modifyIORef' failRef (1 +)
          putStrLn ("INFO exec/array-simd-probe: FAIL " ++ take 160 (out ++ err))

-- | Validate the B3 probe modules with every available independent
-- validator.  The heap probe is structurally verified only (See the
-- module header): both external validators refuse its pre-existing
-- @stgDispatch@ block shape, so it reports @SKIP@ with the reason.
runExternalProbes :: IORef Int -> IORef Int -> IO ()
runExternalProbes posRef failRef = do
  tmpDir <- getTemporaryDirectory
  let probeDir = tmpDir </> "mb-wasmgc-tier5-b3"
  createDirectoryIfMissing True probeDir
  let simdPath = probeDir </> "array-simd-probe.wasm"
      exnPath = probeDir </> "exn-probe.wasm"
      simdCwasm = probeDir </> "array-simd-probe.cwasm"
      exnCwasm = probeDir </> "exn-probe.cwasm"
  BS.writeFile simdPath assembleArraySimdProbe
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
      runExternal failRef exe ["validate", simdPath]
        "wasm-tools-validate/array-simd-probe"
      runExternal failRef exe ["validate", exnPath]
        "wasm-tools-validate/exn-probe"
  wasmtime <- resolveValidator "wasmtime"
  case wasmtime of
    Nothing ->
      putStrLn "INFO external/wasmtime: SKIP (not on PATH or Nix store)"
    Just exe -> do
      runExternal failRef exe ["compile", simdPath, "-o", simdCwasm]
        "wasmtime-compile/array-simd-probe"
      runExternal failRef exe ["compile", exnPath, "-o", exnCwasm]
        "wasmtime-compile/exn-probe"
      runExecProbe failRef exe simdPath
  putStrLn
    "INFO external/heap-probe: SKIP (pre-existing stgDispatch block-result mismatch refused by both validators; out of scope)"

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
    ("Pass: mb-wasmgc-tier5-b3 -- regressions="
      ++ show reg
      ++ " positives="
      ++ show pos
      ++ " negatives="
      ++ show neg)
  unless (failures == 0) exitFailure
  exitSuccess
