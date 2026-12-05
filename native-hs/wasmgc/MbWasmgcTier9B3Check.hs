-- SPDX-License-Identifier: Apache-2.0
-- | Batch B3 (Class M) retained-author acceptance check for the
-- @mb-wasmgc-tier9-b3@ (@mstg-multibackend@) slice.
--
-- Drives ONLY the five new Tier-9 B3 heap folds, the fused B9 writer
-- driver, and the B9 end-to-end pipeline helpers plus the
-- previously-pinned probe emitters -- no live runtimes and no
-- hand-coded benchmark kernels (INV-TEST-004 scope discipline) -- and
-- asserts the INV-QUAL-007 @+@ \/ @-@ \/ regression triad in one
-- @exit 0 on 0 failures@ binary:
--
-- * regression (exact failing-first goldens): the empty-block
--   elimination golden, the unanimous branch-table golden, the
--   tee\/drop golden, the pure const\/drop golden, the provably-dead
--   struct-load golden, the trailing-dead-local golden, the fused
--   driver byte-identity golden, the compact-emission byte-identity
--   golden, and the dead-weight shrinkage golden;
-- * positive (@+@): every B9 fold is idempotent, the B9 pass is a
--   no-op on the clean probe, the B9-folded probe verifies at AST and
--   byte level, B9 and stock compilations agree on every canonical
--   program, stock and B9 simulations agree on every canonical
--   program, the fused driver agrees with the reference driver on
--   every canonical module, B9 artifacts link, and all probe binaries
--   assemble;
-- * negative (@-@): out-of-range integer literals (directly and
--   through the B9 pass), out-of-range dedup-remap indices, unknown B9
--   entry closures, truncated LEB payloads, and overflowing U32
--   payloads all fail closed with the owning slice prefix and zero
--   crashes;
-- * external validators (@wasm-tools validate@, @wasmtime compile@)
--   run over the five canonical B9 end-to-end binaries when present
--   on @PATH@ or the Nix store and report @SKIP@ otherwise.
module Main (main) where

import Control.Exception (SomeException, try)
import Data.IORef (IORef, modifyIORef', newIORef, readIORef)
import Data.List (find, isInfixOf, isPrefixOf, sort)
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

import MstgAst
  ( MstgIdent (..)
  , wasmGcProfile
  )
import MstgToWasmGc (compileModule)
import WasmGcAst
  ( BlockType (..)
  , CompositeType (..)
  , FieldType (..)
  , HeapType (..)
  , Instr (..)
  , RefType (..)
  , StorageType (..)
  , SubType (..)
  , ValType (..)
  , WasmFunc (..)
  , WasmModule (..)
  , WasmModuleSummary (..)
  , flattenTypes
  )
import WasmGcBinaryWriter
  ( encodeBodyAppend
  , encodeBodyAppendB9
  , encInstrAppendB9
  , remapFuncTypeIdx
  , writeWasm
  , writeWasmCompactB9
  , writeWasmEither
  )
import WasmGcHeapLowering
  ( dropEmptyBlocksB9
  , emitProbeBytes
  , foldBrTableB9
  , foldConstDropB9
  , foldDeadStructGetB9
  , foldTeeDropB9
  , optWasmBodyB9
  , optWasmModuleB3
  , optWasmModuleB9
  , probeHeapModule
  , trimDeadTailLocalsB9
  )
import WasmGcPipeline
  ( E2eArtifact (..)
  , canonicalE2eNames
  , compileE2eProgram
  , compileE2eProgramB9
  , linkE2eBinary
  , verifyLinkedBinary
  )
import WasmGcPrograms (WasmProgram (..), canonicalPrograms)
import WasmGcSimOracle (SimOutcome (..), runWasmModule)
import WasmGcVerifier (verifyWasmGcBytes, verifyWasmModule)
import qualified WasmGcLeb128 as L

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

-- | A body carrying every B9 shape at once: an empty block, a
-- unanimous branch table, a tee\/drop pair, orphaned constant
-- producers, and -- once B3 runs first -- nothing left behind.
fixtureDeadB9 :: [Instr]
fixtureDeadB9 =
  [ I_Block BT_Empty []
  , I_BrTable [4, 4] 4
  , I_LocalTee 2
  , I_Drop
  , I_I32Const 3
  , I_Drop
  ]

-- | The folded form of 'fixtureDeadB9'.
fixtureDeadB9Folded :: [Instr]
fixtureDeadB9Folded = [I_Br 4, I_LocalSet 2]

-- | The canonical probe with B9 dead weight injected at the head of
-- every function body: the B9 folds must strip exactly the injected
-- prefix and no more.
injectedB9 :: WasmModule
injectedB9 = probeHeapModule {wmFuncs = map injectHead (wmFuncs probeHeapModule)}
  where
    injectHead :: WasmFunc -> WasmFunc
    injectHead func = func {wfBody = deadPrefix ++ wfBody func}
    deadPrefix :: [Instr]
    deadPrefix =
      [ I_Nop
      , I_LocalGet 0
      , I_Drop
      , I_Block BT_Empty []
      , I_I32Const 9
      , I_Drop
      ]

-- | The canonical probe with an out-of-range @i64.const@ in every
-- function body: both checked emitters must refuse it, including
-- through the B9 pass.
oobProbe :: WasmModule
oobProbe = probeHeapModule {wmFuncs = map oobHead (wmFuncs probeHeapModule)}
  where
    oobHead :: WasmFunc -> WasmFunc
    oobHead func =
      func {wfBody = I_I64Const (2 ^ (63 :: Int)) : wfBody func}

-- | An entry identity naming no top-level closure.
bogusEntry :: MstgIdent
bogusEntry = MstgIdent Nothing Nothing "v" "no-such-b9-closure" Nothing (Just 424242)

-- | A single two-field struct descriptor for the dead-load golden:
-- field 0 is a tag word, field 1 a non-nullable reference payload.
b9Flat :: [SubType]
b9Flat =
  [ SubType
      True
      []
      (CT_Struct
        [ FieldType False (ST_Val VT_I32)
        , FieldType False (ST_Val (VT_Ref (RefType False HT_Any)))
        ])
  ]

-- | A resolver claiming every local holds a non-nullable reference.
b9EnvNN :: Word32 -> Maybe ValType
b9EnvNN _ = Just (VT_Ref (RefType False HT_Any))

-- | A resolver claiming every local holds a nullable reference.
b9EnvN :: Word32 -> Maybe ValType
b9EnvN _ = Just (VT_Ref (RefType True HT_Any))

-- ---------------------------------------------------------------------------
-- Regression legs (exact failing-first goldens for the new B9 helpers)
-- ---------------------------------------------------------------------------

runRegressions :: IORef Int -> IORef Int -> IO ()
runRegressions passRef failRef = do
  reportReg passRef failRef "b9-empty-blocks"
    ( dropEmptyBlocksB9 [I_Block BT_Empty [], I_I32Const 1, I_Loop BT_Empty []]
        == [I_I32Const 1]
        && dropEmptyBlocksB9 [I_Block (BT_Val VT_I32) [I_Block BT_Empty []]]
          == [I_Block (BT_Val VT_I32) []]
        && dropEmptyBlocksB9 [I_Loop (BT_Val VT_I32) [I_Loop BT_Empty []]]
          == [I_Loop (BT_Val VT_I32) []]
        && dropEmptyBlocksB9 [I_Br 0] == [I_Br 0]
        && (let once = dropEmptyBlocksB9 [I_Block BT_Empty [I_Block BT_Empty []]]
            in once == [] && dropEmptyBlocksB9 once == once)
    )
  reportReg passRef failRef "b9-brtable"
    ( foldBrTableB9 [I_BrTable [] 3, I_I32Const 1] == [I_Br 3, I_I32Const 1]
        && foldBrTableB9 [I_BrTable [2, 2] 2] == [I_Br 2]
        && foldBrTableB9 [I_BrTable [1, 2] 2] == [I_BrTable [1, 2] 2]
        && foldBrTableB9 [I_Block BT_Empty [I_BrTable [] 0]]
          == [I_Block BT_Empty [I_Br 0]]
    )
  reportReg passRef failRef "b9-tee-drop"
    ( foldTeeDropB9 [I_LocalTee 5, I_Drop, I_I32Const 1]
        == [I_LocalSet 5, I_I32Const 1]
        && foldTeeDropB9 [I_LocalTee 5, I_I32Const 1]
          == [I_LocalTee 5, I_I32Const 1]
        && foldTeeDropB9 [I_Block BT_Empty [I_LocalTee 1, I_Drop]]
          == [I_Block BT_Empty [I_LocalSet 1]]
    )
  reportReg passRef failRef "b9-const-drop"
    ( foldConstDropB9 [I_I32Const 7, I_Drop, I_I64Const 8, I_Drop, I_F64Const 1.5, I_Drop]
        == []
        && foldConstDropB9 [I_I32Const 7] == [I_I32Const 7]
        && foldConstDropB9 [I_Block BT_Empty [I_I64Const 8, I_Drop]]
          == [I_Block BT_Empty []]
    )
  reportReg passRef failRef "b9-structget-drop"
    ( foldDeadStructGetB9 b9EnvNN b9Flat [I_LocalGet 0, I_StructGet 0 1, I_Drop, I_I32Const 1]
        == [I_I32Const 1]
        && foldDeadStructGetB9 b9EnvNN b9Flat [I_LocalGet 0, I_StructGetS 0 0, I_Drop]
          == []
        && foldDeadStructGetB9 b9EnvNN b9Flat [I_LocalGet 0, I_StructGetU 0 1, I_Drop]
          == []
        && foldDeadStructGetB9 b9EnvNN b9Flat [I_LocalGet 0, I_StructGet 0 7, I_Drop]
          == [I_LocalGet 0, I_StructGet 0 7, I_Drop]
        && foldDeadStructGetB9 b9EnvN b9Flat [I_LocalGet 0, I_StructGet 0 1, I_Drop]
          == [I_LocalGet 0, I_StructGet 0 1, I_Drop]
        && foldDeadStructGetB9 (const Nothing) b9Flat [I_LocalGet 0, I_StructGet 0 1, I_Drop]
          == [I_LocalGet 0, I_StructGet 0 1, I_Drop]
    )
  reportReg passRef failRef "b9-trim-locals"
    ( trimDeadTailLocalsB9 [] [I_LocalGet 0] [VT_I32, VT_I64] == [VT_I32]
        && trimDeadTailLocalsB9 [] [I_I32Const 1] [VT_I32] == []
        && trimDeadTailLocalsB9 [VT_I32] [I_LocalGet 0] [VT_I64] == []
        && trimDeadTailLocalsB9 [] [I_LocalGet 1] [VT_I32, VT_I64]
          == [VT_I32, VT_I64]
        && trimDeadTailLocalsB9 [] [] [VT_I32] == []
    )
  reportReg passRef failRef "b9-fused-bytes"
    ( encodeBodyAppendB9 [I_Nop, I_I32Const 1, I_Drop, I_LocalGet 0] []
        == encodeBodyAppend [I_Nop, I_I32Const 1, I_Drop, I_LocalGet 0] []
        && encodeBodyAppendB9 [I_I32Const 1] [0x0B] == [0x41, 0x01, 0x0B]
        && encInstrAppendB9 I_Nop [] == [0x01]
        && encInstrAppendB9 (I_I32Const 300) [] == [0x41, 0xAC, 0x02]
        && encInstrAppendB9 (I_Block BT_Empty [I_Nop]) [] == [0x02, 0x40, 0x01, 0x0B]
    )
  reportReg passRef failRef "b9-compact-agrees"
    ( writeWasmCompactB9 probeHeapModule == writeWasmEither probeHeapModule
        && writeWasmCompactB9 probeHeapModule == Right (writeWasm probeHeapModule)
    )
  reportReg passRef failRef "b9-shrinks-dead-weight"
    ( writeWasmCompactB9 (optWasmModuleB9 injectedB9)
        == writeWasmEither probeHeapModule
        && BS.length (writeWasm injectedB9)
          > BS.length (writeWasm probeHeapModule)
    )

-- ---------------------------------------------------------------------------
-- Positive legs (valid general inputs)
-- ---------------------------------------------------------------------------

runPositives :: IORef Int -> IORef Int -> IO ()
runPositives passRef failRef = do
  reportPos passRef failRef "b9-idempotent"
    ( let flat9 = flattenTypes (wmTypes probeHeapModule)
      in optWasmBodyB9 noEnv flat9 (optWasmBodyB9 noEnv flat9 fixtureDeadB9)
          == optWasmBodyB9 noEnv flat9 fixtureDeadB9
          && optWasmBodyB9 noEnv flat9 fixtureDeadB9 == fixtureDeadB9Folded
          && optWasmModuleB9 (optWasmModuleB9 injectedB9)
            == optWasmModuleB9 injectedB9
          && optWasmModuleB9 (optWasmModuleB9 probeHeapModule)
            == optWasmModuleB9 probeHeapModule
    )
  reportPos passRef failRef "b9-noop-on-clean"
    ( writeWasmCompactB9 (optWasmModuleB9 probeHeapModule)
        == writeWasmEither probeHeapModule
        && optWasmModuleB9 probeHeapModule
          == optWasmModuleB3 probeHeapModule
    )
  reportPos passRef failRef "b9-probe-verifies"
    ( isRight (asUnit (verifyWasmModule (optWasmModuleB9 probeHeapModule)))
        && (case writeWasmCompactB9 (optWasmModuleB9 probeHeapModule) of
              Left _ -> False
              Right bytes -> isRight (asUnit (verifyWasmGcBytes bytes)))
        && isRight (asUnit (emitProbeBytes probeHeapModule))
    )
  reportPos passRef failRef "b9-compile-agrees"
    ( all
        (\prog ->
          case compileModule wasmGcProfile (wpModule prog) (wpEntry prog) of
            Right stock ->
              case ( verifyWasmModule stock
                   , verifyWasmModule (optWasmModuleB9 stock)) of
                (Right sumStock, Right sumB9) ->
                  sumTypeCount sumStock == sumTypeCount sumB9
                    && sumFuncCount sumStock == sumFuncCount sumB9
                _ -> False
            Left _ -> False)
        canonicalPrograms
    )
  reportPos passRef failRef "b9-e2e-agrees"
    ( all
        (\prog ->
          case (compileE2eProgram prog, compileE2eProgramB9 prog) of
            (Right stock, Right b9) ->
              sumTypeCount (eaSummary stock) == sumTypeCount (eaSummary b9)
                && sumFuncCount (eaSummary stock) == sumFuncCount (eaSummary b9)
                && (case verifyWasmGcBytes (eaBytes b9) of
                      Right _ -> True
                      Left _ -> False)
            _ -> False)
        canonicalPrograms
    )
  reportPos passRef failRef "b9-sim-agrees"
    ( all
        (\prog ->
          case compileModule wasmGcProfile (wpModule prog) (wpEntry prog) of
            Right stock ->
              let folded = optWasmModuleB9 stock
              in case ( runWasmModule stock (wpArgs prog)
                      , runWasmModule folded (wpArgs prog)) of
                   (Right outS, Right outB) ->
                     outValues outS == outValues outB
                   _ -> False
            Left _ -> False)
        canonicalPrograms
    )
  reportPos passRef failRef "b9-corpus-bytes"
    ( all
        (\prog ->
          case compileModule wasmGcProfile (wpModule prog) (wpEntry prog) of
            Right stock ->
              writeWasmCompactB9 stock == writeWasmEither stock
                && writeWasmEither stock == Right (writeWasm stock)
                && writeWasmCompactB9 (optWasmModuleB9 stock)
                  == writeWasmEither (optWasmModuleB9 stock)
            Left _ -> False)
        canonicalPrograms
    )
  reportPos passRef failRef "b9-links"
    ( all
        (\prog ->
          case compileModule wasmGcProfile (wpModule prog) (wpEntry prog) of
            Right stock ->
              let folded = optWasmModuleB9 stock
              in case (linkE2eBinary folded, verifyWasmModule folded) of
                   (Right linked, Right sumA) ->
                     case verifyLinkedBinary linked of
                       Right sumB ->
                         sumTypeCount sumA == sumTypeCount sumB
                           && sumFuncCount sumA == sumFuncCount sumB
                       Left _ -> False
                   _ -> False
            Left _ -> False)
        canonicalPrograms
    )
  where
    noEnv :: Word32 -> Maybe ValType
    noEnv = const Nothing

-- ---------------------------------------------------------------------------
-- Negative legs (corrupt and out-of-contract inputs fail closed)
-- ---------------------------------------------------------------------------

runNegatives :: IORef Int -> IORef Int -> IO ()
runNegatives passRef failRef = do
  reportNeg passRef failRef "writer-oob"
    (isRefusal "writer:" (asUnit (writeWasmCompactB9 oobProbe)))
  reportNeg passRef failRef "b9-preserves-refusal"
    (isRefusal "writer:" (asUnit (writeWasmCompactB9 (optWasmModuleB9 oobProbe))))
  reportNeg passRef failRef "remap-oob"
    ( isRefusal "b3-writer:" (asUnit (remapFuncTypeIdx [0, 1, 0] 3))
        && isRefusal "b3-writer:" (asUnit (remapFuncTypeIdx [] 0))
    )
  reportNeg passRef failRef "b9-entry-unknown"
    ( all
        (\prog ->
          isRefusal
            "refuse-wasmgc:"
            (asUnit (compileE2eProgramB9 (prog {wpEntry = bogusEntry}))))
        canonicalPrograms
    )
  reportNeg passRef failRef "leb-truncated"
    ( isRefusal "leb128:" (asUnit (L.decodeU32 (BS.pack [0x80]) 0))
        && isRefusal "leb128:" (asUnit (L.decodeS32 (BS.pack [0x80]) 0))
        && isRefusal "leb128:" (asUnit (L.decodeF64 (BS.pack [0x00]) 0))
    )
  reportNeg passRef failRef "leb-u32-overflow"
    (isRefusal "leb128:" (asUnit (L.decodeU32 (BS.pack [0x80, 0x80, 0x80, 0x80, 0x10]) 0)))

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

-- | Emit one canonical B9 end-to-end binary to the probe
-- directory, returning its path on success.  Emission failures are
-- already counted by the @b9-e2e-agrees@ leg, so this helper only
-- decides which validator runs are meaningful.
emitE2eB9 :: FilePath -> String -> IO (Maybe FilePath)
emitE2eB9 probeDir want =
  case find (\prog -> wpName prog == want) canonicalPrograms of
    Nothing -> pure Nothing
    Just prog ->
      case compileE2eProgramB9 prog of
        Left _ -> pure Nothing
        Right artifact -> do
          let path = probeDir </> (want ++ "-b9.wasm")
          BS.writeFile path (eaBytes artifact)
          pure (Just path)

-- | Validate the Tier-9 artifacts with every available independent
-- validator.  The heap stock\/B9 probes assemble (gated above) and
-- verify internally (gated by @b9-probe-verifies@); independent
-- validation gates on the five canonical B9 end-to-end binaries,
-- which carry real compiled programs through the full pipeline.
-- (The pinned heap probe predates third-party GC validation and is
-- not gated externally here, matching 'WasmGcHeapCheck', whose
-- external probe is informational only.)
runExternalProbes :: IORef Int -> IORef Int -> IO ()
runExternalProbes posRef failRef = do
  tmpDir <- getTemporaryDirectory
  let probeDir = tmpDir </> "mb-wasmgc-tier9-b3"
  createDirectoryIfMissing True probeDir
  case emitProbeBytes probeHeapModule of
    Left _ -> reportPos posRef failRef "stock-probe-assemble" False
    Right (bytes, _) ->
      reportPos posRef failRef "stock-probe-assemble"
        (BS.take 4 bytes == BS.pack [0x00, 0x61, 0x73, 0x6D])
  case writeWasmCompactB9 (optWasmModuleB9 probeHeapModule) of
    Left _ -> reportPos posRef failRef "b9-probe-assemble" False
    Right bytes ->
      reportPos posRef failRef "b9-probe-assemble"
        (BS.take 4 bytes == BS.pack [0x00, 0x61, 0x73, 0x6D])
  e2ePaths <- mapM (emitE2eB9 probeDir) canonicalE2eNames
  reportPos posRef failRef "e2e-b9-binaries-emit"
    (length e2ePaths == length canonicalE2eNames
      && all isJustPath e2ePaths)
  let binaries =
        [(want, path) | (want, Just path) <- zip canonicalE2eNames e2ePaths]
  wasmTools <- resolveValidator "wasm-tools"
  case wasmTools of
    Nothing ->
      putStrLn "INFO external/wasm-tools: SKIP (not on PATH or Nix store)"
    Just exe ->
      mapM_
        (\(want, path) ->
          runExternal failRef exe ["validate", path]
            ("wasm-tools-validate/" ++ want ++ "-b9"))
        binaries
  wasmtime <- resolveValidator "wasmtime"
  case wasmtime of
    Nothing ->
      putStrLn "INFO external/wasmtime: SKIP (not on PATH or Nix store)"
    Just exe ->
      mapM_
        (\(want, path) ->
          runExternal failRef exe
            ["compile", path, "-o", probeDir </> (want ++ "-b9.cwasm")]
            ("wasmtime-compile/" ++ want ++ "-b9"))
        binaries
  where
    isJustPath :: Maybe FilePath -> Bool
    isJustPath Nothing = False
    isJustPath (Just _) = True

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
    ("Pass: mb-wasmgc-tier9-b3 -- regressions="
      ++ show reg
      ++ " positives="
      ++ show pos
      ++ " negatives="
      ++ show neg)
  if failures == 0 then exitSuccess else exitFailure
