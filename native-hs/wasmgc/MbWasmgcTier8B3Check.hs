-- SPDX-License-Identifier: Apache-2.0
-- | Batch B3 (Class M) retained-author acceptance check for the
-- @mb-wasmgc-tier8-b3@ (@mstg-multibackend@) slice.
--
-- Drives ONLY the five owned Tier-8 B3 pipeline helpers plus the
-- previously-pinned probe emitters -- no live runtimes and no
-- hand-coded benchmark kernels (INV-TEST-004 scope discipline) -- and
-- asserts the INV-QUAL-007 @+@ \/ @-@ \/ regression triad in one
-- @exit 0 on 0 failures@ binary:
--
-- * regression (exact failing-first goldens): the U32\/U64\/S32\/S64
--   minimal-width fastpath goldens, the U32 width-table golden, the
--   buffered body-encoding golden, the function-type dedup golden,
--   the nop-elimination golden, the get\/drop-fold golden, the heap
--   representation-fold golden, the compact-emission byte-identity
--   golden, and the dead-weight shrinkage golden;
-- * positive (@+@): every fastpath round-trips through its decoder,
--   reported widths agree with encoded lengths, both body folds and
--   the module fold are idempotent, the representation fold commutes
--   with constructor completion, the folded probe verifies at AST and
--   byte level, B3 and stock compilations agree on every canonical
--   program, and both probe binaries assemble;
-- * negative (@-@): out-of-range integer literals, out-of-range
--   dedup-remap indices, unknown B3 entry closures, truncated LEB
--   payloads, and overflowing U32 payloads all fail closed with the
--   owning slice prefix and zero crashes;
-- * external validators (@wasm-tools validate@, @wasmtime compile@)
--   run over the five canonical B3 end-to-end binaries when present
--   on @PATH@ or the Nix store and report @SKIP@ otherwise.
module Main (main) where

import Control.Exception (SomeException, try)
import Data.IORef (IORef, modifyIORef', newIORef, readIORef)
import Data.List (find, isInfixOf, isPrefixOf, sort)
import Data.Word (Word32, Word64)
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
  ( MstgBinder (..)
  , MstgIdent (..)
  , MstgRep (..)
  , localIdent
  , wasmGcProfile
  )
import MstgToWasmGc (compileModule, compileModuleB3)
import WasmGcAst
  ( BlockType (..)
  , FuncType (..)
  , Instr (..)
  , ValType (..)
  , WasmFunc (..)
  , WasmModule (..)
  , WasmModuleSummary (..)
  )
import WasmGcBinaryWriter
  ( dedupeFuncTypes
  , encodeBodyAppend
  , remapFuncTypeIdx
  , writeWasm
  , writeWasmCompact
  , writeWasmEither
  )
import WasmGcHeapLowering
  ( censusLocalUses
  , dropNopInstrs
  , emitProbeBytes
  , foldGetDropPairs
  , optWasmBodyB3
  , optWasmModuleB3
  , probeHeapModule
  )
import WasmGcRepNorm
  ( canonHeapRep
  , foldBinderHeapReps
  , foldModuleHeapReps
  , normalizeModuleForWasmGc
  )
import WasmGcPipeline
  ( E2eArtifact (..)
  , canonicalE2eNames
  , compileE2eProgram
  , compileE2eProgramB3
  )
import WasmGcPrograms (WasmProgram (..), canonicalPrograms)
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

-- | Two distinct function signatures for the dedup worklist.
sigA :: FuncType
sigA = FuncType [VT_I32] [VT_I32]

-- | The empty signature, distinct from 'sigA'.
sigB :: FuncType
sigB = FuncType [] []

-- | A body carrying both folds: nops at top level and nested, plus
-- an adjacent get\/drop pair.
fixtureDeadBody :: [Instr]
fixtureDeadBody =
  [ I_Nop
  , I_LocalGet 0
  , I_Drop
  , I_I32Const 1
  , I_Block BT_Empty [I_Nop, I_LocalGet 1]
  ]

-- | The folded form of 'fixtureDeadBody': nops gone, the adjacent
-- get\/drop pair gone, the nested read kept.
fixtureDeadFolded :: [Instr]
fixtureDeadFolded =
  [ I_I32Const 1
  , I_Block BT_Empty [I_LocalGet 1]
  ]

-- | The canonical probe with dead weight injected at the head of
-- every function body: the B3 folds must strip exactly the injected
-- prefix and no more.
injectedProbe :: WasmModule
injectedProbe = probeHeapModule {wmFuncs = map injectHead (wmFuncs probeHeapModule)}
  where
    injectHead :: WasmFunc -> WasmFunc
    injectHead func = func {wfBody = [I_Nop, I_LocalGet 0, I_Drop] ++ wfBody func}

-- | The canonical probe with an out-of-range @i64.const@ in every
-- function body: both checked emitters must refuse it.
oobProbe :: WasmModule
oobProbe = probeHeapModule {wmFuncs = map oobHead (wmFuncs probeHeapModule)}
  where
    oobHead :: WasmFunc -> WasmFunc
    oobHead func =
      func {wfBody = I_I64Const (2 ^ (63 :: Int)) : wfBody func}

-- | An entry identity naming no top-level closure.
bogusEntry :: MstgIdent
bogusEntry = MstgIdent Nothing Nothing "v" "no-such-b3-closure" Nothing (Just 424242)

-- | Total word-indexed list lookup for the remap roundtrip golden
-- (INV-QUAL-004): structural recursion over the list with a 'Word32'
-- counter; out-of-range is 'Nothing', never an exception.
safeIndexW :: [a] -> Word32 -> Maybe a
safeIndexW [] _ = Nothing
safeIndexW (x : _) 0 = Just x
safeIndexW (_ : xs) n = safeIndexW xs (n - 1)

-- ---------------------------------------------------------------------------
-- Regression legs (exact failing-first goldens for the new B3 helpers)
-- ---------------------------------------------------------------------------

runRegressions :: IORef Int -> IORef Int -> IO ()
runRegressions passRef failRef = do
  reportReg passRef failRef "leb-u32-fast"
    ( L.encodeU32Fast 0 == [0x00]
        && L.encodeU32Fast 127 == [0x7F]
        && L.encodeU32Fast 128 == [0x80, 0x01]
        && L.encodeU32Fast 300 == [0xAC, 0x02]
        && L.encodeU32Fast (maxBound :: Word32) == [0xFF, 0xFF, 0xFF, 0xFF, 0x0F]
        && L.encodeU32Fast 0 == L.encodeU32 0
        && L.encodeU32Fast 128 == L.encodeU32 128
        && L.encodeU32Fast 300 == L.encodeU32 300
        && L.encodeU32Fast 268435455 == L.encodeU32 268435455
        && L.encodeU32Fast (maxBound :: Word32) == L.encodeU32 (maxBound :: Word32)
    )
  reportReg passRef failRef "leb-u32-width"
    ( map L.lebByteLengthU32 [0, 127, 128, 16383, 16384, 2097151, 2097152, 268435455, 268435456, maxBound]
        == [1, 1, 2, 2, 3, 3, 4, 4, 5, 5]
    )
  reportReg passRef failRef "leb-u64-fast"
    ( L.encodeU64Fast 0 == L.encodeU64 0
        && L.encodeU64Fast 127 == L.encodeU64 127
        && L.encodeU64Fast 128 == L.encodeU64 128
        && L.encodeU64Fast 4294967295 == L.encodeU64 4294967295
        && L.encodeU64Fast 4294967296 == L.encodeU64 4294967296
        && L.encodeU64Fast 9223372036854775807 == L.encodeU64 9223372036854775807
        && L.encodeU64Fast (maxBound :: Word64) == L.encodeU64 (maxBound :: Word64)
        && L.encodeU64Fast (maxBound :: Word64)
          == replicate 9 0xFF ++ [0x01]
    )
  reportReg passRef failRef "leb-s32-fast"
    ( all (\v -> L.encodeS32Fast v == L.encodeS32 v)
        [0, 1, -1, 63, 64, -64, -65, 127, 128, -128, -129, 2147483647, -2147483648]
        && L.encodeS32Fast 0 == [0x00]
        && L.encodeS32Fast (-1) == [0x7F]
        && L.encodeS32Fast 64 == [0xC0, 0x00]
    )
  reportReg passRef failRef "leb-s64-fast"
    ( all (\v -> L.encodeS64Fast v == L.encodeS64 v)
        [0, 1, -1, 63, -64, 9223372036854775807, -9223372036854775808]
        && L.encodeS64Fast 0 == [0x00]
        && L.encodeS64Fast (-1) == [0x7F]
    )
  reportReg passRef failRef "body-append-bytes"
    ( encodeBodyAppend [I_Nop, I_I32Const 1, I_Drop, I_LocalGet 0] []
        == [0x01, 0x41, 0x01, 0x1A, 0x20, 0x00]
        && encodeBodyAppend [I_I32Const 1] [0x0B] == [0x41, 0x01, 0x0B]
    )
  reportReg passRef failRef "dedupe-functypes"
    ( dedupeFuncTypes [sigA, sigB, sigA] == ([sigA, sigB], [0, 1, 0])
        && dedupeFuncTypes [] == ([], [])
        && dedupeFuncTypes [sigA, sigA] == ([sigA], [0, 0])
    )
  reportReg passRef failRef "drop-nop"
    ( dropNopInstrs fixtureDeadBodyNoDrop == fixtureDeadFoldedNoDrop
        && dropNopInstrs (dropNopInstrs fixtureDeadBodyNoDrop)
          == fixtureDeadFoldedNoDrop
    )
  reportReg passRef failRef "fold-get-drop"
    ( foldGetDropPairs [I_LocalGet 3, I_Drop, I_I32Const 1, I_LocalGet 0]
        == [I_I32Const 1, I_LocalGet 0]
        && foldGetDropPairs [I_LocalSet 3, I_Drop] == [I_LocalSet 3, I_Drop]
        && foldGetDropPairs [I_Block BT_Empty [I_LocalGet 2, I_Drop]]
          == [I_Block BT_Empty []]
        && optWasmBodyB3 fixtureDeadBody == fixtureDeadFolded
    )
  reportReg passRef failRef "canon-heap-rep"
    ( canonHeapRep (MstgRep "boxed") == MstgRep "lifted"
        && canonHeapRep (MstgRep "unboxed") == MstgRep "lifted"
        && canonHeapRep (MstgRep "lifted") == MstgRep "lifted"
        && canonHeapRep (MstgRep "int") == MstgRep "int"
        && canonHeapRep (MstgRep "double") == MstgRep "double"
        && canonHeapRep (MstgRep "addr") == MstgRep "addr"
        && canonHeapRep (MstgRep "fun") == MstgRep "fun"
        && canonHeapRep (MstgRep "ref:Foo") == MstgRep "ref:Foo"
        && foldBinderHeapReps (MstgBinder (localIdent "x" 1) [MstgRep "boxed"] Nothing)
          == MstgBinder (localIdent "x" 1) [MstgRep "lifted"] Nothing
    )
  reportReg passRef failRef "b3-bytes-agree"
    ( writeWasmCompact probeHeapModule == writeWasmEither probeHeapModule
        && writeWasmCompact probeHeapModule == Right (writeWasm probeHeapModule)
    )
  reportReg passRef failRef "b3-shrinks-dead-weight"
    ( writeWasmCompact (optWasmModuleB3 injectedProbe)
        == writeWasmEither probeHeapModule
        && BS.length (writeWasm injectedProbe)
          > BS.length (writeWasm probeHeapModule)
    )

-- | 'fixtureDeadBody' without the get\/drop pair: the nop-only
-- projection used by the nop golden.
fixtureDeadBodyNoDrop :: [Instr]
fixtureDeadBodyNoDrop =
  [ I_Nop
  , I_I32Const 1
  , I_Block BT_Empty [I_Nop, I_LocalGet 1]
  ]

-- | The folded form of 'fixtureDeadBodyNoDrop'.
fixtureDeadFoldedNoDrop :: [Instr]
fixtureDeadFoldedNoDrop =
  [ I_I32Const 1
  , I_Block BT_Empty [I_LocalGet 1]
  ]

-- ---------------------------------------------------------------------------
-- Positive legs (valid general inputs)
-- ---------------------------------------------------------------------------

runPositives :: IORef Int -> IORef Int -> IO ()
runPositives passRef failRef = do
  reportPos passRef failRef "leb-fast-roundtrip"
    ( all
        (\w -> L.decodeU32 (BS.pack (L.encodeU32Fast w)) 0
          == Right (w, L.lebByteLengthU32 w))
        [0, 1, 127, 128, 300, 16383, 16384, 268435455, maxBound]
        && all
          (\w -> L.decodeU64 (BS.pack (L.encodeU64Fast w)) 0
            == Right (w, L.lebByteLengthU64 w))
          [0, 127, 128, 4294967295, 4294967296, maxBound]
        && all
          (\v -> L.decodeS32 (BS.pack (L.encodeS32Fast v)) 0
            == Right (v, length (L.encodeS32 v)))
          [0, 1, -1, 64, -64, 2147483647, -2147483648]
        && all
          (\v -> L.decodeS64 (BS.pack (L.encodeS64Fast v)) 0
            == Right (v, length (L.encodeS64 v)))
          [0, 1, -1, 9223372036854775807, -9223372036854775808]
    )
  reportPos passRef failRef "leb-width-agrees"
    ( all (\w -> L.lebByteLengthU32 w == length (L.encodeU32Fast w))
        [0, 1, 126, 127, 128, 129, 16382, 16383, 16384, 2097151, 2097152,
         268435454, 268435455, 268435456, maxBound]
        && all (\w -> L.lebByteLengthU64 w == length (L.encodeU64Fast w))
          [0, 127, 128, 16383, 16384, 4294967295, 4294967296,
           9223372036854775807, maxBound]
    )
  reportPos passRef failRef "b3-idempotent"
    ( optWasmBodyB3 (optWasmBodyB3 fixtureDeadBody)
        == optWasmBodyB3 fixtureDeadBody
        && optWasmModuleB3 (optWasmModuleB3 injectedProbe)
          == optWasmModuleB3 injectedProbe
        && optWasmModuleB3 (optWasmModuleB3 probeHeapModule)
          == optWasmModuleB3 probeHeapModule
    )
  reportPos passRef failRef "fold-idempotent-commutes"
    ( all
        (\prog ->
          let mod_ = wpModule prog
          in foldModuleHeapReps (foldModuleHeapReps mod_)
              == foldModuleHeapReps mod_
              && foldModuleHeapReps (normalizeModuleForWasmGc mod_)
                == normalizeModuleForWasmGc (foldModuleHeapReps mod_))
        canonicalPrograms
    )
  reportPos passRef failRef "b3-probe-verifies"
    ( isRight (asUnit (verifyWasmModule (optWasmModuleB3 probeHeapModule)))
        && (case writeWasmCompact (optWasmModuleB3 probeHeapModule) of
              Left _ -> False
              Right bytes -> isRight (asUnit (verifyWasmGcBytes bytes)))
        && isRight (asUnit (emitProbeBytes probeHeapModule))
    )
  reportPos passRef failRef "b3-compile-agrees"
    ( all
        (\prog ->
          case ( compileModule wasmGcProfile (wpModule prog) (wpEntry prog)
               , compileModuleB3 wasmGcProfile (wpModule prog) (wpEntry prog)) of
            (Right stock, Right b3) ->
              case (verifyWasmModule stock, verifyWasmModule b3) of
                (Right sumStock, Right sumB3) ->
                  sumTypeCount sumStock == sumTypeCount sumB3
                    && sumFuncCount sumStock == sumFuncCount sumB3
                _ -> False
            _ -> False)
        canonicalPrograms
    )
  reportPos passRef failRef "b3-e2e-agrees"
    ( all
        (\prog ->
          case (compileE2eProgram prog, compileE2eProgramB3 prog) of
            (Right stock, Right b3) ->
              sumTypeCount (eaSummary stock) == sumTypeCount (eaSummary b3)
                && sumFuncCount (eaSummary stock) == sumFuncCount (eaSummary b3)
                && (case verifyWasmGcBytes (eaBytes b3) of
                      Right _ -> True
                      Left _ -> False)
            _ -> False)
        canonicalPrograms
    )
  reportPos passRef failRef "census-uses"
    ( censusLocalUses [I_LocalGet 2, I_LocalSet 1, I_I32Const 9]
        == [1, 2]
        && censusLocalUses
          [I_Block BT_Empty [I_LocalTee 2, I_LocalGet 5], I_Drop]
          == [2, 5]
        && censusLocalUses [I_I32Const 1, I_Drop] == []
    )
  reportPos passRef failRef "dedupe-remap-roundtrip"
    ( case dedupeFuncTypes [sigA, sigB, sigA, sigB, sigA] of
        (uniq, remap) ->
          length uniq == 2
            && remap == [0, 1, 0, 1, 0]
            && all
              (\idx -> case safeIndexW remap idx of
                Just x -> remapFuncTypeIdx remap idx == Right x
                Nothing -> False)
              [0 .. 4]
            && all
              (\idx -> case safeIndexW uniq idx of
                Just sig -> sig `elem` [sigA, sigB]
                Nothing -> False)
              remap
    )

-- ---------------------------------------------------------------------------
-- Negative legs (corrupt and out-of-contract inputs fail closed)
-- ---------------------------------------------------------------------------

runNegatives :: IORef Int -> IORef Int -> IO ()
runNegatives passRef failRef = do
  reportNeg passRef failRef "writer-oob"
    (isRefusal "writer:" (asUnit (writeWasmCompact oobProbe)))
  reportNeg passRef failRef "either-oob-agrees"
    (isRefusal "writer:" (asUnit (writeWasmEither oobProbe)))
  reportNeg passRef failRef "remap-oob"
    ( isRefusal "b3-writer:" (asUnit (remapFuncTypeIdx [0, 1, 0] 3))
        && isRefusal "b3-writer:" (asUnit (remapFuncTypeIdx [] 0))
    )
  reportNeg passRef failRef "b3-entry-unknown"
    ( all
        (\prog ->
          isRefusal
            "refuse-wasmgc:"
            (asUnit (compileModuleB3 wasmGcProfile (wpModule prog) bogusEntry)))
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

-- | Emit one canonical B3 end-to-end binary to the probe
-- directory, returning its path on success.  Emission failures are
-- already counted by the @b3-e2e-agrees@ leg, so this helper only
-- decides which validator runs are meaningful.
emitE2eB3 :: FilePath -> String -> IO (Maybe FilePath)
emitE2eB3 probeDir want =
  case find (\prog -> wpName prog == want) canonicalPrograms of
    Nothing -> pure Nothing
    Just prog ->
      case compileE2eProgramB3 prog of
        Left _ -> pure Nothing
        Right artifact -> do
          let path = probeDir </> (want ++ "-b3.wasm")
          BS.writeFile path (eaBytes artifact)
          pure (Just path)

-- | Validate the Tier-8 artifacts with every available independent
-- validator.  The heap stock\/B3 probes assemble (gated above) and
-- verify internally (gated by @b3-probe-verifies@); independent
-- validation gates on the five canonical B3 end-to-end binaries,
-- which carry real compiled programs through the full pipeline.
-- (The pinned heap probe predates third-party GC validation and is
-- not gated externally here, matching 'WasmGcHeapCheck', whose
-- external probe is informational only.)
runExternalProbes :: IORef Int -> IORef Int -> IO ()
runExternalProbes posRef failRef = do
  tmpDir <- getTemporaryDirectory
  let probeDir = tmpDir </> "mb-wasmgc-tier8-b3"
  createDirectoryIfMissing True probeDir
  case emitProbeBytes probeHeapModule of
    Left _ -> reportPos posRef failRef "stock-probe-assemble" False
    Right (bytes, _) ->
      reportPos posRef failRef "stock-probe-assemble"
        (BS.take 4 bytes == BS.pack [0x00, 0x61, 0x73, 0x6D])
  case writeWasmCompact (optWasmModuleB3 probeHeapModule) of
    Left _ -> reportPos posRef failRef "b3-probe-assemble" False
    Right bytes ->
      reportPos posRef failRef "b3-probe-assemble"
        (BS.take 4 bytes == BS.pack [0x00, 0x61, 0x73, 0x6D])
  e2ePaths <- mapM (emitE2eB3 probeDir) canonicalE2eNames
  reportPos posRef failRef "e2e-b3-binaries-emit"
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
            ("wasm-tools-validate/" ++ want ++ "-b3"))
        binaries
  wasmtime <- resolveValidator "wasmtime"
  case wasmtime of
    Nothing ->
      putStrLn "INFO external/wasmtime: SKIP (not on PATH or Nix store)"
    Just exe ->
      mapM_
        (\(want, path) ->
          runExternal failRef exe
            ["compile", path, "-o", probeDir </> (want ++ "-b3.cwasm")]
            ("wasmtime-compile/" ++ want ++ "-b3"))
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
    ("Pass: mb-wasmgc-tier8-b3 -- regressions="
      ++ show reg
      ++ " positives="
      ++ show pos
      ++ " negatives="
      ++ show neg)
  if failures == 0 then exitSuccess else exitFailure
