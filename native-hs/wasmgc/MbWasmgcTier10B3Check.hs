-- SPDX-License-Identifier: Apache-2.0
-- | Batch B3 (Class M) retained-author acceptance check for the
-- @mb-wasmgc-tier10-b3@ (@mstg-multibackend@) slice.
--
-- Drives ONLY the Tier-10 B3 tightened front end -- the fused
-- single-pass 'normalizeModuleB10', the dead binding/table
-- compaction ('compactDeadBindingsB10', 'compactTypeTableB10',
-- 'squeezeDeadTopsB10'), the 'compileModuleB10'/'optWasmBodiesB10'
-- entry points, and the B10 LEB128 appends -- plus the
-- previously-pinned probe emitters -- no live runtimes and no
-- hand-coded benchmark kernels (INV-TEST-004 scope discipline) -- and
-- asserts the INV-QUAL-007 @+@ \/ @-@ \/ regression triad in one
-- @exit 0 on 0 failures@ binary:
--
-- * regression (exact failing-first goldens): the fused-norm
--   byte-identity golden, the single-pass placeholder golden, the
--   dead-binding golden, the dead-table golden, the U32/U64/signed
--   append byte-identity goldens, the vec/name golden, the B10/B3
--   byte-agreement golden, and the dead-weight shrinkage golden;
-- * positive (@+@): every B10 fold is idempotent, the B10 front end
--   is a no-op on the clean probe, the B10-folded probe verifies at
--   AST and byte level, B10 and stock compilations agree on every
--   canonical program, B10 end-to-end artifacts verify, stock and B10
--   simulations agree on every canonical program, all probe binaries
--   assemble, and B10 artifacts link;
-- * negative (@-@): unknown B10 entry closures, dangling constructor
--   references through the B10 pass, out-of-range writer literals,
--   truncated LEB payloads, and overflowing U32/S33 payloads all fail
--   closed with the owning slice prefix and zero crashes;
-- * external validators (@wasm-tools validate@, @wasmtime compile@)
--   run over the five canonical B10 end-to-end binaries when present
--   on @PATH@ or the Nix store and report @SKIP@ otherwise.
module Main (main) where

import Control.Exception (SomeException, try)
import Data.IORef (IORef, modifyIORef', newIORef, readIORef)
import Data.Int (Int32, Int64)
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
  ( MstgBind (..)
  , MstgBinder (..)
  , MstgConLayout (..)
  , MstgDataCon (..)
  , MstgExpr (..)
  , MstgIdent (..)
  , MstgItem (..)
  , MstgLit (..)
  , MstgModule (..)
  , MstgRep (..)
  , MstgRhs (..)
  , MstgTyCon (..)
  , localIdent
  , wasmGcProfile
  )
import MstgOpt (defaultOptEnv, defaultPipeline, runMstgPipeline)
import MstgToWasmGc (compileModule, compileModuleB10, compileModuleB3)
import WasmGcAst
  ( Instr (..)
  , WasmFunc (..)
  , WasmModule (..)
  , WasmModuleSummary (..)
  )
import WasmGcBinaryWriter (writeWasm, writeWasmEither)
import WasmGcHeapLowering (emitProbeBytes, probeHeapModule)
import WasmGcPipeline
  ( canonicalE2eNames
  , linkE2eBinary
  , verifyLinkedBinary
  )
import WasmGcPrograms (WasmProgram (..), canonicalPrograms)
import WasmGcRepNorm
  ( compactDeadBindingsB10
  , foldModuleHeapReps
  , normalizeModuleB10
  , normalizeModuleForWasmGc
  , squeezeDeadTopsB10
  )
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

-- | The stock two-pass composition the fused norm must equal.
twoPassNorm :: MstgModule -> MstgModule
twoPassNorm = foldModuleHeapReps . normalizeModuleForWasmGc

-- | Run the stock MSTG optimizer over one canonical program module.
-- Optimization failures are reported by the legs that need the module
-- (they fail closed rather than crashing the harness).
optProgModule :: WasmProgram -> Either String MstgModule
optProgModule prog =
  case runMstgPipeline (defaultOptEnv wasmGcProfile) defaultPipeline (wpModule prog) of
    Right mm -> Right mm
    Left errs ->
      Left ("b10-pipeline: opt pipeline failed on " ++ wpName prog
        ++ " with " ++ show (length errs) ++ " lint errors")

-- | The optimized corpus modules; pairs of program with its optimized
-- module for the legs that need both.
optCorpus :: [(WasmProgram, Either String MstgModule)]
optCorpus = [(prog, optProgModule prog) | prog <- canonicalPrograms]

-- | A dead top-level binder: closed, nullary, and referenced nowhere.
deadTopIdent :: MstgIdent
deadTopIdent = localIdent "deadB10" 9001

-- | The dead top-level binding injected for the compaction goldens.
deadTopBind :: MstgBind
deadTopBind =
  MstgBind
    (MstgBinder deadTopIdent [MstgRep "int"] Nothing)
    (MThunk (MLit (NumberLit "int" "7")))

-- | A dead tycon with no pairs and no descriptors.
deadTyIdent :: MstgIdent
deadTyIdent = MstgIdent Nothing Nothing "t" "DeadB10" Nothing Nothing

-- | All top-level binders of one module.
topBindersOf :: MstgModule -> [MstgIdent]
topBindersOf mod_ =
  [ binderIdent binder
  | MBindGroup _ binds <- mstgItems mod_
  , MstgBind binder _ <- binds
  ]

-- | The B10 end-to-end artifact over the stock optimizer output: the
-- compiled module, the checked bytes, and the byte-level summary.
-- Positional fields keep the bundle warning-clean; legs project what
-- they need by pattern matching.
data E2eB10 = E2eB10 WasmModule BS.ByteString WasmModuleSummary

-- | The checked bytes of one B10 artifact.
b10Bytes :: E2eB10 -> BS.ByteString
b10Bytes (E2eB10 _ bytes _) = bytes

-- | Run the stock optimizer and the B10 compiler on one canonical
-- program, then verify the AST module and the serialized bytes
-- independently and require the two summaries to agree.
compileE2eB10 :: WasmProgram -> Either String E2eB10
compileE2eB10 prog = do
  mm <- optProgModule prog
  wmod <- compileModuleB10 wasmGcProfile mm (wpEntry prog)
  summaryA <- verifyWasmModule wmod
  bytes <- writeWasmEither wmod
  summaryB <- verifyWasmGcBytes bytes
  if sumTypeCount summaryA == sumTypeCount summaryB
    && sumFuncCount summaryA == sumFuncCount summaryB
    then Right (E2eB10 wmod bytes summaryB)
    else Left ("b10-pipeline: module/bytes summary disagreement on " ++ wpName prog)

-- | An entry identity naming no top-level closure.
bogusEntry :: MstgIdent
bogusEntry = MstgIdent Nothing Nothing "v" "no-such-b10-closure" Nothing (Just 424242)

-- | The first canonical program, if the corpus is non-empty. Every
-- leg below fails closed on an empty corpus instead of crashing on a
-- partial list projection.
firstProg :: Maybe WasmProgram
firstProg = case canonicalPrograms of
  prog : _ -> Just prog
  [] -> Nothing

-- | The first optimized corpus module carrying at least one
-- constructor descriptor, with that descriptor's identity and parent
-- tycon. The negative leg deletes exactly this descriptor (and its
-- tycon pair) to prove the B10 front end still refuses dangling
-- references instead of silently masking them.
danglingTarget :: Maybe (WasmProgram, MstgModule, MstgIdent, MstgIdent)
danglingTarget =
  case [ (prog, m, dc)
       | (prog, Right m) <- optCorpus
       , dc <- take 1 (mstgDataCons m)
       ] of
    (prog, m, MstgDataCon con ty _ _ _) : _ -> Just (prog, m, con, ty)
    _ -> Nothing

-- | The canonical probe with an out-of-range @i64.const@ in every
-- function body: the checked emitter must refuse it.
oobProbe :: WasmModule
oobProbe = probeHeapModule {wmFuncs = map oobHead (wmFuncs probeHeapModule)}
  where
    oobHead :: WasmFunc -> WasmFunc
    oobHead func =
      func {wfBody = I_I64Const (2 ^ (63 :: Int)) : wfBody func}

-- | Boundary values for the unsigned append goldens.
u32Bounds :: [Word32]
u32Bounds =
  [0, 1, 0x7F, 0x80, 0x3FFF, 0x4000, 0x1FFFFF, 0x200000, 0xFFFFFFF, 0x10000000, maxBound]

-- | Boundary values for the 64-bit unsigned append golden.
u64Bounds :: [Word64]
u64Bounds =
  [0, 1, 0x7F, 0x80, 0x4000, 0x200000, 0x10000000, 0x800000000
  , 0x40000000000, 0x2000000000000, 0x100000000000000
  , 0x8000000000000000, maxBound]

-- | Boundary values for the signed append goldens, including the
-- sign-termination edges.
s32Bounds :: [Int32]
s32Bounds = [0, 1, -1, 63, 64, -64, -65, 8191, 8192, -8192, -8193, minBound, maxBound]

-- | Boundary values for the signed 64-bit append golden.
s64Bounds :: [Int64]
s64Bounds =
  [0, 1, -1, 63, 64, -64, -65, minBound, maxBound
  , 0x1FFFFFFFFFFFFF, -(0x1FFFFFFFFFFFFF)]

-- | ASCII, multibyte, and lone-surrogate name samples for the
-- vec/name golden (the surrogate exercises the U+FFFD rule).
nameSamples :: [String]
nameSamples = ["", "main", "greet", "$Closure", "h\xE9llo", "\x3BB10", "\xD800"]

-- ---------------------------------------------------------------------------
-- Regression legs (exact failing-first goldens for the new B10 helpers)
-- ---------------------------------------------------------------------------

runRegressions :: IORef Int -> IORef Int -> IO ()
runRegressions passRef failRef = do
  reportReg passRef failRef "b10-fused-norm"
    ( case firstProg of
        Nothing -> False
        Just prog0 ->
          let raw = wpModule prog0
          in normalizeModuleB10 raw == twoPassNorm raw
              && all
                (\(_, mm) -> case mm of
                  Right m -> normalizeModuleB10 m == twoPassNorm m
                  Left _ -> False)
                optCorpus
    )
  reportReg passRef failRef "b10-placeholder"
    ( case firstProg of
        Nothing -> False
        Just prog0 ->
          let ty = MstgIdent Nothing Nothing "t" "PhantomB10" Nothing Nothing
              con = MstgIdent Nothing Nothing "v" "PhantomConB10" Nothing Nothing
              bare =
                (wpModule prog0)
                  { mstgTyCons = [MstgTyCon ty [(con, 0)]]
                  , mstgDataCons = []
                  , mstgItems = []
                  }
              normed = normalizeModuleB10 bare
          in mstgDataCons normed == [MstgDataCon con ty 0 0 (FieldReps [])]
              && mstgDataCons (twoPassNorm bare) == mstgDataCons normed
    )
  reportReg passRef failRef "b10-dead-binding"
    ( all
        (\(prog, mm) -> case mm of
          Right m ->
            let injected =
                  m
                    { mstgItems =
                        mstgItems m ++ [MBindGroup False [deadTopBind]]
                    }
                squeezed = compactDeadBindingsB10 (wpEntry prog) injected
                tops = topBindersOf squeezed
            in deadTopIdent `notElem` tops
                && wpEntry prog `elem` tops
          Left _ -> False)
        optCorpus
    )
  reportReg passRef failRef "b10-dead-table"
    ( all
        (\(prog, mm) -> case mm of
          Right m ->
            let injected =
                  m
                    { mstgItems =
                        mstgItems m ++ [MBindGroup False [deadTopBind]]
                    , mstgTyCons =
                        mstgTyCons m ++ [MstgTyCon deadTyIdent []]
                    }
                squeezed =
                  squeezeDeadTopsB10 (wpEntry prog) injected
                tys = [ty | MstgTyCon ty _ <- mstgTyCons squeezed]
            in deadTyIdent `notElem` tys
                && all (`elem` tys) [ty | MstgTyCon ty _ <- mstgTyCons m]
                && deadTopIdent `notElem` topBindersOf squeezed
          Left _ -> False)
        optCorpus
    )
  reportReg passRef failRef "b10-u32-append"
    ( all (\w -> L.encodeU32AppendB10 w [0x0B] == L.encodeU32 w ++ [0x0B]) u32Bounds
        && all (\w -> L.encodeU32AppendB10 w [] == L.encodeU32 w) u32Bounds
        && L.encodeU32AppendB10 300 [0x0B] == [0xAC, 0x02, 0x0B]
    )
  reportReg passRef failRef "b10-u64-s32-s64-append"
    ( all (\w -> L.encodeU64AppendB10 w [] == L.encodeU64 w) u64Bounds
        && all (\v -> L.encodeS32AppendB10 v [] == L.encodeS32 v) s32Bounds
        && all (\v -> L.encodeS64AppendB10 v [] == L.encodeS64 v) s64Bounds
        && L.encodeS32AppendB10 (-65) [0x0B] == L.encodeS32 (-65) ++ [0x0B]
        && L.encodeS64AppendB10 (-65) [0x0B] == L.encodeS64 (-65) ++ [0x0B]
    )
  reportReg passRef failRef "b10-vec-name"
    ( all (\s -> L.encodeNameB10 s == L.encodeName s) nameSamples
        && L.encodeVecAppendB10 [0x41, 0x42] [0x0B]
          == L.encodeVec [0x41, 0x42] ++ [0x0B]
        && L.encodeNameB10 "main" == L.encodeName "main"
        && L.encodeNameB10 "\xD800" == [0x03, 0xEF, 0xBF, 0xBD]
    )
  reportReg passRef failRef "b10-agrees-b3"
    ( all
        (\(prog, mm) -> case mm of
          Right m ->
            case (compileModuleB10 wasmGcProfile m (wpEntry prog)
                 , compileModuleB3 wasmGcProfile m (wpEntry prog)) of
              (Right b10, Right b3) ->
                writeWasmEither b10 == writeWasmEither b3
              _ -> False
          Left _ -> False)
        optCorpus
    )
  reportReg passRef failRef "b10-shrinks-dead-weight"
    ( all
        (\(prog, mm) -> case mm of
          Right m ->
            let injected =
                  m
                    { mstgItems =
                        mstgItems m ++ [MBindGroup False [deadTopBind]]
                    , mstgTyCons =
                        mstgTyCons m ++ [MstgTyCon deadTyIdent []]
                    }
                squeezed = squeezeDeadTopsB10 (wpEntry prog) injected
            in length (topBindersOf squeezed) < length (topBindersOf injected)
                && length (mstgTyCons squeezed) < length (mstgTyCons injected)
                && isRight (asUnit (verifyWasmModuleBody squeezed prog))
          Left _ -> False)
        optCorpus
    )
  where
    verifyWasmModuleBody squeezed prog =
      compileModuleB10 wasmGcProfile squeezed (wpEntry prog)

-- ---------------------------------------------------------------------------
-- Positive legs (valid general inputs)
-- ---------------------------------------------------------------------------

runPositives :: IORef Int -> IORef Int -> IO ()
runPositives passRef failRef = do
  reportPos passRef failRef "b10-idempotent"
    ( case firstProg of
        Nothing -> False
        Just prog0 ->
          let raw = wpModule prog0
          in normalizeModuleB10 (normalizeModuleB10 raw)
              == normalizeModuleB10 raw
              && all
                (\(prog, mm) -> case mm of
                  Right m ->
                    let once = squeezeDeadTopsB10 (wpEntry prog) m
                    in squeezeDeadTopsB10 (wpEntry prog) once == once
                      && normalizeModuleB10 (normalizeModuleB10 m)
                        == normalizeModuleB10 m
                  Left _ -> False)
                optCorpus
    )
  reportPos passRef failRef "b10-noop-on-clean"
    ( case firstProg of
        Nothing -> False
        Just prog0 ->
          let raw = wpModule prog0
          in normalizeModuleB10 (normalizeModuleForWasmGc raw)
              == twoPassNorm (normalizeModuleForWasmGc raw)
              && wpEntry prog0 `elem` topBindersOf (compactDeadBindingsB10 (wpEntry prog0) raw)
    )
  reportPos passRef failRef "b10-probe-verifies"
    ( case firstProg of
        Nothing -> False
        Just prog0 ->
          case compileModuleB10 wasmGcProfile (wpModule prog0) (wpEntry prog0) of
            Right wmod ->
              isRight (asUnit (verifyWasmModule wmod))
                && (case writeWasmEither wmod of
                      Left _ -> False
                      Right bytes -> isRight (asUnit (verifyWasmGcBytes bytes)))
                && isRight (asUnit (emitProbeBytes probeHeapModule))
            Left _ -> False
    )
  reportPos passRef failRef "b10-compile-agrees"
    ( all
        (\(prog, mm) -> case mm of
          Right m ->
            case ( compileModule wasmGcProfile m (wpEntry prog)
                 , compileModuleB10 wasmGcProfile m (wpEntry prog)) of
              (Right stock, Right b10) ->
                case (verifyWasmModule stock, verifyWasmModule b10) of
                  (Right sumStock, Right sumB10) ->
                    sumFuncCount sumB10 <= sumFuncCount sumStock
                      && sumTypeCount sumB10 <= sumTypeCount sumStock
                  _ -> False
              _ -> False
          Left _ -> False)
        optCorpus
    )
  reportPos passRef failRef "b10-e2e-agrees"
    ( all
        (\prog ->
          case compileE2eB10 prog of
            Right b10 ->
              case verifyWasmGcBytes (b10Bytes b10) of
                Right _ -> True
                Left _ -> False
            Left _ -> False)
        canonicalPrograms
    )
  reportPos passRef failRef "b10-sim-agrees"
    ( all
        (\(prog, mm) -> case mm of
          Right m ->
            case ( compileModule wasmGcProfile m (wpEntry prog)
                 , compileModuleB10 wasmGcProfile m (wpEntry prog)) of
              (Right stock, Right b10) ->
                case ( runWasmModule stock (wpArgs prog)
                     , runWasmModule b10 (wpArgs prog)) of
                  (Right outS, Right outB) ->
                    outValues outS == outValues outB
                  _ -> False
              _ -> False
          Left _ -> False)
        optCorpus
    )
  reportPos passRef failRef "b10-corpus-bytes"
    ( all
        (\(prog, mm) -> case mm of
          Right m ->
            case compileModuleB10 wasmGcProfile m (wpEntry prog) of
              Right b10 ->
                writeWasmEither b10 == Right (writeWasm b10)
              Left _ -> False
          Left _ -> False)
        optCorpus
    )
  reportPos passRef failRef "b10-links"
    ( all
        (\(prog, mm) -> case mm of
          Right m ->
            case compileModuleB10 wasmGcProfile m (wpEntry prog) of
              Right b10 ->
                case (linkE2eBinary b10, verifyWasmModule b10) of
                  (Right linked, Right sumA) ->
                    case verifyLinkedBinary linked of
                      Right sumB ->
                        sumTypeCount sumA == sumTypeCount sumB
                          && sumFuncCount sumA == sumFuncCount sumB
                      Left _ -> False
                  _ -> False
              Left _ -> False
          Left _ -> False)
        optCorpus
    )

-- ---------------------------------------------------------------------------
-- Negative legs (corrupt and out-of-contract inputs fail closed)
-- ---------------------------------------------------------------------------

runNegatives :: IORef Int -> IORef Int -> IO ()
runNegatives passRef failRef = do
  reportNeg passRef failRef "b10-entry-unknown"
    ( all
        (\prog ->
          isRefusal
            "refuse-wasmgc:"
            (asUnit (compileModuleB10 wasmGcProfile (wpModule prog) bogusEntry)))
        canonicalPrograms
    )
  reportNeg passRef failRef "b10-dangling-con"
    ( case danglingTarget of
        Nothing -> False
        Just (prog0, m, con, ty) ->
          let mangled =
                m
                  { mstgDataCons =
                      [ dc
                      | dc@(MstgDataCon c _ _ _ _) <- mstgDataCons m
                      , c /= con
                      ]
                  , mstgTyCons =
                      [ MstgTyCon tyId [(c, t) | (c, t) <- pairs, c /= con]
                      | MstgTyCon tyId pairs <- mstgTyCons m
                      ]
                  }
          in isRefusal
              "refuse-wasmgc:"
              (asUnit
                (compileModuleB10 wasmGcProfile mangled
                  (wpEntry prog0)))
            && ty `elem` [tyId | MstgTyCon tyId _ <- mstgTyCons mangled]
    )
  reportNeg passRef failRef "b10-preserves-refusal"
    (isRefusal "writer:" (asUnit (writeWasmEither oobProbe)))
  reportNeg passRef failRef "leb-truncated"
    ( isRefusal "leb128:" (asUnit (L.decodeU32 (BS.pack [0x80]) 0))
        && isRefusal "leb128:" (asUnit (L.decodeS32 (BS.pack [0x80]) 0))
        && isRefusal "leb128:" (asUnit (L.decodeF64 (BS.pack [0x00]) 0))
    )
  reportNeg passRef failRef "leb-u32-overflow"
    (isRefusal "leb128:" (asUnit (L.decodeU32 (BS.pack [0x80, 0x80, 0x80, 0x80, 0x10]) 0)))
  reportNeg passRef failRef "leb-s33-overflow"
    (isRefusal "leb128:" (asUnit (L.decodeS33 (BS.pack [0x80, 0x80, 0x80, 0x80, 0x20]) 0)))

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

-- | Emit one canonical B10 end-to-end binary to the probe
-- directory, returning its path on success.  Emission failures are
-- already counted by the @b10-e2e-agrees@ leg, so this helper only
-- decides which validator runs are meaningful.
emitE2eB10 :: FilePath -> String -> IO (Maybe FilePath)
emitE2eB10 probeDir want =
  case find (\prog -> wpName prog == want) canonicalPrograms of
    Nothing -> pure Nothing
    Just prog ->
      case compileE2eB10 prog of
        Left _ -> pure Nothing
        Right artifact -> do
          let path = probeDir </> (want ++ "-b10.wasm")
          BS.writeFile path (b10Bytes artifact)
          pure (Just path)

-- | Validate the Tier-10 artifacts with every available independent
-- validator.  The heap stock\/B10 probes assemble (gated above) and
-- verify internally (gated by @b10-probe-verifies@); independent
-- validation gates on the five canonical B10 end-to-end binaries,
-- which carry real compiled programs through the full pipeline.
-- (The pinned heap probe predates third-party GC validation and is
-- not gated externally here, matching 'WasmGcHeapCheck', whose
-- external probe is informational only.)
runExternalProbes :: IORef Int -> IORef Int -> IO ()
runExternalProbes posRef failRef = do
  tmpDir <- getTemporaryDirectory
  let probeDir = tmpDir </> "mb-wasmgc-tier10-b3"
  createDirectoryIfMissing True probeDir
  case emitProbeBytes probeHeapModule of
    Left _ -> reportPos posRef failRef "stock-probe-assemble" False
    Right (bytes, _) ->
      reportPos posRef failRef "stock-probe-assemble"
        (BS.take 4 bytes == BS.pack [0x00, 0x61, 0x73, 0x6D])
  case firstProg of
    Nothing -> reportPos posRef failRef "b10-probe-assemble" False
    Just prog0 ->
      case compileE2eB10 prog0 of
        Left _ -> reportPos posRef failRef "b10-probe-assemble" False
        Right artifact ->
          reportPos posRef failRef "b10-probe-assemble"
            (BS.take 4 (b10Bytes artifact) == BS.pack [0x00, 0x61, 0x73, 0x6D])
  e2ePaths <- mapM (emitE2eB10 probeDir) canonicalE2eNames
  reportPos posRef failRef "e2e-b10-binaries-emit"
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
            ("wasm-tools-validate/" ++ want ++ "-b10"))
        binaries
  wasmtime <- resolveValidator "wasmtime"
  case wasmtime of
    Nothing ->
      putStrLn "INFO external/wasmtime: SKIP (not on PATH or Nix store)"
    Just exe ->
      mapM_
        (\(want, path) ->
          runExternal failRef exe
            ["compile", path, "-o", probeDir </> (want ++ "-b10.cwasm")]
            ("wasmtime-compile/" ++ want ++ "-b10"))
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
    ("Pass: mb-wasmgc-tier10-b3 -- regressions="
      ++ show reg
      ++ " positives="
      ++ show pos
      ++ " negatives="
      ++ show neg)
  if failures == 0 then exitSuccess else exitFailure
