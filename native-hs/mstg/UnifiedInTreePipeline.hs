-- SPDX-License-Identifier: Apache-2.0
{-# LANGUAGE GADTs #-}
{-# LANGUAGE LambdaCase #-}
-- | Direct in-memory @GHC.Driver.Pipeline@ MSTG 3.0 backend hook
-- (@native-hs/mstg@).
--
-- This module is the auditable in-tree cutover target: instead of
-- serializing @.jstg.json@ and shelling out to an external @java@
-- code generator, it intercepts post-@unarise@ @[CgStgTopBinding]@
-- directly inside GHC's compilation pipeline through the public
-- 'Hooks' ('stgToCmmHook' for capture plus a 'runPhaseHook' that
-- neutralizes the downstream object\/assembler phases, mirroring
-- 'PureJvmBootLinker.compileHsToMstg'), then runs the shared
-- @GHC.StgToMstg -> MstgLint -> MstgOpt -> ClassFileWriter \/
-- CilDllWriter \/ WasmGcBinaryWriter@ lowering in memory.
--
-- Supported flags (TODO.md:76):
--
-- * @-ddump-mstg-core@: dump the post-optimization module and continue.
-- * @-ddump-mstg@ \/ @--dump-mstg@: dump the pre-optimization module.
-- * @-ddump-bmstg@ \/ @--dump-bmstg@: dump the post-optimization module
--   as a clean binary @.bmstg@ frame.
-- * @--mstg-out DIR@: write per-module canonical @.mstg@ files.
-- * @.mstg@ \/ @.bmstg@ inputs, @-x mstg@ \/ @-x bmstg@ overrides.
-- * @--from-mstg[=IN|-]@: resumable-IR re-entry (Goal 0037): auto-detect
--   @.bmstg@ vs @.mstg@ bytes from a file or @stdin@ (@-@), so in-memory
--   stages compose as @ghc | ghc | ghc@ with byte-identical results.
--   The caller reads @stdin@ and passes its bytes as the @-@ input to
--   'resolveInTreeInputs' ('decodeResumableBytes'); 'encodeResumableBytes'
--   re-freezes either projection for the next stage.
-- * @-dmstg-lint@ (default) \/ @-fno-mstg-lint@: lint boundary switch.
-- * @--opt-mstg[=PASSES]@: 'MstgOpt' pass selection (default: full).
--
-- Backwards-compatible aliases: @-ddump-jstg@ (spelling of
-- @-ddump-mstg@), @--jstg-out DIR@ (spelling of @--mstg-out DIR@),
-- @.jstg@ inputs and @-x jstg@ (decoded through the same adapter).
--
-- Only @base@, @bytestring@, @containers@, @directory@, @filepath@,
-- @ghc@ and @ghc-boot@ are used besides the sibling MSTG
-- packages. The only @IO@ is file reads\/writes and the GHC API
-- session itself: zero subprocesses, zero @java@\/@python@ at
-- compile time ('INV-COMP-006').
module UnifiedInTreePipeline
  ( InTreeToolchain (..)
  , InTreeOptions (..)
  , defaultInTreeOptions
  , parseInTreeFlags
  , InTreeInputs (..)
  , resolveInTreeInputs
  , decodeResumableBytes
  , encodeResumableBytes
  , decodeResumableStream
  , encodeResumableStream
  , compileInTreeModules
  , applyInTreeOpt
  , writeInTreeOutputs
  , linkInTreeTargets
  , sortLinkTargets
  , parseLinkTargetsStrict
  , renderInTreeManifest
  , validateInTreeJobs
  , validateLinkLegBinding
  , inTreePipelineStages
  , validatePipelineStages
  , refuseLegacyShims
  , inTreeFlagTable
  , unifiedCasFingerprint
  , persistUnifiedModules
  , lookupUnifiedModule
  ) where

import qualified Data.ByteString as BS
import Control.Exception (IOException, SomeException, try)
import Control.Monad (forM_, unless)
import Control.Monad.IO.Class (liftIO)
import Data.IORef (IORef, modifyIORef', newIORef, readIORef)
import Data.List (isInfixOf, isPrefixOf, isSuffixOf, nub, sort, sortBy)

import qualified Data.Set as Set
import Data.Maybe (fromMaybe)
import System.Directory (createDirectoryIfMissing, doesFileExist)
import System.FilePath ((</>), takeBaseName, takeFileName)

import qualified GHC as G
import GHC.Driver.Env (hsc_all_home_unit_ids, hsc_hooks, hsc_logger)
import qualified GHC.Driver.Make as Make
import GHC.Driver.Messager (Messager, batchMsg, batchMultiMsg)
import GHC.Driver.Hooks (Hooks (..))
import GHC.Driver.Monad (getSession, modifySession)
import GHC.Driver.Pipeline (runPhase)
import GHC.Driver.Pipeline.Phases (PhaseHook (..), TPhase (..))
import GHC.Driver.Session
  ( DynFlags (..)
  , GeneralFlag (..)
  , gopt_set
  )
import GHC.Platform (Platform)
import GHC.StgToCmm.Config (stgToCmmOmitIfPragmas, stgToCmmPlatform, stgToCmmThisModule)
import GHC.StgToCmm.Closure (mkConLFInfo, mkLFReEntrant, mkLFStringLit, mkLFThunk)
import GHC.StgToCmm.Layout (mkArgDescr)
import GHC.StgToCmm.Types (LambdaFormInfo (..), ModuleLFInfos)
import GHC.Types.Basic (TopLevelFlag (TopLevel))
import GHC.Types.Id (Id, idName, idType)
import GHC.Types.Name.Env (mkNameEnv)
import GHC.Types.SrcLoc (noLoc)
import GHC.Types.Unique.Supply (initUniqSupply)
import GHC.Types.Var.Set (isEmptyDVarSet)
import GHC.Unit.Module (moduleName, moduleNameString)
import GHC.Stg.Syntax (CgStgRhs, CgStgTopBinding, GenStgBinding (..), GenStgRhs (..), GenStgTopBinding (..))
import GHC.Utils.Outputable (ppr, text, (<+>))
import GHC.Utils.Panic (assertPpr)
import GHC.Version (cProjectVersion)
import GHC.Driver.Errors.Types (GhcMessage (GhcDriverMessage))
import GHC.Types.Error (isEmptyMessages, mkUnknownDiagnostic)
import GHC.Types.SourceError (throwErrors)

import JvmRtsAbi (RtsAbi, defaultRtsAbi, parseRtsAbi)
import MstgAst (MstgModule (..), jvm25Profile)
import MstgBridge (toJstgDoc)
import MstgCodec (binaryMagic, freezeBinary, freezeText, thawAny)
import MstgDriverPipeline (resolvePasses)
import UnifiedReuse (ReuseReport (..), emptyReuseReport, writeBytesReuse)
import MstgLint (LintError (..), enforceLintBoundary, lintMessage, lintScope)
import MstgOpt (MstgOptEnv (..), defaultOptEnv, runMstgPipeline)
import UnifiedTargetSettings (BackendLeg (..), backendLegName, linkTargetLeg, parseCompilerEpoch, parseJobsFlag)
import InTreeMstgPipeline (CompiledModule (..), compiledModuleUnit)
import PkgCasFormat (PkgCasError (..))
import PkgCasWriter
  ( CasFingerprint (..)
  , CasLoaded (..)
  , CasStoreResult (..)
  , loadCasModule
  , mkCasFingerprint
  , storeCasModule
  )
import StgToMstg (StgInput (..), exportMstgModule)
import UnifiedMstgPhasePipe
  ( InputLang (..)
  , decodeInputBytes
  , resolveInputLang
  )
import UnifiedMultiTargetLink
  ( LinkArtifact (..)
  , LinkOptions (..)
  , LinkTarget (..)
  , linkModules
  , linkTargetName
  , linkTargetProfile
  , parseLinkTarget
  , prepareForLink
  )

-- | One-line rendering of a lint error.
lintText :: LintError -> String
lintText err = "[" ++ lintScope err ++ "] " ++ lintMessage err

-- ---------------------------------------------------------------------------
-- Toolchain and options
-- ---------------------------------------------------------------------------

-- | Pinned-GHC toolchain coordinates for one in-tree capture session.
data InTreeToolchain = InTreeToolchain
  { ittLibdir :: FilePath
  -- ^ Pinned GHC libdir (@ghc --print-libdir@).
  , ittOpt :: String
  -- ^ Optimization flag for the STG producer (for example @"-O1"@).
  } deriving (Eq, Show)

-- | In-tree pipeline options: exactly the TODO.md:76 flag surface.
data InTreeOptions = InTreeOptions
  { itoDumpMstgCore :: Bool
  -- ^ @-ddump-mstg-core@: dump the post-optimization module.
  , itoDumpMstg :: Bool
  -- ^ @-ddump-mstg@ (and the @-ddump-jstg@ alias): dump the
  -- pre-optimization module.
  , itoMstgOut :: Maybe FilePath
  -- ^ @--mstg-out DIR@ (and the @--jstg-out@ alias): write per-module
  -- canonical @.mstg@ files.
  , itoOptPasses :: Maybe [String]
  -- ^ @--opt-mstg[=PASSES]@: pass selection ('Nothing' selects the
  -- default full 6-pass pipeline).
  , itoLint :: Bool
  -- ^ @-dmstg-lint@ ('True', the default) versus @-fno-mstg-lint@.
  , itoLangOverride :: Maybe String
  -- ^ @-x mstg@ \/ @-x bmstg@ \/ @-x jstg@ input language override.
  , itoRtsAbi :: RtsAbi
  -- ^ @--rts-abi=bridge|production@: JVM runtime ABI selection
  -- ('JvmRtsAbi'); production targets the canonical @ghcjvm.rts.*@
  -- ABI and never embeds the toy @bridge\/rt@ runtime.
  , itoReuseAbi :: Bool
  -- ^ @--reuse-abi@: reuse cached codegen entries whose content
  -- digest matches (CAS hit); re-emit on miss.
  , itoRegenCodegen :: Bool
  -- ^ @--regen-codegen@: force re-emission and refresh cached
  -- entries (mutually exclusive with @--reuse-abi@).
  , itoFromMstg :: Maybe FilePath
  -- ^ @--from-mstg[=IN|-]@: resumable-IR re-entry source in auto
  -- format (@Just \"-\"@ is @stdin@, whose bytes the caller supplies
  -- to 'resolveInTreeInputs' under the name @\"-\"@; 'Nothing' means
  -- ordinary positional inputs).
  , itoDumpBmstg :: Bool
  -- ^ @-ddump-bmstg@ (and the @--dump-bmstg@ alias): dump the
  -- post-optimization module as a clean binary @.bmstg@ frame.
  , itoPkgCasDir :: Maybe FilePath
  -- ^ @--pkg-cas DIR@: '@.pkg-cas@' CAS directory for multi-module
  -- persistence' ('persistUnifiedModules' \/ 'lookupUnifiedModule').
  , itoCasEpoch :: Maybe String
  -- ^ @--cas-epoch=STAMP@: INV-COMP-008 compiler epoch stamp mixed
  -- into every CAS key (validated by 'parseCompilerEpoch').
  } deriving (Eq, Show)

-- | Defaults: no dumps, no @--mstg-out@, default pipeline, lint on.
defaultInTreeOptions :: InTreeOptions
defaultInTreeOptions = InTreeOptions
  { itoDumpMstgCore = False
  , itoDumpMstg = False
  , itoMstgOut = Nothing
  , itoOptPasses = Nothing
  , itoLint = True
  , itoLangOverride = Nothing
  , itoRtsAbi = defaultRtsAbi
  , itoReuseAbi = False
  , itoRegenCodegen = False
  , itoFromMstg = Nothing
  , itoDumpBmstg = False
  , itoPkgCasDir = Nothing
  , itoCasEpoch = Nothing
  }

-- | Parse in-tree driver flags plus input paths. Unknown flags are
-- refused; the first @--@ ends flag parsing (remaining arguments are
-- paths). A bare @-@ (stdin) positional is refused here: stdin enters
-- resumable-IR mode through @--from-mstg -@, and callers read stdin
-- themselves, passing its bytes via 'resolveInTreeInputs' under the
-- name @\"-\"@ (auto-detected by 'decodeResumableBytes').
parseInTreeFlags :: [String] -> Either String (InTreeOptions, [FilePath])
parseInTreeFlags = go defaultInTreeOptions []
  where
    go opts paths [] = finish opts (reverse paths)
    go opts paths ("--" : rest) = finish opts (reverse paths ++ rest)
    go opts paths (arg : rest)
      | arg == "-ddump-mstg-core" = go (opts {itoDumpMstgCore = True}) paths rest
      | arg == "-ddump-mstg" = go (opts {itoDumpMstg = True}) paths rest
      | arg == "--dump-mstg" = go (opts {itoDumpMstg = True}) paths rest
      | arg == "-ddump-bmstg" = go (opts {itoDumpBmstg = True}) paths rest
      | arg == "--dump-bmstg" = go (opts {itoDumpBmstg = True}) paths rest
      | arg == "-ddump-jstg" = go (opts {itoDumpMstg = True}) paths rest
      | arg == "--from-mstg" = case rest of
          (val : more)
            | val == "-" || not ("-" `isPrefixOf` val) ->
                withFrom opts (Just val) paths more
          _ -> withFrom opts (Just "-") paths rest
      | "--from-mstg=" `isPrefixOf` arg =
          let val = drop (length "--from-mstg=") arg
          in if null val
            then Left "empty argument to --from-mstg"
            else withFrom opts (Just val) paths rest
      | arg == "-dmstg-lint" = go (opts {itoLint = True}) paths rest
      | arg == "-fno-mstg-lint" = go (opts {itoLint = False}) paths rest
      | arg == "--pkg-cas" = need1 "--pkg-cas" rest $ \val more ->
          go (opts {itoPkgCasDir = Just val}) paths more
      | "--pkg-cas=" `isPrefixOf` arg =
          go (opts {itoPkgCasDir = Just (drop (length "--pkg-cas=") arg)}) paths rest
      | arg == "--cas-epoch" = need1 "--cas-epoch" rest $ \val more ->
          withEpoch opts val paths more
      | "--cas-epoch=" `isPrefixOf` arg =
          withEpoch opts (drop (length "--cas-epoch=") arg) paths rest
      | arg == "--reuse-abi" = go (opts {itoReuseAbi = True}) paths rest
      | arg == "--regen-codegen" = go (opts {itoRegenCodegen = True}) paths rest
      | "--rts-abi=" `isPrefixOf` arg = case parseRtsAbi (drop (length "--rts-abi=") arg) of
          Left why -> Left why
          Right abi -> go (opts {itoRtsAbi = abi}) paths rest
      | arg == "--rts-abi" =
          Left "missing argument to --rts-abi (want bridge|production)"
      | arg == "--opt-mstg" = go (opts {itoOptPasses = Nothing}) paths rest
      | "--opt-mstg=" `isPrefixOf` arg =
          go (opts {itoOptPasses = Just (splitOpt (drop (length "--opt-mstg=") arg))}) paths rest
      | arg == "--mstg-out" = need1 "--mstg-out" rest $ \val more ->
          go (opts {itoMstgOut = Just val}) paths more
      | "--mstg-out=" `isPrefixOf` arg =
          go (opts {itoMstgOut = Just (drop (length "--mstg-out=") arg)}) paths rest
      | arg == "--jstg-out" = need1 "--jstg-out" rest $ \val more ->
          go (opts {itoMstgOut = Just val}) paths more
      | "--jstg-out=" `isPrefixOf` arg =
          go (opts {itoMstgOut = Just (drop (length "--jstg-out=") arg)}) paths rest
      | arg == "-x" = need1 "-x" rest $ \val more ->
          go (opts {itoLangOverride = Just val}) paths more
      | "-x" `isPrefixOf` arg && length arg > 2 =
          go (opts {itoLangOverride = Just (drop 2 arg)}) paths rest
      | "-" `isPrefixOf` arg = Left ("unknown in-tree flag: " ++ arg)
      | otherwise = go opts (arg : paths) rest
    need1 _ [] _ = Left "missing argument to flag"
    need1 _ (val : more) k = k val more
    -- CAS epoch stamps fail closed at parse time (INV-COMP-008):
    -- a malformed stamp never reaches a key derivation.
    withEpoch opts val paths more = case parseCompilerEpoch val of
      Left err -> Left err
      Right _ -> go (opts {itoCasEpoch = Just val}) paths more
    -- @--from-mstg@ records the resumable-IR source and selects the
    -- @auto@ decode door unless an explicit @-x@ was already given
    -- (a later @-x@ still wins by ordinary parse order). At most one
    -- source: a second @--from-mstg@ fails closed here.
    withFrom opts mSrc paths rest = case (itoFromMstg opts, mSrc) of
      (Just _, _) -> Left "at most one --from-mstg source"
      (_, Just "") -> Left "empty argument to --from-mstg"
      (_, src) -> go (opts {itoFromMstg = src, itoLangOverride = autoLang}) paths rest
        where
          autoLang = case itoLangOverride opts of
            Nothing -> Just "auto"
            current -> current
    finish opts paths
      | itoReuseAbi opts && itoRegenCodegen opts =
          Left "cannot combine --reuse-abi with --regen-codegen"
      | itoFromMstg opts /= Nothing && not (null paths) =
          Left "cannot combine --from-mstg with positional inputs"
      | otherwise = Right (opts, paths)
    splitOpt [] = []
    splitOpt txt =
      let (field, rest) = break (== ',') txt
      in field : case rest of
        [] -> []
        (_ : more) -> splitOpt more

-- | The supported flag table: @(spelling, meaning)@, primary flags
-- first, backwards-compatible aliases after the marker.
inTreeFlagTable :: [(String, String)]
inTreeFlagTable =
  [ ("-ddump-mstg-core", "dump the post-optimization module and continue")
  , ("-ddump-mstg", "dump the pre-optimization module")
  , ("--mstg-out DIR", "write per-module canonical .mstg files")
  , ("-dmstg-lint", "fail closed on lint violations (default)")
  , ("-fno-mstg-lint", "skip the pre/post-pass lint boundary")
  , ("--opt-mstg[=PASSES]", "select the MstgOpt pass pipeline")
  , ("--rts-abi=bridge|production", "JVM runtime ABI (default: bridge)")
  , ("--pkg-cas DIR", ".pkg-cas CAS directory (multi-module persistence)")
  , ("--cas-epoch=STAMP", "INV-COMP-008 epoch stamp in every CAS key")
  , ("--reuse-abi", "reuse cached codegen entries on CAS hit")
  , ("--regen-codegen", "force re-emission and refresh cached entries")
  , ("-x mstg|bmstg", "MSTG input language override")
  , ("-- aliases --", "backwards-compatible spellings")
  , ("-ddump-jstg", "spelling of -ddump-mstg")
  , ("--jstg-out DIR", "spelling of --mstg-out DIR")
  , ("-x jstg", "JSTG input language override")
  ]

-- ---------------------------------------------------------------------------
-- Inputs: .mstg / .bmstg / .jstg decode
-- ---------------------------------------------------------------------------

-- | Named raw inputs for 'resolveInTreeInputs'.
data InTreeInputs = InTreeInputs
  { iiName :: FilePath
  -- ^ Display name (used in diagnostics).
  , iiBytes :: BS.ByteString
  -- ^ Raw file bytes.
  } deriving (Eq, Show)

-- | Auto-detecting resumable-IR decode: @BMSTG@ magic selects the
-- binary codec, anything else canonical @.mstg@ text (both fail
-- closed on corrupt headers, truncation, version mismatch and
-- trailing bytes). This is the pure re-entry door behind
-- @--from-mstg@ \/ @-@ streaming: pipe stages in, in-memory stage out.
decodeResumableBytes :: BS.ByteString -> Either String MstgModule
decodeResumableBytes = thawAny

-- | Re-freeze a module for the next pipe stage: 'True' emits the
-- clean binary @.bmstg@ frame, 'False' the canonical @.mstg@ text.
-- Round-trip idempotence: @encodeResumableBytes b (thaw result)@
-- reproduces the single-shot bytes of the same projection.
encodeResumableBytes :: Bool -> MstgModule -> BS.ByteString
encodeResumableBytes True = freezeBinary
encodeResumableBytes False = freezeText

-- Note [W282 Multi-Module Resumable Stream]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- A multi-module compile emits one canonical frame per home module
-- (@ghc --dump-bmstg -@ over @Lib.hs Main.hs@), so the stdout pipe
-- carries /concatenated/ frames while 'decodeResumableBytes' admits
-- exactly one module and refuses the rest as "trailing bytes": the
-- pipe door could resume a single module but never a package.
-- 'decodeResumableStream' splits the stream frame by frame: a binary
-- frame ends at the next @BMSTG@ magic (or EOF), a text frame at the
-- next newline-terminated line boundary (or EOF), and each candidate
-- frame must decode canonically (re-freeze byte-identical), so a
-- magic\/newline inside a payload string is skipped as a false
-- boundary and truncation, corruption or non-canonical bytes fail
-- closed naming the frame. 'encodeResumableStream' is its exact
-- inverse, so @encodeResumableStream b (decodeResumableStream s) == s@
-- for every accepted stream and stages compose as @ghc | ghc | ghc@
-- over whole packages, not just single modules.
-- See Note [W282 Multi-Module Resumable Stream].

-- | Decode a concatenated resumable-IR stream (one canonical
-- @.bmstg@\/@.mstg@ frame per module) into every module, in stream
-- order. Empty, truncated, corrupt, or non-canonical frames fail
-- closed with the 1-based frame number named.
decodeResumableStream :: BS.ByteString -> Either String [MstgModule]
decodeResumableStream bytes
  | BS.null bytes = Left "resumable stream: empty stream (want at least one .bmstg/.mstg frame)"
  | otherwise = go bytes (1 :: Int)
  where
    go rest n
      | BS.null rest = Right []
      | otherwise = do
          (mm, frameLen) <- decodeFirstFrame n rest
          (mm :) <$> go (BS.drop frameLen rest) (n + 1)
    decodeFirstFrame n rest =
      case firstFrameOf rest of
        Just (mm, frameLen) -> Right (mm, frameLen)
        Nothing -> Left ("resumable stream frame " ++ show n ++ ": " ++ singleError rest)
    singleError rest = case decodeResumableBytes rest of
      Left err -> err
      Right _ -> "non-canonical frame (re-frozen bytes differ from the stream)"
    firstFrameOf rest = case search candidates of
      hit@(Just _) -> hit
      Nothing
        | isBinary rest -> boundarySearch 8 (BS.length rest)
        | otherwise -> Nothing
      where
        isBinary bs = BS.take 5 bs == BS.pack [0x42, 0x4D, 0x53, 0x54, 0x47]
        -- Fallback boundary search for a binary frame followed by
        -- non-frame bytes (no next magic to bound it): prefix decodes
        -- fail as truncated below the frame end and as trailing-bytes
        -- above it, so binary search finds the exact canonical end
        -- in O(log n) probes instead of trusting the garbage tail.
        boundarySearch lo hi
          | lo > hi = Nothing
          | otherwise = case decodeResumableBytes (BS.take mid rest) of
              Right mm | freezeBinary mm == BS.take mid rest -> Just (mm, mid)
              Left err | "trailing bytes" `isInfixOf` err -> boundarySearch lo (mid - 1)
              _ -> boundarySearch (mid + 1) hi
          where
            mid = (lo + hi) `div` 2
        search [] = Nothing
        search (end : ends) = case decodeResumableBytes (BS.take end rest) of
          Right mm | encodeFrame mm == BS.take end rest -> Just (mm, end)
          _ -> search ends
        encodeFrame mm
          | BS.take 5 rest == BS.pack [0x42, 0x4D, 0x53, 0x54, 0x47] = freezeBinary mm
          | otherwise = freezeText mm
        candidates
          | BS.take 5 rest == BS.pack [0x42, 0x4D, 0x53, 0x54, 0x47] =
              [i | i <- [8 .. BS.length rest - 1], binaryMagic `BS.isPrefixOf` BS.drop i rest]
                ++ [BS.length rest]
          | otherwise =
              [ i + 1
              | i <- [0 .. BS.length rest - 1]
              , BS.index rest i == 0x0A
              , i + 1 == BS.length rest || BS.index rest (i + 1) == 0x28
              ]

-- | Freeze every module for the next pipe stage as one concatenated
-- canonical stream: 'True' emits binary @.bmstg@ frames, 'False'
-- canonical @.mstg@ text frames. The exact inverse of
-- 'decodeResumableStream'.
encodeResumableStream :: Bool -> [MstgModule] -> BS.ByteString
encodeResumableStream binary = BS.concat . map (encodeResumableBytes binary)

-- | Decode named IR inputs under the target profile and the @-x@
-- override. @.hs@ inputs are refused here: they enter through
-- 'compileInTreeModules' (PhaseHs). The stdin name @\"-\"@ and the
-- @\"auto\"@ override (set by @--from-mstg@) decode through
-- 'decodeResumableStream' plus the same lint boundary as every other
-- serialized input, since a suffix cannot be read off a stream: a
-- multi-module stdout pipe expands to one row per frame (the first
-- keeps the input name, later frames are @name#2@, @name#3@, ...),
-- so a whole package resumes from the single stdin stream
-- (see Note [W282 Multi-Module Resumable Stream]).
resolveInTreeInputs
  :: LinkTarget -> Maybe String -> [InTreeInputs] -> Either String [(FilePath, MstgModule)]
resolveInTreeInputs target langOpt = fmap concat . mapM decodeOne
  where
    profile = linkTargetProfile target
    decodeOne (InTreeInputs name bytes)
      | name == "-" || langOpt == Just "auto" = decodeAuto name bytes
      | otherwise = case resolveInputLang langOpt name of
          Left err -> Left (name ++ ": " ++ err)
          Right LangHs -> Left (name ++ ": .hs inputs need compileInTreeModules (PhaseHs)")
          Right LangLhs -> Left (name ++ ": .lhs inputs need compileInTreeModules (PhaseHs)")
          Right lang -> case decodeInputBytes profile lang bytes of
            Left err -> Left (name ++ ": " ++ err)
            Right mm -> case enforceLintBoundary "decode" True mm of
              Left errs -> Left (name ++ ": " ++ unlines (map lintText errs))
              Right checked -> Right [(name, checked)]
    decodeAuto name bytes = case decodeResumableStream bytes of
      Left err -> Left (name ++ ": " ++ err)
      Right mms -> mapM lintOne (zip [(1 :: Int) ..] mms)
      where
        lintOne (n, mm) = case enforceLintBoundary "decode" True mm of
          Left errs -> Left (streamName n ++ ": " ++ unlines (map lintText errs))
          Right checked -> Right (streamName n, checked)
        streamName 1 = name
        streamName n = name ++ "#" ++ show n

-- ---------------------------------------------------------------------------
-- GHC session: post-unarise STG capture through public Hooks
-- ---------------------------------------------------------------------------

-- | Compile @.hs@ sources in memory through the pinned GHC API: one
-- 'G.runGhc' session whose 'stgToCmmHook' calls
-- 'StgToMstg.exportMstgModule' directly on the codegen-input STG and
-- whose 'runPhaseHook' neutralizes the downstream native
-- object\/assembler phases (zero external @clang@\/@as@\/@ld@
-- spawns). Returns @(module-name, 'MstgModule')@ pairs, failing
-- closed on any GHC, lint, or missing-module error.
compileInTreeModules
  :: InTreeToolchain -> FilePath -> [(FilePath, String)] -> IO (Either String [(String, MstgModule)])
compileInTreeModules tc tmpRoot sources = do
  createDirectoryIfMissing True tmpRoot
  let objDir = tmpRoot </> "obj"
      hiDir = tmpRoot </> "hi"
  createDirectoryIfMissing True objDir
  createDirectoryIfMissing True hiDir
  forM_ sources $ \(rel, content) -> writeFile (tmpRoot </> rel) content
  let files = [tmpRoot </> rel | (rel, _) <- sources]
      wanted = [takeBaseName rel | (rel, _) <- sources]
  outcome <- try (G.runGhc (Just (ittLibdir tc)) $ do
    env0 <- getSession
    df0 <- G.getSessionDynFlags
    (df1, _leftover, _warns) <- G.parseDynamicFlags (hsc_logger env0) df0 (map noLoc [ittOpt tc, "-no-link", "-i" ++ tmpRoot])
    liftIO (initUniqSupply (initialUnique df1) (uniqueIncrement df1))
    let df2 = df1 { objectDir = Just objDir, hiDir = Just hiDir }
    _ <- G.setSessionDynFlags (gopt_set df2 Opt_ForceRecomp)
    targets <- mapM (\f -> G.guessTarget f Nothing Nothing) files
    G.setTargets targets
    installNoAsmPhaseHook
    pending <- liftIO (newIORef [])
    failures <- liftIO (newIORef [])
    installCaptureHook pending failures
    messager <- batchMessager
    (depErrs, graph) <- G.depanalE mkUnknownDiagnostic (Just messager) [] False
    res <- Make.load' Make.noIfaceCache G.LoadAllTargets mkUnknownDiagnostic (Just messager) graph
    unless (isEmptyMessages depErrs) (throwErrors (GhcDriverMessage <$> depErrs))
    held <- liftIO (readIORef pending)
    failed <- liftIO (readIORef failures)
    pure (res, held, failed)
    ) :: IO (Either SomeException (G.SuccessFlag, [(String, MstgModule)], [(String, [String])]))
  pure (finishLoad wanted outcome)

-- | Neutralize downstream native object\/assembler phases since STG was
-- already captured in memory (zero external @clang@\/@as@\/@ld@ spawns).
installNoAsmPhaseHook :: G.Ghc ()
installNoAsmPhaseHook = do
  env <- getSession
  let prior = runPhaseHook (hsc_hooks env)
      runPrior :: TPhase a -> IO a
      runPrior tp = case prior of
        Nothing -> runPhase tp
        Just (PhaseHook h) -> h tp
      hooked :: TPhase a -> IO a
      hooked tp = case tp of
        T_LlvmOpt _ _ f -> pure f
        T_LlvmLlc _ _ f -> pure f
        T_LlvmMangle _ _ f -> pure f
        T_LlvmAs _ _ _ _ f -> pure f
        T_As _ _ _ _ f -> pure f
        T_MergeForeign _ _ f _ -> pure f
        _ -> runPrior tp
  modifySession (\e -> e {hsc_hooks = (hsc_hooks e) {runPhaseHook = Just (PhaseHook hooked)}})

-- | Interpret one 'G.runGhc' outcome fail-closed.
finishLoad :: [String] -> Either SomeException (G.SuccessFlag, [(String, MstgModule)], [(String, [String])]) -> Either String [(String, MstgModule)]
finishLoad _ (Left ex) = Left ("in-tree ghc: " ++ show ex)
finishLoad wanted (Right (res, held, failed))
  | not (G.succeeded res) = Left "in-tree ghc: load failed"
  | not (null failed) = Left ("in-tree ghc: module failures: " ++ unwords (map fst failed))
  | not (null missing) = Left ("in-tree ghc: no MSTG module for: " ++ unwords missing)
  | otherwise = Right held
  where
    -- See Note [B3 Mstg Omni Perf]: one 'Set' of held names plus a
    -- single 'filter' (was @w `notElem` map fst held@ per wanted
    -- module: O(W*H)).
    heldNames = Set.fromList (map fst held)
    missing = filter (`Set.notMember` heldNames) wanted

-- | Install the capture 'stgToCmmHook': direct lowering plus
-- 'lintModule', recording successes and failures.
installCaptureHook :: IORef [(String, MstgModule)] -> IORef [(String, [String])] -> G.Ghc ()
installCaptureHook pending failures =
  modifySession (\e -> e {hsc_hooks = (hsc_hooks e) {stgToCmmHook = Just hook}})
  where
    hook cfg _ipm tycons _ccs binds = do
      let this = stgToCmmThisModule cfg
          name = moduleNameString (moduleName this)
          sinput = StgInput
            { siModule = this
            , siOpt = "-O1"
            , siOptFlags = []
            , siGhcVersion = cProjectVersion
            , siFrontendVersion = "unified-intree-wo"
            , siTyCons = tycons
            , siBinds = binds
            }
      liftIO (case exportMstgModule jvm25Profile sinput of
        Left msgs -> modifyIORef' failures ((name, msgs) :)
        Right mm -> case enforceLintBoundary "capture" True mm of
          Left errs -> modifyIORef' failures ((name, map lintText errs) :)
          Right checked -> modifyIORef' pending ((name, checked) :))
      pure (if stgToCmmOmitIfPragmas cfg then mkNameEnv [] else stgLFInfos (stgToCmmPlatform cfg) binds)

-- | The batch progress messager 'G.load' uses.
batchMessager :: G.Ghc Messager
batchMessager = do
  env <- getSession
  pure (if Set.size (hsc_all_home_unit_ids env) > 1 then batchMultiMsg else batchMsg)

-- | The module's LFInfo from the actual post-STG bindings.
stgLFInfos :: Platform -> [CgStgTopBinding] -> ModuleLFInfos
stgLFInfos platform = mkNameEnv . concatMap lfInfos
  where
    lfInfos (StgTopLifted (StgNonRec binder rhs)) = [(idName binder, stgRhsLFInfo platform binder rhs)]
    lfInfos (StgTopLifted (StgRec pairs)) =
      [(idName binder, stgRhsLFInfo platform binder rhs) | (binder, rhs) <- pairs]
    lfInfos (StgTopStringLit binder _) = [(idName binder, mkLFStringLit)]

-- | LFInfo for one right-hand side.
stgRhsLFInfo :: Platform -> Id -> CgStgRhs -> LambdaFormInfo
stgRhsLFInfo platform binder rhs = case rhs of
  StgRhsClosure fvs _ update args _ _ ->
    assertPpr (isEmptyDVarSet fvs) (text "fvs:" <+> ppr fvs) $
      if null args
        then mkLFThunk (idType binder) TopLevel [] update
        else mkLFReEntrant TopLevel [] args (mkArgDescr platform args)
  StgRhsCon _ con _ _ _ _ -> mkConLFInfo con

-- ---------------------------------------------------------------------------
-- Optimize: MstgLint + MstgOpt under the flag selection
-- ---------------------------------------------------------------------------

-- | Run the flag-selected passes over one captured module: lint the
-- input when 'itoLint' holds, resolve @--opt-mstg@, run the pipeline
-- with the matching lint switch, and demand @toJstgDoc@ success so
-- backends never see an unrepresentable module. Returns the
-- @(pre-opt, post-opt)@ pair.
applyInTreeOpt :: InTreeOptions -> MstgModule -> Either String (MstgModule, MstgModule)
applyInTreeOpt opts mm = do
  -- Labelled pre/post-opt boundaries (Note [W289 Pre/Post Mstg Lint
  -- Boundary]) around the per-pass pipeline gates: the switches honour
  -- @-fno-mstg-lint@, the malformed-binder precondition holds either
  -- way, and every refusal names its stage.
  checked <- case enforceLintBoundary "pre-opt" (itoLint opts) mm of
    Left errs -> Left (unlines (map lintText errs))
    Right m -> Right m
  passes <- case resolvePasses (itoOptPasses opts) of
    Left why -> Left ("--opt-mstg: " ++ why)
    Right ps -> Right ps
  post <- case runMstgPipeline ((defaultOptEnv jvm25Profile) {envLint = itoLint opts}) passes checked of
    Left errs -> Left (unlines (map lintText errs))
    Right m -> Right m
  final <- case enforceLintBoundary "post-opt" (itoLint opts) post of
    Left errs -> Left (unlines (map lintText errs))
    Right m -> Right m
  case toJstgDoc final of
    Left err -> Left ("lower: " ++ err)
    Right _ -> Right (checked, final)

-- ---------------------------------------------------------------------------
-- Outputs: --mstg-out plus -ddump-mstg[-core]
-- ---------------------------------------------------------------------------

-- | Per-module object name: the input base name with source and IR
-- suffixes stripped plus @.mstg@. Stdin (@-@) maps to @stdin.mstg@.
inTreeObjectName :: FilePath -> FilePath
inTreeObjectName "-" = "stdin.mstg"
inTreeObjectName path = stripSrc (takeFileName path) ++ ".mstg"
  where
    stripSrc name
      | ".mstg.sexpr" `isSuffixOf` name = take (length name - length ".mstg.sexpr") name
      | ".jstg.json" `isSuffixOf` name = take (length name - length ".jstg.json") name
      | ".bmstg" `isSuffixOf` name = take (length name - length ".bmstg") name
      | ".mstg" `isSuffixOf` name = take (length name - length ".mstg") name
      | ".jstg" `isSuffixOf` name = take (length name - length ".jstg") name
      | ".lhs" `isSuffixOf` name = take (length name - length ".lhs") name
      | ".hs" `isSuffixOf` name = take (length name - length ".hs") name
      | otherwise = name

-- | Write @--mstg-out@ objects plus dumps. @--mstg-out@ carries the
-- post-optimization modules; @-ddump-mstg@ carries the pre-optimization
-- modules as @<base>.dump-mstg@; @-ddump-mstg-core@ carries the
-- post-optimization modules as @<base>.dump-mstg-core@. Dumps land in
-- @--mstg-out DIR@ when it is set, otherwise in the caller workdir.
-- Under @--reuse-abi@ byte-identical files already on disk are reused
-- (the write is skipped); the returned counts say how many were
-- emitted versus reused.
writeInTreeOutputs
  :: InTreeOptions -> FilePath -> [(FilePath, MstgModule, MstgModule)] -> IO (Either String ReuseReport)
writeInTreeOutputs opts workdir mods = do
  let outDir = case itoMstgOut opts of
        Just dir -> dir
        Nothing -> workdir
  created <- try (createDirectoryIfMissing True outDir) :: IO (Either IOException ())
  case created of
    Left ex -> pure (Left ("cannot create output directory " ++ outDir ++ ": " ++ show ex))
    Right () -> do
      results <- mapM (writeOne outDir) mods
      pure (case [err | Left err <- results] of
        (err : _) -> Left err
        -- See Note [B3 Mstg Omni Perf]: strict accumulation.
        [] -> Right (sumReports emptyReuseReport [rep | Right rep <- results]))
  where
    add (ReuseReport e1 r1) (ReuseReport e2 r2) = ReuseReport (e1 + e2) (r1 + r2)
    -- Explicit strict tail recursion over the reuse counts (total,
    -- seq-forced accumulator).
    sumReports acc [] = acc
    sumReports acc (r : rs) =
      let acc' = add acc r
       in acc' `seq` sumReports acc' rs
    writeOne outDir (name, pre, post) = do
      let base = inTreeObjectName name
          wantOut = itoMstgOut opts /= Nothing
          wantPre = itoDumpMstg opts
          wantPost = itoDumpMstgCore opts
          wantBin = itoDumpBmstg opts
          reuse = itoReuseAbi opts
      r1 <- if wantOut then writeCounted reuse (outDir </> base) (freezeText post) else pure (Right emptyReuseReport)
      r2 <- if wantPre then writeCounted reuse (outDir </> base ++ ".dump-mstg") (freezeText pre) else pure (Right emptyReuseReport)
      r3 <- if wantPost then writeCounted reuse (outDir </> base ++ ".dump-mstg-core") (freezeText post) else pure (Right emptyReuseReport)
      r4 <- if wantBin then writeCounted reuse (outDir </> base ++ ".dump-bmstg") (freezeBinary post) else pure (Right emptyReuseReport)
      pure (add4 r1 r2 r3 r4)
    add4 (Right a) (Right b) (Right c) (Right d) = Right (add (add (add a b) c) d)
    add4 (Left err) _ _ _ = Left err
    add4 _ (Left err) _ _ = Left err
    add4 _ _ (Left err) _ = Left err
    add4 _ _ _ (Left err) = Left err
    writeCounted reuse path bytes = do
      res <- writeBytesReuse reuse path bytes
      pure (case res of
        Left err -> Left err
        Right True -> Right (ReuseReport 1 0)
        Right False -> Right (ReuseReport 0 1))

-- ---------------------------------------------------------------------------
-- Link: per-target artifacts through UnifiedMultiTargetLink
-- ---------------------------------------------------------------------------

-- | Merge, optionally optimize, and link the post-optimization modules
-- to every requested bound target. The entry defaults to @main@.
linkInTreeTargets
  :: InTreeOptions -> LinkOptions -> [LinkTarget] -> [MstgModule] -> Either String [LinkArtifact]
linkInTreeTargets opts linkOpts targets mods = do
  _ <- case (itoReuseAbi opts, itoRegenCodegen opts) of
    (True, True) -> Left "link: cannot combine --reuse-abi with --regen-codegen"
    _ -> Right ()
  -- See Note [W183 Deterministic In-Tree Link]: canonicalize the
  -- target and module order up front so every @-jN@ schedule links
  -- byte-identical bytes.
  let orderedTargets = sortLinkTargets targets
      orderedMods = sortMstgModules mods
  let boundOpts = linkOpts {loRtsAbi = itoRtsAbi opts}
  prepared <- case prepareForLink boundOpts orderedMods of
    Left err -> Left ("link: " ++ err)
    Right mm -> Right mm
  -- Labelled link boundaries (Note [W289 Pre/Post Mstg Lint Boundary]):
  -- the merged prepared unit is linted before the link-opt passes (and
  -- still linted when @Just []@ selects no passes), and the exact unit
  -- handed to 'linkModules' is re-checked after them.
  preChecked <- case enforceLintBoundary "pre-link-opt" (itoLint opts) prepared of
    Left errs -> Left ("link: " ++ unlines (map lintText errs))
    Right m -> Right m
  linkedRaw <- case itoOptPasses opts of
    Just [] -> Right preChecked
    _ -> case applyLinkOpt orderedTargets preChecked of
      Left err -> Left ("mstg-opt: " ++ err)
      Right m -> Right m
  linked <- case enforceLintBoundary "post-link-opt" (itoLint opts) linkedRaw of
    Left errs -> Left ("link: " ++ unlines (map lintText errs))
    Right m -> Right m
  case linkModules boundOpts orderedTargets [linked] of
    Left err -> Left ("link: " ++ err)
    Right [] -> Left "link: no artifacts emitted"
    Right arts -> Right arts
  where
    applyLinkOpt ordered mm = do
      passes <- case resolvePasses (itoOptPasses opts) of
        Left why -> Left why
        Right ps -> Right ps
      case runMstgPipeline ((defaultOptEnv (linkTargetProfile (headDef LinkJvmJar ordered))) {envLint = itoLint opts}) passes mm of
        Left errs -> Left (unlines (map lintText errs))
        Right m -> Right m
    headDef def [] = def
    headDef _ (t : _) = t

-- | Canonicalize a link-target list for @-jN@ execution:
-- deduplicate and sort so every worker order emits identical bytes.
-- See Note [W183 Deterministic In-Tree Link].
sortLinkTargets :: [LinkTarget] -> [LinkTarget]
sortLinkTargets = sort . nub

-- | Sort captured modules by module name so the merge\/link input is
-- independent of the @-jN@ capture completion order.
-- See Note [W183 Deterministic In-Tree Link].
sortMstgModules :: [MstgModule] -> [MstgModule]
sortMstgModules = sortBy (\a b -> compare (mstgName a) (mstgName b))

-- | Strictly parse link-target spellings: each name goes through
-- 'parseLinkTarget' (so @all@ expands and unknown names fail
-- closed), an empty request fails closed, and a duplicated target
-- fails closed rather than emitting twice. The accepted list is
-- returned in 'sortLinkTargets' canonical order.
-- See Note [W183 Deterministic In-Tree Link].
parseLinkTargetsStrict :: [String] -> Either String [LinkTarget]
parseLinkTargetsStrict [] =
  Left "no link targets (want jvm-jar|cil-dll|wasm-gc|darwin-arm64|all)"
parseLinkTargetsStrict names = do
  expanded <- fmap concat (mapM parseLinkTarget names)
  case findDuplicateTarget expanded of
    Just dup ->
      Left
        ( "duplicate link target: " ++ linkTargetName dup
            ++ " (pass each target once; use all for the full set)"
        )
    Nothing -> Right (sortLinkTargets expanded)
  where
    findDuplicateTarget = goFind []
    goFind _ [] = Nothing
    goFind seen (t : rest)
      | t `elem` seen = Just t
      | otherwise = goFind (t : seen) rest

-- | Deterministic manifest over @(file-name, content-digest)@ rows:
-- sorted by file name with one @\<file\>  \<digest\>@ row per entry,
-- so the rendered bytes are identical regardless of the @-jN@
-- completion order that produced the rows. Callers hash this
-- rendering with 'MstgCasHasher' when they need a cryptographic
-- digest; the rendering itself carries no crypto.
-- See Note [W183 Deterministic In-Tree Link].
renderInTreeManifest :: [(FilePath, String)] -> String
renderInTreeManifest rows =
  unlines [name ++ "  " ++ digest | (name, digest) <- sort rows]

-- | Strictly validate one @-jN@ parallelism token: this is
-- 'parseJobsFlag' in "UnifiedTargetSettings" under the link-stage
-- name, so both stages share one implementation (including the
-- @maxBound :: Int@ overflow refusal) and accept identical
-- @(want -j[-N]|--jobs=N)@ tokens by construction; the count only
-- sizes the worker pool and never changes output bytes.
-- See Note [W183 Deterministic In-Tree Link].
validateInTreeJobs :: String -> Either String (Maybe Int)
validateInTreeJobs = parseJobsFlag

-- | The canonical single-binary pipeline stages in execution order:
-- capture (@.hs@ through the in-tree STG hook), lint, optimize, merge,
-- link, and emit. The single binary proves the stage plan up front with
-- 'validatePipelineStages' instead of discovering a missing stage
-- mid-emission.
-- See Note [W192 Strict Single-Binary Link Stages].
inTreePipelineStages :: [String]
inTreePipelineStages = ["capture", "lint", "opt", "merge", "link", "emit"]

-- | Validate one stage plan fail-closed: an empty plan (every stage
-- missing), an unknown stage name, and a duplicated stage are 'Left',
-- never a silent skip. The accepted plan is returned in
-- 'inTreePipelineStages' canonical order so every @-jN@ schedule runs
-- identical stage sequences.
-- See Note [W192 Strict Single-Binary Link Stages].
validatePipelineStages :: [String] -> Either String [String]
validatePipelineStages [] =
  Left "no pipeline stages (want capture,lint,opt,merge,link,emit)"
validatePipelineStages stages = do
  mapM_ checkKnown stages
  case duplicates stages of
    (dup : _) -> Left ("duplicate pipeline stage: " ++ dup ++ " (pass each stage once)")
    [] -> Right [stage | stage <- inTreePipelineStages, stage `elem` stages]
  where
    checkKnown :: String -> Either String ()
    checkKnown stage
      | stage `elem` inTreePipelineStages = Right ()
      | otherwise =
          Left ("unknown pipeline stage: " ++ stage ++ " (want capture,lint,opt,merge,link,emit)")
    duplicates :: [String] -> [String]
    duplicates seen = [stage | stage <- nub seen, length (filter (== stage) seen) > 1]

-- | Prove every requested link target belongs to the bound backend leg
-- before any artifact is emitted: each target resolves through
-- 'linkTargetLeg' and must equal the bound leg. A JVM-bound binary
-- asked for @darwin-arm64@ (or vice versa) fails closed here rather
-- than emitting the wrong artifact kind; unknown target names fail on
-- resolution, never as a silent default. An empty request list passes
-- vacuously (emptiness is 'parseLinkTargetsStrict's refusal).
-- See Note [W192 Strict Single-Binary Link Stages].
validateLinkLegBinding :: BackendLeg -> [LinkTarget] -> Either String ()
validateLinkLegBinding leg targets = mapM_ check targets
  where
    check :: LinkTarget -> Either String ()
    check target = case linkTargetLeg (linkTargetName target) of
      Left err -> Left err
      Right targetLeg
        | targetLeg == leg -> Right ()
        | otherwise ->
            Left ("link target " ++ linkTargetName target ++ " belongs to leg "
              ++ backendLegName targetLeg ++ " but the binary is bound to leg "
              ++ backendLegName leg)

-- | Refuse legacy JSTG shims for the single binary: a @-x jstg@
-- language override or a @.jstg@ (or @.jstg.json@) resume input is a
-- legacy shim that the decode path still accepts for backwards
-- compatibility, but the in-process pipeline must never silently honor
-- it. Fails closed on the legacy spelling; canonical @.mstg@\/@.bmstg@
-- inputs and overrides pass through. (The @-ddump-jstg@ and
-- @--jstg-out@ flag aliases stay accepted spellings of the canonical
-- dumps; only resume inputs are refused here.)
-- See Note [W192 Strict Single-Binary Link Stages].
refuseLegacyShims :: Maybe String -> [FilePath] -> Either String ()
refuseLegacyShims langOverride paths = do
  case langOverride of
    Just lang
      | lang == "jstg" ->
          Left "refusing legacy -x jstg override (resume from .mstg or .bmstg)"
      | otherwise -> Right ()
    Nothing -> Right ()
  mapM_ checkPath paths
  where
    checkPath :: FilePath -> Either String ()
    checkPath path
      | ".jstg.json" `isSuffixOf` path || ".jstg" `isSuffixOf` path =
          Left ("refusing legacy .jstg input " ++ path ++ " (resume from .mstg or .bmstg)")
      | otherwise = Right ()

-- Note [W192 Strict Single-Binary Link Stages]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- Goal 0037 links and emits in one process, so the link stage must
-- prove three facts before any artifact bytes exist: the stage plan is
-- complete ('validatePipelineStages' refuses empty, unknown, and
-- duplicated stages and canonicalizes the accepted plan into
-- 'inTreePipelineStages' order, so every @-jN@ schedule runs identical
-- sequences), every requested link target belongs to the bound backend
-- leg ('validateLinkLegBinding' over 'linkTargetLeg', so a JVM-bound
-- binary never emits @darwin-arm64@), and no legacy JSTG shim input
-- rides along ('refuseLegacyShims' refuses @.jstg@ resume inputs the
-- decoder still accepts for compatibility). All three are total and
-- fail closed, never silent skips, defaults, or vacuous passes.
-- See Note [W192 Strict Single-Binary Link Stages].

-- Note [W183 Deterministic In-Tree Link]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- W183 hardens the link stage for the unified single binary across the
-- five backend legs (@NCG@, @LLVM@, @JVM@, @CLR@, @WasmGC@):
--
-- * 'linkInTreeTargets' canonicalizes its inputs up front: targets go
--   through 'sortLinkTargets' and modules through 'sortMstgModules', so
--   the pre-link 'MstgOpt' profile choice (first canonical target) and
--   the merge input no longer depend on the @-jN@ capture completion
--   order. Single-target and pre-sorted inputs link byte-identically to
--   before; only permuted multi-target requests change (from
--   order-dependent to canonical).
-- * 'parseLinkTargetsStrict' validates the target request fail-closed
--   (unknown names, empty requests, and duplicates are 'Left'), and
--   'validateInTreeJobs' delegates to 'parseJobsFlag' in
--   "UnifiedTargetSettings", so both stages share one @-jN@
--   implementation (including the overflow refusal) by construction.
-- * 'renderInTreeManifest' sorts @(file, digest)@ rows by file name so
--   output hashing is order-independent; it carries no crypto itself
--   (hash the rendering with 'MstgCasHasher' for a digest).
-- See Note [W183 Deterministic In-Tree Link].

{-
Note [B3 Mstg Omni Perf]
~~~~~~~~~~~~~~~~~~~~~~~~
B3 linearizes the in-tree capture bookkeeping with identical
diagnostics and zero new flags (INV-QUAL-006):

* 'finishLoad' builds one 'Set' of held module names and filters
  the wanted list once (was @w `notElem` map fst held@ per wanted
  module: O(W*H)).
* The 'ReuseReport' accumulation is strict left accumulation with a
  seq-forced counter pair (was a lazy left accumulation).
* Flag/input accumulation was already newest-first with one
  reversal at each exit and is untouched.
-}

-- ---------------------------------------------------------------------------
-- .pkg-cas persistence (INV-COMP-008)
-- ---------------------------------------------------------------------------

-- Note [W265 Unified PkgCas Persistence]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- The unified stage persists captured modules under INV-COMP-008
-- keys derived by 'unifiedCasFingerprint' (pinned GHC version plus
-- the @--cas-epoch@ stamp, the RTS ABI selection, and the MSTG JVM
-- codegen identity) over the canonical text IR of each module:
-- because the key content is the IR itself, any upstream module
-- edit rekeys its dependents through their own IR change, while a
-- fingerprint drift derives unreachable keys (miss, never stale
-- reuse) and a corrupt present entry refuses fail-closed through
-- 'PkgCasWriter.loadCasModule'. Source-addressed incremental keys
-- over multi-module @.hs@ graphs live in
-- 'InTreeMstgPipeline.compileModulesWithCas'; both doors store the
-- same entry shape (deterministic pack plus @.bmstg@\/.hi@
-- sidecars) through 'PkgCasWriter.storeCasModule'.

-- | The INV-COMP-008 fingerprint for the unified stage.
unifiedCasFingerprint :: InTreeOptions -> CasFingerprint
unifiedCasFingerprint opts = mkCasFingerprint
  ("ghc-unified:" ++ cProjectVersion ++ ":" ++ fromMaybe "" (itoCasEpoch opts))
  ("rts-" ++ show (itoRtsAbi opts))
  "codegen-unified-mstg-jvm25"

-- | Validate the optional epoch stamp fail-closed (malformed
-- stamps never derive a key).
unifiedEpochOk :: InTreeOptions -> Either String ()
unifiedEpochOk opts = case itoCasEpoch opts of
  Nothing -> Right ()
  Just stamp -> case parseCompilerEpoch stamp of
    Left err -> Left ("pkg-cas: " ++ err)
    Right _ -> Right ()

-- | Persist captured modules to the @--pkg-cas@ directory: one
-- deterministic '@.pkg-cas@' pack plus '@.bmstg@' and @.hi@
-- sidecars per module (the @.hi@ bytes are read from @hiDir@, the
-- capture session's owned scratch). Returns @(module, key-hex,
-- reused)@ rows in input order.
persistUnifiedModules
  :: InTreeOptions -> FilePath -> [(String, MstgModule)]
  -> IO (Either String [(String, String, Bool)])
persistUnifiedModules opts hiDir mods = case itoPkgCasDir opts of
  Nothing -> pure (Left "pkg-cas: --pkg-cas DIR not set (refusing unkeyed persistence)")
  Just casDir -> case unifiedEpochOk opts of
    Left err -> pure (Left err)
    Right () -> fmap sequence (mapM (storeOne casDir) mods)
  where
    fp = unifiedCasFingerprint opts
    -- Cas-store boundary (Note [W290 Tightened Lint Boundaries]):
    -- lint before any store IO, under the configured switch, so a
    -- violating module never enters the store this binary writes
    -- (the malformed-binder precondition holds even with lint off).
    storeOne casDir (name, mm) = case enforceLintBoundary "cas-store" (itoLint opts) mm of
      Left errs -> pure (Left ("pkg-cas: store " ++ name ++ " refused: " ++ unlines (map lintText errs)))
      Right _ -> storeChecked casDir (name, mm)
    storeChecked casDir (name, mm) = do
      let nested = inTreeHiPath name
          hiPath = hiDir </> nested ++ ".hi"
      exists <- doesFileExist hiPath
      if not exists
        then pure (Left ("pkg-cas: missing .hi sidecar for " ++ name ++ " at " ++ hiPath))
        else do
          hiBytes <- BS.readFile hiPath
          let bmstg = freezeBinary mm
              cm = CompiledModule
                { cmName = name
                , cmIfaceHash = Nothing
                , cmImports = []
                , cmDirect = mm
                , cmOptimized = mm
                }
              unit = compiledModuleUnit fp cm bmstg
          stored <- storeCasModule casDir fp name (freezeText mm) [] bmstg hiBytes unit
          pure (case stored of
            Left err -> Left ("pkg-cas: store " ++ name ++ " failed: " ++ pceReason err)
            Right res -> Right (name, csrKeyHex res, csrReused res))

-- | @.hi@ scratch relative path for a module name (dots to dirs).
inTreeHiPath :: String -> String
inTreeHiPath name = go name
  where
    go [] = []
    go ('.' : rest) = '/' : go rest
    go (c : rest) = c : go rest

-- | Verified CAS lookup for one captured module under the current
-- fingerprint: @Right (bmstg, hi)@ on a verified hit, @cas-miss@ on
-- epoch\/content drift, @cas-refuse@ on a corrupt present entry.
lookupUnifiedModule
  :: InTreeOptions -> String -> MstgModule
  -> IO (Either String (BS.ByteString, BS.ByteString))
lookupUnifiedModule opts name mm = case itoPkgCasDir opts of
  Nothing -> pure (Left "pkg-cas: --pkg-cas DIR not set")
  Just casDir -> case unifiedEpochOk opts of
    Left err -> pure (Left err)
    Right () -> do
      loaded <- loadCasModule casDir (unifiedCasFingerprint opts) name (freezeText mm) []
      -- Cas-resume boundary (Note [W290 Tightened Lint Boundaries]):
      -- a verified hit returns the stored @.bmstg@ bytes verbatim, but
      -- only after the thawed unit passes the unconditional lint
      -- boundary -- hash verification proves the bytes are the stored
      -- bytes, not that a lint-off or older-binary store wrote a
      -- lint-clean module. A violating entry refuses here instead of
      -- handing unchecked bytes to the caller's thaw.
      let resumeChecked entry = case thawAny (clBmstg entry) of
            Left err -> Left ("pkg-cas: cannot thaw bmstg for " ++ name ++ ": " ++ err)
            Right stored -> case enforceLintBoundary "cas-resume" True stored of
              Left errs -> Left ("pkg-cas: " ++ name ++ ": " ++ unlines (map lintText errs))
              Right _ -> Right (clBmstg entry, clHi entry)
      pure (loaded >>= resumeChecked)
