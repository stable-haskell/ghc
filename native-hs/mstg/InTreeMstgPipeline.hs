-- SPDX-License-Identifier: Apache-2.0
{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE PackageImports #-}
-- | In-tree unified MSTG 3.0 pipeline (@native-hs/mstg@).
--
-- The complete pure-Haskell @GHC -> StgToMstg -> MstgOpt -> Multi-Backend@
-- driver pipeline that the @MstgPlugin@ hook feeds in-process:
--
-- * 'compileHsToMstg' drives the pinned GHC 9.14 over @.hs@ sources
--   through Parse\/Rename\/Typecheck\/Desugar\/SimplCore\/CorePrep\/
--   CoreToStg\/stg2stg (unarise), captures codegen-input STG with
--   'GhcJvm.Frontend.MstgPlugin.installMstgStgHook' (zero JSON
--   intermediate file), and lowers every module in memory with
--   'StgToMstg.exportMstgModule', then the 6-pass 'MstgOpt' pipeline.
--   GHC writes its own @.hi@ files into owned scratch; this module
--   writes the @.bmstg@ interface summaries (optimized MSTG plus the
--   ABI @interface@ header) beside them.
-- * 'loadIrModule' resumes from @.mstg@ \/ @-x mstg@, @.bmstg@ \/
--   @-x bmstg@, and backwards-compatible @.jstg@ \/ @-x jstg@ inputs.
-- * 'mergeForLink' merges multi-module packages (@LibA -> LibB -> Main@)
--   into one closed module (entry-unboxed, entry-pruned, top-unique).
-- * 'emitJarBytes' \/ 'emitDllBytes' \/ 'emitWasmBytes' \/ 'emitBcBytes'
--   lower the merged module in memory to runnable @ClassFile v69@ @.jar@
--   ('MstgToJvmClass' + manifest assembly), verified @PE32+@ @.dll@
--   ('MstgToCilDll'), @WasmGC@ @.wasm@ ('WasmGcClosureLayout' over
--   'MstgToWasmGc'), and LLVM
--   @.bc@ ('MstgToLlvmBitcode').
--
-- Zero subprocesses, zero @java@\/@python@ at compile time
-- ('INV-COMP-006'): the only 'IO' is file reads\/writes and the GHC API
-- session itself.
--
-- Note [B3 PkgCas Slices Perf]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- Batch 137 linearizes this driver to @O(N log N)@: 'groupSummaries'
-- groups per-module summaries in one strict left fold (per-module
-- cons plus a single 'reverse' reproduces 'Map.fromListWith
-- (flip (++))' output exactly, never per-step '(++)'); dependency
-- hashes still deduplicate through 'nubSort'. Rendered modules,
-- digests, and refusals are byte-identical.
module InTreeMstgPipeline
  ( InTreeTarget (..)
  , parseInTreeTarget
  , targetProfileOf
  , InTreeConfig (..)
  , defaultInTreeConfig
  , CompiledModule (..)
  , compileHsToMstg
  , writeMstgOutputs
  , loadIrModule
  , ifaceHashOf
  , ifaceImportsOf
  , compiledModuleOfIr
  , compiledModuleOfIrChecked
  , applyOptPasses
  , mergeForLink
  , emitClassBytes
  , emitJarBytes
  , emitJarBytesChecked
  , emitDllBytes
  , emitDllEntry
  , emitWasmBytes
  , emitWasmSmart
  , emitWasmCliBytes
  , emitBcBytes
  , verifyCommuteModule
  , addIfaceHash
  , resolveEntryName
  , defaultLinkEntry
  , inTreeTargetLeg
  , validateInTreeBackend
  , resolveEntryStrict
  , refuseLegacyIrInput
  , checkCompilerEpoch
  , CasModuleReport (..)
  , inTreeCasFingerprint
  , compiledModuleUnit
  , persistCompiledModules
  , compileModulesWithCas
  , linkCompiledJar
  , linkCompiledJarStrict
  , lowerFfiNative
  , lowerMutablePrimops
  , checkExplicitStackClasses
  ) where

import Control.Exception (SomeException, try)
import Control.Monad (filterM, forM, forM_, unless, when)
import Control.Monad.IO.Class (liftIO)
import Data.IORef (newIORef, readIORef, modifyIORef')
import Data.List (group, intercalate, isInfixOf, isPrefixOf, isSuffixOf, nub, sort)
import qualified Data.Map.Strict as Map
import qualified Data.Set as Set
import qualified Data.ByteString as BS
import qualified Data.ByteString.Char8 as BSC
import UnifiedTargetSettings (BackendLeg (..), checkEpochAgreement, parseCompilerEpoch)
import System.Directory (createDirectoryIfMissing, doesFileExist, renameFile)
import System.Environment (getExecutablePath)
import System.FilePath ((</>), dropExtension, takeFileName)
import System.IO (hPutStrLn, stderr)

import qualified GHC as G
-- Package-qualified: @native-hs/mstg/GHC/Driver/Backend.hs@ is the
-- unified-@ghc@ leg registry and shadows the real
-- @GHC.Driver.Backend@ on the @-i@ path; the effective-backend
-- boundary below needs the real @backendName :: Backend ->
-- BackendName@ over @DynFlags@, never the registry one.
import "ghc" GHC.Driver.Backend (backendName)
-- The unified JVM leg (native-hs/mstg): owns the last in-process
-- mile from lowered class bytes to a verified runnable jar.
-- See Note [W263b Real MSTG JVM Jar Emission] in
-- GHC.Driver.Backend.JVM.
import qualified GHC.Driver.Backend.JVM as JvmBackend
import GHC.Driver.Backend.Internal (BackendName (..))
import GHC.Driver.Env (hsc_HUG, hsc_logger)
import GHC.Driver.Monad (getSession)
import qualified GHC.Driver.Make as Make
import GHC.Driver.Messager (Messager, batchMsg)
import GHC.Driver.Session
  ( DynFlags (..)
  , GeneralFlag (..)
  , ParMakeCount (..)
  , gopt
  , gopt_set
  , isNoLink
  , xopt
  )
import qualified GHC.LanguageExtensions.Type as LangExt
import GHC.Platform.Ways (Way (..), hasWay)
import GHC.Types.SourceFile (HscSource (..))
import GHC.Types.Unique.Supply (initUniqSupply)
import GHC.Unit.Home.Graph (HomeUnitGraph, lookupHugByModule)
import GHC.Unit.Home.ModInfo (hm_iface)
import GHC.Unit.Module (Module, mkModule, moduleName, moduleNameString, moduleUnit)
import GHC.Unit.Module.Graph (mgModSummaries)
import GHC.Unit.Module.ModIface (mi_mod_hash)
import GHC.Unit.Module.ModSummary (ModSummary, ms_home_imps, ms_hsc_src, ms_hspp_opts, ms_mod, ms_mod_name)
import GHC.Driver.Errors.Types (GhcMessage (GhcDriverMessage))
import GHC.Types.Error (isEmptyMessages, mkUnknownDiagnostic)
import GHC.Types.SourceError (throwErrors)
import GHC.Types.SrcLoc (noLoc, unLoc)
import GHC.Utils.TmpFs (TempDir (..))

import GhcJvm.Frontend.Export (ExportInput (..), exportModule)
import qualified GhcJvm.Frontend.Json as FJ
import GhcJvm.Frontend.MstgPlugin
  ( MstgPluginOptions (..)
  , StgHookHandler (..)
  , StgHookInput (..)
  , defaultMstgPluginOptions
  , installMstgStgHook
  , mstgPluginVersion
  )
import Jstg.Ast (bootArchiveAstEnvelope, readAstDocWithEnvelope)
import Jstg.Json (JVal (..), parseJson)
import LlvmBitcodeWriter (encodeModule)
import MstgAst
  ( MstgAlt (..)
  , MstgAltCon (..)
  , MstgAltType (..)
  , MstgArg (..)
  , MstgBind (..)
  , MstgBinder (..)
  , MstgDataCon (..)
  , MstgExpr (..)
  , MstgExternal (..)
  , MstgIdent (..)
  , MstgItem (..)
  , MstgLit (..)
  , MstgModule (..)
  , MstgOp (..)
  , MstgRep (..)
  , MstgRhs (..)
  , TargetProfile
  , binderIdent
  , clr10Profile
  , freeVarsExprSet
  , jvm25Profile
  , llvmPhaseBProfile
  , localIdent
  , miModule
  , miName
  , tpName
  , wasmGcProfile
  )
import MstgBridge (fromJstgDoc, toJstgDoc)
import MstgCodec (freezeBinary, freezeText, thawAny)
import PkgCasFormat
  ( ModuleSpec (..)
  , NsTag (NsValue)
  , PkgCasError (..)
  , PkgCasUnit (..)
  , SccKind (KindValue)
  , SccSpec (..)
  , utf8Encode
  , visExported
  )
import PkgCasHash (sha256, toHexLower)
import PkgCasWriter
  ( CasFingerprint (..)
  , CasLoaded (..)
  , CasStoreResult (..)
  , casSourceKey
  , casKeyHex
  , discoverJvmArtifacts
  , liveCasFingerprint
  , loadCasModule
  , mkCasFingerprint
  , storeCasModule
  )
import JvmClosureLower (MutablePlan (..), mutablePlanFor)
import MstgDriverPipeline (decodeDriverInput, resolveInputFormat, resolvePasses)
import MstgLint (LintError (..), enforceLintBoundary)
import MstgOpt (MstgOptEnv (..), defaultOptEnv, defaultPipeline, passName, runMstgPipeline)
import MstgToCilDll (mstgToDll, mstgToDllEntry)
import MstgToJvmClass (JvmProgram (..), hsXStackClassName, jvmAssembleJar, mstgToJvmProgram)
import qualified JvmEmitVerify as EmitVerify
import MstgToLlvmBitcode (lowerDocWith)
import MstgTotal (lastMay)
import WasmGcClosureLayout (emitAndVerify, layoutClosureModule)
import WasmGcWasiDriver
  ( PairedSpec (..)
  , analyzePairedDriver
  , synthesizeWasiCli
  )
import StgMultiTargetPipeline
  ( checkUniqueTopNames
  , mergeMstgModules
  , normalizeAltOrder
  , pruneDeadFromEntry
  , unboxIntEntry
  )
import StgToMstg (StgInput (..), exportMstgModule)

-- ---------------------------------------------------------------------------
-- Targets and configuration
-- ---------------------------------------------------------------------------

-- | The four managed link targets of the in-tree driver.
data InTreeTarget
  = TargetJvm25
  | TargetClr10
  | TargetWasmGc
  | TargetLlvmPhaseB
  deriving (Eq, Show, Enum, Bounded)

-- | Parse a @--target@ spelling (fail closed; never silently default).
parseInTreeTarget :: String -> Either String InTreeTarget
parseInTreeTarget name = case name of
  "jvm25" -> Right TargetJvm25
  "jvm" -> Right TargetJvm25
  "clr10" -> Right TargetClr10
  "clr" -> Right TargetClr10
  "wasmgc" -> Right TargetWasmGc
  "llvm-phaseB" -> Right TargetLlvmPhaseB
  "llvm" -> Right TargetLlvmPhaseB
  _ -> Left ("unknown --target: " ++ name ++ " (want jvm25|clr10|wasmgc|llvm-phaseB)")

-- | Optimizer profile per target.
targetProfileOf :: InTreeTarget -> TargetProfile
targetProfileOf TargetJvm25 = jvm25Profile
targetProfileOf TargetClr10 = clr10Profile
targetProfileOf TargetWasmGc = wasmGcProfile
targetProfileOf TargetLlvmPhaseB = llvmPhaseBProfile

-- | Backend leg per in-tree target: the leg the single binary must be
-- bound to before it lowers this target in process.
-- See Note [W192 Strict Single-Binary In-Tree Pipeline].
inTreeTargetLeg :: InTreeTarget -> BackendLeg
inTreeTargetLeg TargetJvm25 = LegJVM
inTreeTargetLeg TargetClr10 = LegCLR
inTreeTargetLeg TargetWasmGc = LegWasmGC
inTreeTargetLeg TargetLlvmPhaseB = LegLLVM

-- | Fail closed when the configured target and the bound backend leg
-- disagree (for example @--target wasmgc@ on a @jvm@-bound binary):
-- emitting under the wrong leg would silently produce the wrong
-- artifact kind, so the mismatch is refused up front.
-- See Note [W192 Strict Single-Binary In-Tree Pipeline].
validateInTreeBackend :: InTreeTarget -> BackendLeg -> Either String ()
validateInTreeBackend target leg
  | inTreeTargetLeg target == leg = Right ()
  | otherwise =
      Left ("in-tree pipeline: target " ++ show target
        ++ " needs leg " ++ show (inTreeTargetLeg target)
        ++ " but the binary is bound to leg " ++ show leg)

-- Note [W192 Strict Single-Binary In-Tree Pipeline]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- Goal 0037 compiles, links, and emits in one process, so the in-tree
-- driver must refuse four shapes that the split pipeline used to absorb
-- downstream: a target bound to the wrong backend leg
-- ('validateInTreeBackend' over 'inTreeTargetLeg'), a misspelled entry
-- silently rebound to another top-level binder ('resolveEntryStrict'
-- refuses where 'resolveEntryName' falls back), a legacy @.jstg@
-- resume input ('refuseLegacyIrInput' refuses what 'loadIrModule'
-- still decodes for backwards compatibility), and a stale or malformed
-- compiler epoch ('checkCompilerEpoch' pins INV-COMP-008 before any
-- cached artifact is trusted). The lenient spellings stay exported for
-- compatibility; the single binary wires only the strict checks.
-- See Note [W192 Strict Single-Binary In-Tree Pipeline].

-- | In-tree pipeline configuration.
data InTreeConfig = InTreeConfig
  { itcTarget :: InTreeTarget
  , itcEntry :: String
  , itcOptPasses :: Maybe [String]
  -- ^ 'Nothing' = default 6-pass pipeline; @Just ps@ = exactly @ps@
  -- (possibly @[]@ for zero passes).
  , itcLint :: Bool
  , itcVerifyCommute :: Bool
  , itcLibdir :: Maybe FilePath
  -- ^ Explicit GHC libdir for 'G.runGhc'. 'Nothing' (the default) uses
  -- the libdir baked into this binary, which matches the linked GHC
  -- library by construction (INV-COMP-001: pinned matching GHC). Pass
  -- 'Just' only to override with the libdir of the exact GHC that
  -- built this binary; a foreign toolchain's libdir fails session
  -- init (e.g. @No entry for ... in ...\/settings@) and is refused.
  , itcGhcArgs :: [String]
  -- ^ Extra GHC arguments (@-O1@, @-i@ dirs, defines). @-no-link@ is
  -- always added by the driver.
  , itcWorkDir :: FilePath
  -- ^ Owned scratch root for GHC artifacts (@.hi@) and outputs.
  , itcPluginOpts :: MstgPluginOptions
  } deriving (Eq, Show)

-- | Defaults: @jvm25@ target, @main@ entry, default pipeline, lint and
-- commute verification on.
defaultInTreeConfig :: FilePath -> InTreeConfig
defaultInTreeConfig workDir = InTreeConfig
  { itcTarget = TargetJvm25
  , itcEntry = "main"
  , itcOptPasses = Nothing
  , itcLint = True
  , itcVerifyCommute = True
  , itcLibdir = Nothing
  , itcGhcArgs = ["-O1"]
  , itcWorkDir = workDir
  , itcPluginOpts = defaultMstgPluginOptions
  }

-- | One compiled home module: pre-optimization ('cmDirect') and
-- post-optimization ('cmOptimized') MSTG plus the ABI interface summary
-- (own @.hi@ hash and sorted home-import hashes, mirroring the
-- @ghc-jvm-frontend@ post-load document completion).
data CompiledModule = CompiledModule
  { cmName :: String
  , cmIfaceHash :: Maybe String
  , cmImports :: [(String, String)]
  , cmDirect :: MstgModule
  , cmOptimized :: MstgModule
  } deriving (Eq, Show)

-- ---------------------------------------------------------------------------
-- GHC session: artifact isolation and refusal boundary
-- ---------------------------------------------------------------------------

-- | Force all GHC file outputs to owned scratch dirs under the work dir,
-- never the source tree or shared build dirs.
isolateInTreeArtifacts :: FilePath -> DynFlags -> IO DynFlags
isolateInTreeArtifacts workDir df = do
  let root = workDir </> "ghc-artifacts"
      objDir = root </> "obj"
      hi = root </> "hi"
      hie = root </> "hie"
      stub = root </> "stub"
      dump = root </> "dump"
      tmp = root </> "tmp"
  forM_ [root, objDir, hi, hie, stub, dump, tmp] $ \d ->
    createDirectoryIfMissing True d
  pure
    df
      { objectDir = Just objDir
      , hiDir = Just hi
      , hieDir = Just hie
      , stubDir = Just stub
      , dumpDir = Just dump
      , tmpDir = TempDir tmp
      , outputFile_ = Nothing
      , dynOutputFile_ = Nothing
      , outputHi = Nothing
      , dynOutputHi = Nothing
      , dumpPrefixForce = Nothing
      }

-- | Flags whose effect on the hook path has not been measured. Mirrors
-- the @--jstg-only@ refusal set; always on for the in-tree cutover.
refusedInTreeFlags :: DynFlags -> [String]
refusedInTreeFlags df =
  concat
    [ ["-fobject-determinism" | gopt Opt_ObjectDeterminism df]
    , ["-prof" | hasWay (targetWays_ df) WayProf]
    , ["-g" | debugLevel df > 0]
    , ["-fhpc" | gopt Opt_Hpc df]
    , ["in-tree pipeline requires effective -no-link" | not (isNoLink (ghcLink df))]
    , ["-dcmm-lint is unsupported" | gopt Opt_DoCmmLinting df]
    , ["home-module Template Haskell/QuasiQuotes are unsupported"
      | xopt LangExt.TemplateHaskell df || xopt LangExt.QuasiQuotes df]
    , ["-fbyte-code-and-object-code is unsupported"
      | gopt Opt_ByteCodeAndObjectCode df]
    , ["in-tree pipeline refuses byte-code interpreter backend (effective -fbyte-code)"
      | gopt Opt_ByteCode df]
    , ["-keep-s-files is unsupported (artifact isolation)"
      | gopt Opt_KeepSFiles df]
    , ["-keep-hc-files is unsupported (artifact isolation)"
      | gopt Opt_KeepHcFiles df]
    , ["-keep-hscpp-files is unsupported (artifact isolation)"
      | gopt Opt_KeepHscppFiles df]
    , ["-keep-llvm-files is unsupported (artifact isolation)"
      | gopt Opt_KeepLlvmFiles df]
    , ["-j (more than one job)" | parallel (parMakeCount df)]
    ]
  where
    parallel = \case
      Nothing -> False
      Just (ParMakeThisMany n) -> n > 1
      Just _ -> True

-- | Effective-backend boundary: any effective backend other than the
-- oracle default object backend captured before user flags is refused.
refusedInTreeBackend :: BackendName -> DynFlags -> [String]
refusedInTreeBackend allowed df =
  case backendName (backend df) of
    name
      | name == allowed -> []
      | name == NoBackend ->
          ["in-tree pipeline refuses effective no-code backend (effective -fno-code)"]
      | name == Interpreter ->
          ["in-tree pipeline refuses byte-code interpreter backend (effective -fbyte-code)"]
      | otherwise ->
          ["in-tree pipeline refuses effective backend " ++ show name
            ++ " (expected " ++ show allowed ++ ")"]

-- | The batch progress messager.
batchInTreeMessager :: G.Ghc Messager
batchInTreeMessager = pure batchMsg

-- ---------------------------------------------------------------------------
-- GHC session: compile @.hs@ sources to MSTG in memory
-- ---------------------------------------------------------------------------

-- | Compile @.hs@ sources end to end through GHC 9.14's 'GHC' API with
-- the in-process 'MstgPlugin' STG hook: no JSON intermediate file, no
-- external compile-time process. Returns one 'CompiledModule' per home
-- module in capture order, or the collected failure messages.
compileHsToMstg :: InTreeConfig -> [FilePath] -> IO (Either String [CompiledModule])
compileHsToMstg cfg files = do
  createDirectoryIfMissing True (itcWorkDir cfg)
  preflight <- checkLibdir (itcLibdir cfg)
  case preflight of
    Left err -> pure (Left err)
    Right () -> do
      result <-
        (try (G.runGhc (itcLibdir cfg) compileBody) :: IO (Either SomeException ([Either [String] CompiledModule], [(String, [String])], [String])))
      case result of
        Left err -> pure (Left (libdirHint (itcLibdir cfg) ("in-tree pipeline: " ++ show err)))
        Right (mods, fails, compiled) -> pure (collectOutputs mods fails compiled)
  where
   compileBody = do
    env0 <- getSession
    df0 <- G.getSessionDynFlags
    let allowedBackend = backendName (backend df0)
        ghcArgs = itcGhcArgs cfg ++ files ++ ["-no-link"]
    (df1, fileArgs, _warns) <- G.parseDynamicFlags (hsc_logger env0) df0 (map noLoc ghcArgs)
    let refused = refusedInTreeFlags df1 ++ refusedInTreeBackend allowedBackend df1
    unless (null refused) $
      liftIO (ioError (userError ("in-tree pipeline: refused flags: " ++ unwords refused)))
    liftIO (initUniqSupply (initialUnique df1) (uniqueIncrement df1))
    dfIso <- liftIO (isolateInTreeArtifacts (itcWorkDir cfg) df1)
    _ <- G.setSessionDynFlags (gopt_set dfIso Opt_ForceRecomp)
    let optArg = case lastMay ("-O0" : filter isOptArg ghcArgs) of
          Just a -> a
          -- Unreachable: the list is non-empty by construction ("-O0" cons).
          Nothing -> "-O0"
        popts = (itcPluginOpts cfg) {mpoOpt = optArg}
        profile = targetProfileOf (itcTarget cfg)
    missing <- liftIO (filterM (fmap not . doesFileExist) (filter looksFileish (map unLoc fileArgs)))
    unless (null missing) $
      liftIO (ioError (userError ("in-tree pipeline: missing input files: " ++ unwords missing)))
    targets <- mapM (\f -> G.guessTarget (unLoc f) Nothing Nothing) fileArgs
    G.setTargets targets
    messager <- batchInTreeMessager
    (depErrs, graph) <- G.depanalE mkUnknownDiagnostic (Just messager) [] False
    let summaryIndex =
          groupSummaries [ms | ms <- mgModSummaries graph, ms_hsc_src ms == HsSrcFile]
        -- First summary of a module group. Groups are non-empty by
        -- construction (built from singleton lists above); the empty
        -- case fails loudly instead of using the partial 'head'.
        firstOf what xs = case xs of
          (y : _) -> y
          [] -> error ("in-tree pipeline: empty module group for " ++ what)
        flagIndex = Map.map (ms_hspp_opts . firstOf "flags") summaryIndex
        importIndex =
          Map.map (homeImports . firstOf "imports") summaryIndex
    pending <- liftIO (newIORef [])
    failures <- liftIO (newIORef [])
    installMstgStgHook popts flagIndex (StgHookHandler (liftIO . pushStg pending))
    res <- Make.load' Make.noIfaceCache G.LoadAllTargets mkUnknownDiagnostic (Just messager) graph
    unless (isEmptyMessages depErrs) (throwErrors (GhcDriverMessage <$> depErrs))
    unless (G.succeeded res) $
      liftIO (ioError (userError "in-tree pipeline: GHC compilation failed"))
    hug <- hsc_HUG <$> getSession
    held <- liftIO (readIORef pending)
    mods <- forM (reverse held) $ \input ->
      liftIO (processModule cfg profile hug importIndex input)
    fails <- liftIO (readIORef failures)
    pure (mods, fails, map (moduleNameString . ms_mod_name) (mgModSummaries graph))
    where
      pushStg ref input = modifyIORef' ref (input :)
      homeImports ms =
        [ mkModule (moduleUnit (ms_mod ms)) (unLoc n)
        | (_, _, n) <- ms_home_imps ms
        ]

-- | The final per-module accounting: every graph module must have
-- produced exactly one 'CompiledModule' and no failures may stand.
collectOutputs
  :: [Either [String] CompiledModule]
  -> [(String, [String])]
  -> [String]
  -> Either String [CompiledModule]
collectOutputs mods fails compiled =
  case (concatMap (either id (const [])) mods, fails) of
    ([], []) ->
      let got = [cmName m | Right m <- mods]
          missing = filter (`notElem` got) compiled
      in if null missing
           then Right [m | Right m <- mods]
           else Left ("in-tree pipeline: no MSTG module captured for: " ++ unwords missing)
    (errs, more) ->
      Left (unlines (errs ++ [name ++ ": " ++ intercalate "; " msgs | (name, msgs) <- more]))

-- | Pre-flight for an explicit libdir: the GHC session reads
-- @\<libdir\>\/settings@ at init, so a path without that file can only
-- fail inside 'G.runGhc' with a @No entry for ... in ...\/settings@
-- message. Refuse early with the actionable remedy (omit the override;
-- INV-COMP-001). 'Nothing' needs no check: the binary's own libdir
-- always ships its settings file. Read-only probe; no sandbox impact.
checkLibdir :: Maybe FilePath -> IO (Either String ())
checkLibdir Nothing = pure (Right ())
checkLibdir (Just dir) = do
  let settings = dir </> "settings"
  exists <- doesFileExist settings
  if exists
    then pure (Right ())
    else pure (Left ("in-tree pipeline: no settings file at " ++ settings
      ++ " (libdir " ++ dir ++ " does not match this binary;"
      ++ " omit --libdir to use the binary's own pinned GHC libdir)"))

-- | When session init fails on a settings lookup while an explicit
-- libdir override is in force, name the skew and the remedy. Anything
-- else passes through unchanged.
libdirHint :: Maybe FilePath -> String -> String
libdirHint (Just dir) msg
  | "No entry for" `isInfixOf` msg =
      msg ++ " (libdir " ++ dir ++ " does not match the GHC library"
      ++ " linked into this binary; omit --libdir to use the binary's"
      ++ " own pinned GHC libdir, or pass the libdir of the GHC that"
      ++ " built this binary)"
libdirHint _ msg = msg

-- | Lower one captured STG module: direct MSTG, lint, optimization,
-- interface summary, and optional commute verification.
processModule
  :: InTreeConfig
  -> TargetProfile
  -> HomeUnitGraph
  -> Map.Map Module [Module]
  -> StgHookInput
  -> IO (Either [String] CompiledModule)
processModule cfg profile hug importIndex input = do
  let this = shiModule input
      name = moduleNameString (moduleName this)
      sinput =
        StgInput
          { siModule = this
          , siOpt = shiOpt input
          , siOptFlags = shiOptFlags input
          , siGhcVersion = shiGhcVersion input
          , siFrontendVersion = mstgPluginVersion
          , siTyCons = shiTyCons input
          , siBinds = shiBinds input
          }
      einput =
        ExportInput
          { eiModule = this
          , eiOpt = shiOpt input
          , eiOptFlags = shiOptFlags input
          , eiGhcVersion = shiGhcVersion input
          , eiFrontendVersion = mstgPluginVersion
          , eiTyCons = shiTyCons input
          , eiBinds = shiBinds input
          }
  case exportMstgModule profile sinput of
    Left msgs -> pure (Left [name ++ ": STG export failed: " ++ intercalate "; " msgs])
    Right direct -> case checkLint direct of
      Left msgs -> pure (Left [name ++ ": " ++ intercalate "; " msgs])
      Right checked -> case applyOptPasses cfg checked of
        Left msgs -> pure (Left [name ++ ": " ++ intercalate "; " msgs])
        Right final -> do
          own <- hashOf hug this
          let imports = Map.findWithDefault [] this importIndex
          deps <- fmap concat . forM imports $ \m ->
            maybe [] (\h -> [(moduleNameString (moduleName m), h)]) <$> hashOf hug m
          case own of
            Nothing -> pure (Left [name ++ ": no interface after compilation"])
            Just h -> do
              let sortedDeps = nubSort deps
                  finalI = addIfaceHash final h sortedDeps
              case (if itcVerifyCommute cfg then verifyCommuteModule profile einput direct h sortedDeps else Right ()) of
                Left msg -> pure (Left [name ++ ": " ++ msg])
                Right () -> pure (Right CompiledModule
                  { cmName = name
                  , cmIfaceHash = Just h
                  , cmImports = sortedDeps
                  , cmDirect = direct
                  , cmOptimized = finalI
                  })
  where
    -- Pre-opt boundary (Note [W289 Pre/Post Mstg Lint Boundary]): the
    -- configured lint switch governs this door, and the malformed-binder
    -- precondition holds even with lint off (as in 'runMstgPipeline').
    checkLint mm = case enforceLintBoundary "pre-opt" (itcLint cfg) mm of
      Left errs -> Left (map (("lint: " ++) . fmtLint) errs)
      Right checked -> Right checked

-- | A home module's ABI hash; 'Nothing' for non-home modules.
hashOf :: HomeUnitGraph -> Module -> IO (Maybe String)
hashOf hug m = fmap (show . mi_mod_hash . hm_iface) <$> lookupHugByModule m hug

-- | '@-O@, @-O0@, @-O1@, @-O2@': the arguments that select an
-- optimisation level.
isOptArg :: String -> Bool
isOptArg a = a == "-O" || (take 2 a == "-O" && all (`elem` ['0' .. '9']) (drop 2 a) && length a > 2)

-- | A leftover target that names a file (rather than a module): it must exist.
looksFileish :: String -> Bool
looksFileish f = "/" `isInfixOf` f || any (`isSuffixOf` f) [".hs", ".lhs", ".hsig", ".hs-boot"]

-- | Sorted deduplication.
nubSort :: Ord a => [a] -> [a]
nubSort = concatMap (take 1) . group . sort

-- | Group summaries by module in one strict left fold: per-module
-- cons plus a single 'reverse' reproduces @Map.fromListWith
-- (flip (++))@ output exactly in @O(N log N)@ total.
-- See Note [B3 PkgCas Slices Perf].
groupSummaries :: [ModSummary] -> Map.Map Module [ModSummary]
groupSummaries summaries =
  Map.map reverse (insertAll Map.empty summaries)
  where
    -- Total: explicit strict recursion replacing the former
    -- 'Data.List.foldl'' site (identical map).
    insertAll acc [] = acc
    insertAll acc (ms : rest) =
      let acc' = insertOne acc ms in acc' `seq` insertAll acc' rest
    insertOne acc ms =
      Map.insert (ms_mod ms) (ms : Map.findWithDefault [] (ms_mod ms) acc) acc

-- | One lint error, human readable.
fmtLint :: LintError -> String
fmtLint err = "[" ++ lintScope err ++ "] " ++ lintMessage err

-- ---------------------------------------------------------------------------
-- Optimization, resume-from-IR, and multi-module linking
-- ---------------------------------------------------------------------------

-- | Run the configured pass pipeline over one module with the target
-- profile and the configured lint switch. 'Nothing' selects the default
-- 6-pass pipeline; @Just ps@ selects exactly @ps@ (possibly @[]@).
--
-- Note [W279-s8c Strength-Reduce JVM Guard]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- The JVM target drops the @strength-reduce@ pass here: it rewrites
-- @x *# 2^k@ (and quot\/rem twins) to plain @uncheckedShiftL#@\/
-- @uncheckedShiftRL#@\/@uncheckedShiftRA#@ nodes, but the JVM class
-- lowering only maps the @uncheckedIShiftL#@\/narrow spellings to
-- @ishl@\/@ishru@, so a variable-operand product silently miscompiles
-- (@f x = x * 2; f 21@ ran to @0@ instead of @42@, and @either@
-- over @Data.Either@ with a @(* 2)@ branch lost the @Left@ arm).
-- Literal-constant products folded earlier by GHC were unaffected,
-- which hid the defect. Other targets keep the pass. Remove this
-- guard only when the JVM lowering maps the plain shift spellings.
-- See Note [W279-s8c Strength-Reduce JVM Guard].
applyOptPasses :: InTreeConfig -> MstgModule -> Either [String] MstgModule
applyOptPasses cfg mm = do
  passes0 <- case itcOptPasses cfg of
    Nothing -> Right defaultPipeline
    Just names -> case resolvePasses (Just names) of
      Left why -> Left ["unknown opt pass: " ++ why]
      Right ps -> Right ps
  let passes = case itcTarget cfg of
        TargetJvm25 -> filter ((/= "strength-reduce") . passName) passes0
        _ -> passes0
      env = (defaultOptEnv (targetProfileOf (itcTarget cfg))) {envLint = itcLint cfg}
  -- Labelled pre/post-opt boundaries around the per-pass pipeline gates
  -- (Note [W289 Pre/Post Mstg Lint Boundary]): the pre-opt door refuses
  -- a violating input naming its stage even for an empty pass list, and
  -- the post-opt door re-checks the exact module the caller receives,
  -- so no pass selection (including @Just []@) can smuggle an
  -- unchecked module past this entry point.
  checked <- case enforceLintBoundary "pre-opt" (itcLint cfg) mm of
    Left errs -> Left (map (("opt: " ++) . fmtLint) errs)
    Right m -> Right m
  case runMstgPipeline env passes checked of
    Left errs -> Left (map (("opt: " ++) . fmtLint) errs)
    Right mm2 -> case enforceLintBoundary "post-opt" (itcLint cfg) mm2 of
      Left errs -> Left (map (("opt: " ++) . fmtLint) errs)
      Right m2 -> Right m2

-- | Refuse legacy JSTG resume inputs for the single binary: a @.jstg@
-- (or @.jstg.json@) path or a @-x jstg@ language override is a legacy
-- shim input that 'loadIrModule' still decodes for backwards
-- compatibility, but the in-process pipeline must never silently honor
-- it (a stale-versioned document would enter the link unit). Fails
-- closed on the legacy spelling; canonical @.mstg@\/@.bmstg@ inputs
-- pass through.
-- See Note [W192 Strict Single-Binary In-Tree Pipeline].
refuseLegacyIrInput :: Maybe String -> FilePath -> Either String ()
refuseLegacyIrInput langOverride path
  | Just lang <- langOverride, lang == "jstg" =
      Left ("in-tree pipeline: refusing legacy -x jstg override for " ++ path ++ " (resume from .mstg or .bmstg)")
  | ".jstg.json" `isSuffixOf` path || ".jstg" `isSuffixOf` path =
      Left ("in-tree pipeline: refusing legacy .jstg input " ++ path ++ " (resume from .mstg or .bmstg)")
  | otherwise = Right ()

-- | Pin the compiler epoch before trusting any cached artifact
-- (INV-COMP-008): both stamps must parse ('parseCompilerEpoch' fails
-- closed on malformed stamps, never a vacuous epoch zero) and the live
-- toolchain epoch must equal the pinned epoch ('checkEpochAgreement'
-- refuses stale daemons, caches, and boot-archive receipts).
-- See Note [W192 Strict Single-Binary In-Tree Pipeline].
checkCompilerEpoch :: String -> String -> Either String ()
checkCompilerEpoch liveStamp pinnedStamp = do
  live <- case parseCompilerEpoch liveStamp of
    Left err -> Left ("in-tree pipeline: live epoch: " ++ err)
    Right epoch -> Right epoch
  pinned <- case parseCompilerEpoch pinnedStamp of
    Left err -> Left ("in-tree pipeline: pinned epoch: " ++ err)
    Right epoch -> Right epoch
  checkEpochAgreement live pinned

-- | Resume one module from @.mstg@ \/ @-x mstg@, @.bmstg@ \/ @-x bmstg@,
-- or backwards-compatible @.jstg@ \/ @-x jstg@ bytes. A missing or
-- unreadable file and corrupt bytes refuse as a plain 'Left' (never an
-- escaping exception): the driver turns every 'Left' into a clean
-- exit-1 refusal with no output artifact written.
-- See Note [W270 Fail-Closed IR Resume].
loadIrModule :: TargetProfile -> Maybe String -> FilePath -> IO (Either String MstgModule)
loadIrModule profile langOverride path = do
  exists <- doesFileExist path
  if not exists
    then pure (Left ("in-tree pipeline: IR input does not exist: " ++ path))
    else do
      readBack <- (try (BS.readFile path) :: IO (Either SomeException BS.ByteString))
      case readBack of
        Left err -> pure (Left ("in-tree pipeline: cannot read IR input " ++ path ++ ": " ++ show err))
        Right bytes -> pure (decodeIrBytes profile langOverride path bytes)

-- | Decode resumed IR bytes under the fail-closed contract of
-- 'loadIrModule': unknown formats and corrupt bytes are plain refusals.
-- Serialized input is untrusted, so a successfully decoded module must
-- still pass the unconditional @resume@ lint boundary (Note [W289
-- Pre/Post Mstg Lint Boundary]) before any caller may optimize,
-- merge, or emit from it: a drifted frame that decodes structurally
-- (duplicate binders, unknown constructors, rep drift) refuses here
-- naming the file, never entering the link unit unchecked.
decodeIrBytes :: TargetProfile -> Maybe String -> FilePath -> BS.ByteString -> Either String MstgModule
decodeIrBytes profile langOverride path bytes = do
  fmt <- case resolveInputFormat langOverride path of
    Left why -> Left ("in-tree pipeline: " ++ why)
    Right f -> Right f
  mm <- decodeDriverInput profile fmt bytes
  -- Cross-profile resume is refused here (Note [W292 Resume Profile
  -- and Pairing Coherence]): the binary/text decoders ignore the
  -- profile, so without this check a @jvm25@ module resumes silently
  -- under a @clr10@\/@wasmgc@ request and is optimized and emitted
  -- under the wrong target tuning. JSTG inputs carry the requested
  -- profile by construction ('fromJstgDoc'), so they pass trivially.
  if mstgTarget mm == tpName profile
    then case enforceLintBoundary "resume" True mm of
      Left errs -> Left ("in-tree pipeline: " ++ path ++ ": " ++ unlines (map fmtLint errs))
      Right checked -> Right checked
    else Left ("in-tree pipeline: " ++ path ++ ": module target "
      ++ show (mstgTarget mm) ++ " does not match requested profile "
      ++ show (tpName profile) ++ " (refusing cross-profile resume)")

-- | The ABI interface hash recorded in a module's @interface@ header
-- ('addIfaceHash'), or 'Nothing' when the header is absent.
-- See Note [W270 Fail-Closed IR Resume].
ifaceHashOf :: MstgModule -> Maybe String
ifaceHashOf mm = case lookup "interface" (mstgHeader mm) of
  Just (JObj kvs) -> case lookup "hash" kvs of
    Just (JStr h) -> Just h
    _ -> Nothing
  _ -> Nothing

-- | The sorted home imports recorded in a module's @interface@ header
-- (module name plus interface hash pairs). Resumed @.bmstg@ units carry
-- this header from 'processModule', so the strict link closure check
-- ('linkCompiledJarStrict') sees exactly the imports the @.hs@ compile
-- recorded; a resumed unit naming a missing home module refuses at
-- link time instead of degrading to external stubs.
-- See Note [W270 Fail-Closed IR Resume].
ifaceImportsOf :: MstgModule -> [(String, String)]
ifaceImportsOf mm = case lookup "interface" (mstgHeader mm) of
  Just (JObj kvs) -> nubSort
    [ (modName, modHash)
    | JObj fields <- arrItems (lookup "imports" kvs)
    , Just (JStr modName) <- [lookup "module" fields]
    , Just (JStr modHash) <- [lookup "hash" fields]
    ]
  _ -> []
  where
    arrItems (Just (JArr xs)) = xs
    arrItems _ = []

-- | Assemble the 'CompiledModule' for one resumed IR input: the module
-- identity comes from the unit itself ('mstgName', falling back to the
-- file stem for header-less legacy bytes), and the import closure and
-- interface hash come from the @interface@ header snapshot taken on
-- the direct (pre-optimization) unit, so a missing-unit resume refuses
-- through the same strict link as a fresh @.hs@ compile.
-- See Note [W270 Fail-Closed IR Resume].
compiledModuleOfIr :: FilePath -> MstgModule -> MstgModule -> CompiledModule
compiledModuleOfIr path direct optimized = CompiledModule
  { cmName = if null (mstgName direct) then dropExtension (takeFileName path) else mstgName direct
  , cmIfaceHash = ifaceHashOf direct
  , cmImports = ifaceImportsOf direct
  , cmDirect = direct
  , cmOptimized = optimized
  }

-- | Checked pairing for the resume chain (Note [W292 Resume Profile
-- and Pairing Coherence]): the direct and optimized units must be
-- the same module (unit, name, target, and JSTG version all agree;
-- the file-stem naming fallback applies only when the direct unit is
-- header-less). A mismatched pair would otherwise link the optimized
-- body of one module under the identity and import closure of
-- another, so the single-binary driver refuses it here instead.
compiledModuleOfIrChecked
  :: FilePath -> MstgModule -> MstgModule -> Either String CompiledModule
compiledModuleOfIrChecked path direct optimized
  | null mismatched = Right (compiledModuleOfIr path direct optimized)
  | otherwise =
      Left ("in-tree pipeline: resumed module pair incoherent for " ++ path
        ++ " (mismatched " ++ intercalate ", " mismatched ++ ")")
  where
    stem = dropExtension (takeFileName path)
    namesOk =
      mstgName direct == mstgName optimized
        || (null (mstgName direct) && mstgName optimized == stem)
    mismatched =
      [label | (label, ok) <-
        [ ("unit", mstgUnit direct == mstgUnit optimized)
        , ("name", namesOk)
        , ("target", mstgTarget direct == mstgTarget optimized)
        , ("version", mstgJstgVersion direct == mstgJstgVersion optimized)
        ], not ok]

-- Note [W292 Resume Profile and Pairing Coherence]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- Two resume doors stayed loose after W270: 'decodeIrBytes' decoded
-- @.bmstg@\/@.mstg@ bytes through decoders that ignore the requested
-- profile, so a module frozen for one target resumed under another
-- and was optimized and emitted with the wrong target tuning; and
-- 'compiledModuleOfIr' paired any direct unit with any optimized
-- unit, so a mismatched pair linked one module's body under another
-- module's identity and import closure. The resume door now refuses
-- when the module's recorded target differs from the requested
-- profile (@mstgTarget@ vs @tpName@), and the driver pairs resumed
-- units through 'compiledModuleOfIrChecked', which refuses unless
-- unit, name, target, and version agree across the pair. The lenient
-- 'compiledModuleOfIr' stays exported for compatibility.
-- See Note [W292 Resume Profile and Pairing Coherence].

-- Note [W270 Fail-Closed IR Resume]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- Resume-from-IR used to drop the link closure on the floor: the
-- driver synthesized 'CompiledModule' rows with an empty import list
-- and a file-stem name, and 'loadIrModule' let a missing file escape
-- as a raw IO exception. A resumed @Main.bmstg@ that imports @Lib@
-- therefore linked (or stubbed) instead of refusing, and a corrupt
-- @.bmstg@ crashed the driver instead of refusing cleanly. The fix
-- keeps one contract for both entry paths: 'loadIrModule' refuses
-- missing, unreadable, and undecodable inputs as 'Left' values, and
-- 'compiledModuleOfIr' snapshots the @interface@ header (hash plus
-- sorted home imports) that 'processModule' recorded at @.hs@ compile
-- time, so 'linkCompiledJarStrict' applies the identical
-- empty\\/duplicate\\/missing-import\\/bad-entry refusals to resumed
-- units and fresh compiles alike. Header-less legacy bytes keep the
-- previous empty-import behavior; every canonical @.bmstg@ carries
-- the header.
-- See Note [W270 Fail-Closed IR Resume].

-- | Enter closed nullary top-level closures at value positions:
-- rewrite @MVar f@ to @MApp f []@ when @f@ names a top-level
-- 0-argument closure with no free variables. Entering such a closure
-- is exactly forcing it, so the rewrite is semantics-preserving; it
-- puts the linked unit in the shape every backend invokes. In
-- particular the WasmGC backend resolves top-level references only in
-- call position and honestly refuses value-position uses, so without
-- this step a valid linked unit (a @case@ scrutinee over a home-module
-- CAF) fails @compileModule@ with @unbound variable@. Total and
-- fail-soft: thunks, static constructors and any other shape are left
-- unchanged for the backends to refuse honestly.
callNullaryTops :: MstgModule -> MstgModule
callNullaryTops mm = mm {mstgItems = map callItem (mstgItems mm)}
  where
    nullary = Set.fromList
      [ binderIdent binder
      | item <- mstgItems mm
      , MstgBind binder rhs <- bindsOf item
      , isNullaryTop rhs
      ]
    isNullaryTop (MClosure _ _ free args _ _ _) = null args && null free
    isNullaryTop _ = False
    bindsOf (MBindGroup _ binds) = binds
    bindsOf (MStringItem _ _) = []
    -- References between members of one recursive group stay in
    -- 'MVar' form: entering a fellow CAF (or the CAF itself, e.g.
    -- the tail of @ones = 1 : ones@) by a direct worker call
    -- recurses before WHNF exists. Left as variables, the JVM
    -- backend loads the shared thunk placeholder instead (see
    -- Note [Shared CAF Thunks and Blackhole-Tolerant Loads] in
    -- MstgToJvmClass); other backends refuse the shape honestly
    -- rather than loop. Non-recursive groups and cross-group
    -- references keep the entering rewrite.
    callItem (MBindGroup rec binds) =
      MBindGroup rec (map (callBind selfSet) binds)
      where
        selfSet = if rec
          then Set.fromList [binderIdent binder | MstgBind binder _ <- binds]
          else Set.empty
    callItem item = item
    callBind selfSet (MstgBind binder rhs) = MstgBind binder (callRhs selfSet rhs)
    callRhs selfSet (MClosure uu cc free args body ty dd) =
      MClosure uu cc free args (callExpr selfSet body) ty dd
    callRhs selfSet (MThunk body) = MThunk (callExpr selfSet body)
    callRhs selfSet (MSingleEntry body) = MSingleEntry (callExpr selfSet body)
    callRhs _ rhs = rhs
    callExpr selfSet (MVar ident)
      | ident `Set.member` nullary && ident `Set.notMember` selfSet = MApp ident []
      | otherwise = MVar ident
    callExpr selfSet (MCase scrut binder ty alts) =
      MCase (callExpr selfSet scrut) binder ty (map (callAlt selfSet) alts)
    callExpr selfSet (MLet rec binds body) =
      MLet rec (map (callBind selfSet) binds) (callExpr selfSet body)
    callExpr selfSet (MLetNoEscape rec binds body) =
      MLetNoEscape rec (map (callBind selfSet) binds) (callExpr selfSet body)
    callExpr selfSet (MTick name body) = MTick name (callExpr selfSet body)
    callExpr selfSet (MSpeculativeEval n fast slow) =
      MSpeculativeEval n (callExpr selfSet fast) (callExpr selfSet slow)
    callExpr selfSet (MTmcLoop hole input nil cons fun tl) =
      MTmcLoop hole input (callExpr selfSet nil) cons fun tl
    callExpr selfSet (MSimdCountedLoop n idx bound body) =
      MSimdCountedLoop n idx bound (callExpr selfSet body)
    callExpr selfSet (MChargeBytes n body) = MChargeBytes n (callExpr selfSet body)
    callExpr _ expr = expr
    callAlt selfSet (MstgAlt con binders body) = MstgAlt con binders (callExpr selfSet body)

-- | Alpha-rename top-level binders whose names collide across
-- the modules being merged. GHC-generated saturation/lift tops
-- (@lvl1@, @$llLift@, \ldots) are module-local in spirit but share
-- spellings across home modules, and the merged unit keys tops by
-- bare name, so a @Lib@ and a @Main@ that both lift a string used
-- to refuse the whole link with a name collision after pruning.
-- Every later module's colliding top (never the entry) is renamed
-- to @\<name\>$\<Module\>@ (numeric suffixes on further clashes)
-- and every value-position reference qualified by that module is
-- renamed with it; constructor, tycon, and local-binder positions
-- are untouched (locals carry no module qualification, so the
-- rename rule cannot reach them). Total and fail-soft: a module
-- set without collisions maps to itself unchanged.
-- See Note [Cross-Module Top Name Collisions].
dedupeTopNames :: String -> [MstgModule] -> [MstgModule]
dedupeTopNames entry mms = map renameInModule mms
  where
    renames = [((modName, old), new) | (modName, old, new) <- buildRenames Set.empty mms]
    renameInModule mm = mm {mstgItems = map (renameItem renames) (mstgItems mm)}
    moduleTops mm = [(miModule (binderIdent b), miName (binderIdent b))
                    | item <- mstgItems mm, MBindGroup _ binds <- [item]
                    , MstgBind b _ <- binds]
                    ++ [(miModule (binderIdent b), miName (binderIdent b))
                       | MStringItem b _ <- mstgItems mm]
    allNames = Set.fromList [n | mm <- mms, (_, n) <- moduleTops mm]
    freshName taken (modName, n) = go (0 :: Int)
      where
        base = n ++ "$" ++ maybe "M" id modName
        go k | cand `Set.notMember` taken = cand
             | otherwise = go (k + 1)
          where cand = base ++ if k == 0 then "" else "$" ++ show k
    buildRenames _ [] = []
    buildRenames seen (mm : rest) =
      let pairs = nub [(modName, n) | (modName, n) <- moduleTops mm
                                   , n /= entry
                                   , n `Set.member` seen]
          step (acc, taken) pair =
            let newName = freshName taken pair
            in ((fst pair, snd pair, newName) : acc,
                Set.insert newName taken)
          (newRenamesRev, _) = foldl step ([], seen `Set.union` allNames) pairs
          newRenames = reverse newRenamesRev
          seen' = seen `Set.union` Set.fromList [n | (_, n) <- moduleTops mm]
      in newRenames ++ buildRenames seen' rest
    renameIdent table ident =
      case lookup (miModule ident, miName ident) table of
        Just newName -> ident {miName = newName}
        Nothing -> ident
    renameFun table = renameIdent table
    renameArg table (MVarArg ident) = MVarArg (renameIdent table ident)
    renameArg _ (MLitArg lit) = MLitArg lit
    renameBind table (MstgBind binder rhs) =
      MstgBind binder {binderIdent = renameIdent table (binderIdent binder)}
        (renameRhs table rhs)
    renameRhs table (MClosure uu cc free args body ty dd) =
      MClosure uu cc (map (renameIdent table) free) args (renameExpr table body) ty dd
    renameRhs table (MConRhs tag con args rest) =
      MConRhs tag con (map (renameArg table) args) rest
    renameRhs table (MThunk body) = MThunk (renameExpr table body)
    renameRhs table (MSingleEntry body) = MSingleEntry (renameExpr table body)
    renameRhs table (MSelector idx con arg) =
      MSelector idx con (renameArg table arg)
    renameExpr table expr = case expr of
      MApp fun args -> MApp (renameFun table fun) (map (renameArg table) args)
      MVar ident -> MVar (renameIdent table ident)
      MLit lit -> MLit lit
      MCon con args -> MCon con (map (renameArg table) args)
      MOp op args reps tycon -> MOp op (map (renameArg table) args) reps tycon
      MCase scrut binder ty alts ->
        MCase (renameExpr table scrut) binder ty (map (renameAlt table) alts)
      MLet rec binds body ->
        MLet rec (map (renameBind table) binds) (renameExpr table body)
      MLetNoEscape rec binds body ->
        MLetNoEscape rec (map (renameBind table) binds) (renameExpr table body)
      MTick tick body -> MTick tick (renameExpr table body)
      MDirectCall fun args reps ->
        MDirectCall (renameFun table fun) (map (renameArg table) args) reps
      MPureRecCall fun args depth reps ->
        MPureRecCall (renameFun table fun) (map (renameArg table) args) depth reps
      MUnboxedReturn con args -> MUnboxedReturn con (map (renameArg table) args)
      MAllocCon mode con args -> MAllocCon mode con (map (renameArg table) args)
      MAllocSelector idx con arg -> MAllocSelector idx con (renameArg table arg)
      MSpeculativeEval budget fast slow ->
        MSpeculativeEval budget (renameExpr table fast) (renameExpr table slow)
      MRegionVirtualCon con args -> MRegionVirtualCon con (map (renameArg table) args)
      MTmcLoop hole input nil con elemFn tailFn ->
        MTmcLoop hole (renameArg table input) (renameExpr table nil) con
          (renameFun table elemFn) (renameFun table tailFn)
      MManagedSlice owner off len ->
        MManagedSlice (renameArg table owner) (renameArg table off) (renameArg table len)
      MSimdCountedLoop n idx bound body ->
        MSimdCountedLoop n idx (renameArg table bound) (renameExpr table body)
      MMakeHaskellWeak key val fin ->
        MMakeHaskellWeak (renameArg table key) (renameArg table val)
          (fmap (renameArg table) fin)
      MChargeBytes n body -> MChargeBytes n (renameExpr table body)
    renameAlt table (MstgAlt con binders body) =
      MstgAlt con binders (renameExpr table body)
    renameItem table (MBindGroup rec binds) =
      MBindGroup rec (map (renameBind table) binds)
    renameItem table (MStringItem binder text) =
      MStringItem binder {binderIdent = renameIdent table (binderIdent binder)} text

-- | Totalize compiler-omitted defaults: GHC omits the @DEFAULT@
-- alternative of a total match (such as @case x of I# b -> ...@), but
-- the WasmGC backend compiles every case as a test chain that requires
-- a trailing default alternative. Append a dead
-- @MDefaultAlt [] -> MApp self []@ (a manifest loop) to any case whose
-- last alternative is not a default, where @self@ is the enclosing
-- top-level nullary closure. The arm is dead by GHC's own totality
-- judgment, so it never executes; it only satisfies the backend's
-- syntactic shape requirement. Cases under non-nullary tops are left
-- for the backends to refuse honestly.
totalizeCaseDefaults :: MstgModule -> MstgModule
totalizeCaseDefaults mm = mm {mstgItems = map totalItem (mstgItems mm)}
  where
    selfOf binder rhs = case rhs of
      MClosure _ _ free args _ _ _ | null args && null free -> Just (binderIdent binder)
      _ -> Nothing
    totalItem (MBindGroup rec binds) = MBindGroup rec (map totalBind binds)
    totalItem item = item
    totalBind (MstgBind binder rhs) = MstgBind binder (totalRhs (selfOf binder rhs) rhs)
    totalRhs self (MClosure uu cc free args body ty dd) =
      MClosure uu cc free args (totalExpr self body) ty dd
    totalRhs self (MThunk body) = MThunk (totalExpr self body)
    totalRhs self (MSingleEntry body) = MSingleEntry (totalExpr self body)
    totalRhs _ rhs = rhs
    totalExpr self (MCase scrut binder ty alts) =
      MCase (totalExpr self scrut) binder ty (map (totalAlt self) (ensureDefault self alts))
    totalExpr self (MLet rec binds body) =
      MLet rec (map (totalLocal self) binds) (totalExpr self body)
    totalExpr self (MLetNoEscape rec binds body) =
      MLetNoEscape rec (map (totalLocal self) binds) (totalExpr self body)
    totalExpr self (MTick name body) = MTick name (totalExpr self body)
    totalExpr self (MSpeculativeEval n fast slow) =
      MSpeculativeEval n (totalExpr self fast) (totalExpr self slow)
    totalExpr self (MTmcLoop hole input nil cons fun tl) =
      MTmcLoop hole input (totalExpr self nil) cons fun tl
    totalExpr self (MSimdCountedLoop n idx bound body) =
      MSimdCountedLoop n idx bound (totalExpr self body)
    totalExpr self (MChargeBytes n body) = MChargeBytes n (totalExpr self body)
    totalExpr _ expr = expr
    totalLocal self (MstgBind binder rhs) = MstgBind binder (totalRhs self rhs)
    totalAlt self (MstgAlt con binders body) = MstgAlt con binders (totalExpr self body)
    ensureDefault (Just self) alts = case alts of
      [] -> alts
      -- See Note [Total indexing over guarded lists] in MstgTotal:
      -- the outer match pins 'alts' non-empty, so 'Nothing' below is
      -- unreachable and keeps the totalizer total instead of throwing.
      _ -> case lastMay alts of
        Nothing -> alts
        Just l -> case altConOf l of
          MDefaultAlt -> alts
          _ -> alts ++ [MstgAlt MDefaultAlt [] (MApp self [])]
    ensureDefault Nothing alts = alts
    altConOf (MstgAlt con _ _) = con

-- | Unbox every nullary top-level @I#@-returning closure in a linked
-- unit, not just the entry: 'unboxIntEntry' rewrites one named entry,
-- but after linking @AppMain.main = case (bVal ()) of wild { I# b -> ... }@
-- still scrutinizes a boxed @Int@ through the lifted binder @wild@, which
-- the WasmGC backend honestly refuses (@unsupported representation
-- spelling: lifted@). Folding 'unboxIntEntry' over every 0-argument
-- top-level closure turns @LibB.bVal@ into a bare unboxed-@Int#@ producer
-- end to end; the companion 'unboxIntCaseScrutinees' below repairs the
-- case sites that scrutinized the old boxed shape. Total and fail-soft:
-- 'unboxIntEntry' leaves every non-@I#@ shape unchanged for the backends
-- to refuse honestly.
unboxNullaryIntTops :: MstgModule -> MstgModule
unboxNullaryIntTops mm = foldr unboxIntEntry mm nullaryNames
  where
    nullaryNames =
      [ miName (binderIdent binder)
      | item <- mstgItems mm
      , MBindGroup _ binds <- [item]
      , MstgBind binder rhs <- binds
      , isNullaryTop rhs
      ]
    isNullaryTop (MClosure _ _ _ [] _ _ _) = True
    isNullaryTop _ = False

-- | Integer representation spellings the WasmGC backend lowers to its
-- @i64@ lane (mirrors @intRepSpellings@ in @MstgToWasmGc@).
isIntSpelling :: String -> Bool
isIntSpelling spelling = spelling `elem`
  ["int", "int8", "int16", "int32", "int64"
  , "word", "word8", "word16", "word32", "word64"
  ]

-- | Rewrite @case (f ()) of wild { I# x -> body }@ (single @I#@ arm,
-- unused case binder) to @case (f ()) of x { DEFAULT -> body }@ once @f@
-- names a nullary top closure that 'unboxNullaryIntTops' already lowered to
-- a bare unboxed-integer producer. The scrutinee value is exactly the
-- integer the @I#@ pattern would unwrap, so dropping the boxing pattern
-- preserves the value for every backend and for 'MstgEval'; the primitive
-- case with its trailing default is the shape the WasmGC backend compiles.
-- Anything else (used case binder, non-@I#@ constructor, a scrutinee that
-- is not a call to an unboxed nullary top, a non-integer field binder) is
-- left for the backends to refuse honestly.
unboxIntCaseScrutinees :: MstgModule -> MstgModule
unboxIntCaseScrutinees mm = mm {mstgItems = map goItem (mstgItems mm)}
  where
    -- Nullary tops already lowered to a bare integer result: GHC never
    -- offers an unlifted top-level binding, so these are exactly the
    -- closures 'unboxNullaryIntTops' produced (plus any optimizer-built
    -- integer worker, which genuinely returns an integer as well).
    intTops = Set.fromList
      [ binderIdent binder
      | item <- mstgItems mm
      , MBindGroup _ binds <- [item]
      , MstgBind binder rhs <- binds
      , isIntTop rhs
      ]
    isIntTop (MClosure _ _ _ [] _ (Just [rep]) _) = isIntSpelling (repSpelling rep)
    isIntTop _ = False
    -- Bare-integer tops of any arity (w271-s9b): a top closure whose
    -- every result path is a bare integer once the nullary int tops
    -- above are unboxed (nested StgCase alternatives returning shared
    -- nullary tops are the motivating shape). Fixed point seeded by
    -- 'intTops'; such tops are retyped to a bare @int@ result and
    -- their @I#@-scrutinizing cases revealed as primitive below.
    topBodies =
      [ (binderIdent binder, body)
      | item <- mstgItems mm
      , MBindGroup _ binds <- [item]
      , MstgBind binder (MClosure _ _ _ _ body _ _) <- binds
      ]
    bareTops = closeBare (length topBodies + 1) intTops
    closeBare 0 s = s
    closeBare n s =
      let s' = foldr addBare s topBodies
       in if Set.size s' == Set.size s then s else closeBare (n - 1) s'
    addBare (ident, body) acc
      | bareExpr acc body = Set.insert ident acc
      | otherwise = acc
    bareExpr s = \case
      MLit (NumberLit rep _) -> isIntSpelling rep
      MVar ident -> ident `Set.member` s
      MApp fun _ -> fun `Set.member` s
      MDirectCall fun _ _ -> fun `Set.member` s
      MPureRecCall fun _ _ _ -> fun `Set.member` s
      MCase _ _ _ alts -> not (null alts) && all (\(MstgAlt _ _ body) -> bareExpr s body) alts
      MLet _ _ body -> bareExpr s body
      MLetNoEscape _ _ body -> bareExpr s body
      MTick _ body -> bareExpr s body
      MChargeBytes _ body -> bareExpr s body
      MSpeculativeEval _ fast slow -> bareExpr s fast && bareExpr s slow
      MOp _ _ reps _ -> case reps of
        [rep] -> isIntSpelling (repSpelling rep)
        _ -> False
      _ -> False
    goItem (MBindGroup rec binds) = MBindGroup rec (map goBind binds)
    goItem item = item
    goBind (MstgBind binder rhs) = MstgBind binder' (goRhs rhs')
      where
        (binder', rhs')
          | binderIdent binder `Set.member` bareTops = retypeBare binder rhs
          | otherwise = (binder, rhs)
    retypeBare b (MClosure uu cc free args body _ dd) =
      (b {binderReps = [MstgRep "int"]}, MClosure uu cc free args body (Just [MstgRep "int"]) dd)
    retypeBare b rhs = (b, rhs)
    goRhs (MClosure uu cc free args body ty dd) =
      MClosure uu cc free args (goExpr body) ty dd
    goRhs (MThunk body) = MThunk (goExpr body)
    goRhs (MSingleEntry body) = MSingleEntry (goExpr body)
    goRhs rhs = rhs
    goAlt (MstgAlt con binders body) = MstgAlt con binders (goExpr body)
    goExpr (MCase scrut binder _ty [MstgAlt (MDataAlt con) [field] rhs])
      | miName con == "I#"
      , isIntSpelling (singleRep field)
      , isIntTopCall scrut
      , binderIdent binder `Set.notMember` freeVarsExprSet rhs =
        MCase (enterTop scrut) field (MPrimAlt (MstgRep "int")) [MstgAlt MDefaultAlt [] (goExpr rhs)]
    goExpr (MCase scrut binder ty alts) =
      MCase (goExpr scrut) binder ty (map goAlt alts)
    goExpr (MLet rec binds body) =
      MLet rec (map goBind binds) (goExpr body)
    goExpr (MLetNoEscape rec binds body) =
      MLetNoEscape rec (map goBind binds) (goExpr body)
    goExpr (MTick name body) = MTick name (goExpr body)
    goExpr (MSpeculativeEval n fast slow) =
      MSpeculativeEval n (goExpr fast) (goExpr slow)
    goExpr (MTmcLoop hole input nil cons fun tl) =
      MTmcLoop hole input (goExpr nil) cons fun tl
    goExpr (MSimdCountedLoop n idx bound body) =
      MSimdCountedLoop n idx bound (goExpr body)
    goExpr (MChargeBytes n body) = MChargeBytes n (goExpr body)
    goExpr expr = expr
    singleRep binder = case binderReps binder of
      [rep] -> repSpelling rep
      _ -> ""
    isIntTopCall (MApp fun _) = fun `Set.member` bareTops
    isIntTopCall (MVar fun) = fun `Set.member` bareTops
    isIntTopCall _ = False
    enterTop (MVar fun) = MApp fun []
    enterTop scrut = scrut

-- | Merge compiled package modules into one closed link unit: first
-- module keeps its identity rows, alternative order normalized,
-- value-position uses of closed nullary top closures entered as calls,
-- the boxed-@Int@ entry unboxed, every nullary @I#@ top unboxed with its
-- @I#@-scrutinizing cases revealed as primitive cases, compiler-omitted
-- case defaults totalized, unreachable bindings pruned from the entry,
-- top-level uniqueness enforced, and a final lint.
mergeForLink :: Bool -> String -> [MstgModule] -> Either String MstgModule
mergeForLink doLint entry mms = do
  merged <- mergeMstgModules (dedupeTopNames entry mms)
  let normalized = callNullaryTops (normalizeAltOrder merged)
      unboxed = unboxIntEntry entry normalized
      -- Reveal bare-int scrutinees (w271-s9b), then unbox the entry
      -- again: a single-call entry scrutinizing a bare-int worker
      -- only becomes a bare-integer producer after the reveal, and
      -- 'unboxIntEntry' is a no-op on entries already unboxed.
      revealed = unboxIntCaseScrutinees (unboxNullaryIntTops unboxed)
      linked = totalizeCaseDefaults (unboxIntEntry entry revealed)
  -- A constant-folded entry (every argument a literal, so the
  -- optimizer folds the body to a non-closure right-hand side) has
  -- no closure for 'pruneDeadFromEntry' to prune from: keep the
  -- linked module unpruned (deduplicated by top name, so generated
  -- per-module tops such as @$trModule@ cannot collide) instead of
  -- refusing a program the backends lower fine.
  -- See Note [W272 Float Lane and Wide Frame Slots] in
  -- 'MstgToJvmClass'.
  pruned <- case pruneDeadFromEntry entry linked of
    Left why
      | "entry right-hand side is not a function" `isInfixOf` why ->
          Right (dedupeTopBinders linked)
    other -> other
  let resolved = resolveBaseMapExternal pruned
  _ <- checkUniqueTopNames resolved
  -- Labelled post-link boundary (Note [W290 Tightened Lint
  -- Boundaries]): the merged unit is the exact value every backend
  -- receives, so it passes the shared boundary at @post-link@ with
  -- the caller's switch -- full lint when on, and the
  -- malformed-binder precondition (specific sites, never a generic
  -- message) even when off. No truncation: every violation is named.
  case enforceLintBoundary "post-link" doLint resolved of
    Left errs -> Left ("link lint failed: " ++ unlines (map fmtLint errs))
    Right checked -> Right checked

-- | Resolve the pure base @map@ external at link time by synthesizing
-- its definition as a top-level binder of the merged unit and dropping
-- the external row, so references resolve to the real closure instead
-- of the boxed external stub (which returns the type default, @null@
-- for a lifted result). Fail-soft: without the external row, without
-- both list constructors, or when a home top already binds @map@, the
-- module passes through unchanged for the backends to refuse honestly.
-- See Note [W280-s8c Base Map External Resolution].
resolveBaseMapExternal :: MstgModule -> MstgModule
resolveBaseMapExternal mm = case (mapExternal, nilCon, consInfo) of
  (Just mapId, Just nilC, Just (consC, listTy))
    | "map" `notElem` topOccNames mm ->
        mm { mstgExternals = [e | e@(MstgExternal i _ _ _ _ _) <- mstgExternals mm, i /= mapId]
           , mstgItems = mstgItems mm ++ [MBindGroup True [mapBind mapId nilC consC listTy]]
           }
  _ -> mm
  where
    isBaseMap i = miName i == "map"
      && miModule i `elem` map Just ["GHC.Internal.Base", "GHC.Base"]
    mapExternal = case [i | MstgExternal i _ _ _ _ _ <- mstgExternals mm, isBaseMap i] of
      (i : _) -> Just i
      [] -> Nothing
    isListCon i = miModule i `elem` map Just ["GHC.Internal.Types", "GHC.Types"]
    conOf nm = case [c | c@(MstgDataCon i _ _ _ _) <- mstgDataCons mm, miName i == nm, isListCon i] of
      (c : _) -> Just c
      [] -> Nothing
    nilCon = case conOf "[]" of
      Just (MstgDataCon c _ _ _ _) -> Just c
      Nothing -> Nothing
    consInfo = case conOf ":" of
      Just (MstgDataCon c ty _ _ _) -> Just (c, ty)
      Nothing -> Nothing
    liftedB nm ord = MstgBinder (localIdent nm ord) [MstgRep "lifted"] Nothing
    mapBind mapId nilC consC listTy =
      let fB = liftedB "w280MapF" 9100
          xsB = liftedB "w280MapXs" 9101
          scrB = liftedB "w280MapScr" 9102
          xB = liftedB "w280MapX" 9103
          xsB' = liftedB "w280MapXs'" 9104
          yB = liftedB "w280MapY" 9105
          tB = liftedB "w280MapT" 9106
          fid = binderIdent fB
          body = MCase (MVar (binderIdent xsB)) scrB (MAlgAlt listTy)
            [ MstgAlt (MDataAlt nilC) [] (MCon nilC [])
            , MstgAlt (MDataAlt consC) [xB, xsB'] $
                MLet False [MstgBind yB (MThunk (MApp fid [MVarArg (binderIdent xB)]))]
                  (MLet False [MstgBind tB (MThunk (MApp mapId [MVarArg fid, MVarArg (binderIdent xsB')]))]
                    (MCon consC [MVarArg (binderIdent yB), MVarArg (binderIdent tB)]))
            ]
      in MstgBind (MstgBinder mapId [MstgRep "lifted"] (Just False))
           (MClosure "reentrant" "current" [] [fB, xsB] body (Just [MstgRep "lifted"]) Nothing)

-- | Keep the first top-level binder per name, in module order (the
-- unpruned constant-entry fallback above: per-module generated tops
-- share names across the merged modules and must not collide at
-- 'checkUniqueTopNames').
dedupeTopBinders :: MstgModule -> MstgModule
dedupeTopBinders mm = mm {mstgItems = goItems (mstgItems mm) []}
  where
    goItems [] _ = []
    goItems (MBindGroup rec binds : rest) seen =
      let (kept, seen') = goBinds binds seen
      in (if null kept then [] else [MBindGroup rec kept]) ++ goItems rest seen'
    goItems (item : rest) seen = item : goItems rest seen
    goBinds [] seen = ([], seen)
    goBinds (b@(MstgBind binder _) : rest) seen
      | miName (binderIdent binder) `elem` seen = goBinds rest seen
      | otherwise =
          let (kept, seen') = goBinds rest (miName (binderIdent binder) : seen)
          in (b : kept, seen')

-- | Top-level occurrence names bound by a module, in module order.
topOccNames :: MstgModule -> [String]
topOccNames mm =
  [miName (binderIdent binder) | item <- mstgItems mm, MstgBind binder _ <- itemBinds item]
  where
    itemBinds (MBindGroup _ binds) = binds
    itemBinds _ = []

-- | Last user-written top binder: GHC-generated binders (@$trModule@,
-- @$w...@ workers) sort wherever GHC emits them, but user-written
-- Haskell binders never start with @$@. Falls back to the plain last
-- binder when every binder is generated.
lastUserTop :: [String] -> Maybe String
lastUserTop tops = case filter (not . isGen) tops of
  (user : users) -> lastMay (user : users)
  [] -> lastMay tops
  where
    isGen ('$' : _) = True
    isGen _ = False

-- | Resolve the entry binding name: the requested name when bound, else
-- the last user-written top-level binder. Fails closed on binder-less
-- modules.
resolveEntryName :: String -> MstgModule -> Either String String
resolveEntryName want mm = case filter (== want) (topOccNames mm) of
  (found : _) -> Right found
  [] -> case lastUserTop (topOccNames mm) of
    Just fallback -> Right fallback
    Nothing -> Left "link: module has no top-level bindings"

-- | Strict entry resolution for the single binary: the requested name
-- must name a bound top-level binder, else the link is refused. Unlike
-- 'resolveEntryName' there is no fallback to the last user-written
-- binder: silently entering another binder would run a program the
-- caller never named, so a misspelled @--entry@ fails closed here.
-- See Note [W192 Strict Single-Binary In-Tree Pipeline].
resolveEntryStrict :: String -> MstgModule -> Either String String
resolveEntryStrict want mm
  | want `elem` topOccNames mm = Right want
  | null (topOccNames mm) = Left "link: module has no top-level bindings"
  | otherwise =
      Left ("link: entry " ++ show want ++ " is not bound (refusing silent fallback to another binder)")

-- | Default link entry across modules: @main@ when any module binds
-- it, else the last user-written top-level binder across the modules in
-- order ('lastUserTop'), so a single-entry module without @main@ (such
-- as @Fib@ offering @result@) resolves to the entry the user wrote; an
-- explicit @--entry@ never falls back. Fails closed on binder-less
-- inputs.
defaultLinkEntry :: [MstgModule] -> Either String String
defaultLinkEntry mms =
  let tops = concatMap topOccNames mms
  in case tops of
    [] -> Left "link: no top-level bindings to choose a default entry from"
    _ | "main" `elem` tops -> Right "main"
      | otherwise -> case lastUserTop tops of
          Just fallback -> Right fallback
          Nothing -> Left "link: no top-level bindings to choose a default entry from"

-- | Resolve the WasmGC entry closure identity: the requested name when
-- it names a top-level closure, else the last user-written top-level
-- closure (same rationale as 'resolveEntryName').
resolveWasmEntry :: String -> MstgModule -> Either String MstgIdent
resolveWasmEntry want mm = case filter ((== want) . miName) closures of
  (found : _) -> Right found
  [] -> case lastUserTop (map miName closures) of
    Nothing -> Left "link: module has no top-level closures for the wasm entry"
    Just fallback -> case filter ((== fallback) . miName) closures of
      (found : _) -> Right found
      [] -> Left "link: module has no top-level closures for the wasm entry"
  where
    closures =
      [binderIdent binder | item <- mstgItems mm, MstgBind binder rhs <- itemBinds item, isClosure rhs]
    itemBinds (MBindGroup _ binds) = binds
    itemBinds _ = []
    isClosure (MClosure {}) = True
    isClosure _ = False

-- ---------------------------------------------------------------------------
-- Multi-backend emission (all in memory, zero subprocesses)
-- ---------------------------------------------------------------------------

-- | Normalize any module for backend emission: resolve the entry (the
-- requested name when bound, else the default link entry) and run the
-- link step without lint (entry-unbox, nullary-call normalization,
-- entry pruning, top-uniqueness). Already-linked units pass through
-- unchanged: every step is idempotent. Backend verification still
-- fails closed on genuinely unsupported shapes.
linkForEmit :: String -> MstgModule -> Either String (MstgModule, String)
linkForEmit want mm = do
  entry <- resolveEntryName want mm
  linked <- mergeForLink False entry [mm]
  Right (linked, entry)

-- | Lower one normalized MSTG module to the verified JVM class
-- files of the real @StgTopBinding -> MSTG -> MstgToJvmClass@ path:
-- the requested entry is validated by the JVM leg and bound
-- strictly to a top-level binder ('resolveEntryStrict', never a
-- silent fallback to another binder), the module is link-normalized
-- from that entry, lowered in memory, and every emitted class
-- clears the JVM leg's per-class gate (non-empty, @0xCAFEBABE@,
-- @ClassFile v69@, readable constant pool) before any byte leaves
-- this function. Empty, malformed, or unbound entries fail closed
-- with no class bytes at all.
-- See Note [W263b Real MSTG JVM Jar Emission] in
-- GHC.Driver.Backend.JVM.
emitClassBytes :: MstgModule -> String -> Either String [(String, BS.ByteString)]
emitClassBytes mm want = do
  prog <- strictJvmProgram mm want
  Right (jvmClasses prog)

-- | Runnable @ClassFile v69@ @.jar@ bytes with a manifest @Main-Class@:
-- the entry closure is evaluated and its @Int@ result printed. The
-- entry is strict (see 'emitClassBytes'): an empty, malformed, or
-- unbound entry name refuses with no jar bytes, never a jar that
-- runs a different binder than the caller named. Jar assembly and
-- archive re-verification belong to the JVM leg
-- ('JvmBackend.emitBackendJar'): gate, deterministic STORED pack,
-- structural re-check of the finished bytes. No external @java@,
-- @javac@, @jar@ tool, host-compiler, or Java-compiler subprocess is
-- involved at any point ('INV-COMP-006'); HotSpot @-Xverify:all@
-- execution is the live second leg at test time ('INV-QUAL-002').
emitJarBytes :: MstgModule -> String -> Either String BS.ByteString
emitJarBytes mm want = do
  prog <- strictJvmProgram mm want
  JvmBackend.emitBackendJar (jvmMainClass prog) (jvmClasses prog)

-- | Checked jar emission (w273-s9c): strict entry binding and
-- link-normalization as 'emitJarBytes', then both independent jar
-- assembly paths must agree byte for byte: the JVM leg packer
-- ('JvmBackend.emitBackendJar', with its archive re-verification)
-- and the 'MstgToJvmClass' assembler ('jvmAssembleJar', gated by
-- 'EmitVerify.verifyEmittedClasses'). Deterministic emission is a
-- hard requirement, so any divergence between the two packers
-- fails closed with no jar bytes instead of shipping whichever
-- packer happened to run. HotSpot @-Xverify:all@ execution remains
-- the live third leg at test time.
emitJarBytesChecked :: MstgModule -> String -> Either String BS.ByteString
emitJarBytesChecked mm want = do
  prog <- strictJvmProgram mm want
  _ <- EmitVerify.verifyEmittedClasses (jvmMainClass prog) (jvmClasses prog)
  jarBackend <- JvmBackend.emitBackendJar (jvmMainClass prog) (jvmClasses prog)
  jarDirect <- jvmAssembleJar prog
  if jarBackend == jarDirect
    then Right jarBackend
    else Left "in-tree pipeline: jar packers disagree (refusing non-deterministic emission)"

-- | Fail closed when a lowered program references the explicit
-- Haskell stack class (@bridge\/rt\/HsXStack@, see
-- Note [W275 Explicit Haskell Stack Frames] in 'MstgToJvmClass')
-- without carrying the class itself: such a jar would die at
-- HotSpot link time instead of at emission.
checkExplicitStackClasses :: JvmProgram -> Either String ()
checkExplicitStackClasses prog
  | not needsStack = Right ()
  | hsXStackClassName `elem` map fst (jvmClasses prog) = Right ()
  | otherwise =
      Left "in-tree pipeline: program references bridge/rt/HsXStack but the explicit-stack class is missing (refusing to emit)"
  where
    needle = BSC.pack hsXStackClassName
    needsStack = any (\(name, bytes) -> name /= hsXStackClassName && BS.isInfixOf needle bytes) (jvmClasses prog)

-- | Strict JVM lowering shared by 'emitClassBytes' and
-- 'emitJarBytes': validate the entry spelling, bind it strictly
-- to a top-level binder, link-normalize from it, lower through
-- 'MstgToJvmClass', and gate the emitted classes at the JVM leg.
strictJvmProgram :: MstgModule -> String -> Either String JvmProgram
strictJvmProgram mm want = do
  entry0 <- JvmBackend.validateBackendEntry want
  entry <- resolveEntryStrict entry0 mm
  linked0 <- mergeForLink False entry [mm]
  linked <- lowerFfiNative linked0
  prog <- mstgToJvmProgram (lowerMutablePrimops linked) entry []
  _ <- JvmBackend.verifyBackendClasses (jvmMainClass prog) (jvmClasses prog)
  _ <- checkExplicitStackClasses prog
  Right prog

-- | Admitted static-@ccall@ libm symbols lowering to the exact
-- @java.lang.Math@ delegate primops of the JVM lane (see Note
-- [W274-s9d FfiNative Downcall Lowering]): unary @Double -> Double@
-- symbols map to their @*Double#@ primops; @pow@ maps to @**##@.
ffiNativeUnary :: [(String, String)]
ffiNativeUnary =
  [ (s, s ++ "Double#")
  | s <- [ "sin", "cos", "tan", "asin", "acos", "atan"
         , "sinh", "cosh", "tanh", "asinh", "acosh", "atanh"
         , "exp", "expm1", "log", "log1p", "sqrt", "fabs" ]
  ]

-- | Lower every foreign call in a linked module (see Note
-- [W274-s9d FfiNative Downcall Lowering]): admitted static
-- @ccall@ safe\/unsafe libm shapes become their primop lanes with
-- the trailing STG state-token argument dropped; every other
-- foreign shape (dynamic, @capi@, @interruptible@, unknown symbol,
-- wrong arity or result rep) refuses deterministically with no
-- class bytes, never the historical verified zero stub.
lowerFfiNative :: MstgModule -> Either String MstgModule
lowerFfiNative mm = do
  items <- mapM ffiItem (mstgItems mm)
  Right (mm {mstgItems = items})
  where
    ffiItem (MBindGroup rec binds) = MBindGroup rec <$> mapM ffiBind binds
    ffiItem (MStringItem b s) = Right (MStringItem b s)
    ffiBind (MstgBind b rhs) = MstgBind b <$> ffiRhs rhs
    ffiRhs (MClosure u ccs free args body tr dead) =
      MClosure u ccs free args <$> ffiExpr body <*> pure tr <*> pure dead
    ffiRhs (MConRhs ccs con args mstrs) = Right (MConRhs ccs con args mstrs)
    ffiRhs (MThunk e) = MThunk <$> ffiExpr e
    ffiRhs (MSingleEntry e) = MSingleEntry <$> ffiExpr e
    ffiRhs (MSelector n i a) = Right (MSelector n i a)
    ffiExpr (MOp op args reps ty) = ffiOp op args reps ty
    ffiExpr (MCase e b t alts) =
      MCase <$> ffiExpr e <*> pure b <*> pure t <*> mapM ffiAlt alts
    ffiExpr (MLet r binds e) = MLet r <$> mapM ffiBind binds <*> ffiExpr e
    ffiExpr (MLetNoEscape r binds e) =
      MLetNoEscape r <$> mapM ffiBind binds <*> ffiExpr e
    ffiExpr (MTick n e) = MTick n <$> ffiExpr e
    ffiExpr (MSpeculativeEval n e1 e2) =
      MSpeculativeEval n <$> ffiExpr e1 <*> ffiExpr e2
    ffiExpr (MTmcLoop b a e i1 i2 i3) =
      MTmcLoop b a <$> ffiExpr e <*> pure i1 <*> pure i2 <*> pure i3
    ffiExpr (MSimdCountedLoop n b1 b2 e) =
      MSimdCountedLoop n b1 b2 <$> ffiExpr e
    ffiExpr (MChargeBytes n e) = MChargeBytes n <$> ffiExpr e
    ffiExpr (MApp i args) = Right (MApp i args)
    ffiExpr (MVar i) = Right (MVar i)
    ffiExpr (MLit l) = Right (MLit l)
    ffiExpr (MCon i args) = Right (MCon i args)
    ffiExpr (MDirectCall i args reps) = Right (MDirectCall i args reps)
    ffiExpr (MPureRecCall i args n reps) = Right (MPureRecCall i args n reps)
    ffiExpr (MUnboxedReturn i args) = Right (MUnboxedReturn i args)
    ffiExpr (MAllocCon p i args) = Right (MAllocCon p i args)
    ffiExpr (MAllocSelector n i a) = Right (MAllocSelector n i a)
    ffiExpr (MManagedSlice a1 a2 a3) = Right (MManagedSlice a1 a2 a3)
    ffiExpr (MRegionVirtualCon i args) = Right (MRegionVirtualCon i args)
    ffiExpr (MMakeHaskellWeak a1 a2 a3) = Right (MMakeHaskellWeak a1 a2 a3)
    ffiAlt (MstgAlt con binders e) = MstgAlt con binders <$> ffiExpr e
    ffiOp (MPrimOp n) args reps ty = Right (MOp (MPrimOp n) args reps ty)
    ffiOp (MPrimCall n u) args reps ty = Right (MOp (MPrimCall n u) args reps ty)
    ffiOp (MForeignDynamic conv safety) _args _reps _ty =
      Left ("ffi-native: dynamic foreign call refused (conv " ++ conv
        ++ ", safety " ++ safety ++ "): no static C symbol to lower")
    ffiOp (MForeignStatic conv safety label isFun) args reps ty
      | label == "rintDouble" && conv == "ccall"
      , safety `elem` ["safe", "unsafe"] && isFun
      , [r] <- reps, repSpelling r == "double"
      , [xarg, MVarArg stId] <- args
      , miName stId `elem` ["void#", "realWorld#"] =
          Right (rintExpr xarg)
      | otherwise = do
          prim <- ffiPrimName conv safety label isFun args reps
          Right (MOp (MPrimOp prim) (init args) reps ty)
    ffiPrimName conv safety label isFun args reps
      | conv /= "ccall" =
          Left ("ffi-native: foreign conv refused: " ++ conv ++ " " ++ label)
      | safety `notElem` ["safe", "unsafe"] =
          Left ("ffi-native: foreign safety refused: " ++ safety ++ " " ++ label)
      | not isFun =
          Left ("ffi-native: foreign value (non-function) refused: " ++ label)
      | otherwise = case lookup label ffiNativeUnary of
          Just prim
            | repsAreDouble && length args == 2 && hasStateToken ->
                Right prim
            | otherwise -> Left (shapeErr label 1)
          Nothing
            | label == "pow" && repsAreDouble
                && length args == 3 && hasStateToken ->
                Right "**##"
            | label == "pow" -> Left (shapeErr label 2)
            | otherwise ->
                Left ("ffi-native: foreign symbol refused: " ++ label)
      where
        repsAreDouble = case reps of
          [r] -> repSpelling r == "double"
          _ -> False
        shapeErr :: String -> Int -> String
        shapeErr sym arity =
          "ffi-native: foreign shape refused for " ++ sym
            ++ ": want " ++ show arity
            ++ " Double arg(s) plus STG state token, [double] result; got "
            ++ show (length args) ++ " arg(s), reps " ++ show reps
        hasStateToken = case lastMay args of
          Just (MVarArg i) -> miName i `elem` ["void#", "realWorld#"]
          _ -> False

-- | Exact round-half-even rewrite for an admitted @rintDouble@ site
-- (see Note [W281-s8c RintDouble Lowering]): a ladder of single-primop
-- cases over already-lowered primops only -- @fabsDouble#@ magnitude,
-- @double2Int#@ truncation, @-##@ fraction, @>##@\/@==##@ half tests,
-- @remInt#@ parity, sign reapplication, @int2Double#@ result. The
-- argument is a pure STG atom (variable or literal), reused freely.
-- Documented boundary (the LLVM lane's, mirrored): magnitudes past
-- the @Int#@ range saturate at @double2Int#@, NaN collapses to zero,
-- and the sign of @-0.0@ is lost; in-range finite inputs match C
-- @rint@ under the default round-to-nearest-even mode exactly.
rintExpr :: MstgArg -> MstgExpr
rintExpr xarg = go taken0
  where
    taken0 = case xarg of
      MVarArg i -> Set.singleton i
      MLitArg _ -> Set.empty
    var b = MVarArg (binderIdent b)
    halfLit = MLitArg (DoubleBits "3fe0000000000000")
    zeroLit = MLitArg (DoubleBits "0000000000000000")
    intLit :: Int -> MstgArg
    intLit n = MLitArg (NumberLit "int" (show n))
    headRep (r : _) = r
    headRep [] = repIntM
    step taken base reps name args cont =
      let b = freshBinder taken base reps
      in MCase (MOp (MPrimOp name) args reps Nothing) b (MPrimAlt (headRep reps))
           [MstgAlt MDefaultAlt [] (cont (Set.insert (binderIdent b) taken) b)]
    go taken = step taken "w281rintAbs" [repDoubleM] "fabsDouble#" [xarg] $ \t1 aB ->
      step t1 "w281rintTrunc" [repIntM] "double2Int#" [var aB] $ \t2 tiB ->
      step t2 "w281rintTruncD" [repDoubleM] "int2Double#" [var tiB] $ \t3 tdB ->
      step t3 "w281rintFrac" [repDoubleM] "-##" [var aB, var tdB] $ \t4 fracB ->
      step t4 "w281rintGt" [repIntM] ">##" [var fracB, halfLit] $ \t5 gtB ->
      step t5 "w281rintEq" [repIntM] "==##" [var fracB, halfLit] $ \t6 eqB ->
      step t6 "w281rintRem" [repIntM] "remInt#" [var tiB, intLit 2] $ \t7 remB ->
      step t7 "w281rintNeg" [repIntM] "<##" [xarg, zeroLit] $ \t8 negB ->
      step t8 "w281rintBase" [repIntM] "+#" [var tiB, var gtB] $ \t9 baseB ->
      step t9 "w281rintAdj" [repIntM] "*#" [var eqB, var remB] $ \t10 adjB ->
      step t10 "w281rintMag" [repIntM] "+#" [var baseB, var adjB] $ \t11 magB ->
      step t11 "w281rintTwoNeg" [repIntM] "*#" [intLit 2, var negB] $ \t12 twoNegB ->
      step t12 "w281rintSgn" [repIntM] "-#" [intLit 1, var twoNegB] $ \t13 sgnB ->
      step t13 "w281rintRes" [repIntM] "*#" [var magB, var sgnB] $ \_ resB ->
        MOp (MPrimOp "int2Double#") [var resB] [repDoubleM] Nothing

-- Mutable-cell rewrite plans ('MutablePlan', 'mutablePlanFor') are
-- classified in 'JvmClosureLower'; 'lowerMutablePrimops' below applies
-- them. Concurrency primops with no sequential reading (@fork#@,
-- @casMutVar#@) are deliberately absent and stay refused.

-- | Sequential lowering of mutable-cell primops (see Note [W275
-- Sequential Mutable Primop Lowering]): rewrite each planned primop
-- site -- a case over the primop's carrier, in the exact shape GHC
-- emits -- into the read\/write\/flag sequence over the cell primops
-- the JVM lane lowers exactly. Total and fail-soft: a site whose
-- carrier shape, arity, or tuple constructors do not match the plan
-- is left untouched for the boot linker to refuse honestly.
lowerMutablePrimops :: MstgModule -> MstgModule
lowerMutablePrimops mm = mm {mstgItems = map goItem (mstgItems mm)}
  where
    cons = tupleConsOf (mstgDataCons mm)
    goItem (MBindGroup rec binds) = MBindGroup rec (map goBind binds)
    goItem item = item
    goBind (MstgBind b rhs) = MstgBind b (goRhs rhs)
    goRhs (MClosure u ccs free args body tr dead) =
      MClosure u ccs free args (goExpr body) tr dead
    goRhs (MThunk e) = MThunk (goExpr e)
    goRhs (MSingleEntry e) = MSingleEntry (goExpr e)
    goRhs rhs = rhs
    goExpr (MCase (MOp (MPrimOp pn) args reps _) _ _altTy [MstgAlt (MDataAlt con) fields body])
      | Just plan <- mutablePlanFor pn
      , Just rewritten <- planRewrite cons plan args reps con fields (goExpr body) =
          rewritten
    goExpr (MCase e b t alts) =
      MCase (goExpr e) b t (map goAlt alts)
    goExpr (MLet r binds e) = MLet r (map goBind binds) (goExpr e)
    goExpr (MLetNoEscape r binds e) =
      MLetNoEscape r (map goBind binds) (goExpr e)
    goExpr (MTick n e) = MTick n (goExpr e)
    goExpr (MSpeculativeEval n e1 e2) =
      MSpeculativeEval n (goExpr e1) (goExpr e2)
    goExpr (MTmcLoop b a e i1 i2 i3) =
      MTmcLoop b a (goExpr e) i1 i2 i3
    goExpr (MSimdCountedLoop n idx bound e) =
      MSimdCountedLoop n idx bound (goExpr e)
    goExpr (MChargeBytes n e) = MChargeBytes n (goExpr e)
    goExpr e = e
    goAlt (MstgAlt con binders e) = MstgAlt con binders (goExpr e)

-- | Unboxed-tuple constructors of one module, by name.
data TupleCons = TupleCons
  { tcSolo :: Maybe (MstgIdent, MstgIdent)
  , tcUnit :: Maybe MstgIdent
  , tcPair :: Maybe (MstgIdent, MstgIdent)
  }

tupleConsOf :: [MstgDataCon] -> TupleCons
tupleConsOf dcons = TupleCons
  { tcSolo = findCon "MkSolo#"
  , tcUnit = fmap fst (findCon "(##)")
  , tcPair = findCon "(,)"
  }
  where
    findCon name =
      case [(c, t) | MstgDataCon c t _ _ _ <- dcons, miName c == name] of
        (hit : _) -> Just hit
        [] -> Nothing

repLiftedM :: MstgRep
repLiftedM = MstgRep "lifted"

repIntM :: MstgRep
repIntM = MstgRep "int"

-- | Double result rep for the 'rintExpr' rewrite ladder.
repDoubleM :: MstgRep
repDoubleM = MstgRep "double"

-- | One planned rewrite: sequential cell operations ending in the
-- original continuation with the original result binders bound.
-- 'Nothing' refuses the shape (the site is left for the linker).
-- Flag binders are bound as case binders over the @eqAddr#@ result
-- (never as let-thunks), so consumers read a bare integer local.
planRewrite :: TupleCons -> MutablePlan -> [MstgArg] -> [MstgRep]
            -> MstgIdent -> [MstgBinder] -> MstgExpr -> Maybe MstgExpr
planRewrite cons plan args _reps _con fields body = case plan of
  PlanIsEmptyMVar -> case (args, fields, tcSolo cons) of
    ([mv, st], [flagB], Just (soloCon, _)) ->
      let payB = freshFor "w275pay" [repLiftedM]
          flagCase = MCase
            (prim "eqAddr#" [later payB, MLitArg NullAddrLit] [repIntM])
            flagB (MPrimAlt repIntM) [MstgAlt MDefaultAlt [] body]
      in Just (soloCase soloCon payB
        (prim "readMVar#" [mv, st] [repLiftedM]) flagCase)
    _ -> Nothing
  PlanTryPutMVar -> case (args, fields, tcSolo cons, tcUnit cons) of
    ([mv, val, st], [flagB], Just (soloCon, _), Just unitCon) ->
      let payB = freshFor "w275pay" [repLiftedM]
          nullEq = prim "eqAddr#" [MLitArg NullAddrLit, MLitArg NullAddrLit] [repIntM]
          putE = voidCase unitCon
            (prim "putMVar#" [mv, val, st] [])
            (MCase nullEq flagB (MPrimAlt repIntM) [MstgAlt MDefaultAlt [] body])
          fullE = MCase (prim "eqAddr#" [later payB, MLitArg NullAddrLit] [repIntM])
            flagB (MPrimAlt repIntM) [MstgAlt MDefaultAlt [] body]
          flagCase = MCase (prim "eqAddr#" [later payB, MLitArg NullAddrLit] [repIntM])
            (freshFor "w275eq" [repIntM]) (MPrimAlt repIntM)
            [ MstgAlt MDefaultAlt [] fullE
            , MstgAlt (MLitAlt (NumberLit "int" "1")) [] putE ]
      in Just (soloCase soloCon payB
        (prim "readMVar#" [mv, st] [repLiftedM]) flagCase)
    _ -> Nothing
  PlanTryReadMVar -> case (args, fields, tcSolo cons) of
    ([mv, st], [flagB, valB], Just (soloCon, _)) ->
      -- Flag is 1 when present: 1 - (payload == null). The lane's
      -- address-compare lowers every spelling as equality, so the
      -- negation is an explicit integer subtraction.
      let eqB = freshFor "w275eq" [repIntM]
          flagE = MCase (prim "-#" [MLitArg (NumberLit "int" "1"), later eqB] [repIntM])
            flagB (MPrimAlt repIntM) [MstgAlt MDefaultAlt [] body]
          flagCase = MCase (prim "eqAddr#" [later valB, MLitArg NullAddrLit] [repIntM])
            eqB (MPrimAlt repIntM) [MstgAlt MDefaultAlt [] flagE]
      in Just (soloCase soloCon valB
        (prim "readMVar#" [mv, st] [repLiftedM]) flagCase)
    _ -> Nothing
  PlanTryTakeMVar -> case (args, fields, tcSolo cons) of
    ([mv, st], [flagB, valB], Just (soloCon, _)) ->
      let valRep = case binderReps valB of
            (r : _) -> [r]
            [] -> [repLiftedM]
          eqB = freshFor "w275eq" [repIntM]
          withFlag cont = MCase
            (prim "-#" [MLitArg (NumberLit "int" "1"), later eqB] [repIntM])
            flagB (MPrimAlt repIntM) [MstgAlt MDefaultAlt [] cont]
          takeE = soloCase soloCon (freshFor "w275disc" valRep)
            (prim "takeMVar#" [mv, st] valRep) (withFlag body)
          -- eqAddr is 1 exactly when empty (null payload): the
          -- inverted flag is 0 there and the cell stays untouched.
          flagCase = MCase (prim "eqAddr#" [later valB, MLitArg NullAddrLit] [repIntM])
            eqB (MPrimAlt repIntM)
            [ MstgAlt (MLitAlt (NumberLit "int" "1")) [] (withFlag body)
            , MstgAlt MDefaultAlt [] (withFlag takeE) ]
      in Just (soloCase soloCon valB
        (prim "readMVar#" [mv, st] [repLiftedM]) flagCase)
    _ -> Nothing
  PlanAtomicModify2 -> case (args, fields, tcSolo cons, tcUnit cons, tcPair cons) of
    -- Result fields are [old, pair]: the second field is the whole
    -- value @f old@ returns (the new\/result pair), bound here as the
    -- pair case binder so the continuation's own pair case sees the
    -- same object the primop would have returned.
    ([mv, MVarArg funId, st], [oldB, pairB], Just (soloCon, _), Just unitCon, Just (pairCon, pairTy)) ->
      let newB = freshFor "w275new" (binderReps pairB)
          resB = freshFor "w275res" (binderReps pairB)
          writeE = voidCase unitCon
            (prim "writeMutVar#" [mv, later newB, st] []) body
          pairCase = MCase (MApp funId [MVarArg (binderIdent oldB)])
            pairB (MAlgAlt pairTy)
            [MstgAlt (MDataAlt pairCon) [newB, resB] writeE]
      in Just (soloCase soloCon oldB
        (prim "readMutVar#" [mv, st] [repLiftedM]) pairCase)
    _ -> Nothing
  PlanAtomicModify_ -> case (args, fields, tcSolo cons, tcUnit cons) of
    -- @f :: a -> a@ returns the new value directly; result fields are
    -- [old, new]. Bind the function result as a default-case binder,
    -- write it, then alias the new binder to it for the continuation.
    ([mv, MVarArg funId, st], [oldB, newB], Just (soloCon, _), Just unitCon) ->
      let tmpB = freshFor "w275tmp" (binderReps newB)
          writeE = voidCase unitCon
            (prim "writeMutVar#" [mv, later tmpB, st] [])
            (MLet False [MstgBind newB (MThunk (MVar (binderIdent tmpB)))] body)
          resultCase = MCase (MApp funId [MVarArg (binderIdent oldB)])
            tmpB MPolyAlt [MstgAlt MDefaultAlt [] writeE]
      in Just (soloCase soloCon oldB
        (prim "readMutVar#" [mv, st] [repLiftedM]) resultCase)
    _ -> Nothing
  PlanAtomicSwap -> case (args, fields, tcSolo cons, tcUnit cons) of
    ([mv, newArg, st], [oldB], Just (soloCon, _), Just unitCon) ->
      let writeE = voidCase unitCon
            (prim "writeMutVar#" [mv, newArg, st] []) body
      in Just (soloCase soloCon oldB
        (prim "readMutVar#" [mv, st] [repLiftedM]) writeE)
    _ -> Nothing
  where
    prim n as rs = MOp (MPrimOp n) as rs Nothing
    later b = MVarArg (binderIdent b)
    soloCase soloCon fieldB scrut cont = MCase scrut
      (freshFor "w275car1" (binderReps fieldB)) (MMultiAlt 1)
      [MstgAlt (MDataAlt soloCon) [fieldB] cont]
    voidCase unitCon scrut cont = MCase scrut
      (freshFor "w275car0" []) (MMultiAlt 0)
      [MstgAlt (MDataAlt unitCon) [] cont]
    -- Fresh binders avoid every identifier free in the continuation
    -- or bound by the rewritten site, so sequential stages can never
    -- capture a user variable of the same spelling.
    -- Site-unique suffix from the result binders (distinct per site
    -- in one function): reusing one fresh identity at several sites
    -- makes the backend allocate one slot for binders written on
    -- different branches, which fails verification.
    freshFor base reps = freshBinder takenSet (base ++ siteTag) reps
    siteTag = concatMap (\b -> miName (binderIdent b)
      ++ maybe "x" show (miOrdinal (binderIdent b))) fields
    takenSet = Set.unions
      (freeVarsExprSet body
        : [laterIdent a | a <- args]
        ++ [Set.singleton (binderIdent b) | b <- fields])
    laterIdent (MVarArg i) = Set.singleton i
    laterIdent (MLitArg _) = Set.empty

{-
Note [W280-s8c Base Map External Resolution]
~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
A home module whose @map@ use GHC leaves as an external reference
(@GHC.Internal.Base.map@, arity 2) linked through the boxed external
stub, whose lifted result is the type default @null@: a custom
library function such as @scaleList k = map (k *)@ returned @null@
cross-module (a same-module @map@ use GHC unfolds to a local worker
and never took the stub). 'resolveBaseMapExternal' runs at the end of
'mergeForLink': when the merged unit carries that external row, binds
no home top named @map@, and has both list constructors, it appends
the recursive definition as a top-level binder under the external
identity (top-level binders resolve before externals by name) and
drops the row. The synthesis is the total pure @map@ definition over
the unit's own @[]@\\/@:@ constructors, so it is exact for every
element type and lazy in the tail thunk, matching base semantics.
-}
{-
Note [W275 Sequential Mutable Primop Lowering]
~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
The JVM lane lowers the sequential cell primops exactly
(@newMutVar#@\/@readMutVar#@\/@writeMutVar#@ over the volatile
@MutVar@ carrier, @newMVar#@\/@putMVar#@\/@takeMVar#@ over the @HsMVar@
cell): an empty @MVar@ payload reads as null. The flag and atomic
families had no honest lowering -- @tryPutMVar#'@s flag lane and
@atomicModifyMutVar2#'@s retry loop fell to carrier defaults -- so
the boot linker refused sequential @IORef@\/@MVar@ programs
(@tryPutMVar@, @isEmptyMVar@, @atomicModifyIORef'@) outright.
'lowerMutablePrimops' rewrites those sites (plans in
'JvmClosureLower.mutablePlanFor') into the exact sequential
read\/compare\/write sequences over the lowered primops, at the
strict JVM emission boundary ('strictJvmProgram') and in the driver
before the linker refusal scan, so fresh compiles and resumed units
lower identically. The rewrite is single-threaded sequential
semantics: it is exact for the lane's cell model (null payload =
empty, volatile publication on write) and claims no concurrent
atomicity -- @fork#@ and @casMutVar#@ have no sequential reading and
stay refused fail-closed with no jar bytes.
-}

{-
Note [W274-s9d FfiNative Downcall Lowering]
~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
Static STG @ccall@ sites reach MSTG as
@MForeignStatic conv safety label True@ whose trailing argument is
the STG state token (@void#@\/@realWorld#@) and whose result reps
name the C return lane. The JVM lane historically lowered every
such site (and dynamic calls) to a verified zero stub
(@cForeignOp@ discards the site), so @foreign import ccall safe
"sqrt"@ silently computed @0.0@. 'lowerFfiNative' runs at the
strict JVM emission boundary ('strictJvmProgram', sole caller of
'mstgToJvmProgram'): admitted shapes rewrite to the primop lanes
the JVM backend lowers exactly (@sqrtDouble#@ etc. delegate to
@java.lang.Math@, whose IEEE results match libm for the admitted
set; @pow@ to @**##@), dropping the state token the primop lane
does not take. Safe and unsafe both admit: neither blocks on a
Java frame in this lane, so the masking distinction has no
observable effect here. Everything else refuses fail-closed with
no class bytes: dynamic sites carry no static label in MSTG (the
RTS @FfiNative@ dynamic-signature path owns those), @capi@\/
@interruptible@\/unknown symbols would otherwise be
zero-stub miscompilations. The scan is total over the linked
module, so fresh compiles and resumed units refuse identically.
-}

{-
Note [W281-s8c RintDouble Lowering]
~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
Base's @round@ for 'Double' reaches the pipeline as a foreign
@rintDouble@ site, which this lane refused as having no exact
primop lane, so every @round@ on a @Double@ benchmark refused
fail-closed. 'rintExpr' admits exactly the pinned shape
(@ccall@, safe\/unsafe, @[double]@ result, one value argument plus
the state token) and rewrites it to the round-half-even ladder over
primops the JVM lane already lowers exactly; every other shape
under the label still refuses. Boundary (mirroring the LLVM lane):
@Int#@ range saturation, NaN-to-zero, and @-0.0@ sign loss.
See Note [W281-s8c RintDouble Lowering].
-}

-- | Verified @PE32+@ CIL @.dll@ bytes plus the runtimeconfig sidecar is
-- the driver's job; here the bare verified @.dll@ image. The module is
-- link-normalized first (the default link entry when the caller passes
-- a single unlinked module), so single-module emission and
-- sim-oracle evaluation agree.
emitDllBytes :: MstgModule -> Either String BS.ByteString
emitDllBytes mm = do
  entry <- defaultLinkEntry [mm]
  linked <- mergeForLink False entry [mm]
  mstgToDll linked

-- | Verified @PE32+@ CIL @.dll@ image with a runnable entry point:
-- the named entry closure becomes invokable through a public static
-- @Main(string[])@ (see 'MstgToCilDll.mstgToDllEntry'). Used for
-- canonical programs; the entry-less 'emitDllBytes' stays the
-- default for every other caller.
emitDllEntry :: MstgModule -> String -> Either String BS.ByteString
emitDllEntry mm entry = do
  linked <- mergeForLink False entry [mm]
  mstgToDllEntry entry linked

-- | Deterministic @WasmGC@ @.wasm@ image bytes whose entry closure is
-- exported as @main@. Lowering runs through the canonical rec type-group
-- closure layout ('WasmGcClosureLayout.layoutClosureModule': the genuine
-- 'MstgToWasmGc.compileModule' pipeline, never a hand-written emitter),
-- and the image passes both structural verifiers ('emitAndVerify': the
-- AST check plus the byte-level LEB128\/section-framing check) before it
-- is returned. Any refusal carries the uniform @refuse-wasmgc:@ \/
-- @verify-wasmgc:@ prefix.
emitWasmBytes :: MstgModule -> String -> Either String BS.ByteString
emitWasmBytes mm want = do
  (linked, entryName) <- linkForEmit want mm
  entry <- resolveWasmEntry entryName linked
  (wmod, _layout) <- layoutClosureModule wasmGcProfile linked entry
  (bytes, _summary) <- emitAndVerify wmod
  Right bytes

-- | WASI paired-CLI emission for canonical harness drivers (see Note
-- [WASI paired-CLI driver] in 'WasmGcWasiDriver'): resolve the entry,
-- prove the linked module is a harness driver over a supported
-- pure-integer kernel ('analyzePairedDriver'), compile the kernel
-- through the genuine MSTG pipeline, and link the synthesized
-- @_start@. Anything outside the supported driver shape refuses with
-- @refuse-wasmgc:@ (the caller falls back to the worker entry or an
-- honest gap).
emitWasmCliBytes :: MstgModule -> String -> Either String BS.ByteString
emitWasmCliBytes mm want = do
  (linked, entryName) <- linkForEmit want mm
  spec <- analyzePairedDriver linked entryName
  emitWasmCliBytesWith linked spec

-- | CLI emission from an already-analyzed driver spec. The
-- outlined kernel closure rides along as a fresh top-level bind.
emitWasmCliBytesWith :: MstgModule -> PairedSpec -> Either String BS.ByteString
emitWasmCliBytesWith linked spec = do
  let outlined = linked { mstgItems = mstgItems linked ++ [MBindGroup False [psKernelBind spec]] }
  (kmod, _layout) <- layoutClosureModule wasmGcProfile outlined (psKernel spec)
  cli <- case synthesizeWasiCli kmod spec of
    Right cli0 -> Right cli0
    -- See Note [Boxed kernel results unbox at the WASI boundary]:
    -- a box-returning kernel misses the integer pair by construction,
    -- so retry once with an I#-unboxing wrapper. The wrapper is
    -- ordinary MSTG the backend checks, so the retry only succeeds
    -- for a genuine I# box and otherwise the original gate error
    -- stands (fail soft, like the paired-to-worker fallback in
    -- 'emitWasmSmart').
    Left gateErr -> case unboxKernelResult linked (psKernelBind spec) of
      Left _ -> Left gateErr
      Right kbind' ->
        let outlined' = linked { mstgItems = mstgItems linked ++ [MBindGroup False [kbind']] }
        in case layoutClosureModule wasmGcProfile outlined' (psKernel spec) of
          Left _ -> Left gateErr
          Right (kmod', _) -> case synthesizeWasiCli kmod' spec of
            Left _ -> Left gateErr
            Right cli' -> Right cli'
  (bytes, _summary) <- emitAndVerify cli
  Right bytes

-- Note [Boxed kernel results unbox at the WASI boundary]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- The WASI driver keeps per-seed call terminals verbatim when
-- outlining the kernel, and the synthesis gate demands an integer
-- kernel (see 'synthesizeWasiCli'): a kernel whose result position
-- is a call to a box-returning worker (the mask-and-box join of a
-- strict tail loop, the overflow-guard error path of a transition
-- count) misses the pair by construction -- it can never forge one.
-- When the kernel body returns a boxed @Int@, wrapping it as
-- @case body of I# x -> x@ at the boundary is exact (@I#@ is pure
-- boxing, and the kernel has no other caller), and the backend
-- checks the wrapper like any case: a non-@I#@ core refuses, so the
-- retry only fires for genuine boxes. Total and fail-soft: any other
-- kernel shape (missing @I#@ declaration, non-closure bind) leaves
-- the original gate error for the backends to refuse honestly. No
-- benchmark, workload, or library symbol appears here. See Note
-- [Boxed kernel results unbox at the WASI boundary] at
-- 'emitWasmCliBytesWith' and 'unboxNullaryIntTops' above for the
-- established link-time unboxing precedent.
unboxKernelResult :: MstgModule -> MstgBind -> Either String MstgBind
unboxKernelResult linked (MstgBind binder (MClosure u c free args body tr dd)) = do
  (iHash, intTy) <- findBoxCon linked
  let taken = freeVarsExprSet body
      boxB = freshBinder taken "wasiUnboxBox" [MstgRep "lifted"]
      taken' = Set.insert (binderIdent boxB) taken
      payB = freshBinder taken' "wasiUnboxPayload" [MstgRep "int"]
      body' = MCase body boxB (MAlgAlt intTy) [MstgAlt (MDataAlt iHash) [payB] (MVar (binderIdent payB))]
  Right (MstgBind binder (MClosure u c free args body' tr dd))
unboxKernelResult _ _ = Left "kernel bind is not a closure"

-- | Find the single boxed-@Int@ constructor and its tycon in a
-- linked module, for 'unboxKernelResult'. Fail-soft: anything but
-- exactly one @I#@ data constructor leaves the kernel for the
-- backends to refuse honestly.
findBoxCon :: MstgModule -> Either String (MstgIdent, MstgIdent)
findBoxCon linked = case
  [ (con, ty)
  | MstgDataCon con ty _ _ _ <- mstgDataCons linked
  , miName con == "I#"
  , miModule con `elem` map Just ["GHC.Internal.Types", "GHC.Types"]
  ] of
    [(con, ty)] -> Right (con, ty)
    _ -> Left "no single I# constructor"

-- | A fresh local binder that avoids every taken identifier,
-- for 'unboxKernelResult'. Deterministic: the first free
-- @base@-suffixed name with the lowest ordinal wins.
freshBinder :: Set.Set MstgIdent -> String -> [MstgRep] -> MstgBinder
freshBinder taken base reps = MstgBinder (go 0) reps Nothing
  where
    go n =
      let ident = localIdent (base ++ replicate n '\'') (fromIntegral n)
      in if ident `Set.member` taken then go (n + 1) else ident

-- | Shape-dispatched WasmGC emission: a harness-driver entry links
-- the WASI paired-CLI module; any other entry keeps the worker
-- emission ('emitWasmBytes'). Used for @--target wasmgc@.
emitWasmSmart :: MstgModule -> String -> Either String BS.ByteString
emitWasmSmart mm want = do
  (linked, entryName) <- linkForEmit want mm
  case analyzePairedDriver linked entryName of
    Right spec -> emitWasmCliBytesWith linked spec
    Left _ -> emitWasmBytes mm want

-- | LLVM @.bc@ bitcode bytes via the JSTG bridge ('toJstgDoc' lowers
-- every managed node back to valid base-subset JSTG first).
emitBcBytes :: MstgModule -> String -> Either String BS.ByteString
emitBcBytes mm want = do
  (linked, entry) <- linkForEmit want mm
  doc <- toJstgDoc linked
  modul <- lowerDocWith (Just entry) doc
  Right (encodeModule modul)

-- ---------------------------------------------------------------------------
-- Commute verification and interface summaries
-- ---------------------------------------------------------------------------

-- | Insert the post-load @interface@ header value (ABI hash plus sorted
-- home imports) into the sorted header, mirroring the frontend's
-- post-load document completion.
addIfaceHash :: MstgModule -> String -> [(String, String)] -> MstgModule
addIfaceHash mm h deps = mm {mstgHeader = before ++ [("interface", ifaceVal)] ++ after}
  where
    ifaceVal =
      JObj
        [ ("hash", JStr h)
        , ("imports", JArr [JObj [("hash", JStr dh), ("module", JStr dm)] | (dm, dh) <- deps])
        ]
    (before, after) = span ((< "interface") . fst) (mstgHeader mm)

-- | The commute check: @Export.exportModule@ on the same hook inputs,
-- mapped through render->parse->normalize->read->lift, must equal the
-- direct module. Both sides carry the post-load @interface@ header.
verifyCommuteModule :: TargetProfile -> ExportInput -> MstgModule -> String -> [(String, String)] -> Either String ()
verifyCommuteModule profile einput direct ownHash deps =
  case exportModule einput of
    Left msgs -> Left ("commute export failed: " ++ intercalate "; " msgs)
    Right doc -> case parseJson (FJ.render (withInterfaceF ownHash sortedDeps doc)) of
      Left err -> Left ("commute parse failed: " ++ err)
      Right val ->
        case readAstDocWithEnvelope bootArchiveAstEnvelope (normalizeCommuted val) of
          Left err -> Left ("commute read failed: " ++ err)
          Right ast -> case fromJstgDoc profile ast of
            Left err -> Left ("commute lift failed: " ++ err)
            Right back
              | back == addIfaceHash direct ownHash sortedDeps -> Right ()
              | otherwise ->
                  Left "commute mismatch: bridge module differs from direct module"
  where
    sortedDeps = nubSort deps

-- | The post-load document completion: prepend the @interface@ header.
withInterfaceF :: String -> [(String, String)] -> FJ.J -> FJ.J
withInterfaceF h deps (FJ.JObj kvs) =
  FJ.JObj
    ( ( "interface"
      , FJ.obj
          [ ("hash", FJ.JStr h)
          , ("imports", FJ.JArr [FJ.obj [("hash", FJ.JStr dh), ("module", FJ.JStr dm)] | (dm, dh) <- deps])
          ]
      )
        : kvs
    )
withInterfaceF _ _ other = other

-- | JSTG 2.3-draft to 2.2-draft normalization for the commute check: the
-- pinned reader admits exactly 2.2, so the top-level version, the
-- profile ABI and the per-@binds[]@ 2.3 advisory facts are rewritten or
-- dropped. Structurally fail-open.
normalizeCommuted :: JVal -> JVal
normalizeCommuted = walk
  where
    walk (JObj kvs) = dropAdvisory (JObj (map (fmap walk) kvs))
    walk (JArr vs) = JArr (map walk vs)
    walk v = v
    dropAdvisory (JObj bfs)
      | any ((== "binder") . fst) bfs && any ((== "rhs") . fst) bfs =
          JObj [normField kv | kv@(k, _) <- bfs, k `notElem` ["tag_sig", "cpr", "one_shot", "strictness"]]
      | otherwise = JObj (map normField bfs)
    dropAdvisory v = v
    normField ("version", JStr "2.3-draft") = ("version", JStr "2.2-draft")
    normField ("jstg_abi", JStr "jstg-2.3-draft") = ("jstg_abi", JStr "jstg-2.2-draft")
    normField (k, v) = (k, v)

-- ---------------------------------------------------------------------------
-- File outputs
-- ---------------------------------------------------------------------------

-- | Atomically write one file (temp plus rename).
writeFileAtomic :: FilePath -> BS.ByteString -> IO ()
writeFileAtomic final bytes = do
  let tmp = final ++ ".tmp"
  BS.writeFile tmp bytes
  renameFile tmp final

-- | Atomically write @DIR/<Module>.mstg@ (text codec) and\/or
-- @DIR/<Module>.bmstg@ (binary codec, the @.bmstg@ interface summaries)
-- for every compiled module, plus @-ddump-mstg-core@ style stderr dumps
-- when requested. Returns the written paths.
writeMstgOutputs :: Maybe FilePath -> Maybe FilePath -> Bool -> [CompiledModule] -> IO [FilePath]
writeMstgOutputs mstgOut bmstgOut dump mods = do
  forM_ (maybe [] (: []) mstgOut ++ maybe [] (: []) bmstgOut) (createDirectoryIfMissing True)
  paths <- forM mods $ \m -> do
    tm <- case mstgOut of
      Nothing -> pure []
      Just dir -> do
        let path = dir </> cmName m ++ ".mstg"
        writeFileAtomic path (freezeText (cmOptimized m))
        pure [path]
    tb <- case bmstgOut of
      Nothing -> pure []
      Just dir -> do
        let path = dir </> cmName m ++ ".bmstg"
        writeFileAtomic path (freezeBinary (cmOptimized m))
        pure [path]
    when dump (hPutStrLn stderr (show (cmOptimized m)))
    pure (tm ++ tb)
  pure (concat paths)

-- ---------------------------------------------------------------------------
-- .pkg-cas persistence and incremental reuse (INV-COMP-008)
-- ---------------------------------------------------------------------------

-- Note [W265 Multi-Module PkgCas Persistence]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- 'compileModulesWithCas' is the multi-module CAS front door: every
-- home module's key binds the live INV-COMP-008 fingerprint (the
-- label triple -- compiler epoch stamp, RTS identity, codegen
-- identity -- with the running compiler executable, any configured
-- GHC libdir settings, and for the JVM leg any installed RTS jar
-- digested in; see Note [Live Artifact Cas Epoch] in 'PkgCasWriter'
-- and 'liveInTreeCasFingerprint'), the
-- CAS-schema tag/version, the exact source bytes, and the sorted
-- keys of its in-store dependencies, so an unchanged dependency
-- chain hits byte-identically while any source, dependency, or epoch
-- drift derives a new key and misses. When every module hits, the
-- verified '@.bmstg@' sidecars are thawed in memory and NO GHC
-- session runs at all (unchanged dependencies are never recompiled);
-- the thawed modules link in-process through 'linkCompiledJar'.
-- On any miss the full graph compiles once through
-- 'compileHsToMstg' and every module is persisted (deterministic
-- '@.pkg-cas@' pack plus exact '@.bmstg@' and GHC '@.hi@' sidecars
-- under its key; byte-identical existing entries are reused without
-- rewrite). A present-but-corrupt entry refuses fail-closed
-- (@cas-refuse@ from 'PkgCasWriter.loadCasModule') instead of being
-- silently recompiled over, and a drifted epoch stamp derives
-- unreachable keys, so stale bytecode can never be served.

-- | Per-module CAS accounting for one 'compileModulesWithCas' run:
-- the module name, its 64-hex store key, and whether the module was
-- served from the store ('hit') rather than freshly compiled.
data CasModuleReport = CasModuleReport
  { cmrName :: String
  , cmrKeyHex :: String
  , cmrHit :: Bool
  } deriving (Eq, Show)

-- | The INV-COMP-008 label fingerprint for an in-tree configuration:
-- the compiler component binds the pinned target, the GHC argument
-- set (optimization and @-i@ selection reach the STG producer), and
-- the caller epoch stamp; the RTS and codegen components bind the
-- target profile. Labels alone do not identify the live artifact
-- set, so the automatic store doors never key on this value directly:
-- they bind live artifact digests onto it through
-- 'liveInTreeCasFingerprint' (Note [Live Artifact Cas Epoch] in
-- 'PkgCasWriter'), keeping this pure derivation for compatibility.
inTreeCasFingerprint :: InTreeConfig -> String -> CasFingerprint
inTreeCasFingerprint cfg epoch = mkCasFingerprint
  ("ghc-intree:" ++ show (itcTarget cfg) ++ ":" ++ unwords (itcGhcArgs cfg) ++ ":" ++ epoch)
  ("rts-jvm:" ++ show (itcTarget cfg))
  ("codegen-mstg-class69:" ++ show (itcTarget cfg))

-- | The live fingerprint for automatic lookup\/write: the label
-- fingerprint plus SHA-256 digests of the running compiler
-- executable, the explicit GHC libdir @settings@ file when a libdir
-- override is configured (the toolchain artifact the session reads),
-- and -- for the JVM leg, where the RTS tree is the linked runtime --
-- every resolved JVM artifact from 'discoverJvmArtifacts' (the RTS
-- classes tree by sorted relative path, the boot archive, bcprov,
-- the validator jar when present, and any conventional RTS jar).
-- A changed compiler, toolchain, or JVM artifact drifts every
-- derived key, so entries stored under an older artifact set miss
-- instead of being served. A configured-but-missing @settings@
-- file, or a configured-but-missing\/invalid JVM artifact, refuses
-- fail-closed through 'liveCasFingerprint' \/ 'discoverJvmArtifacts'.
liveInTreeCasFingerprint :: InTreeConfig -> String -> IO (Either String CasFingerprint)
liveInTreeCasFingerprint cfg epoch = do
  exe <- getExecutablePath
  jvmArts <- if itcTarget cfg == TargetJvm25 then discoverJvmArtifacts exe else pure (Right [])
  case jvmArts of
    Left err -> pure (Left err)
    Right disc ->
      liveCasFingerprint (inTreeCasFingerprint cfg epoch)
        (("compiler/executable", exe)
         : [("toolchain/ghc-settings", dir </> "settings") | Just dir <- [itcLibdir cfg]]
         ++ disc)

-- | The deterministic '@.pkg-cas@' unit for one compiled module: one
-- SCC per top-level binder over the exact '@.bmstg@' bytes, header
-- digests equal to the fingerprint triple, interface hash over the
-- '@.bmstg@' sidecar (the load-time anchor 'PkgCasWriter' verifies).
compiledModuleUnit :: CasFingerprint -> CompiledModule -> BS.ByteString -> PkgCasUnit
compiledModuleUnit fp cm bmstg = PkgCasUnit
  { puUnitId = cmName cm
  , puWireHash = cfCompiler fp
  , puCallHash = cfCodegen fp
  , puRtsHash = cfRts fp
  , puIfaceHash = sha256 bmstg
  , puBackend = 1
  , puBits = 8
  , puPurity = 1
  , puPureProfile = False
  , puIndefinite = False
  , puModules = [ModuleSpec "main" (cmName cm) 0 0 0]
  , puSccs = map sccFor occs
  , puReexports = []
  , puCoh = []
  , puFixities = []
  , puCodes = []
  , puHeaders = []
  , puLibs = []
  , puHoles = []
  }
  where
    -- One SCC per symbol: generated binders can repeat an occurrence
    -- spelling across groups, and the pack index refuses duplicates.
    occs = case nub (topOccNames (cmOptimized cm)) of
      [] -> [cmName cm]
      xs -> xs
    sccFor occ = SccSpec
      { sccModPkg = "main"
      , sccModName = cmName cm
      , sccOcc = occ
      , sccNs = NsValue
      , sccKind = KindValue
      , sccVis = visExported
      , sccHole = False
      , sccArity = 0
      , sccInline = 0
      , sccFixity = 0
      , sccSafe = 0
      , sccDemand = 0
      , sccCprTag = 0
      , sccRoles = []
      , sccBangs = []
      , sccPragFlags = 0
      , sccPragRefs = []
      , sccTypePayload = bmstg
      , sccUnfolding = bmstg
      , sccSem = sha256 (utf8Encode occ)
      , sccMstg = sha256 bmstg
      , sccDoc = Nothing
      }

-- | Module name of a source path (file base, extension stripped).
casModuleOfFile :: FilePath -> String
casModuleOfFile path = stripExt (takeFileName path)
  where
    stripExt name
      | ".lhs" `isSuffixOf` name = take (length name - 4) name
      | ".hs" `isSuffixOf` name = take (length name - 3) name
      | otherwise = name

-- | Home-module import names scanned from source lines (ASCII scan
-- over @import@\/@import qualified@ heads; caller intersects with
-- the in-store module set, so foreign imports never enter a key).
casSourceImports :: BS.ByteString -> [String]
casSourceImports bytes = concatMap importsOf (lines (BSC.unpack bytes))
  where
    importsOf line = case words (dropWhile (== ' ') line) of
      ("import" : rest) -> case rest of
        ("qualified" : (m : _)) -> [moduleToken m]
        (m : _) -> [moduleToken m]
        [] -> []
      _ -> []
    moduleToken tok = takeWhile (\c -> c /= '(' && c /= '{') tok

-- | Deterministic topological CAS keys: rounds of modules whose
-- in-store dependencies are all keyed in earlier rounds; each key
-- binds the sorted dependency keys. Dependency names outside the
-- source set (foreign imports such as @Prelude@) never enter a key.
-- Duplicates and cycles fail closed.
casKeysForSources
  :: CasFingerprint -> [(String, BS.ByteString, [String])]
  -> Either String [(String, BS.ByteString)]
casKeysForSources fp sources
  | dupName = Left "pkg-cas: duplicate module in source set"
  | otherwise = go [] sources
  where
    allNames = map (\(n, _, _) -> n) sources
    dupName = any (\n -> length (filter (== n) allNames) > 1) allNames
    go _ [] = Right []
    go done pending
      | null ready =
          Left ("pkg-cas: dependency cycle among: " ++ unwords (map (\(n, _, _) -> n) pending))
      | otherwise = fmap (readyKeys ++) (go (done ++ readyKeys) rest)
      where
        doneNames = map fst done
        inStore deps = filter (`elem` allNames) deps
        ready = [src | src@(_, _, deps) <- pending, all (`elem` doneNames) (inStore deps)]
        readyKeys =
          [ (n, casSourceKey fp n src [k | (dn, k) <- done, dn `elem` inStore deps])
          | (n, src, deps) <- ready
          ]
        rest = [src | src <- pending, not (src `elem` ready)]

-- | Read the GHC @.hi@ for one home module from owned scratch.
readHiFile :: InTreeConfig -> String -> IO (Either String BS.ByteString)
readHiFile cfg name = do
  let nested = intercalate "/" (splitOnDot name)
      path = itcWorkDir cfg </> "ghc-artifacts" </> "hi" </> nested ++ ".hi"
  exists <- doesFileExist path
  if not exists
    then pure (Left ("pkg-cas: missing .hi sidecar for " ++ name ++ " at " ++ path))
    else Right <$> BS.readFile path
  where
    splitOnDot = splitOn '.'
    splitOn _ [] = [[]]
    splitOn sep (c : cs)
      | c == sep = [] : splitOn sep cs
      | otherwise = case splitOn sep cs of
          (h : t) -> (c : h) : t
          [] -> [[c]]

-- | Persist every compiled module under its CAS key: deterministic
-- pack plus exact @.bmstg@ and GHC @.hi@ sidecars. Sources are
-- @(module, exact bytes, scanned dependencies)@ triples in any
-- order; keys and reports follow topological\/input order as built.
persistCompiledModules
  :: InTreeConfig -> FilePath -> String
  -> [(String, BS.ByteString, [String])]
  -> [CompiledModule]
  -> IO (Either String [CasModuleReport])
persistCompiledModules cfg casDir epoch sources mods =
  case parseCompilerEpoch epoch of
    Left err -> pure (Left ("pkg-cas: " ++ err))
    Right _ -> do
      live <- liveInTreeCasFingerprint cfg epoch
      case live of
        Left err -> pure (Left ("pkg-cas: " ++ err))
        Right fp -> case casKeysForSources fp sources of
          Left err -> pure (Left err)
          Right keys -> fmap sequence (mapM (storeOne fp keys) mods)
  where
    -- Cas-store boundary (Note [W290 Tightened Lint Boundaries]):
    -- a module the configured switch would refuse at @pre-opt@ is
    -- never written into the store, so an all-hit resume can never
    -- thaw back a unit this binary itself would have refused. The
    -- malformed-binder precondition holds even with lint off.
    storeOne fp keys cm = case enforceLintBoundary "cas-store" (itcLint cfg) (cmOptimized cm) of
      Left errs -> pure (Left ("pkg-cas: store " ++ cmName cm ++ " refused: " ++ unlines (map fmtLint errs)))
      Right _ -> storeChecked fp keys cm
    storeChecked fp keys cm = case lookup (cmName cm) keys of
      Nothing -> pure (Left ("pkg-cas: no source for compiled module " ++ cmName cm))
      Just _key -> case [(s, ds) | (n, s, ds) <- sources, n == cmName cm] of
        [] -> pure (Left ("pkg-cas: missing source bytes for " ++ cmName cm))
        ((sourceBytes, depNames) : _) -> do
          hiRes <- readHiFile cfg (cmName cm)
          case hiRes of
            Left err -> pure (Left err)
            Right hiBytes -> do
              let bmstg = freezeBinary (cmOptimized cm)
                  unit = compiledModuleUnit fp cm bmstg
                  depKeys = [k | dn <- depNames, Just k <- [lookup dn keys]]
              stored <- storeCasModule casDir fp (cmName cm) sourceBytes depKeys bmstg hiBytes unit
              pure (case stored of
                Left err -> Left ("pkg-cas: store " ++ cmName cm ++ " failed: " ++ pceReason err)
                Right res -> Right (CasModuleReport (cmName cm) (csrKeyHex res) False))

-- | Compile multi-module @.hs@ sources through the CAS: all-hit
-- loads thaw the verified @.bmstg@ sidecars with no GHC session;
-- any miss compiles the graph once and persists every module. A
-- corrupt present entry refuses fail-closed. Returns the compiled
-- modules (in input order) and per-module hit accounting.
compileModulesWithCas
  :: InTreeConfig -> FilePath -> String -> [FilePath]
  -> IO (Either String ([CompiledModule], [CasModuleReport]))
compileModulesWithCas cfg casDir epoch files =
  case parseCompilerEpoch epoch of
    Left err -> pure (Left ("pkg-cas: " ++ err))
    Right _ -> do
      live <- liveInTreeCasFingerprint cfg epoch
      case live of
        Left err -> pure (Left ("pkg-cas: " ++ err))
        Right fp -> compileLive fp
  where
    compileLive fp = do
      srcs <- fmap sequence (mapM readSource files)
      case srcs of
        Left err -> pure (Left err)
        Right sources -> case casKeysForSources fp sources of
          Left err -> pure (Left err)
          Right keys -> do
            loads <- mapM (loadOne fp keys) sources
            case firstRefusal loads of
              Just err -> pure (Left err)
              Nothing
                | allLoaded loads -> pure (thawLoaded sources keys loads)
                | otherwise -> do
                    compiled <- compileHsToMstg cfg files
                    case compiled of
                      Left err -> pure (Left err)
                      Right mods -> do
                        persisted <- persistCompiledModules cfg casDir epoch sources mods
                        pure (fmap (\reps -> (orderedMods sources mods, reps)) persisted)
    readSource path = do
      exists <- doesFileExist path
      if not exists
        then pure (Left ("pkg-cas: cannot read source " ++ path))
        else do
          bytes <- BS.readFile path
          pure (Right (casModuleOfFile path, bytes, casSourceImports bytes))
    loadOne fp keys (name, sourceBytes, depNames) = do
      let depKeys = [k | dn <- depNames, Just k <- [lookup dn keys]]
      loaded <- loadCasModule casDir fp name sourceBytes depKeys
      pure (name, loaded)
    firstRefusal loads =
      case [err | (_, Left err) <- loads, not ("cas-miss:" `isPrefixOf` err)] of
        (err : _) -> Just err
        [] -> Nothing
    allLoaded loads = all (\(_, res) -> case res of Right _ -> True; Left _ -> False) loads
    orderedMods sources mods = [cm | (name, _, _) <- sources, cm <- mods, cmName cm == name]
    thawLoaded sources keys loads = fmap unzip (mapM thawOne sources)
      where
        thawOne (name, _, depNames) = case lookup name loads of
          Nothing -> Left ("pkg-cas: internal missing load for " ++ name)
          Just (Left err) -> Left err
          Just (Right loaded) -> case (lookup name keys, thawAny (clBmstg loaded)) of
            (Just key, Right mm) -> case enforceLintBoundary "cas-resume" True mm of
              -- Stored bytes are untrusted input (Note [W290
              -- Tightened Lint Boundaries]): a store written under a
              -- lint-off session or by an older binary thaws
              -- structurally yet may violate lint, so the all-hit
              -- resume re-lints unconditionally before the module
              -- may enter a 'CompiledModule' -- exactly like the
              -- @resume@ door on serialized files.
              Left errs -> Left ("pkg-cas: " ++ name ++ ": " ++ unlines (map fmtLint errs))
              Right checked -> Right
                ( CompiledModule
                    { cmName = name
                    , cmIfaceHash = Just (toHexLower (sha256 (clBmstg loaded)))
                    , cmImports = [(dn, casKeyHex dk) | dn <- depNames, Just dk <- [lookup dn keys]]
                    , cmDirect = checked
                    , cmOptimized = checked
                    }
                , CasModuleReport name (casKeyHex key) True
                )
            (Just _, Left err) -> Left ("pkg-cas: cannot thaw bmstg for " ++ name ++ ": " ++ err)
            (Nothing, _) -> Left ("pkg-cas: internal missing key for " ++ name)

-- | Link compiled multi-module units in-process and emit the
-- verified runnable JVM @.jar@ (cross-module calls resolve through
-- 'mergeForLink'; no external compiler or runtime tool runs).
linkCompiledJar :: Bool -> String -> [CompiledModule] -> Either String BS.ByteString
linkCompiledJar doLint entry mods = do
  merged <- mergeForLink doLint entry (map cmOptimized mods)
  emitJarBytes merged entry

-- | Strict multi-module link (w267-06): refuse deterministically, with
-- no jar bytes, when the module set is empty, names collide, a home
-- import recorded in 'cmImports' is absent from the set (an unlinked
-- external module: linking only @Main@ when it imports @Lib@ must fail
-- closed here, not degrade to external stubs at run time), or the
-- entry names no top-level binder of the merged unit. This is the
-- link boundary 'PureJvmBootLinker' builds on; 'linkCompiledJar'
-- above keeps its historical lenient entry resolution for existing
-- callers.
-- See Note [W267 Strict Multi-Module Link Closure].
linkCompiledJarStrict :: Bool -> String -> [CompiledModule] -> Either String BS.ByteString
linkCompiledJarStrict doLint entry mods
  | null mods = Left "link-strict: no input modules"
  | not (null dupes) = Left ("link-strict: duplicate module(s): " ++ intercalate ", " dupes)
  | not (null missing) =
      Left ("link-strict: unlinked external module(s): " ++ intercalate ", " missing)
  | otherwise = do
      merged <- mergeForLink doLint entry (map cmOptimized mods)
      _ <- resolveEntryStrict entry merged
      emitJarBytes merged entry
  where
    names = map cmName mods
    dupes = [n | n <- nubSort names, length (filter (== n) names) > 1]
    missing = nubSort [imp | m <- mods, (imp, _) <- cmImports m, imp `notElem` names]

