-- SPDX-License-Identifier: Apache-2.0
{-# LANGUAGE LambdaCase #-}
-- | In-tree MSTG 3.0 GHC pipeline cutover hook
-- (@GhcJvm.Frontend.MstgPlugin@).
--
-- This module owns the __in-process__ interception surface that folds the
-- out-of-tree MSTG 3.0 backend directly into GHC's pipeline (work order
-- @WO68@, @TODO.md@ section 5):
--
-- * 'plugin' is a genuine GHC 'Plugin': its 'installCoreToDos' entry
--   appends the @MstgPluginSeam@ Core-to-Core observation pass, which
--   runs inside the compiler for every module. The pass implements the
--   Core-stage half of @-ddump-mstg-core@ and warns early (fail-open,
--   never refusing a module the STG stage would accept) when a
--   top-level binder type has no known calling-convention representation.
--   Fail-closed enforcement stays in the in-tree driver
--   (@native-hs/intree-mstg-driver@), which runs @MstgLint@ and the
--   6-pass @MstgOpt@ pipeline in memory.
-- * 'installMstgStgHook' installs the post-unarise @stgToCmmHook@ that
--   captures codegen-input STG (@[TyCon]@ plus @[CgStgTopBinding]@) and
--   hands it to an in-memory 'StgHookHandler'. The hook never calls
--   @codeGen@: like the frontend's @--jstg-only@ route it returns only
--   the pinned pure @stgLFInfos@, so no Cmm, no assembler, no object
--   code, no JSON intermediate file, and no external @java@ compile
--   spawn is ever involved.
--
-- Flag surface (shared by @-fplugin-opt@ and the in-tree driver CLI):
-- @-ddump-mstg-core@, @-ddump-mstg@, @--mstg-out[=DIR]@,
-- @--bmstg-out[=DIR]@, @--opt-mstg[=passes]@, @-dmstg-lint@ /
-- @--no-dmstg-lint@, @--mstg-target=...@, @--entry=...@, with the
-- backwards-compatible aliases @-ddump-jstg@, @--jstg-out@, and @.jstg@
-- inputs (100% compatible with existing @frontend@ callers).
module GhcJvm.Frontend.MstgPlugin
  ( MstgPluginOptions (..)
  , OptMstgSetting (..)
  , MstgInputFormat (..)
  , defaultMstgPluginOptions
  , parseMstgPluginArgs
  , mstgInputFormatFor
  , resolveMstgInputFormat
  , supportedTargetNames
  , compatAliasDocs
  , mstgPluginVersion
  , StgHookInput (..)
  , StgHookHandler (..)
  , mkStgHookInput
  , installMstgStgHook
  , validateRepCounts
  , formatCoreSummary
  , plugin
  ) where

import Control.Monad.IO.Class (liftIO)
import Data.List (isPrefixOf, isSuffixOf, nub, sort)
import qualified Data.Map.Strict as Map
import System.IO (hPutStrLn, stderr)

import qualified GHC as G
import GHC.Core (Bind (..))
import GHC.Driver.Env (hsc_hooks)
import GHC.Driver.Hooks (Hooks (..))
import GHC.Driver.Monad (modifySession)
import GHC.Core.Opt.Monad (CoreM)
import GHC.Core.Opt.Pipeline.Types (CoreToDo (..))
import GHC.Driver.Plugins
  ( Plugin (..)
  , defaultPlugin
  )
import GHC.Core.TyCon (TyCon)
import GHC.Driver.Session (DynFlags, gopt)
import GHC.Platform (Platform)
import GHC.Stg.Syntax (CgStgRhs, CgStgTopBinding, GenStgBinding (..), GenStgRhs (..), GenStgTopBinding (..))
import GHC.StgToCmm.Config (stgToCmmOmitIfPragmas, stgToCmmPlatform, stgToCmmThisModule)
import GHC.StgToCmm.Closure (mkConLFInfo, mkLFReEntrant, mkLFStringLit, mkLFThunk)
import GHC.StgToCmm.Layout (mkArgDescr)
import GHC.StgToCmm.Types (LambdaFormInfo (..), ModuleLFInfos)
import GHC.Types.Basic (TopLevelFlag (..))
import GHC.Types.Id (Id, idArity, idName, idType)
import GHC.Types.Name (nameOccName)
import GHC.Types.Name.Env (mkNameEnv)
import GHC.Types.Name.Occurrence (occNameString)
import GHC.Types.RepType (typePrimRep_maybe)
import GHC.Types.Var.Set (isEmptyDVarSet)
import GHC.Unit.Module (Module, moduleName, moduleNameString)
import GHC.Unit.Module.ModGuts (ModGuts (..))
import GHC.Utils.Outputable (ppr, text, (<+>))
import GHC.Utils.Panic (assertPpr)
import GHC.Version (cProjectVersion)

-- ---------------------------------------------------------------------------
-- Options
-- ---------------------------------------------------------------------------

-- | The version string this hook stamps on captured modules. It mirrors
-- @GhcJvm.Frontend.Export@'s producer versioning role for the STG seam.
mstgPluginVersion :: String
mstgPluginVersion = "mstg-plugin 3.0 (in-tree GHC cutover)"

-- | @--opt-mstg[=passes]@ setting. 'OptMstgDefault' runs the full 6-pass
-- @MstgOpt@ pipeline; 'OptMstgOff' skips optimization; 'OptMstgPasses'
-- runs exactly the named passes.
data OptMstgSetting
  = OptMstgDefault
  | OptMstgOff
  | OptMstgPasses [String]
  deriving (Eq, Show)

-- | Plugin options. Every flag has a driver-CLI spelling; plugin-opt use
-- passes the same tokens via @-fplugin-opt=GhcJvm.Frontend.MstgPlugin:@.
data MstgPluginOptions = MstgPluginOptions
  { mpoDumpCore :: Bool
  -- ^ @-ddump-mstg-core@: dump per-module Core/STG summaries to stderr.
  , mpoDumpMstg :: Bool
  -- ^ @-ddump-mstg@ (or alias @-ddump-jstg@): dump captured MSTG text.
  , mpoMstgOut :: Maybe FilePath
  -- ^ @--mstg-out DIR@ (or alias @--jstg-out DIR@).
  , mpoBmstgOut :: Maybe FilePath
  -- ^ @--bmstg-out DIR@.
  , mpoOptMstg :: OptMstgSetting
  -- ^ @--opt-mstg[=passes]@.
  , mpoLint :: Bool
  -- ^ @-dmstg-lint@ (default on); @--no-dmstg-lint@ disables.
  , mpoTarget :: String
  -- ^ @--mstg-target=...@: one of 'supportedTargetNames'.
  , mpoEntry :: String
  -- ^ @--entry=...@: entry binder (default @\"main\"@).
  , mpoOpt :: String
  -- ^ Last @-O@ argument as given, or @-O0@ when none was (mirrors
  -- @ExportInput.eiOpt@).
  } deriving (Eq, Show)

-- | Defaults: dumps off, no outputs, default 6-pass pipeline, lint on,
-- @jvm25@ target, @main@ entry.
defaultMstgPluginOptions :: MstgPluginOptions
defaultMstgPluginOptions = MstgPluginOptions
  { mpoDumpCore = False
  , mpoDumpMstg = False
  , mpoMstgOut = Nothing
  , mpoBmstgOut = Nothing
  , mpoOptMstg = OptMstgDefault
  , mpoLint = True
  , mpoTarget = "jvm25"
  , mpoEntry = "main"
  , mpoOpt = "-O0"
  }

-- | Admitted @--mstg-target=@ names (optimizer profiles).
supportedTargetNames :: [String]
supportedTargetNames = ["jvm25", "clr10", "wasmgc", "llvm-phaseB"]

-- | Backwards-compatible alias documentation: @(alias, canonical)@.
compatAliasDocs :: [(String, String)]
compatAliasDocs =
  [ ("-ddump-jstg", "-ddump-mstg")
  , ("--jstg-out", "--mstg-out")
  , (".jstg / .jstg.json", ".mstg input alias")
  , ("-x jstg", "-x mstg input alias")
  ]

-- | Parse plugin/driver flag tokens. Returns the options plus leftover
-- (non-plugin) arguments. Unknown @-ddump-mstg*@ \/ @--mstg-*@ \/
-- @-dmstg-*@ tokens are refused loudly; everything else passes through.
parseMstgPluginArgs :: [String] -> Either String (MstgPluginOptions, [String])
parseMstgPluginArgs = go defaultMstgPluginOptions []
  where
    go opts rest [] = Right (opts, reverse rest)
    go opts rest (arg : args)
      | arg == "-ddump-mstg-core" = go (opts {mpoDumpCore = True}) rest args
      | arg == "-ddump-mstg" = go (opts {mpoDumpMstg = True}) rest args
      | arg == "-ddump-jstg" = go (opts {mpoDumpMstg = True}) rest args
      | arg == "-dmstg-lint" = go (opts {mpoLint = True}) rest args
      | arg == "--no-dmstg-lint" = go (opts {mpoLint = False}) rest args
      | arg == "--opt-mstg" = go (opts {mpoOptMstg = OptMstgDefault}) rest args
      | "--opt-mstg=" `isPrefixOf` arg =
          case splitComma (drop (length ("--opt-mstg=" :: String)) arg) of
            [] -> Left "empty --opt-mstg= list (want pass names or none)"
            ["none"] -> go (opts {mpoOptMstg = OptMstgOff}) rest args
            ["all"] -> go (opts {mpoOptMstg = OptMstgDefault}) rest args
            names -> go (opts {mpoOptMstg = OptMstgPasses names}) rest args
      | arg == "--mstg-out" = need1 "--mstg-out" args $ \val more ->
          go (opts {mpoMstgOut = Just val}) rest more
      | "--mstg-out=" `isPrefixOf` arg =
          go (opts {mpoMstgOut = Just (drop (length ("--mstg-out=" :: String)) arg)}) rest args
      | arg == "--jstg-out" = need1 "--jstg-out" args $ \val more ->
          go (opts {mpoMstgOut = Just val}) rest more
      | "--jstg-out=" `isPrefixOf` arg =
          go (opts {mpoMstgOut = Just (drop (length ("--jstg-out=" :: String)) arg)}) rest args
      | arg == "--bmstg-out" = need1 "--bmstg-out" args $ \val more ->
          go (opts {mpoBmstgOut = Just val}) rest more
      | "--bmstg-out=" `isPrefixOf` arg =
          go (opts {mpoBmstgOut = Just (drop (length ("--bmstg-out=" :: String)) arg)}) rest args
      | arg == "--entry" = need1 "--entry" args $ \val more ->
          go (opts {mpoEntry = val}) rest more
      | "--entry=" `isPrefixOf` arg =
          go (opts {mpoEntry = drop (length ("--entry=" :: String)) arg}) rest args
      | "--mstg-target=" `isPrefixOf` arg =
          let name = drop (length ("--mstg-target=" :: String)) arg
          in if name `elem` supportedTargetNames
               then go (opts {mpoTarget = name}) rest args
               else Left ("unknown --mstg-target=" ++ name ++ " (want " ++ unwords supportedTargetNames ++ ")")
      | arg `elem` ["-O", "-O0", "-O1", "-O2"] = go (opts {mpoOpt = if arg == "-O" then "-O1" else arg}) rest args
      | arg == "--" = Right (opts, reverse rest ++ args)
      | isPluginFlag arg = Left ("unknown MSTG plugin flag: " ++ arg)
      | otherwise = go opts (arg : rest) args
    need1 _ [] _ = Left "flag needs an argument"
    need1 _ (val : more) k = k val more
    isPluginFlag s =
      "-ddump-mstg" `isPrefixOf` s
        || "-ddump-jstg" `isPrefixOf` s
        || "--mstg-" `isPrefixOf` s
        || "--jstg-" `isPrefixOf` s
        || "-dmstg-" `isPrefixOf` s
        || s == "-dmstg-lint"
        || "--no-dmstg-lint" `isPrefixOf` s

-- | Split a comma-separated pass list (no empty fields survive).
splitComma :: String -> [String]
splitComma [] = []
splitComma s =
  let (field, rest) = break (== ',') s
  in field : case rest of
    [] -> []
    (_ : more) -> splitComma more

-- ---------------------------------------------------------------------------
-- Input formats (backwards-compatible aliases)
-- ---------------------------------------------------------------------------

-- | Admitted resume-from-IR input formats. @InJstg@ covers both @.jstg@
-- and @.jstg.json@ spellings as a transition alias of @InMstg@.
data MstgInputFormat
  = InJstg
  | InMstg
  | InBmstg
  deriving (Eq, Show)

-- | Format implied by a file extension. This duplicates
-- @MstgDriverPipeline.inputFormatFor@ on purpose: @frontend@ cannot
-- depend on @native-hs@ (the Nix frontend closure), and the cutover
-- check asserts the two agree on a shared matrix.
mstgInputFormatFor :: FilePath -> Either String MstgInputFormat
mstgInputFormatFor path
  | ".jstg.json" `isSuffixOf` path = Right InJstg
  | ".jstg" `isSuffixOf` path = Right InJstg
  | ".mstg" `isSuffixOf` path = Right InMstg
  | ".bmstg" `isSuffixOf` path = Right InBmstg
  | otherwise = Left ("unknown input extension (want .jstg/.jstg.json/.mstg/.bmstg): " ++ path)

-- | Resolve the effective input format: an explicit @-x@ language
-- override wins, otherwise the file extension decides. @-x jstg@
-- covers both @.jstg@ spellings for transition compatibility.
resolveMstgInputFormat :: Maybe String -> FilePath -> Either String MstgInputFormat
resolveMstgInputFormat override path = case override of
  Nothing -> mstgInputFormatFor path
  Just lang -> case lang of
    "jstg" -> Right InJstg
    "mstg" -> Right InMstg
    "bmstg" -> Right InBmstg
    _ -> Left ("unknown -x language (want jstg|mstg|bmstg): " ++ lang)

-- ---------------------------------------------------------------------------
-- In-process post-unarise STG hook
-- ---------------------------------------------------------------------------

-- | One captured post-unarise codegen-input module: everything
-- 'StgToMstg.exportMstgModule' needs, in memory, with no JSON involved.
data StgHookInput = StgHookInput
  { shiModule :: Module
  , shiOpt :: String
  , shiOptFlags :: [String]
  , shiGhcVersion :: String
  , shiFrontendVersion :: String
  , shiTyCons :: [TyCon]
  , shiBinds :: [CgStgTopBinding]
  }

-- | The in-memory sink for captured STG modules. The in-tree driver
-- supplies the handler that runs @StgToMstg@ \/ @MstgOpt@ \/ backends.
newtype StgHookHandler = StgHookHandler
  { onStgModule :: StgHookInput -> IO ()
  }

-- | Build a 'StgHookInput' from hook-site parts.
mkStgHookInput
  :: MstgPluginOptions
  -> Module
  -> DynFlags
  -> [TyCon]
  -> [CgStgTopBinding]
  -> StgHookInput
mkStgHookInput opts this df tcs binds = StgHookInput
  { shiModule = this
  , shiOpt = mpoOpt opts
  , shiOptFlags = generalFlagsOn df
  , shiGhcVersion = cProjectVersion
  , shiFrontendVersion = mstgPluginVersion
  , shiTyCons = tcs
  , shiBinds = binds
  }

-- | The optimisation switches from 'optLevelFlags' that are on, sorted.
-- The pinned GHC keeps no level in 'DynFlags'; these switches are what
-- change STG. (Mirrors @GhcJvm.Frontend.Export@'s per-module flags.)
generalFlagsOn :: DynFlags -> [String]
generalFlagsOn df = sort (nub [show f | f <- [(toEnum 0) ..], gopt f df])

-- | Install the post-unarise @stgToCmmHook@ that captures codegen-input
-- STG into the handler and skips native codegen (returning only the
-- pinned pure @stgLFInfos@, exactly like the frontend's @--jstg-only@
-- route). Per-module flags come from the caller-supplied index, built
-- from dependency-analysis summaries exactly like
-- @GhcJvm.Frontend.Export@'s hook.
installMstgStgHook
  :: MstgPluginOptions
  -> Map.Map Module DynFlags
  -> StgHookHandler
  -> G.Ghc ()
installMstgStgHook opts flagIndex handler =
  modifySession $ \e -> e {hsc_hooks = (hsc_hooks e) {stgToCmmHook = Just hook}}
  where
    hook cfg _ipm tycons _ccs binds = do
      let this = stgToCmmThisModule cfg
          name = moduleNameString (moduleName this)
      liftIO $ do
        whenDump (mpoDumpCore opts) $
          hPutStrLn stderr $
            "mstg-plugin: captured " ++ name
              ++ " (" ++ show (length binds) ++ " top binds, "
              ++ show (length tycons) ++ " tycons, opt=" ++ mpoOpt opts ++ ")"
        case Map.lookup this flagIndex of
          Nothing -> onStgModule handler (mkStgHookInput opts this (missingFlags this) tycons binds)
          Just df -> onStgModule handler (mkStgHookInput opts this df tycons binds)
      pure $
        if stgToCmmOmitIfPragmas cfg
          then mkNameEnv []
          else stgLFInfos (stgToCmmPlatform cfg) binds
    whenDump False _ = pure ()
    whenDump True act = act
    missingFlags :: Module -> DynFlags
    missingFlags _ = error "GhcJvm.Frontend.MstgPlugin: no DynFlags for module"

-- | Derive LFInfos from the actual post-STG bindings using the pinned
-- pure helpers (the @--jstg-only@ route; CAF/SRT/IPE facts stay
-- conservative). Copied from @ghc-jvm-frontend@'s hook: the contract is
-- byte-identical behavior on the shared seam.
stgLFInfos :: Platform -> [CgStgTopBinding] -> ModuleLFInfos
stgLFInfos platform = mkNameEnv . concatMap lfInfos
  where
    lfInfos = \case
      StgTopLifted (StgNonRec binder rhs) -> [(idName binder, stgRhsLFInfo platform binder rhs)]
      StgTopLifted (StgRec bindings) ->
        [(idName binder, stgRhsLFInfo platform binder rhs) | (binder, rhs) <- bindings]
      StgTopStringLit binder _ -> [(idName binder, mkLFStringLit)]

stgRhsLFInfo :: Platform -> Id -> CgStgRhs -> LambdaFormInfo
stgRhsLFInfo platform binder = \case
  StgRhsClosure fvs _ update args _ _ ->
    assertPpr (isEmptyDVarSet fvs) (text "fvs:" <+> ppr fvs) $
      if null args
        then mkLFThunk (idType binder) TopLevel [] update
        else mkLFReEntrant TopLevel [] args (mkArgDescr platform args)
  StgRhsCon _ con _ _ _ _ -> mkConLFInfo con

-- ---------------------------------------------------------------------------
-- Core-stage seam pass (pure logic + plugin wiring)
-- ---------------------------------------------------------------------------

-- | Conservative pre-check mirroring exactly what @StgToMstg@ demands of
-- top-level binders ('idReps' fails the module when a top-level binder
-- type has no known 'typePrimRep_maybe'): one warning per binder whose
-- representation count is unknown. The pass itself stays fail-open; the
-- in-tree driver fails closed later with full STG context.
validateRepCounts :: [(String, Maybe Int)] -> [String]
validateRepCounts binders =
  ["top-level binder with unknown representation: " ++ occ | (occ, Nothing) <- binders]

-- | One-line Core-stage summary for @-ddump-mstg-core@:
-- @module name (N binds): occ/arity/reps, ...@.
formatCoreSummary :: String -> [(String, Int, Maybe Int)] -> String
formatCoreSummary modName binders =
  modName ++ " (" ++ show (length binders) ++ " binds): " ++ unwords (map fmt binders)
  where
    fmt (occ, arity, reps) = occ ++ "/" ++ show arity ++ "/" ++ maybe "?" show reps

-- | The @MstgPluginSeam@ Core-to-Core observation pass: dumps the
-- per-module summary when @-ddump-mstg-core@ is set, warns on
-- representation-unknown top-level binders, and returns the binds
-- unchanged (it never rewrites Core).
seamPass :: MstgPluginOptions -> ModGuts -> CoreM ModGuts
seamPass opts guts = do
  let briefs =
        [ (occNameString (nameOccName (idName b)), idArity b, fmap length (typePrimRep_maybe (idType b)))
        | bind <- mg_binds guts
        , b <- flattenBind bind
        ]
  liftIO $ do
    case validateRepCounts [(occ, reps) | (occ, _, reps) <- briefs] of
      [] -> pure ()
      warns -> mapM_ (hPutStrLn stderr . ("mstg-plugin warning: " ++)) warns
    if mpoDumpCore opts
      then hPutStrLn stderr ("mstg-plugin core: " ++ formatCoreSummary (moduleNameString (moduleName (mg_module guts))) briefs)
      else pure ()
  pure guts
  where
    flattenBind (NonRec b _) = [b]
    flattenBind (Rec pairs) = map fst pairs

-- | The GHC plugin: @-fplugin=GhcJvm.Frontend.MstgPlugin@ with options
-- via @-fplugin-opt=GhcJvm.Frontend.MstgPlugin:<token>@ using the same
-- spellings as 'parseMstgPluginArgs'. Unknown MSTG tokens fail the
-- compilation loudly; the seam pass itself never rewrites Core.
plugin :: Plugin
plugin = defaultPlugin {installCoreToDos = install}
  where
    install opts todos = case parseMstgPluginArgs opts of
      Left err -> liftIO (ioError (userError ("GhcJvm.Frontend.MstgPlugin: " ++ err)))
      Right (popts, _) -> pure (CoreDoPluginPass "MstgPluginSeam" (seamPass popts) : todos)
