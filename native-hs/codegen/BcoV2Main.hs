-- SPDX-License-Identifier: Apache-2.0
{-# LANGUAGE GADTs #-}
-- | @ghc-bcov2@: pinned-GHC @.hs@ to BCOv2 register-bytecode compiler.
--
-- @ghc-bcov2 [--ghc-libdir DIR] [--opt OPT] [--workdir DIR] [--out FILE] FILE.hs...@
--
-- For every input file this runs one pinned-GHC session whose
-- @stgToCmmHook@ calls 'StgToMstg.exportMstgModule' directly on the
-- codegen-input STG (the @--jstg-only@ route: no code generation,
-- empty Cmm, zero external @clang@\/@as@\/@ld@ spawns), lints the
-- resulting 'MstgModule', lowers it with 'compileMstgModule', checks
-- structural validity ('validateModule'), checks the canonical
-- 'encodeBcoV2'\/'decodeBcoV2' round trip, and writes the artifact
-- bytes to @FILE.bcov2@ (or @--out@ for a single input). Content
-- identity is reported as the 'MstgCasHasher' SHA-256 hex of the
-- canonical bytes; nothing here hand-rolls SHA-256.
--
-- The frontend driver ('compileHsToMstg') is shared with the
-- @bcov2-check@ suite, so the suite exercises the shipping path.
-- Remote build mirrors the sibling suites (run via
-- @scripts\/remote_ssh.sh@, never locally for qualification):
--
-- @
-- GHC=...\/ghc; $GHC --make -O1 -Wall -Werror -threaded -rtsopts \\
--   -hide-all-packages -package base -package bytestring \\
--   -package containers -package directory -package filepath \\
--   -package process -package ghc -package ghc-boot \\
--   -inative-hs\/codegen -inative-hs\/mstg -inative-hs\/jstg \\
--   -inative-hs\/jstg \\
--   -main-is BcoV2Main \\
--   native-hs\/codegen\/BcoV2Main.hs \\
--   -outputdir ... -o ...\/ghc-bcov2
-- @
module BcoV2Main
  ( main
  , compileHsToMstg
  , compileMstgToBcoV2
  , BcoV2ArtifactBytes (..)
  -- * B3 O(N log N) lowering helpers (See Note [B3 BcoV2 Arm32 Perf]).
  , missingModulesB3
  , artifactCountsB3
  ) where

import qualified Data.ByteString as BS
import Control.Exception (SomeException, try)
import Control.Monad (forM, forM_, unless, when)
import Control.Monad.IO.Class (liftIO)
import Data.IORef (IORef, modifyIORef', newIORef, readIORef)
import qualified Data.Set as Set
import System.Directory (createDirectoryIfMissing)
import System.Environment (getArgs)
import System.Exit (exitFailure)
import System.FilePath ((</>), dropExtension, takeBaseName, takeDirectory)
import System.IO (hPutStrLn, stderr)
import qualified GHC as G
import GHC.Driver.Env (hsc_all_home_unit_ids, hsc_hooks, hsc_logger)
import qualified GHC.Driver.Make as Make
import GHC.Driver.Messager (Messager, batchMsg, batchMultiMsg)
import GHC.Driver.Hooks (Hooks (..))
import GHC.Driver.Monad (getSession, modifySession)
import GHC.Driver.Pipeline (runPhase)
import GHC.Driver.Pipeline.Phases (PhaseHook (..), TPhase (..))
import GHC.Driver.Session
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
import MstgAst (MstgModule (..), jvm25Profile)
import MstgLint (lintModule)
import StgToMstg (StgInput (..), exportMstgModule)
import MstgToBcoV2 (compileMstgModule)
import BcoV2Ast (BcoV2Module (..), funCode, validateModule)
import BcoV2Codec (decodeBcoV2, encodeBcoV2)
import MstgCasHasher (hashRaw, hashToHex)

-- ---------------------------------------------------------------------------
-- Options
-- ---------------------------------------------------------------------------

-- | CLI options.
data CliOpts = CliOpts
  { cliLibdir :: Maybe FilePath
  , cliOpt :: String
  , cliWorkdir :: FilePath
  , cliOut :: Maybe FilePath
  , cliInputs :: [FilePath]
  } deriving (Show)

-- | Parse CLI argv; 'Left' is a usage error.
parseCliOpts :: [String] -> Either String CliOpts
parseCliOpts = go (CliOpts Nothing "-O1" ".bcov2-work" Nothing [])
  where
    go o [] = Right o { cliInputs = reverse (cliInputs o) }
    go o ("--ghc-libdir" : p : rest) = go o { cliLibdir = Just p } rest
    go o ("--opt" : p : rest) = go o { cliOpt = p } rest
    go o ("--workdir" : p : rest) = go o { cliWorkdir = p } rest
    go o ("--out" : p : rest) = go o { cliOut = Just p } rest
    go _ (flag : _)
      | "--" `isPrefixOf` flag = Left ("unknown flag: " ++ flag)
    go o (file : rest) = go o { cliInputs = file : cliInputs o } rest
    isPrefixOf pre s = take (length pre) s == pre

-- ---------------------------------------------------------------------------
-- Artifact pipeline
-- ---------------------------------------------------------------------------

-- | Compiled artifact bytes plus identity evidence.
data BcoV2ArtifactBytes = BcoV2ArtifactBytes
  { artifactModule :: String
  , artifactBytes :: BS.ByteString
  , artifactShaHex :: String
  , artifactFuns :: Int
  , artifactInstrs :: Int
  } deriving (Eq, Show)

-- | Lower one lint-clean 'MstgModule' to canonical artifact bytes.
-- Fails closed on validation errors and codec round-trip mismatch.
compileMstgToBcoV2 :: MstgModule -> Either String BcoV2ArtifactBytes
compileMstgToBcoV2 mm = do
  let bco = compileMstgModule mm
  case validateModule bco of
    [] -> pure ()
    problems -> Left ("validateModule: " ++ unlines problems)
  let bytes = encodeBcoV2 bco
  case decodeBcoV2 bytes of
    Left err -> Left ("codec round trip decode failed: " ++ err)
    Right back
      | back == bco -> Right BcoV2ArtifactBytes
          { artifactModule = mstgName mm
          , artifactBytes = bytes
          , artifactShaHex = hashToHex (hashRaw bytes)
          , artifactFuns = length (modFuns bco)
          , artifactInstrs = sum (map (length . funCode) (modFuns bco))
          }
      | otherwise -> Left "codec round trip mismatch"

-- ---------------------------------------------------------------------------
-- Pinned-GHC frontend driver (shared with @bcov2-check@)
-- ---------------------------------------------------------------------------

-- | Compile @.hs@ sources (written by the caller under @workRoot@)
-- in memory: one 'G.runGhc' session whose @stgToCmmHook@ calls
-- 'exportMstgModule' directly on the codegen-input STG and returns
-- empty Cmm (the @--jstg-only@ route). Returns @(module-name,
-- 'MstgModule')@ pairs. Fails closed on any GHC, lint, or missing
-- module error. The @libdir@ argument selects the pinned GHC
-- installation ('Nothing' uses the ambient default). 'extraImportDirs'
-- are appended as @-i@ roots (empty entries ignored) so a target may
-- import co-located sibling sources, à la @ghc --make@.
compileHsToMstg
  :: Maybe FilePath -> FilePath -> String -> [FilePath] -> [(FilePath, String)]
  -> IO (Either String [(String, MstgModule)])
compileHsToMstg mLibdir workRoot optLevel extraImportDirs sources = do
  createDirectoryIfMissing True workRoot
  let objDir = workRoot </> "obj"
      hiDir = workRoot </> "hi"
  createDirectoryIfMissing True objDir
  createDirectoryIfMissing True hiDir
  forM_ sources $ \(rel, content) -> writeFile (workRoot </> rel) content
  let files = [workRoot </> rel | (rel, _) <- sources]
      wanted = [takeBaseName rel | (rel, _) <- sources]
  outcome <- try (G.runGhc mLibdir $ do
    env0 <- getSession
    df0 <- G.getSessionDynFlags
    (df1, _leftover, _warns) <- G.parseDynamicFlags (hsc_logger env0) df0 (map noLoc ([optLevel, "-no-link", "-i" ++ workRoot] ++ ["-i" ++ d | d <- extraImportDirs, not (null d)]))
    liftIO (initUniqSupply (initialUnique df1) (uniqueIncrement df1))
    let df2 = df1 { objectDir = Just objDir, hiDir = Just hiDir }
    _ <- G.setSessionDynFlags (gopt_set df2 Opt_ForceRecomp)
    targets <- mapM (\f -> G.guessTarget f Nothing Nothing) files
    G.setTargets targets
    installNoAsmPhaseHook
    pending <- liftIO (newIORef [])
    failures <- liftIO (newIORef [])
    installSuiteHook pending failures
    messager <- batchMessager
    (depErrs, graph) <- G.depanalE mkUnknownDiagnostic (Just messager) [] False
    res <- Make.load' Make.noIfaceCache G.LoadAllTargets mkUnknownDiagnostic (Just messager) graph
    unless (isEmptyMessages depErrs) (throwErrors (GhcDriverMessage <$> depErrs))
    held <- liftIO (readIORef pending)
    failed <- liftIO (readIORef failures)
    pure (res, held, failed)
    ) :: IO (Either SomeException (G.SuccessFlag, [(String, MstgModule)], [(String, [String])]))
  pure (finishLoad wanted outcome)

-- | Interpret one 'G.runGhc' outcome fail-closed.
finishLoad
  :: [String]
  -> Either SomeException (G.SuccessFlag, [(String, MstgModule)], [(String, [String])])
  -> Either String [(String, MstgModule)]
finishLoad _ (Left ex) = Left ("ghc: " ++ show ex)
finishLoad wanted (Right (res, held, failed))
  | not (G.succeeded res) = Left "ghc: load failed"
  | not (null failed) = Left ("ghc: module failures: " ++ unwords (map fst failed))
  | not (null missing) = Left ("ghc: no MSTG module for: " ++ unwords missing)
  | otherwise = Right held
  where
    missing = missingModulesB3 wanted held

-- ---------------------------------------------------------------------------
-- B3 O(N log N) helpers.
-- ---------------------------------------------------------------------------
--
-- Note [B3 BcoV2 Arm32 Perf]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~
-- The legacy paths above scan association lists once per query:
-- 'finishLoad' runs a @notElem@ scan over the held modules per wanted
-- module, and 'compileMstgToBcoV2' counts functions and instructions
-- with two separate traversals ('length' plus @sum . map length@).
--
-- The @B3@ entry points below keep exactly identical results while
-- replacing the quadratic scans with indexed single passes:
-- 'missingModulesB3' tests membership in a 'Set.Set' built once from
-- the held modules, and 'artifactCountsB3' folds functions and
-- instruction counts in one traversal. No new flags, no
-- benchmark-name special-casing (INV-QUAL-006); output is
-- deterministic across runs and platforms. See Note [B3 BcoV2 Arm32
-- Perf].

-- | Wanted modules with no held lowering. Identical output to the
-- @missing@ binding of 'finishLoad'; membership is tested in a
-- 'Set.Set' instead of a per-wanted @notElem@ scan.
missingModulesB3 :: [String] -> [(String, MstgModule)] -> [String]
missingModulesB3 wanted held =
  let have = Set.fromList (map fst held)
  in [w | w <- wanted, not (Set.member w have)]

-- | @(function count, instruction count)@ of a module in one
-- traversal. Identical output to the @(length, sum . map length)@
-- pair in 'compileMstgToBcoV2'.
artifactCountsB3 :: BcoV2Module -> (Int, Int)
artifactCountsB3 bco = go (modFuns bco) 0 0
  where
    go [] nF nI = (nF, nI)
    go (f : rest) nF nI = go rest (nF + 1) (nI + length (funCode f))

-- | Neutralize downstream native object/assembler phases since STG was
-- already lowered in memory (zero external @clang@\/@as@\/@ld@ spawns).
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

-- | Install the @stgToCmmHook@: direct lowering plus 'lintModule',
-- recording successes and failures.
installSuiteHook :: IORef [(String, MstgModule)] -> IORef [(String, [String])] -> G.Ghc ()
installSuiteHook pending failures =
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
            , siFrontendVersion = "ghc-bcov2"
            , siTyCons = tycons
            , siBinds = binds
            }
      liftIO (case exportMstgModule jvm25Profile sinput of
        Left msgs -> modifyIORef' failures ((name, msgs) :)
        Right mm -> case lintModule mm of
          Left errs -> modifyIORef' failures ((name, map show errs) :)
          Right () -> modifyIORef' pending ((name, mm) :))
      pure (if stgToCmmOmitIfPragmas cfg then mkNameEnv [] else stgLFInfos (stgToCmmPlatform cfg) binds)

-- | The batch progress messager 'G.load' uses.
batchMessager :: G.Ghc Messager
batchMessager = do
  env <- getSession
  pure (if Set.size (hsc_all_home_unit_ids env) > 1 then batchMultiMsg else batchMsg)

-- | The module's LFInfo derived from the actual post-STG bindings
-- (mirrors @StgToMstgDriver.stgLFInfos@).
stgLFInfos :: Platform -> [CgStgTopBinding] -> ModuleLFInfos
stgLFInfos platform = mkNameEnv . concatMap lfInfos
  where
    lfInfos (StgTopLifted (StgNonRec binder rhs)) = [(idName binder, stgRhsLFInfo platform binder rhs)]
    lfInfos (StgTopLifted (StgRec pairs)) =
      [(idName binder, stgRhsLFInfo platform binder rhs) | (binder, rhs) <- pairs]
    lfInfos (StgTopStringLit binder _) = [(idName binder, mkLFStringLit)]

-- | LFInfo for one right-hand side (mirrors @StgToMstgDriver@).
stgRhsLFInfo :: Platform -> Id -> CgStgRhs -> LambdaFormInfo
stgRhsLFInfo platform binder rhs = case rhs of
  StgRhsClosure fvs _ update args _ _ ->
    assertPpr (isEmptyDVarSet fvs) (text "fvs:" <+> ppr fvs) $
      if null args
        then mkLFThunk (idType binder) TopLevel [] update
        else mkLFReEntrant TopLevel [] args (mkArgDescr platform args)
  StgRhsCon _ con _ _ _ _ -> mkConLFInfo con

-- ---------------------------------------------------------------------------
-- Entry point
-- ---------------------------------------------------------------------------

-- | Compile every input file to @.bcov2@ bytes.
main :: IO ()
main = do
  argv <- getArgs
  case parseCliOpts argv of
    Left err -> do
      hPutStrLn stderr ("ghc-bcov2: " ++ err)
      hPutStrLn stderr "usage: ghc-bcov2 [--ghc-libdir DIR] [--opt OPT] [--workdir DIR] [--out FILE] FILE.hs..."
      exitFailure
    Right opts -> do
      when (null (cliInputs opts)) $ do
        hPutStrLn stderr "ghc-bcov2: no input files"
        exitFailure
      when (length (cliInputs opts) > 1 && cliOut opts /= Nothing) $ do
        hPutStrLn stderr "ghc-bcov2: --out takes a single input file"
        exitFailure
      failures <- fmap concat (forM (cliInputs opts) (compileOne opts))
      when (not (null failures)) $ do
        mapM_ (hPutStrLn stderr) failures
        exitFailure

-- | Compile one input file; returns failure lines (empty on success).
-- Only the target module's artifact is written: dependencies pulled in
-- through the input file's own directory are visible to the frontend
-- but never emitted under the target's output path.
compileOne :: CliOpts -> FilePath -> IO [String]
compileOne opts path = do
  content <- readFile path
  let rel = takeBaseName path ++ ".hs"
      want = takeBaseName path
      workRoot = cliWorkdir opts </> want
  compiled <- compileHsToMstg (cliLibdir opts) workRoot (cliOpt opts) [takeDirectory path] [(rel, content)]
  case compiled of
    Left err -> pure ["ghc-bcov2: " ++ path ++ ": " ++ err]
    Right mods -> case [mm | (name, mm) <- mods, name == want] of
      [mm] -> case compileMstgToBcoV2 mm of
        Left err -> pure ["ghc-bcov2: " ++ path ++ " (" ++ want ++ "): " ++ err]
        Right art -> do
          let outPath = case cliOut opts of
                Just o -> o
                Nothing -> dropExtension path ++ ".bcov2"
          BS.writeFile outPath (artifactBytes art)
          putStrLn (outPath ++ ": module " ++ artifactModule art
            ++ " funs=" ++ show (artifactFuns art)
            ++ " instrs=" ++ show (artifactInstrs art)
            ++ " sha256=" ++ artifactShaHex art)
          pure []
      [] -> pure ["ghc-bcov2: " ++ path ++ ": target module " ++ want ++ " not lowered"]
      (_ : _ : _) -> pure ["ghc-bcov2: " ++ path ++ ": duplicate module " ++ want]
