-- SPDX-License-Identifier: Apache-2.0
{-# LANGUAGE LambdaCase #-}

-- | ghc-jvm-frontend: the Goal 0020 oracle GHC with a JSTG v2 export hook.
--
-- Usage:
--
-- > ghc-jvm-frontend [--ghc-libdir DIR] --jstg-out DIR [--jstg-no-hook] GHC-FLAGS... MODULES...
--
-- It compiles like @ghc --make@, always recompiling, and writes
-- @DIR/<Module>.jstg.json@ for every module it compiles. The hook chains to
-- the default codegen, so interfaces and objects are the oracle's own
-- (ADR 0010 §1). @--jstg-no-hook@ runs the same driver without the hook, as the
-- control for the transparency check.
--
-- A refused flag is refused on the command line and in any module's
-- @OPTIONS_GHC@ pragma, naming the module.
--
-- Exit status: 0 success; 1 compilation failed; 2 usage error or refused flag;
-- 3 a module failed to serialize or produced no document.
module Main (main) where

import Control.Exception (throwIO)
import Control.Monad (forM_, unless, when)
import Control.Monad.IO.Class (liftIO)
import qualified Data.ByteString.Builder as BB
import Data.IORef
import Data.List (group, sort)
import System.Directory (createDirectoryIfMissing, renameFile)
import System.Environment (getArgs)
import System.Exit (ExitCode (..), exitWith)
import System.FilePath ((</>))
import System.IO (hPutStrLn, stderr, withBinaryFile, IOMode (..))

import qualified GHC as G
import GHC.Driver.Env (hsc_hooks, hsc_logger, hsc_tmpfs)
import GHC.Driver.Hooks (Hooks (..))
import GHC.Driver.Monad (getSession, modifySession, reflectGhc, reifyGhc)
import GHC.Driver.Session
  ( DynFlags (..)
  , GeneralFlag (..)
  , ParMakeCount (..)
  , gopt
  , gopt_set
  )
import GHC.Platform.Ways (Way (..), hasWay)
import GHC.Types.SourceFile (HscSource (..))
import GHC.StgToCmm (codeGen)
import GHC.StgToCmm.Config (stgToCmmThisModule)
import GHC.Types.SrcLoc (noLoc, unLoc)
import GHC.Types.Unique.Supply (initUniqSupply)
import GHC.Unit.Module (moduleName, moduleNameString)
import GHC.Unit.Module.Graph (mgModSummaries)
import GHC.Unit.Module.ModSummary (ms_hsc_src, ms_hspp_opts, ms_mod, ms_mod_name)
import GHC.Version (cProjectVersion)

import GhcJvm.Frontend.Export
import GhcJvm.Frontend.Json (render)
import qualified GhcJvm.Frontend.Paths as Paths

frontendVersion :: String
frontendVersion = "ghc-jvm-frontend 0.1"

data Opts = Opts
  { optLibdir :: Maybe FilePath
  , optOut :: Maybe FilePath
  , optHook :: Bool
  , optRest :: [String]
  }

parseOpts :: [String] -> Either String Opts
parseOpts = go (Opts Nothing Nothing True [])
  where
    go o = \case
      [] -> Right o {optRest = reverse (optRest o)}
      "--ghc-libdir" : d : xs -> go o {optLibdir = Just d} xs
      "--jstg-out" : d : xs -> go o {optOut = Just d} xs
      "--jstg-no-hook" : xs -> go o {optHook = False} xs
      [flag] | flag `elem` ["--ghc-libdir", "--jstg-out"] -> Left (flag ++ " needs an argument")
      x : xs -> go o {optRest = x : optRest o} xs

usage :: String -> IO a
usage msg = do
  hPutStrLn stderr ("ghc-jvm-frontend: " ++ msg)
  hPutStrLn stderr "usage: ghc-jvm-frontend [--ghc-libdir DIR] --jstg-out DIR [--jstg-no-hook] GHC-FLAGS... MODULES..."
  exitWith (ExitFailure 2)

-- | Flags whose effect on the hook path has not been measured (ADR 0010 §1).
refusedFlags :: DynFlags -> [String]
refusedFlags df =
  concat
    [ ["-fobject-determinism" | gopt Opt_ObjectDeterminism df]
    , ["-prof" | hasWay (targetWays_ df) WayProf]
    , ["-g" | debugLevel df > 0]
    , ["-fhpc" | gopt Opt_Hpc df]
    , ["-j (more than one job)" | parallel (parMakeCount df)]
    ]
  where
    parallel = \case
      Nothing -> False
      Just (ParMakeThisMany n) -> n > 1
      Just _ -> True

main :: IO ()
main = do
  opts <- either usage pure . parseOpts =<< getArgs
  libdir <- maybe (usage "--ghc-libdir is required for a development build") pure (maybe Paths.ghcLibdir Just (optLibdir opts))
  outDir <- case (optHook opts, optOut opts) of
    (True, Nothing) -> usage "--jstg-out is required"
    (_, d) -> pure d
  written <- newIORef []
  failures <- newIORef []
  (ok, compiled) <- G.runGhc (Just libdir) $ do
    env0 <- getSession
    df0 <- G.getSessionDynFlags
    (df1, files, _warns) <- G.parseDynamicFlags (hsc_logger env0) df0 (map noLoc (optRest opts))
    let refused = refusedFlags df1
    unless (null refused) $ liftIO (usage ("refused flags: " ++ unwords refused))
    -- As ghc/Main.hs does after parsing flags: without this, -dinitial-unique
    -- and -dunique-increment are silently ignored (regression test in
    -- tests/e2e/test_frontend.py).
    liftIO $ initUniqSupply (initialUnique df1) (uniqueIncrement df1)
    _ <- G.setSessionDynFlags (gopt_set df1 Opt_ForceRecomp)
    let optArg = last ("-O0" : filter isOptArg (optRest opts))
    forM_ outDir $ \dir -> do
      liftIO (createDirectoryIfMissing True dir)
      installHook dir optArg written failures
    targets <- mapM (\f -> G.guessTarget (unLoc f) Nothing Nothing) files
    G.setTargets targets
    -- An OPTIONS_GHC pragma sets a refused flag in its module's own flags,
    -- which the command line never shows (Goal 0005 freeze section 11, N11).
    -- A module that does not parse is left to G.load, which reports it.
    graph0 <- G.handleSourceError (const (pure Nothing)) (Just <$> G.depanal [] False)
    forM_ (maybe [] mgModSummaries graph0) $ \ms -> do
      let refusedHere = refusedFlags (ms_hspp_opts ms)
      unless (null refusedHere) $
        liftIO (usage (moduleNameString (ms_mod_name ms) ++ ": refused flags: " ++ unwords refusedHere))
    res <- G.load G.LoadAllTargets
    graph <- G.getModuleGraph
    pure (res, map (moduleNameString . ms_mod_name) (mgModSummaries graph))
  unless (G.succeeded ok) (exitWith (ExitFailure 1))
  fails <- readIORef failures
  forM_ (reverse fails) $ \(m, msgs) -> forM_ msgs $ \msg -> hPutStrLn stderr ("ghc-jvm-frontend: " ++ m ++ ": " ++ msg)
  docs <- readIORef written
  let missing = if optHook opts then filter (`notElem` docs) compiled else []
  forM_ missing $ \m -> hPutStrLn stderr ("ghc-jvm-frontend: " ++ m ++ ": no JSTG document was written")
  when (not (null fails) || not (null missing)) (exitWith (ExitFailure 3))
  when (optHook opts) $ hPutStrLn stderr ("ghc-jvm-frontend: wrote " ++ show (length docs) ++ " documents: " ++ unwords (sort docs))

-- | @-O@, @-O0@, @-O1@, @-O2@: the arguments that select an optimisation level.
isOptArg :: String -> Bool
isOptArg a = a == "-O" || (take 2 a == "-O" && all (`elem` ['0' .. '9']) (drop 2 a) && length a > 2)

nubSort :: Ord a => [a] -> [a]
nubSort = concatMap (take 1) . group . sort

-- | Every general flag that is on, by GHC's Show name, sorted (spec V2.3).
-- GeneralFlag has Show and Enum but no Ord in the pinned GHC: sort by name.
generalFlagsOn :: DynFlags -> [String]
generalFlagsOn df = nubSort [show f | f <- [toEnum 0 ..], gopt f df]

installHook :: FilePath -> String -> IORef [String] -> IORef [(String, [String])] -> G.Ghc ()
installHook dir optArg written failures = do
  env <- getSession
  session <- reifyGhc pure
  let logger = hsc_logger env
      tmpfs = hsc_tmpfs env
      hook cfg ipm tycons ccs binds = do
        let this = stgToCmmThisModule cfg
            name = moduleNameString (moduleName this)
        -- The module's effective flags, with its OPTIONS_GHC, are those of its
        -- summary; `load` puts the module graph in the session before it
        -- compiles (GHC.Driver.Make).
        graph <- liftIO (reflectGhc G.getModuleGraph session)
        liftIO $ case [ms | ms <- mgModSummaries graph, ms_mod ms == this, ms_hsc_src ms == HsSrcFile] of
          [ms] -> writeDocument name (ExportInput this optArg (generalFlagsOn (ms_hspp_opts ms)) cProjectVersion frontendVersion tycons binds)
          found -> modifyIORef' failures ((name, ["expected one module summary, found " ++ show (length found)]) :)
        fst <$> codeGen logger tmpfs cfg ipm tycons ccs binds
      writeDocument name input = case exportModule input of
        Left msgs -> modifyIORef' failures ((name, msgs) :)
        Right doc -> do
          let final = dir </> (name ++ ".jstg.json")
              tmp = final ++ ".tmp"
          withBinaryFile tmp WriteMode $ \h -> BB.hPutBuilder h (BB.stringUtf8 (render doc))
          renameFile tmp final
          modifyIORef' written (name :)
  modifySession $ \e -> e {hsc_hooks = (hsc_hooks e) {stgToCmmHook = Just hook}}

-- Silence an unused-import warning on platforms where throwIO is not needed.
_unused :: IO ()
_unused = throwIO (userError "unused")
