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
import GHC.Driver.Env (hsc_HUG, hsc_hooks, hsc_logger, hsc_tmpfs)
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
import GHC.Unit.Home.Graph (HomeUnitGraph, lookupHugByModule)
import GHC.Unit.Home.ModInfo (hm_iface)
import GHC.Unit.Module (Module, mkModule, moduleName, moduleNameString, moduleUnit)
import GHC.Unit.Module.Graph (mgModSummaries)
import GHC.Unit.Module.ModIface (mi_mod_hash)
import GHC.Unit.Module.ModSummary (ms_home_imps, ms_hsc_src, ms_hspp_opts, ms_mod, ms_mod_name)
import GHC.Version (cProjectVersion)

import GhcJvm.Frontend.Export
import GhcJvm.Frontend.Json (J (..), obj, render)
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
  pending <- newIORef []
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
      installHook optArg pending failures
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
    -- A module's interface, and with it its ABI hash, is made after codegen,
    -- so the documents are completed and written here (spec V2.7).
    when (G.succeeded res) $ forM_ outDir $ \dir -> do
      hug <- hsc_HUG <$> getSession
      held <- liftIO (readIORef pending)
      forM_ (reverse held) $ \(name, this, imports, doc) -> liftIO $ do
        own <- hashOf hug this
        deps <- concat <$> mapM (\m -> maybe [] (\h -> [(moduleNameString (moduleName m), h)]) <$> hashOf hug m) imports
        case own of
          Nothing -> modifyIORef' failures ((name, ["no interface after compilation"]) :)
          Just h -> writeDocument dir written name (withInterface h (nubSort deps) doc)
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

-- | A home module's ABI hash, as 32 lowercase hexadecimal digits (spec V2.7);
-- Nothing for a module that is not in the home unit graph.
hashOf :: HomeUnitGraph -> Module -> IO (Maybe String)
hashOf hug m = fmap (show . mi_mod_hash . hm_iface) <$> lookupHugByModule m hug

-- | The document with its `interface` header (spec V2.7).
withInterface :: String -> [(String, String)] -> J -> J
withInterface h deps (JObj kvs) =
  JObj (("interface", obj [("hash", JStr h), ("imports", JArr [obj [("hash", JStr dh), ("module", JStr dm)] | (dm, dh) <- deps])]) : kvs)
withInterface _ _ _ = error "a JSTG document is an object"

writeDocument :: FilePath -> IORef [String] -> String -> J -> IO ()
writeDocument dir written name doc = do
  let final = dir </> (name ++ ".jstg.json")
      tmp = final ++ ".tmp"
  withBinaryFile tmp WriteMode $ \h -> BB.hPutBuilder h (BB.stringUtf8 (render doc))
  renameFile tmp final
  modifyIORef' written (name :)

installHook :: String -> IORef [(String, Module, [Module], J)] -> IORef [(String, [String])] -> G.Ghc ()
installHook optArg pending failures = do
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
          [ms] -> case exportModule (ExportInput this optArg (generalFlagsOn (ms_hspp_opts ms)) cProjectVersion frontendVersion tycons binds) of
            Left msgs -> modifyIORef' failures ((name, msgs) :)
            Right doc -> modifyIORef' pending ((name, this, [mkModule (moduleUnit this) (unLoc n) | (_, _, n) <- ms_home_imps ms], doc) :)
          found -> modifyIORef' failures ((name, ["expected one module summary, found " ++ show (length found)]) :)
        fst <$> codeGen logger tmpfs cfg ipm tycons ccs binds
  modifySession $ \e -> e {hsc_hooks = (hsc_hooks e) {stgToCmmHook = Just hook}}

-- Silence an unused-import warning on platforms where throwIO is not needed.
_unused :: IO ()
_unused = throwIO (userError "unused")
