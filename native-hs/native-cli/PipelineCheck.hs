-- SPDX-License-Identifier: Apache-2.0
-- | Narrow bounded checks for the 'Pipeline' native orchestration
-- (base only). UNRUN source: execution belongs to a later strict
-- window (lease held elsewhere; no heavy run here).
--
-- Refusal-path vectors plus tool-binding legs, all spawn-free: a
-- nonexistent home refuses at discovery without touching any tool.
-- With an explicit installed-home argv (read-only discovery), the
-- exact qualified frontend binds while tools-record helpers,
-- /bin/true, relative, and nonexistent paths refuse. Later stages
-- (integrity, admission, frontend run, validation, publish) need
-- a real installed layout and the built supervisor, and are owed
-- to that window -- they are NOT covered here and no pass is
-- claimed for them.
--
-- Toolchain: pinned GHC 9.14, @ghc --make -Wall -Werror@.
module Main (main) where

import InstalledResources
  ( DiscoveredResources (..)
  , InstalledLayout (..)
  , discoverInstalledResources
  , frontendToolsDirs
  )
import Jstg.Json (JVal (..))
import Pipeline
  ( PipelineFailure (..)
  , PipelineRequest (..)
  , bindTool
  , defaultMaxJstgBytes
  , runPipeline
  )
import ProcAdapter (SupervisedRequest (..))
import SupervisedCapture (CaptureCaps (..))
import Control.Exception (IOException, catch)
import System.Directory (doesFileExist, listDirectory)
import System.Environment (getArgs)
import System.Exit (exitFailure)
import System.FilePath ((</>))
import System.IO (hPutStrLn, stderr)

-- | A request whose home does not exist: discovery refuses before
-- any provider, spawn, validation, or publish exists.
badHomeRequest :: PipelineRequest
badHomeRequest =
  PipelineRequest
    { plHome = Just "/nonexistent/pipeline/home-0000"
    , plDigestProvider = Nothing
    , plFrontend =
        SupervisedRequest
          { srSupervisor = "relative/supervisor"
          , srTool = "/bin/echo"
          , srToolArgs = ["hi"]
          , srTimeoutSecs = 5
          , srCpuSecs = 0
          , srAdapterSecs = 30
          }
    , plCaps = CaptureCaps 1024 4096 1024 4096
    , plJstgOut = "/nonexistent/pipeline/out.jstg.json"
    , plMaxJstgBytes = defaultMaxJstgBytes
    , plSchema = JStr "unused-schema"
    , plPublish = "/nonexistent/pipeline/published.jstg.json"
    , plStagePolicy = Nothing
    }

check :: String -> IO Bool -> IO Bool
check name action = do
  ok <- action
  if ok then return True else hPutStrLn stderr ("FAIL: " ++ name) >> return False

-- | Nonexistent home refuses at discovery with no other stage
-- evaluated (no provider call, no spawn: 'plDigestProvider' is
-- 'Nothing' and the supervisor path is relative anyway).
discoveryRefuses :: IO Bool
discoveryRefuses = do
  outcome <- runPipeline badHomeRequest
  case outcome of
    Left (DiscoveryFailed _) -> return True
    _ -> return False

main :: IO ()
main = do
  args <- getArgs
  results <- sequence [check "nonexistent home refuses at discovery" discoveryRefuses]
  bound <- case args of
    (home : _) -> bindLegs home
    [] -> do
      hPutStrLn stderr "SKIP bind legs: pass an installed home argv for positive/negative tool binding"
      return [True]
  if and (results ++ bound) then return () else exitFailure

-- | Tool-binding legs against a REAL discovered layout (read-only
-- discovery, no spawn): the exact qualified frontend binds;
-- a helper executable from the compiler-helper tools record,
-- /bin/true, a relative path, and a nonexistent absolute path
-- all refuse. The tools record is never an allowlist.
bindLegs :: FilePath -> IO [Bool]
bindLegs home = do
  disco <- discoverInstalledResources (Just home)
  case disco of
    Left refusal -> do
      hPutStrLn stderr ("FAIL: explicit home undiscoverable: " ++ show refusal)
      return [False]
    Right resources -> do
      let exe = frontendExe (discoveredLayout resources)
      positive <- check "exact qualified frontend binds" (expectBound resources exe True)
      clang <- clangHelperLeg resources
      tru <- check "/bin/true refuses" (expectBound resources "/bin/true" False)
      rel <- check "relative tool refuses" (expectBound resources "bin/tool" False)
      missing <-
        check "nonexistent absolute refuses"
          (expectBound resources "/nonexistent/pipeline/tool-0000" False)
      return (positive : clang ++ [tru, rel, missing])

expectBound :: DiscoveredResources -> FilePath -> Bool -> IO Bool
expectBound disco tool want = do
  bound <- bindTool disco tool
  case bound of
    Right _ -> return want
    Left _ -> return (not want)

-- | First executable found under the first tools-record directory
-- must refuse: this is the exact reported bug (clang-helper dir
-- accepted as frontend). Loud skip when the record names no
-- usable executable; never a silent pass.
clangHelperLeg :: DiscoveredResources -> IO [Bool]
clangHelperLeg disco = do
  found <- firstHelperExe (frontendToolsDirs disco)
  case found of
    Nothing -> do
      hPutStrLn stderr "SKIP clang-helper leg: no executable under tools-record dirs"
      return [True]
    Just helper ->
      (: []) <$> check ("tools-record helper refuses: " ++ helper)
        (expectBound disco helper False)

firstHelperExe :: [FilePath] -> IO (Maybe FilePath)
firstHelperExe [] = return Nothing
firstHelperExe (dir : rest) = do
  entries <- tryList dir
  case entries of
    Nothing -> firstHelperExe rest
    Just names -> search (map (dir </>) names) rest
  where
    tryList :: FilePath -> IO (Maybe [FilePath])
    tryList d = do
      result <- (listDirectory d >>= return . Just) `catch` handleIO
      return result
      where
        handleIO :: IOException -> IO (Maybe [FilePath])
        handleIO _ = return Nothing
    search [] restDirs = firstHelperExe restDirs
    search (p : ps) restDirs = do
      ok <- doesFileExist p
      if ok then return (Just p) else search ps restDirs
