-- SPDX-License-Identifier: Apache-2.0
-- | Narrow bounded checks for the 'Pipeline' native orchestration
-- (base only). UNRUN source: execution belongs to a later strict
-- window (lease held elsewhere; no heavy run here).
--
-- Refusal-path vectors only, all spawn-free: a nonexistent home
-- refuses at discovery without touching any tool. Later stages
-- (integrity, admission, frontend run, validation, publish) need
-- a real installed layout and the built supervisor, and are owed
-- to that window -- they are NOT covered here and no pass is
-- claimed for them.
--
-- Toolchain: pinned GHC 9.14, @ghc --make -Wall -Werror@.
module Main where

import Jstg.Json (JVal (..))
import Pipeline (PipelineFailure (..), PipelineRequest (..), defaultMaxJstgBytes, runPipeline)
import ProcAdapter (SupervisedRequest (..))
import SupervisedCapture (CaptureCaps (..))
import System.Exit (exitFailure)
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
  results <- sequence [check "nonexistent home refuses at discovery" discoveryRefuses]
  if and results then return () else exitFailure
