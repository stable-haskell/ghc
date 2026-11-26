-- SPDX-License-Identifier: Apache-2.0
-- Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
module Main (main) where

import StagePolicyOsProbe (ProbeBindings (..), runStagePolicyOsProbe)
import System.Environment (getArgs)
import System.Exit (exitFailure)
import System.IO (hPutStrLn, stderr)

main :: IO ()
main = do
  args <- getArgs
  case args of
    [ supervisor, supervisorHash, sha256sum, sha256sumHash
      , java, javaHash, jdkHome, fixture, fixtureHash
      ] -> do
        result <- runStagePolicyOsProbe ProbeBindings
          { probeSupervisor = supervisor
          , probeSupervisorSha256 = supervisorHash
          , probeSha256sum = sha256sum
          , probeSha256sumSha256 = sha256sumHash
          , probeJava = java
          , probeJavaSha256 = javaHash
          , probeJdkHome = jdkHome
          , probeFixture = fixture
          , probeFixtureSha256 = fixtureHash
          }
        case result of
          Left why -> hPutStrLn stderr ("StagePolicyOsProbe: " ++ why) >> exitFailure
          Right checks -> do
            putStrLn ("StagePolicyOsProbe: " ++ show (length checks) ++ " checks passed")
            mapM_ (putStrLn . ("PASS " ++)) checks
    _ -> do
      hPutStrLn stderr
        "usage: StagePolicyOsProbeCheck SUPERVISOR SUPERVISOR_SHA256 SHA256SUM SHA256SUM_SHA256 JAVA JAVA_SHA256 JDK_HOME FIXTURE FIXTURE_SHA256"
      exitFailure
