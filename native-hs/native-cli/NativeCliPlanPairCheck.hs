-- SPDX-License-Identifier: Apache-2.0
-- Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
-- | Parser, frontend isolation and pre-child refusal controls. No real
-- compiler/frontend/JVM, source capture, sidecar replay or publication here.
-- Build with JarMain and the existing native-jar-build closure/packages,
-- adding plan-collection and -main-is NativeCliPlanPairCheck separately.
module NativeCliPlanPairCheck (main) where

import Data.List (isInfixOf)
import InstalledResources (installLayout)
import System.FilePath (takeDirectory)
import Jstg.Json (JVal (..))
import qualified Main as Cli
import Pipeline (PipelineRequest (..))
import PipelineTiming (noTiming)
import ProcAdapter (SupervisedRequest (..))
import SourceToJar
  ( AutoTools (..), FrontendCheck (..), JarFailure (..), JarRequest (..)
  , pipelineRequest, planCollectionSidecarFor, planSidecarFor
  , runSourceToJarPairAnnouncedTimed )
import SupervisedCapture (CaptureCaps (..))
import System.Exit (exitFailure)
import System.IO (BufferMode (LineBuffering), hSetBuffering, stdout)

source :: String
source = "/owned/source/Main.hs"

parsed :: [String] -> Cli.JarCliOpts
parsed = either error id . Cli.parseArgs

refused :: [String] -> Bool
refused args = case Cli.parseArgs args of Left _ -> True; Right _ -> False

request :: Cli.JarCliOpts -> JarRequest
request opts = JarRequest
  { jrHome = Just "/owned/install"
  , jrDigestProvider = Nothing
  , jrSchema = JStr "bound-schema-placeholder"
  , jrMaxJstgBytes = Cli.coMaxJstgBytes opts
  , jrSupervisor = "/bound/supervisor"
  , jrTimeoutSecs = Cli.coTimeoutSecs opts
  , jrCpuSecs = Cli.coCpuSecs opts
  , jrCaps = Cli.jarCaps
  , jrSource = source
  , jrSourceDisplay = source
  , jrDriverCwd = takeDirectory source
  , jrOutput = "/owned/output/program.jar"
  , jrOpt = Cli.coOpt opts
  , jrFrontendChecks = Cli.coFrontendChecks opts
  , jrPrune = Cli.coPrune opts
  , jrSaveMainJstg = Cli.coSaveMainJstg opts
  , jrCompileOnly = Cli.coCompileOnly opts
  , jrExtraSources = []
  , jrFrontendArgs = Cli.coGhcArgs opts
  , jrOutputDir = Cli.coOutputDir opts
  , jrHidir = Cli.coHidir opts
  , jrOdir = Cli.coOdir opts
  , jrHiedir = Cli.coHiedir opts
  , jrOutputExplicit = False
  }

frontend :: Cli.JarCliOpts -> SupervisedRequest
frontend opts = plFrontend (pipelineRequest (request opts) (installLayout "/owned/install")
  "/owned/jstg" "/owned/ghc" "/owned/jstg/Main.jstg.json")

checks :: [(String,Bool)]
checks =
  [("default single auto unchanged",not (Cli.coNativePlanPair defaults) && Cli.coOpt defaults == "-O1")
  ,("flag before and after source",before == after)
  ,("pair repeat idempotent",before == parsed ["--native-plan-pair",source,"--native-plan-pair"])
  ,("explicit opt-in",Cli.coNativePlanPair before)
  ,("other options preserved",configured {Cli.coNativePlanPair=False} == old)
  ,("quiet timings and ordered lint flags",Cli.coQuiet configured && Cli.coTimings configured
      && Cli.coFrontendChecks configured == [StgLint,CoreLint,StgLint,CmmLint])
  ,("O2 last wins preserved",Cli.coOpt configured == "-O2")
  ,("native caps unchanged",Cli.jarCaps == CaptureCaps 1048576 1048576 1048576 1048576)
  ,("resource defaults unchanged",Cli.coTimeoutSecs before == 600 && Cli.coCpuSecs before == 60
      && Cli.coMaxJstgBytes before == 1048576)
  ,("frontend args unchanged",srToolArgs (frontend before) == srToolArgs (frontend defaults))
  ,("pair flag never forwarded",not (any (isInfixOf "native-plan-pair") (srToolArgs (frontend configured))))
  ,("exact actual frontend recipe",srToolArgs (frontend configured) ==
      ["--jstg-out","/owned/jstg","-O2","-dstg-lint","-dcore-lint","-dstg-lint","-dcmm-lint",
       "-no-link","-no-user-package-db","-package-env","-","-outputdir","/owned/ghc","-i/owned/source",source])
  ,("frontend tool binding",srTool (frontend before) == "/owned/install/libexec/ghc-jvm/frontend/bin/ghc-jvm-frontend")
  ,("supervisor binding",srSupervisor (frontend before) == "/bound/supervisor")
  ,("usage is explicit and default off","[--native-plan-pair]" `isInfixOf` Cli.usage "native-cli"
      && "default off" `isInfixOf` Cli.usage "native-cli")
  ,("collection and single sidecars distinct",planCollectionSidecarFor "/owned/Main.jstg.json"
      /= planSidecarFor "/owned/Main.jstg.json")]
  ++ [("refuse " ++ show args,refused args) | args <-
    [["--native-plan-pair"], [source,"--native-plan-pair=true"], [source,"--native-plan-pairs"],
     [source,"--native-plan-pair=1"], ["--native-plan-pair",source,"Other.hs"],
     ["--native-plan-pair",source,"--prune"], ["--prune",source,"--native-plan-pair"],
     ["--native-plan-pair",source,"-O3"], ["--native-plan-pair",source,"--ghc-arg"],
     ["--native-plan-pair",source,"--cpu","0"], ["--native-plan-pair",source,"--timeout","bad"],
     ["--native-plan-pair",source,"--max-jstg-bytes","0"],
     ["-c",source,"--native-plan-pair"], ["--make",source,"--native-plan-pair"],
     ["--make","--native-plan-pair",source]]]
  ++ [("sidecar " ++ path,planCollectionSidecarFor path == expected) | (path,expected) <-
    [("/owned/Main.jstg.json","/owned/Main.plans.json"),
     ("/owned/path with spaces/M.jstg.json","/owned/path with spaces/M.plans.json"),
     ("/owned/input.json","/owned/input.json.plans.json"),
     ("/owned/Main.plan.json","/owned/Main.plan.json.plans.json")]]
  where
    defaults = parsed [source]
    before = parsed ["--native-plan-pair",source]
    after = parsed [source,"--native-plan-pair"]
    options = ["-O0","-v0","--timings","-dstg-lint","-dcore-lint","-dstg-lint","-dcmm-lint",
      "--home","/owned/install","--schema","/bound/schema","--supervisor","/bound/supervisor",
      "--sha256sum","/bound/sha256sum","--timeout","17","--cpu","9",
      "--max-jstg-bytes","8192","-o","/owned/output/result",source,"-O2"]
    old = parsed options
    configured = parsed ("--native-plan-pair":options)

main :: IO ()
main = do
  hSetBuffering stdout LineBuffering
  -- A public-library prune refusal must happen before discovery, filesystem
  -- staging, announcement or any child, even with unbound test resources.
  blocked <- runSourceToJarPairAnnouncedTimed noTiming
    (\_ -> error "prune refusal announced a child stage") AutoTools
    ((request (parsed [source])) {jrPrune=True})
  let allChecks = checks ++ [("library prune refuses before children",case blocked of
        Left (JarUsage why) -> "incompatible with --prune" `isInfixOf` why
        _ -> False)]
  mapM_ (\(name,ok) -> putStrLn ((if ok then "PASS " else "FAIL ") ++ name)) allChecks
  if all snd allChecks
    then putStrLn ("NativeCliPlanPairCheck: " ++ show (length allChecks) ++ " checks passed")
    else exitFailure
