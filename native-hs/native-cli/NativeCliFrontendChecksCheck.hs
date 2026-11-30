-- SPDX-License-Identifier: Apache-2.0
-- Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
-- | Actual CLI parser and frontend-request controls, with no tool execution.
-- Compile with JarMain.hs and the existing native-jar-build strict closure,
-- -main-is NativeCliFrontendChecksCheck, and separate owned output dirs.
-- Compiled controls are UNRUN until admitted. The old CLI refusal is a
-- regression to execute later, not an observed failing-first result.
module NativeCliFrontendChecksCheck (main) where

import Control.Monad (forM_, unless)
import Data.List (isInfixOf, permutations)
import InstalledResources (InstalledLayout (..))
import Jstg.Json (JVal (..))
import qualified Main as Cli
import Pipeline (PipelineRequest (..))
import ProcAdapter (SupervisedRequest (..))
import SourceToJar (BootJavaValidation (..), FrontendCheck (..), JarRequest (..), pipelineRequest)
import SupervisedCapture (CaptureCaps (..))
import System.FilePath (takeDirectory)
import System.IO (BufferMode (LineBuffering), hSetBuffering, stdout)

type Control = (String, Bool)

source :: String
source = "/owned/source/Main.hs"

checks :: [(String, FrontendCheck)]
checks = [("-dcore-lint", CoreLint), ("-dstg-lint", StgLint), ("-dcmm-lint", CmmLint)]

parsed :: [String] -> IO Cli.JarCliOpts
parsed = either (ioError . userError) pure . Cli.parseArgs

refused :: [String] -> Bool
refused args = case Cli.parseArgs args of
  Left _ -> True
  Right _ -> False

request :: Cli.JarCliOpts -> JarRequest
request opts = JarRequest
  { jrHome = Just "/owned/install"
  , jrDigestProvider = Nothing
  , jrSchema = JStr "bound-schema-placeholder"
  , jrMaxJstgBytes = Cli.coMaxJstgBytes opts
  , jrSupervisor = "/bound/supervisor"
  , jrTimeoutSecs = Cli.coTimeoutSecs opts
  , jrCpuSecs = Cli.coCpuSecs opts
  , jrCaps = CaptureCaps 1048576 1048576 1048576 1048576
  , jrSource = Cli.coSource opts
  , jrSourceDisplay = Cli.coSource opts
  , jrDriverCwd = takeDirectory (Cli.coSource opts)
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

layout :: InstalledLayout
layout = InstalledLayout
  { installHome = "/owned/install"
  , frontendExe = "/bound/frontend"
  , compilerJar = "/bound/compiler.jar"
  , rtsJar = "/bound/rts.jar"
  , bcprovJar = "/bound/provider.jar"
  , validatorJar = "/bound/validator.jar"
  , rtsClasses = "/bound/rts"
  , nativeDir = "/bound/native"
  , licensesDir = "/bound/licenses"
  , validatorSchema = "/bound/schema"
  , bootlibIndex = "/bound/index"
  , jdkRecord = "/bound/jdk-record"
  , frontendToolsRecord = "/bound/tools-record"
  , toolRuntimeRootsRecord = "/bound/tool-runtime-read-roots.txt"
  , toolRuntimeSeedsRecord = "/bound/tool-runtime-read-seeds.txt"
  , frontendProducerSeedsRecord = "/bound/frontend-producer-seeds.txt"
  }

pipeline :: JarRequest -> PipelineRequest
pipeline req = pipelineRequest req layout "/owned/jstg" "/owned/ghc" "/owned/jstg/Main.jstg.json"

arguments :: JarRequest -> [String]
arguments = srToolArgs . plFrontend . pipeline

expectedArgs :: String -> [String] -> [String]
expectedArgs opt flags = ["--jstg-out", "/owned/jstg", opt] ++ flags
  ++ ["-no-link", "-no-user-package-db", "-package-env", "-", "-outputdir", "/owned/ghc", "-i/owned/source", source]

-- | Package-stack hermeticity: the exact fixed pair appears once, and
-- no other package-db/env/path flag can reach the frontend through this
-- builder (the CLI takes no package passthrough).
packageStackGuard :: [String] -> Bool
packageStackGuard args =
  length (filter (== "-no-user-package-db") args) == 1
  && length (filter (== "-package-env") args) == 1
  && length (filter (== ("-package-env", "-")) (zip args (drop 1 args))) == 1
  && not (any isForeignPackageFlag args)
  where
    isForeignPackageFlag a = a /= "-no-user-package-db" && a /= "-package-env" && a /= "-"
      && ("package-db" `isInfixOf` a || "package-env" `isInfixOf` a || "package-path" `isInfixOf` a)

parserControls :: IO [Control]
parserControls = do
  defaults <- parsed [source]
  let existing = ["-v0", "--timings", "--prune", "-O0", "-o", "/owned/output/result",
                  "--home", "/bound/home", "--schema", "/bound/schema", "--supervisor", "/bound/supervisor",
                  "--sha256sum", "/bound/sha256sum", "--timeout", "17", "--cpu", "9",
                  "--max-jstg-bytes", "8192", source]
  before <- parsed (map fst checks ++ existing)
  original <- parsed existing
  after <- parsed (existing ++ map fst checks)
  repeated <- parsed ["-dstg-lint", source, "-dcore-lint", "-dstg-lint", "-dcmm-lint", "-dcore-lint"]
  singles <- mapM (\(flag, kind) -> do
    opts <- parsed [source, flag]
    pure ("single-exact-flag-" ++ flag, Cli.coFrontendChecks opts == [kind])) checks
  orders <- mapM (\ordered -> do
    opts <- parsed (map fst ordered ++ [source])
    pure ("parser-order-" ++ show (map fst ordered), Cli.coFrontendChecks opts == map snd ordered)) (permutations checks)
  forwarded <- mapM (\flag -> do
    opts <- parsed [source, flag]
    req <- pure (request opts)
    pure ( ("forwarded-" ++ flag
           , Cli.coGhcArgs opts == [flag]
             && arguments req == expectedArgs "-O1" [flag]))) ["-dlint", "-fno-code", "-fno-dump-with-ways"]
  odirOpts <- parsed [source, "-odir", "/outside"]
  pure $
    [ ("default-empty", null (Cli.coFrontendChecks defaults))
    , ("flags-anywhere", before == after)
    , ("all-existing-fields-preserved", before {Cli.coFrontendChecks = []} == original)
    , ("repeats-preserved", Cli.coFrontendChecks repeated == [StgLint, CoreLint, StgLint, CmmLint, CoreLint])
    , ("boot-java-absent-by-default", Cli.bootJavaOf defaults == Right Nothing)
    ] ++ singles ++ orders ++ bootJavaControls ++
    [("unsupported-" ++ show args, refused args) | args <-
      [["-dcore-lint"], ["-dcore-lint=1", source], ["-dstg-lint=0", source], ["-dcmm-lint=1", source],
       ["-dcore-lints", source], ["-dno-core-lint", source],
       ["--ghc-arg", "-dcore-lint", source], ["--jstg-only", source],
       ["-dcmm-lint", "1", source], ["-odir"],
       ["-dcore-lint", "-O3", source], ["-dstg-lint", source, "Other.hs"]]]
    ++ forwarded
    ++ [ ("odir-accepted-with-value", Cli.coOdir odirOpts == Just "/outside")
       , ("odir-not-forwarded-to-frontend",
           arguments (request odirOpts) == expectedArgs "-O1" [])
       ]

-- | Boot-Java CLI legs: all-or-nothing binding, positive deadline,
-- and exact bound facts through the shared constructor.
bootJavaControls :: [Control]
bootJavaControls =
  [ ("boot-java-partial-refused", refused [source, "--boot-java-deadline-ms", "60000"])
  , ("boot-java-zero-deadline-refused",
      refused [source, "--boot-java-deadline-ms", "0", "--boot-java-heap", "512m", "--boot-java-path", "/p"])
  , ("boot-java-empty-heap-refused",
      refused [source, "--boot-java-deadline-ms", "60000", "--boot-java-heap", "", "--boot-java-path", "/p"])
  , ("boot-java-full-trio-binds-exact",
      case Cli.parseArgs [source, "--boot-java-deadline-ms", "60000", "--boot-java-heap", "512m", "--boot-java-path", "/p"] of
        Left _ -> False
        Right opts -> Cli.bootJavaOf opts == Right (Just (BootJavaValidation 60000 "512m" "/p")))
  ]

argvControls :: IO [Control]
argvControls = do
  defaults <- request <$> parsed [source]
  orderedControls <- mapM (\ordered -> do
    req <- request <$> parsed (map fst ordered ++ [source])
    pure ("actual-argv-order-" ++ show (map fst ordered), arguments req == expectedArgs "-O1" (map fst ordered))) (permutations checks)
  repeated <- request <$> parsed ["-dstg-lint", "-dcore-lint", "-dstg-lint", source]
  let allFlags = map fst checks
  configured <- request <$> parsed (["-O0", "--timeout", "17", "--cpu", "9", "--max-jstg-bytes", "8192"] ++ allFlags ++ [source])
  pruned <- request <$> parsed (["--prune"] ++ allFlags ++ [source])
  let actual = pipeline configured
      child = plFrontend actual
  pure $
    [ ("old-default-argv-byte-exact", arguments defaults == expectedArgs "-O1" [])
    , ("actual-argv-repeats", arguments repeated == expectedArgs "-O1" ["-dstg-lint", "-dcore-lint", "-dstg-lint"])
    , ("actual-argv-opt-before-checks", arguments configured == expectedArgs "-O0" allFlags)
    , ("auto-prune-share-frontend-argv", arguments pruned == arguments (pruned {jrPrune = False}))
    , ("bound-tool-and-supervisor", srTool child == "/bound/frontend" && srSupervisor child == "/bound/supervisor")
    , ("cpu-wall-adapter-caps-preserved", srTimeoutSecs child == 17 && srCpuSecs child == 9 && srAdapterSecs child == 17)
    , ("stream-caps-preserved", plCaps actual == CaptureCaps 1048576 1048576 1048576 1048576)
    , ("schema-and-input-limit-preserved", plSchema actual == jrSchema configured && plMaxJstgBytes actual == 8192)
    , ("owned-publication-preserved", plJstgOut actual == "/owned/jstg/Main.jstg.json" && plPublish actual == plJstgOut actual)
    , ("user-package-db-ignored-default", packageStackGuard (arguments defaults))
    , ("user-package-db-ignored-repeats", packageStackGuard (arguments repeated))
    , ("user-package-db-ignored-configured", packageStackGuard (arguments configured))
    , ("package-env-pair-required", not (packageStackGuard ["-no-link", "-no-user-package-db", "-outputdir", "/o", "-i/s", "S.hs"]))
    , ("foreign-package-db-refused", not (packageStackGuard (expectedArgs "-O1" [] ++ ["-package-db", "/x"])))
    , ("foreign-package-env-value-refused", not (packageStackGuard (expectedArgs "-O1" [] ++ ["-package-env", "/other.env"])))
    , ("attached-package-env-refused", not (packageStackGuard ["-no-link", "-no-user-package-db", "-package-env=-", "-outputdir", "/o", "-i/s", "S.hs"]))
    ] ++ orderedControls

main :: IO ()
main = do
  hSetBuffering stdout LineBuffering
  controls <- (++) <$> parserControls <*> argvControls
  forM_ controls $ \(label, ok) -> do
    unless ok (ioError (userError ("FAIL: " ++ label)))
    putStrLn ("PASS: " ++ label)
  putStrLn ("native CLI frontend checks: " ++ show (length controls) ++ " controls passed")
