-- SPDX-License-Identifier: Apache-2.0
-- Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
-- | Actual native CLI --save-main-jstg parser and diagnostic-export
-- refusal controls. Compile with JarMain.hs, the existing
-- native-jar-build import/package closure and
-- -main-is NativeCliSaveJstgCheck in separate owned output dirs.
-- No compiler/frontend/JVM is launched and no filesystem object is
-- created or mutated: the export legs exercise only refusal paths
-- (absent option, relative directory, preexisting root, missing
-- provider). Successful export runs only under a leased admission;
-- compilation/execution is UNRUN here.
module NativeCliSaveJstgCheck (main) where

import Control.Monad (forM_, unless)
import Data.List (isInfixOf)
import qualified Data.ByteString as BS
import Jstg.Json (JVal (..))
import qualified Main as Cli
import SourceToJar (JarFailure (..), JarRequest (..), exportMainJstg)
import System.IO (BufferMode (LineBuffering), hSetBuffering, stdout)

type Control = (String, Bool)

source :: String
source = "/owned/source/SaveMainJstgProbe.hs"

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
  , jrCaps = Cli.jarCaps
  , jrSource = Cli.coSource opts
  , jrOutput = "/owned/output/program.jar"
  , jrOpt = Cli.coOpt opts
  , jrFrontendChecks = Cli.coFrontendChecks opts
  , jrPrune = Cli.coPrune opts
  , jrSaveMainJstg = Cli.coSaveMainJstg opts
  }

parserControls :: IO [Control]
parserControls = do
  defaults <- parsed [source]
  flagged <- parsed ["--save-main-jstg", "/owned/export", source]
  after <- parsed [source, "--save-main-jstg", "/owned/export"]
  repeated <- parsed ["--save-main-jstg", "/owned/first", "--save-main-jstg", "/owned/second", source]
  pruned <- parsed ["--prune", source]
  return
    [ ("absent-option-preserves-nothing", Cli.coSaveMainJstg defaults == Nothing)
    , ("flag-before-and-after-source-agree", Cli.coSaveMainJstg flagged == Cli.coSaveMainJstg after)
    , ("flag-carries-absolute-directory", Cli.coSaveMainJstg flagged == Just "/owned/export")
    , ("flag-repeat-last-wins", Cli.coSaveMainJstg repeated == Just "/owned/second")
    , ("missing-value-refused", refused ["--save-main-jstg"])
    , ("prune-combination-refused", refused ["--prune", "--save-main-jstg", "/owned/export", source])
    , ("prune-alone-still-parses", not (refused ["--prune", source]) && Cli.coSaveMainJstg pruned == Nothing)
    , ("other-options-preserved", flagged {Cli.coSaveMainJstg = Nothing} == defaults)
    , ("usage-names-flag", "--save-main-jstg DIR" `isInfixOf` Cli.usage "probe")
    , ("help-states-default-off", "default-off" `isInfixOf` Cli.usage "probe")
    , ("request-threads-option", jrSaveMainJstg (request flagged) == Just "/owned/export")
    , ("request-default-is-absent", jrSaveMainJstg (request defaults) == Nothing)
    ]

exportControls :: IO [Control]
exportControls = do
  defaults <- parsed [source]
  flagged <- parsed ["--save-main-jstg", "/owned/export", source]
  let base = request defaults
      asked = request flagged
      doc = BS.pack [1, 2, 3]
  absent <- exportMainJstg base "/owned/jstg/Main.jstg.json" doc "/owned/stage/out.jar" "src"
  relative <- exportMainJstg (asked {jrSaveMainJstg = Just "relative/dir"}) "/owned/jstg/Main.jstg.json" doc "/owned/stage/out.jar" "src"
  let stubbed = asked {jrDigestProvider = Just (\_ -> return (Right "stub"))}
  preexisting <- exportMainJstg (stubbed {jrSaveMainJstg = Just "/"}) "/owned/jstg/Main.jstg.json" doc "/owned/stage/out.jar" "src"
  noprovider <- exportMainJstg (asked {jrSaveMainJstg = Just "/definitely/absent/owned-export"}) "/owned/jstg/Main.jstg.json" doc "/owned/stage/out.jar" "src"
  return
    [ ("absent-option-is-noop-success", absent == Right ())
    , ("relative-directory-refused-before-io", case relative of
        Left (JarUsage _) -> True
        _ -> False)
    , ("preexisting-root-refused-without-overwrite", case preexisting of
        -- / always exists, so exclusive creation fails on every host
        -- with no mutation; the stub provider is never reached.
        Left (JarStage _) -> True
        _ -> False)
    , ("missing-provider-refused-before-touch", case noprovider of
        Left (JarUsage _) -> True
        _ -> False)
    ]

main :: IO ()
main = do
  hSetBuffering stdout LineBuffering
  parser <- parserControls
  exported <- exportControls
  forM_ (parser ++ exported) $ \(name, ok) ->
    putStrLn ((if ok then "PASS " else "FAIL ") ++ name)
  unless (all snd (parser ++ exported)) (ioError (userError "save-jstg controls failed"))
