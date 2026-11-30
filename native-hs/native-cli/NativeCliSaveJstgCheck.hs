-- SPDX-License-Identifier: Apache-2.0
-- Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
-- | Actual native CLI --save-main-jstg parser and diagnostic-export
-- controls. Compile with JarMain.hs, the existing
-- native-jar-build import/package closure and
-- -main-is NativeCliSaveJstgCheck in separate owned output dirs.
-- No compiler/frontend/JVM is launched. Refusal legs create or
-- mutate nothing. Positive legs take exactly one argv entry: an
-- already-existing owned fixture directory; they exclusively create
-- one case subdirectory inside it, remove it on completion (pass or
-- fail), and never touch anything else. Compilation/execution of
-- the product is UNRUN here.
-- Finish-path atomicity (export refusal preserves prior output AND a
-- later publication failure still surfaces) is a source-ordering
-- property of finishOrdinaryAuto, explicitly UNQUALIFIED by these
-- controls: the export-failure-preserves-prior-jar leg covers the
-- first half only. The second half needs admitted execution.
module NativeCliSaveJstgCheck (main) where

import Control.Exception (bracket, try)
import Control.Monad (forM_, unless)
import Data.List (isInfixOf)
import qualified Data.ByteString as BS
import qualified Data.ByteString.Char8 as BSC
import InstalledResources (DigestProvider)
import Jstg.Json (JVal (..))
import qualified Main as Cli
import SourceToJar (JarFailure (..), JarRequest (..), exportMainJstg)
import System.Directory (createDirectory, doesDirectoryExist, removeDirectoryRecursive)
import System.Environment (getArgs)
import System.FilePath (takeDirectory)
import System.IO (BufferMode (LineBuffering), hSetBuffering, stdout)
import System.IO.Error (isDoesNotExistError)
import System.Posix.Files (createSymbolicLink)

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
  , jrTimeoutSecs = Cli.coTimeoutSecs opts
  , jrCpuSecs = Cli.coCpuSecs opts
  , jrCaps = Cli.jarCaps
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
  , jrSupervisor = "/bound/supervisor"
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
    , ("compile-only-combination-refused", refused ["-c", source, "--save-main-jstg", "/owned/export"])
    , ("make-no-output-combination-refused", refused ["--make", source, "--save-main-jstg", "/owned/export"])
    , ("prune-alone-still-parses", not (refused ["--prune", source]) && Cli.coSaveMainJstg pruned == Nothing)
    , ("other-options-preserved", flagged {Cli.coSaveMainJstg = Nothing} == defaults)
    , ("usage-names-flag", "--save-main-jstg DIR" `isInfixOf` Cli.usage "probe")
    , ("help-states-default-off", "default-off" `isInfixOf` Cli.usage "probe")
    , ("request-threads-option", jrSaveMainJstg (request flagged) == Just "/owned/export")
    , ("request-default-is-absent", jrSaveMainJstg (request defaults) == Nothing)
    ]

stubProvider :: DigestProvider
stubProvider _ = return (Right (replicate 64 'a'))

-- Refusal legs: no filesystem object is created or mutated.
refusalControls :: IO [Control]
refusalControls = do
  defaults <- parsed [source]
  flagged <- parsed ["--save-main-jstg", "/owned/export", source]
  let base = request defaults
      asked = request flagged
      doc = BS.pack [1, 2, 3]
  absent <- exportMainJstg base "/owned/jstg/Main.jstg.json" doc "/owned/stage/out.jar" "src"
  relative <- exportMainJstg (asked {jrSaveMainJstg = Just "relative/dir"}) "/owned/jstg/Main.jstg.json" doc "/owned/stage/out.jar" "src"
  preexisting <- exportMainJstg (asked {jrDigestProvider = Just stubProvider, jrSaveMainJstg = Just "/"}) "/owned/jstg/Main.jstg.json" doc "/owned/stage/out.jar" "src"
  noprovider <- exportMainJstg (asked {jrSaveMainJstg = Just "/definitely/absent/owned-export"}) "/owned/jstg/Main.jstg.json" doc "/owned/stage/out.jar" "src"
  return
    [ ("absent-option-is-noop-success", absent == Right ())
    , ("relative-directory-refused-before-io", case relative of
        Left (JarUsage _) -> True
        _ -> False)
    , ("foreign-owned-root-parent-refused-before-io", case preexisting of
        -- / is owned by root, so under required nonroot execution the
        -- caller-ownership check refuses before any filesystem touch.
        Left (JarUsage _) -> True
        _ -> False)
    , ("absent-parent-refused-before-provider-check", case noprovider of
        -- The parent is missing, so this leg proves refusal precedence
        -- only; the true missing-provider leg with a valid owned
        -- parent lives in the positive controls below.
        Left (JarUsage _) -> True
        _ -> False)
    ]

-- Positive legs inside one exclusively created case directory. The
-- caller supplies an already-existing owned fixture root; only the
-- case subdirectory below is created and it is removed afterwards.
positiveControls :: FilePath -> IO [Control]
positiveControls owned = bracket
  (do
    fresh <- try (createDirectory (owned ++ "/save-jstge")) :: IO (Either IOError ())
    case fresh of
      Left err -> ioError err
      Right () -> return (owned ++ "/save-jstge"))
  removeDirectoryRecursive
  (\casedir -> do
    defaults <- parsed [source]
    let doc = BSC.pack "{\"module\":\"Main\"}"
        other = BSC.pack "{\"module\":\"Main\",\"extra\":true}"
        srcPre = replicate 64 '0'
        hexA = replicate 64 'a'
        jstgFile = casedir ++ "/Main.jstg.json"
        -- The assembled JAR lives in a modeled transient stage, exactly
        -- as the real callsite places it; exports must stay outside it.
        stagedir = casedir ++ "/stage"
        buildingJar = stagedir ++ "/out.jar"
        priorJar = casedir ++ "/prior.jar"
        expectedReceipt = BSC.pack ("{\"schema_version\":1,\"phase\":\"assembled\",\"source_sha256\":\"" ++ srcPre
          ++ "\",\"jstg_sha256\":\"" ++ hexA ++ "\",\"jar_sha256\":\"" ++ hexA ++ "\"}\n")
    BS.writeFile jstgFile doc
    createDirectory stagedir
    BS.writeFile buildingJar (BSC.pack "assembled-bytes")
    BS.writeFile priorJar (BSC.pack "prior-output-bytes")
    let asked = (request defaults) {jrDigestProvider = Just stubProvider}
        unprovided = (request defaults) {jrDigestProvider = Nothing}
    -- Missing provider with a valid owned canonical parent refuses
    -- before any write.
    realMissing <- exportMainJstg (unprovided {jrSaveMainJstg = Just (casedir ++ "/noprovider")}) jstgFile doc buildingJar srcPre
    realMissingBorn <- try (BS.readFile (casedir ++ "/noprovider/Main.jstg.json")) :: IO (Either IOError BS.ByteString)
    realMissingDirBorn <- doesDirectoryExist (casedir ++ "/noprovider")
    -- Export inside the modeled transient stage refuses (negative),
    -- as does the stage root itself (boundary); nothing is written.
    inStage <- exportMainJstg (asked {jrSaveMainJstg = Just (stagedir ++ "/inner")}) jstgFile doc buildingJar srcPre
    isStage <- exportMainJstg (asked {jrSaveMainJstg = Just stagedir}) jstgFile doc buildingJar srcPre
    inStageBorn <- try (BS.readFile (stagedir ++ "/inner/Main.jstg.json")) :: IO (Either IOError BS.ByteString)
    inStageDirBorn <- doesDirectoryExist (stagedir ++ "/inner")
    -- Successful exact export.
    good <- exportMainJstg (asked {jrSaveMainJstg = Just (casedir ++ "/export"), jrOutput = priorJar}) jstgFile doc buildingJar srcPre
    savedDoc <- try (BS.readFile (casedir ++ "/export/Main.jstg.json")) :: IO (Either IOError BS.ByteString)
    savedReceipt <- try (BS.readFile (casedir ++ "/export/receipt.json")) :: IO (Either IOError BS.ByteString)
    -- Changed document refuses before any payload write. The helper
    -- creates the empty changed/ directory first; that empty
    -- diagnostic directory is permitted, so only payload absence is
    -- asserted here.
    BS.writeFile jstgFile other
    changed <- exportMainJstg (asked {jrSaveMainJstg = Just (casedir ++ "/changed")}) jstgFile doc buildingJar srcPre
    changedMain <- try (BS.readFile (casedir ++ "/changed/Main.jstg.json")) :: IO (Either IOError BS.ByteString)
    changedReceipt <- try (BS.readFile (casedir ++ "/changed/receipt.json")) :: IO (Either IOError BS.ByteString)
    -- Preexisting file and directory targets refuse with JarStage and
    -- are never overwritten.
    BS.writeFile jstgFile doc
    let existsFile = casedir ++ "/exists-file"
        existsDir = casedir ++ "/exists-dir"
    BS.writeFile existsFile (BSC.pack "original-bytes")
    createDirectory existsDir
    preFile <- exportMainJstg (asked {jrSaveMainJstg = Just existsFile}) jstgFile doc buildingJar srcPre
    preDir <- exportMainJstg (asked {jrSaveMainJstg = Just existsDir}) jstgFile doc buildingJar srcPre
    preFileBytes <- try (BS.readFile existsFile) :: IO (Either IOError BS.ByteString)
    -- Export failure leaves the prior output byte-identical.
    BS.writeFile jstgFile other
    priorBefore <- BS.readFile priorJar
    _ <- exportMainJstg (asked {jrSaveMainJstg = Just (casedir ++ "/failed"), jrOutput = priorJar}) jstgFile doc buildingJar srcPre
    priorAfter <- BS.readFile priorJar
    -- Dangling symlink target refuses without overwrite.
    createSymbolicLink "/definitely/absent/dangling-target" (casedir ++ "/dangling")
    dangling <- exportMainJstg (asked {jrSaveMainJstg = Just (casedir ++ "/dangling")}) jstgFile doc buildingJar srcPre
    return
      [ ("missing-provider-refused-without-writes", case (realMissing, realMissingBorn) of
          (Left (JarUsage _), Left err) -> isDoesNotExistError err && not realMissingDirBorn
          _ -> False)
      , ("export-inside-stage-refused-without-writes", case (inStage, inStageBorn) of
          (Left (JarUsage _), Left err) -> isDoesNotExistError err && not inStageDirBorn
          _ -> False)
      , ("export-at-stage-root-refused", case isStage of
          Left (JarUsage _) -> True
          _ -> False)
      , ("successful-export-exact-doc-and-receipt", good == Right ()
          && savedDoc == Right doc
          && savedReceipt == Right expectedReceipt
          && not (BSC.pack "publish" `BS.isInfixOf` either (const BS.empty) id savedReceipt))
      , ("changed-doc-refuses-without-export", case changed of
          Left (JarJSTG _) -> True
          _ -> False)
      , ("changed-doc-writes-no-payload-files", case (changedMain, changedReceipt) of
          (Left m, Left r) -> isDoesNotExistError m && isDoesNotExistError r
          _ -> False)
      , ("preexisting-file-refused-without-overwrite", case preFile of
          Left (JarStage _) -> preFileBytes == Right (BSC.pack "original-bytes")
          _ -> False)
      , ("preexisting-dir-refused", case preDir of
          Left (JarStage _) -> True
          _ -> False)
      , ("export-failure-preserves-prior-jar", priorBefore == BSC.pack "prior-output-bytes"
          && priorAfter == priorBefore)
      , ("dangling-target-refuses-without-overwrite", case dangling of
          Left (JarStage _) -> True
          _ -> False)
      ])

main :: IO ()
main = do
  hSetBuffering stdout LineBuffering
  args <- getArgs
  owned <- case args of
    [dir] -> return dir
    _ -> ioError (userError "usage: native-cli-save-jstg-check OWNED_FIXTURE_DIR (must already be canonical: /private/tmp/... on macOS, since the export refuses non-canonical parents)")
  parser <- parserControls
  refusedLegs <- refusalControls
  positive <- positiveControls owned
  let controls = parser ++ refusedLegs ++ positive
  forM_ controls $ \(name, ok) ->
    putStrLn ((if ok then "PASS " else "FAIL ") ++ name)
  unless (all snd controls) (ioError (userError "save-jstg controls failed"))
