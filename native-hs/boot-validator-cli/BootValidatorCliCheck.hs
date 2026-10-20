-- SPDX-License-Identifier: Apache-2.0
-- Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
-- | Focused validator-CLI contract controls. String models are transcribed
-- from the pinned CLI sources, NOT captured process output or native/JVM
-- oracles. Contract bytes, jar binding and actual target execution remain
-- caller prerequisites. Fresh execution shape/native/JAR is UNRUN.
--
-- Strict pinned GHC -Wall -Werror, base only, with -i boot-validator-cli.
-- Use the existing bounded resource/sandbox runner.
module Main (main) where

import BootValidatorCli (CliContract (..), DocVerdict (..), ExitMeaning (..), aggregateResults, buildArgv, interpretExit, parseResultLine, parseVersionLine, pinnedContract)
import BootValidatorLaunch (LaunchSpec (..), buildLaunchArgv, validateLaunchSpec, validatorMainClass)
import System.Exit (exitFailure)
import System.IO (hPutStrLn, stderr)

contract :: CliContract
contract = pinnedContract "java" 60000

-- | Independent transcription of the pinned --version line (see header).
versionLine :: String
versionLine = "ghcjvm-validator-cli 1.0.0 contract schema=jstg-v2.schema.json@28acda00391db9e195c5201fa640b32a423f1b4690c31374768de2cac6cffb11 engine=ghcjvm.validator/1.0.0"

check :: String -> Bool -> IO Bool
check label ok = do
  hPutStrLn stderr ((if ok then "PASS " else "FAIL ") ++ label)
  return ok

main :: IO ()
main = do
  results <- sequence
    [ check "pinned contract carries exact engine/schema" $
        cliEngine contract == "ghcjvm.validator"
          && cliEngineVersion contract == "1.0.0"
          && cliSchemaId contract == "jstg-v2.schema.json"
          && length (cliSchemaSha256 contract) == 64
    , check "argv gates relative documents" $
        buildArgv contract ["relative/doc.json"] == Left "document paths must be absolute"
    , check "argv gates empty document list" $
        buildArgv contract [] == Left "at least one document is required"
    , check "argv gates nonpositive deadline" $
        buildArgv (pinnedContract "java" 0) ["/a.json"] == Left "deadline must be at least 1ms"
    , check "argv keeps exact order" $
        buildArgv contract ["/b.json", "/a.json"]
          == Right ["java", "--deadline-ms", "60000", "/b.json", "/a.json"]
    , check "version line pins contract" $
        parseVersionLine contract versionLine == Right ()
    , check "version line refuses one mutated sha hex" $
        parseVersionLine contract (take 63 versionLine ++ "3" ++ drop 64 versionLine) /= Right ()
    , check "version line refuses wrong shape" $
        parseVersionLine contract "ghcjvm-validator-cli 1.0.0" /= Right ()
    , check "valid line parses" $
        parseResultLine "VALID\t/a.json" == Right (DocValid "/a.json")
    , check "refused line parses with rule" $
        parseResultLine "REFUSED\t/a.json\tV1.1\t#\tdepth"
          == Right (DocRefused "/a.json" "V1.1" "#" "depth")
    , check "escapes decode" $
        parseResultLine "VALID\t/a\\tb.json" == Right (DocValid "/a\tb.json")
    , check "blank line refuses" $
        parseResultLine "" /= Right (DocValid "")
    , check "wrong verdict word refuses" $
        parseResultLine "OK\t/a.json" /= Right (DocValid "/a.json")
    , check "raw tab inside field refuses" $
        parseResultLine "VALID\t/a.json\textra" /= Right (DocValid "/a.json")
    , check "exit 0 all valid" $
        interpretExit 0 [DocValid "/a.json", DocValid "/b.json"] == ExitAllValid
    , check "exit 0 empty is no evidence" $
        interpretExit 0 [] == ExitNoEvidence "exit 0 with no output lines"
    , check "exit 1 refusal" $
        interpretExit 1 [DocRefused "/a.json" "V1.1" "#" "depth"] == ExitRefused
    , check "exit 1 timeout is distinct" $
        interpretExit 1 [DocRefused "/a.json" "TIMEOUT" "#" "t"] == ExitTimeout
    , check "exit 1 empty is no evidence" $
        interpretExit 1 [] == ExitNoEvidence "exit 1 with no refusal row"
    , check "exit 1 all valid is no evidence" $
        interpretExit 1 [DocValid "/a.json"] == ExitNoEvidence "exit 1 with no refusal row"
    , check "exit 2 is usage" $
        interpretExit 2 [] == ExitUsage "validator CLI usage error"
    , check "newline escape decodes" $
        parseResultLine "VALID\t/a\\nb.json" == Right (DocValid "/a\nb.json")
    , check "carriage return escape decodes" $
        parseResultLine "VALID\t/a\\rb.json" == Right (DocValid "/a\rb.json")
    , check "backslash escape decodes" $
        parseResultLine "VALID\t/a\\\\b.json" == Right (DocValid "/a\\b.json")
    , check "bad escape refuses" $
        parseResultLine "VALID\t/a\\qb.json" /= Right (DocValid "/a\\qb.json")
    , check "raw newline inside field refuses" $
        parseResultLine "VALID\t/a\nb.json" /= Right (DocValid "/a\nb.json")
    , check "aggregator accepts exact ordered coverage" $
        aggregateResults 0 ["/a.json", "/b.json"] [DocValid "/a.json", DocValid "/b.json"]
          == Right ExitAllValid
    , check "aggregator refuses missing row" $
        aggregateResults 0 ["/a.json", "/b.json"] [DocValid "/a.json"]
          == Left "validator rows do not cover the requested paths one-to-one in order"
    , check "aggregator refuses duplicate row" $
        aggregateResults 0 ["/a.json"] [DocValid "/a.json", DocValid "/a.json"]
          == Left "validator rows do not cover the requested paths one-to-one in order"
    , check "aggregator refuses reordered rows" $
        aggregateResults 0 ["/a.json", "/b.json"] [DocValid "/b.json", DocValid "/a.json"]
          == Left "validator rows do not cover the requested paths one-to-one in order"
    , check "aggregator refuses unexpected path" $
        aggregateResults 0 ["/a.json"] [DocValid "/c.json"]
          == Left "validator rows do not cover the requested paths one-to-one in order"
    , check "launch assembles exact runnable argv" $
        buildLaunchArgv (LaunchSpec "/jdk/bin/java" "1g" ["/cli/classes", "/validator/classes"]) contract ["/b.json", "/a.json"]
          == Right ["/jdk/bin/java", "-Xmx1g", "-cp", "/cli/classes:/validator/classes", validatorMainClass,
            "--deadline-ms", "60000", "/b.json", "/a.json"]
    , check "launch pins the driver main class" $
        validatorMainClass == "ghcjvm.compiler.driver.ValidatorCli"
    , check "launch gates empty classpath" $
        buildLaunchArgv (LaunchSpec "/jdk/bin/java" "1g" []) contract ["/a.json"]
          == Left "at least one classpath entry is required"
    , check "launch gates empty heap" $
        buildLaunchArgv (LaunchSpec "/jdk/bin/java" [] ["/cli/classes"]) contract ["/a.json"]
          == Left "max heap must be nonempty"
    , check "launch shares contract admission" $
        buildLaunchArgv (LaunchSpec "/jdk/bin/java" "1g" ["/cli/classes"]) contract ["relative.json"]
          == Left "document paths must be absolute"
    , check "launch preflight accepts bound entries" $
        validateLaunchSpec (LaunchSpec "/jdk/bin/java" "1g" ["/cli/classes"]) == Right ()
    , check "launch preflight gates empty java" $
        validateLaunchSpec (LaunchSpec "" "1g" ["/cli/classes"]) /= Right ()
    , check "launch preflight gates empty heap" $
        validateLaunchSpec (LaunchSpec "/jdk/bin/java" "" ["/cli/classes"]) /= Right ()
    , check "launch preflight gates empty classpath" $
        validateLaunchSpec (LaunchSpec "/jdk/bin/java" "1g" []) /= Right ()
    ]
  if and results
    then hPutStrLn stderr ("BootValidatorCliCheck: " ++ show (length results) ++ " checks passed")
    else exitFailure
