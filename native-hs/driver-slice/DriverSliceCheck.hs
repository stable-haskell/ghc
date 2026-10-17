-- SPDX-License-Identifier: Apache-2.0
-- | Narrow bounded checks for the 'DriverSlice' pure slice (base only).
module Main (main) where

import DriverSlice
import System.Exit (exitFailure)

check :: String -> Bool -> IO ()
check name True = putStrLn ("PASS " ++ name)
check name False = do
  putStrLn ("FAIL " ++ name)
  exitFailure

isLeft :: Either a b -> Bool
isLeft (Left _) = True
isLeft _        = False

main :: IO ()
main = do
  check "help-long" (parseArgs ["--help"] == Right ShowHelp)
  check "help-short-wins-over-version" (parseArgs ["--version", "-h"] == Right ShowHelp)
  check "version" (parseArgs ["--version"] == Right ShowVersion)
  check "minimal-compile-defaults" (parseArgs ["Main.hs"] == Right (Compile
    (CompileRequest "Main.hs" "Main.jar" OptO1 1800 Nothing False False)))
  check "full-flags" (parseArgs
    ["-O0", "-o", "Out.jar", "--timeout", "60", "--home", "/hx", "--timings", "Main.hs"]
    == Right (Compile (CompileRequest "Main.hs" "Out.jar" OptO0 60 (Just "/hx") False True)))
  check "attached-and-equals-forms" (parseArgs
    ["-oOut.jar", "--timeout=30", "Main.hs"]
    == Right (Compile (CompileRequest "Main.hs" "Out.jar" OptO1 30 Nothing False False)))
  check "exclusive-opt-levels" (parseArgs ["-O0", "-O1", "Main.hs"] == Left MutuallyExclusiveOpt)
  check "missing-source" (parseArgs [] == Left MissingSource)
  check "too-many-sources" (parseArgs ["A.hs", "B.hs"] == Left (TooManySources ["A.hs", "B.hs"]))
  check "non-hs-source" (parseArgs ["Main.jar"] == Left (NonHsSource "Main.jar"))
  check "bad-timeout" (parseArgs ["--timeout", "soon", "Main.hs"] == Left (BadTimeout "soon"))
  check "missing-value" (parseArgs ["-o"] == Left (MissingOptionValue "-o"))
  check "unknown-option" (parseArgs ["--beam", "Main.hs"] == Left (UnknownOption "--beam"))
  check "double-dash" (parseArgs ["--", "-O1"] == Left (NonHsSource "-O1"))
  check "discovery-refuses-compile" $
    isLeft (discoverResources (Compile (CompileRequest "Main.hs" "Main.jar" OptO1 1800 Nothing False False)))
  check "discovery-spares-help" (discoverResources ShowHelp == Right Nothing)
  check "discovery-spares-version" (discoverResources ShowVersion == Right Nothing)
  check "exit-codes" (parseErrorExitCode (UnknownOption "x") == 2
    && refusalExitCode (ResourceDiscoveryUnimplemented "d") == 2)
  putStrLn "ALL CHECKS PASSED"
