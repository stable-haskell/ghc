-- SPDX-License-Identifier: Apache-2.0
-- Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
module Main (main) where

import BootValidatorSandbox (validatorReadOnlyPolicy, wrapValidatorArgv)
import System.Exit (exitFailure)

check :: String -> Bool -> IO Bool
check label ok = do
  putStrLn ((if ok then "PASS " else "FAIL ") ++ label)
  return ok

main :: IO ()
main = do
  let profile = "/tmp/validator profile/read-only.sb"
      tool = ["/nix/store/java/bin/java", "-cp", "/bound/class path", "ValidatorCli"]
      expected = ["/usr/bin/sandbox-exec", "-f", profile] ++ tool
      fixedPolicy = unlines
        [ "(version 1)"
        , "(allow default)"
        , "(deny network*)"
        , "(deny file-write*)"
        ]
      results =
        [ ("fixed read-only policy", validatorReadOnlyPolicy == fixedPolicy)
        , ("absolute argv is prefixed without rewriting", wrapValidatorArgv profile tool == Right expected)
        , ("empty profile rejected", isLeft (wrapValidatorArgv "" tool))
        , ("relative profile rejected", isLeft (wrapValidatorArgv "profile.sb" tool))
        , ("noncanonical profile rejected", isLeft (wrapValidatorArgv "/tmp/a/../profile.sb" tool))
        , ("dot component rejected", isLeft (wrapValidatorArgv "/tmp/./profile.sb" tool))
        , ("repeated separator rejected", isLeft (wrapValidatorArgv "/tmp//profile.sb" tool))
        , ( "dotdot substring accepted"
          , wrapValidatorArgv "/tmp/a..b/profile.sb" tool
              == Right (["/usr/bin/sandbox-exec", "-f", "/tmp/a..b/profile.sb"] ++ tool)
          )
        , ("NUL profile rejected", isLeft (wrapValidatorArgv "/tmp/bad\0profile.sb" tool))
        , ("oversized profile rejected", isLeft (wrapValidatorArgv ("/" ++ replicate 4096 'x') tool))
        , ("missing tool argv rejected", isLeft (wrapValidatorArgv profile []))
        , ("relative executable rejected", isLeft (wrapValidatorArgv profile ("java" : drop 1 tool)))
        , ("NUL tool argument rejected", isLeft (wrapValidatorArgv profile ["/bin/java", "bad\0arg"]))
        , ("oversized tool argument rejected", isLeft (wrapValidatorArgv profile ["/bin/java", replicate 4097 'x']))
        ]
  outcomes <- mapM (uncurry check) results
  if and outcomes
    then putStrLn ("BootValidatorSandboxCheck: " ++ show (length outcomes) ++ " checks passed")
    else exitFailure
  where
    isLeft (Left _) = True
    isLeft (Right _) = False
