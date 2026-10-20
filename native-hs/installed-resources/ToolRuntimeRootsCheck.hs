-- SPDX-License-Identifier: Apache-2.0
-- | Standalone, pure unit checks for parseToolRuntimeRoots.
-- Compile with provisioned GHC 9.14 (DO NOT RUN GHC here; source only):
-- ghc -Wall -Werror -hide-all-packages -package base -package filepath
--     -inative-hs/installed-resources -outputdir OWNED_DIR
--     native-hs/installed-resources/ToolRuntimeRootsCheck.hs -o OWNED_DIR/check
-- No processes, no network, no filesystem access.
module Main (main) where

import Control.Exception (throwIO)
import InstalledResources

check :: String -> Bool -> IO ()
check label ok = if ok then putStrLn ("PASS " ++ label)
  else throwIO (userError ("FAIL " ++ label))

expectCode :: String -> RefusalCode -> Either ResourceRefusal a -> IO ()
expectCode label code result = check label $ case result of
  Left refusal -> refusalCode refusal == code && refusalExitCode refusal == 2
  Right _ -> False

rootA, rootB :: String
rootA = "/nix/store/0y55d4qc8fmdhhmn3c890m0zbakspyrcj-coreutils-9.11"
rootB = "/nix/store/xm36788bm9i0s7fd2x24ny6r215mf59p-gmp-with-cxx-6.3.0"

main :: IO ()
main = do
  check "valid multi-root exact list"
    (parseToolRuntimeRoots "roots" (rootA ++ "\n" ++ rootB ++ "\n") == Right [rootA, rootB])
  expectCode "empty refuses" MalformedResource (parseToolRuntimeRoots "roots" "")
  expectCode "4097 lines refuse" MalformedResource (parseToolRuntimeRoots "roots"
    (unlines (replicate 4097 "/nix/store/0y55d4qc8fmdhhmn3c890m0zbakspyrcj-name")))
  expectCode "513-char line refuses" MalformedResource
    (parseToolRuntimeRoots "roots" ("/nix/store/" ++ replicate 502 'a' ++ "\n"))
  expectCode "relative refuses" MalformedResource
    (parseToolRuntimeRoots "roots" "nix/store/0y55d4qc8fmdhhmn3c890m0zbakspyrcj-name\n")
  expectCode "dot-dot refuses" MalformedResource
    (parseToolRuntimeRoots "roots" "/nix/store/name/../other\n")
  expectCode "/etc/passwd refuses" MalformedResource
    (parseToolRuntimeRoots "roots" "/etc/passwd\n")
  expectCode "NUL refuses" InvalidResourcePath
    (parseToolRuntimeRoots "roots" "/nix/store/bad\0name\n")
  expectCode "bad store chars refuse" MalformedResource
    (parseToolRuntimeRoots "roots" "/nix/store/bad!name\n")
  putStrLn "PASS tool-runtime-roots checks"
