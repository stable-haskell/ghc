-- SPDX-License-Identifier: Apache-2.0
-- | Standalone, pure unit checks for parseToolRuntimeRoots.
-- Build with: make native-tool-runtime-roots-check-build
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

hashA, hashB :: String
hashA = "0123456789abcdfghijklmnpqrsvwxyz"
hashB = "hijklmnpqrsvwxyz0123456789abcdfg"

rootA, rootB :: String
rootA = "/nix/store/" ++ hashA ++ "-coreutils-9.11"
rootB = "/nix/store/" ++ hashB ++ "-gmp-with-cxx-6.3.0"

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
  expectCode "blank line refuses" MalformedResource
    (parseToolRuntimeRoots "roots" (rootA ++ "\n\n"))
  expectCode "padded entry refuses" MalformedResource
    (parseToolRuntimeRoots "roots" (" " ++ rootA ++ "\n"))
  expectCode "trailing-space entry refuses" MalformedResource
    (parseToolRuntimeRoots "roots" (rootA ++ " \n"))
  expectCode "CR entry refuses" MalformedResource
    (parseToolRuntimeRoots "roots" (rootA ++ "\r\n"))
  expectCode "unicode-alnum entry refuses" MalformedResource
    (parseToolRuntimeRoots "roots" ("/nix/store/\xe9" ++ replicate 31 'a' ++ "-name\n"))
  expectCode "short-hash entry refuses" MalformedResource
    (parseToolRuntimeRoots "roots" "/nix/store/abc-name\n")
  expectCode "missing-dash entry refuses" MalformedResource
    (parseToolRuntimeRoots "roots" ("/nix/store/" ++ replicate 32 'a' ++ "name\n"))
  expectCode "duplicate entries refuse" MalformedResource
    (parseToolRuntimeRoots "roots" (rootA ++ "\n" ++ rootA ++ "\n"))
  check "covered seeds hold"
    (seedRootsCoveredBy [rootA] [rootA, rootB])
  check "missing seed fails coverage"
    (not (seedRootsCoveredBy [rootA, rootB] [rootA]))
  check "empty seeds are covered"
    (seedRootsCoveredBy [] [rootA])
  putStrLn "PASS tool-runtime-roots checks"
