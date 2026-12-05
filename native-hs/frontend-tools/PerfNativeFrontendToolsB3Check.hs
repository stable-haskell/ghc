-- SPDX-License-Identifier: Apache-2.0
{-# LANGUAGE OverloadedStrings #-}
-- | B3 performance-slice checker for @native-hs\/frontend-tools@.
--
-- Pins the byte-identical behavior of the Batch 135 linearization
-- (see Note [B3 Frontend Tools Perf] in FrontendProducer): exact
-- wrapper\/linker support executables and refusals (via the retained
-- 'FrontendWrapperSupportCheck' and 'FrontendLinkerSupportCheck'
-- control lists), exact producer records and refusals, exact
-- exec-chain shapes, FIPS SHA-256 vectors, cache-key stability and
-- ordering laws, and a naive hex oracle agreement. No IO beyond
-- stdout, no tools, no filesystem access.
--
-- Build: ghc --make -O1 -Wall -Werror -Wincomplete-patterns
--   -threaded -rtsopts -hide-all-packages
--   -package base -package bytestring -package filepath
--   -inative-hs/frontend-tools
--   native-hs/frontend-tools/PerfNativeFrontendToolsB3Check.hs
--   -o /tmp/perf-native-frontend-tools-b3-check
module Main (main) where

import qualified Data.ByteString as B
import FrontendExecBinding
  ( ChainStep (..)
  , assemblerName
  , chainStep
  , linkerMergeName
  , maxChainDepth
  )
import FrontendLinkerSupport (linkerSupportExecutables, linkerSupportFiles)
import FrontendLinkerSupportCheck (linkerSupportChecks)
import FrontendProducer (emitFrontendProducerSeeds)
import FrontendWrapperSupport
  ( supportPathBound
  , wrapperSupportExecutables
  , wrapperSupportFiles
  )
import FrontendWrapperSupportCheck (wrapperSupportChecks)
import HsCppCacheKey
  ( CppKeyEnv (..)
  , bytesToHex
  , cppCacheKey
  , sha256Hex
  )
import System.Exit (exitFailure)
import System.FilePath ((</>))

-- ---------------------------------------------------------------------------
-- Fixtures
-- ---------------------------------------------------------------------------

shaA :: String
shaA = replicate 64 'a'

rootA, rootB :: String
rootA = "/nix/store/" ++ replicate 32 'a' ++ "-coreutils-9.11"
rootB = "/nix/store/" ++ replicate 32 'b' ++ "-gmp-6.3.0"

-- | A 32-character hash containing @e@, which nix-base32 excludes
-- (with @o@, @t@, @u@): every store-name probe must refuse it.
badHash :: String
badHash = "0123456789abcdfghijklmnpqrsvwxy" ++ "e"

badRoot :: String
badRoot = "/nix/store/" ++ badHash ++ "-coreutils-9.11"

manyRoots :: Int -> [String]
manyRoots n =
  ["/nix/store/" ++ replicate 32 'a' ++ "-n" ++ show i | i <- [1 .. n]]

storeHash :: String
storeHash = "0123456789abcdfghijklmnpqrsvwxyz"

storeRoot :: String -> FilePath
storeRoot name = "/nix/store/" ++ storeHash ++ "-" ++ name

wWrapper, wCompiler, wMktemp, wRemove, wExpand :: FilePath
wWrapper = storeRoot "clang-wrapper" </> "bin/clang"
wCompiler = storeRoot "clang" </> "bin/clang"
wMktemp = storeRoot "coreutils" </> "bin/mktemp"
wRemove = storeRoot "coreutils" </> "bin/rm"
wExpand = storeRoot "expand-response-params" </> "bin/expand-response-params"

wRoots :: [FilePath]
wRoots = map storeRoot ["clang-wrapper", "clang", "coreutils", "expand-response-params"]

lWrapper, lLinker, lMktemp, lRemove, lRealpath, lExpand :: FilePath
lWrapper = storeRoot "ld-wrapper" </> "bin/ld"
lLinker = storeRoot "cctools-ld" </> "bin/ld"
lMktemp = storeRoot "coreutils" </> "bin/mktemp"
lRemove = storeRoot "coreutils" </> "bin/rm"
lRealpath = storeRoot "coreutils" </> "bin/realpath"
lExpand = storeRoot "expand-response-params" </> "bin/expand-response-params"

lRoots :: [FilePath]
lRoots = map storeRoot ["ld-wrapper", "cctools-ld", "coreutils", "expand-response-params"]

baseEnv :: CppKeyEnv
baseEnv = CppKeyEnv
  { keyDefines = [("FOO", "1"), ("BAR", "x")]
  , keyUndefs = ["BAZ", "QUX"]
  , keyIncDirs = [storeRoot "inc"]
  , keySource = "int main() { return 0; }\n"
  , keyHeaders = [(storeRoot "h" </> "h.h", "#define H 1\n")]
  }

-- | Naive hex oracle: explicit recursion over unpacked bytes with the
-- same nibble table, independent of the 'B.foldr' difference-list
-- rendering. Agreement pins nibble order and completeness.
naiveHex :: B.ByteString -> String
naiveHex bs = go (B.unpack bs)
  where
    go [] = []
    go (w : ws) = nybble (w `div` 16) : nybble (w `mod` 16) : go ws
    nybble n
      | n < 10 = toEnum (fromEnum '0' + fromIntegral n)
      | otherwise = toEnum (fromEnum 'a' + fromIntegral n - 10)

refuses :: Either String a -> Bool
refuses (Left _) = True
refuses (Right _) = False

-- ---------------------------------------------------------------------------
-- Legs
-- ---------------------------------------------------------------------------

producerLegs :: [(String, Bool)]
producerLegs =
  [ ("regression-emit-bytes",
      emitFrontendProducerSeeds shaA [rootA, rootB]
        == Right ("frontend " ++ shaA ++ "\n" ++ rootA ++ "\n" ++ rootB ++ "\n"))
  , ("positive-emit-single-root",
      emitFrontendProducerSeeds shaA [rootA]
        == Right ("frontend " ++ shaA ++ "\n" ++ rootA ++ "\n"))
  , ("positive-emit-64-roots-ok",
      case emitFrontendProducerSeeds shaA (manyRoots 64) of
        Right record -> length (lines record) == 65
        Left _ -> False)
  , ("positive-emit-deterministic",
      emitFrontendProducerSeeds shaA [rootA, rootB]
        == emitFrontendProducerSeeds shaA [rootA, rootB])
  , ("negative-emit-short-sha",
      refuses (emitFrontendProducerSeeds (take 63 shaA) [rootA]))
  , ("negative-emit-uppercase-sha",
      refuses (emitFrontendProducerSeeds (map upA shaA) [rootA]))
  , ("negative-emit-zero-roots", refuses (emitFrontendProducerSeeds shaA []))
  , ("negative-emit-65-roots", refuses (emitFrontendProducerSeeds shaA (manyRoots 65)))
  , ("negative-emit-dup-roots",
      refuses (emitFrontendProducerSeeds shaA [rootA, rootB, rootA]))
  , ("negative-emit-nonstore-root",
      refuses (emitFrontendProducerSeeds shaA ["/etc/passwd"]))
  , ("negative-emit-blank-root", refuses (emitFrontendProducerSeeds shaA [""]))
  , ("negative-emit-trailing-slash",
      refuses (emitFrontendProducerSeeds shaA [rootA ++ "/"]))
  , ("negative-emit-dotdot-root",
      refuses (emitFrontendProducerSeeds shaA
        ["/nix/store/" ++ replicate 32 'a' ++ "-x/../y"]))
  , ("negative-emit-bad-hash-char",
      refuses (emitFrontendProducerSeeds shaA [badRoot]))
  ]
  where
    upA 'a' = 'A'
    upA c = c

execLegs :: [(String, Bool)]
execLegs =
  [ ("regression-pinned-names",
      assemblerName == "clang" && linkerMergeName == "ld" && maxChainDepth == 4)
  , ("regression-binary-terminus",
      chainStep "\127ELF\2\1\1\0binary-bytes" == Right ChainBinary
        && chainStep "" == Right ChainBinary)
  , ("regression-first-line-only",
      chainStep "not-a-script\n#!/bin/sh\n" == Right ChainBinary)
  , ("positive-observed-wrapper-shape",
      chainStep "#! /nix/store/szpwxfkbnw35ayiav64w8vxipsf6viwl-bash-5.3p15/bin/bash\nset -eu\n"
        == Right (ChainNext "/nix/store/szpwxfkbnw35ayiav64w8vxipsf6viwl-bash-5.3p15/bin/bash"))
  , ("positive-direct-interp",
      chainStep "#!/bin/sh" == Right (ChainNext "/bin/sh"))
  , ("positive-env-absolute-payload",
      chainStep "#!/usr/bin/env /abs/tool --flag\n"
        == Right (ChainEnvPayload "/abs/tool"))
  , ("positive-env-relative-payload",
      chainStep "#!/usr/bin/env clang\n" == Right (ChainEnvPayload "clang"))
  , ("positive-crlf-carriage-stripped",
      chainStep "#!/bin/sh\r\n" == Right (ChainNext "/bin/sh"))
  , ("negative-empty-shebang",
      refuses (chainStep "#!") && refuses (chainStep "#!\n"))
  , ("negative-relative-interp",
      refuses (chainStep "#!relative/interp\n"))
  , ("negative-env-no-payload",
      refuses (chainStep "#!/usr/bin/env\n"))
  ]

wrapperLegs :: [(String, Bool)]
wrapperLegs =
  [ ("positive-wrapper-files-pair",
      wrapperSupportFiles wRoots wWrapper
        == Right (storeRoot "clang-wrapper" </> "nix-support/orig-cc",
                  storeRoot "clang-wrapper" </> "nix-support/utils.bash"))
  , ("negative-wrapper-outside-roots",
      refuses (wrapperSupportFiles wRoots "/workspace/bin/clang"))
  , ("negative-wrapper-wrong-basename",
      refuses (wrapperSupportFiles wRoots (storeRoot "clang-wrapper" </> "bin/cc")))
  , ("positive-support-path-alias",
      supportPathBound wRoots (storeRoot "coreutils" </> "bin/coreutils"))
  , ("negative-support-path-outside",
      not (supportPathBound wRoots (storeRoot "unrecorded" </> "bin/coreutils")))
  , ("negative-support-path-dotdot",
      not (supportPathBound wRoots (storeRoot "coreutils" </> "bin/../bin/rm")))
  , ("negative-wrapper-bad-hash-char",
      refuses (wrapperSupportFiles wRoots
        ("/nix/store/" ++ badHash ++ "-clang-wrapper" </> "bin/clang")))
  ]

linkerLegs :: [(String, Bool)]
linkerLegs =
  [ ("positive-linker-files-pair",
      linkerSupportFiles lRoots lWrapper
        == Right (lWrapper, storeRoot "ld-wrapper" </> "nix-support/utils.bash"))
  , ("negative-linker-outside-roots",
      refuses (linkerSupportFiles lRoots "/workspace/bin/ld"))
  , ("negative-linker-wrong-basename",
      refuses (linkerSupportFiles lRoots (storeRoot "ld-wrapper" </> "bin/clang")))
  , ("negative-linker-dup-roots-refuse",
      refuses (linkerSupportFiles (storeRoot "ld-wrapper" : lRoots) lWrapper))
  , ("negative-linker-bad-hash-char",
      refuses (linkerSupportFiles lRoots
        ("/nix/store/" ++ badHash ++ "-ld-wrapper" </> "bin/ld")))
  ]

cacheLegs :: [(String, Bool)]
cacheLegs =
  [ ("regression-sha256-abc",
      sha256Hex "abc"
        == "ba7816bf8f01cfea414140de5dae2223b00361a396177a9cb410ff61f20015ad")
  , ("regression-sha256-empty",
      sha256Hex ""
        == "e3b0c44298fc1c149afbf4c8996fb92427ae41e4649b934ca495991b7852b855")
  , ("positive-hex-oracle-agreement",
      all (\bs -> bytesToHex bs == naiveHex bs)
        ["", "abc", "The quick brown fox jumps over the lazy dog",
         B.replicate 64 0, B.replicate 129 255])
  , ("positive-key-shape-64-hex",
      let key = cppCacheKey baseEnv
      in length key == 64 && all isHexLower key)
  , ("positive-key-deterministic",
      cppCacheKey baseEnv == cppCacheKey baseEnv)
  , ("positive-define-order-insensitive",
      cppCacheKey baseEnv
        == cppCacheKey (baseEnv { keyDefines = [("BAR", "x"), ("FOO", "1")] }))
  , ("positive-undef-order-insensitive",
      cppCacheKey baseEnv
        == cppCacheKey (baseEnv { keyUndefs = ["QUX", "BAZ"] }))
  , ("positive-header-order-insensitive",
      let extra = (storeRoot "a" </> "a.h", "#define A 1\n")
          env1 = baseEnv { keyHeaders = keyHeaders baseEnv ++ [extra] }
          env2 = baseEnv { keyHeaders = extra : keyHeaders baseEnv }
      in cppCacheKey env1 == cppCacheKey env2)
  , ("positive-incdir-order-sensitive",
      cppCacheKey baseEnv
        /= cppCacheKey (baseEnv { keyIncDirs = [storeRoot "inc2", storeRoot "inc"] }))
  , ("negative-source-change",
      cppCacheKey baseEnv
        /= cppCacheKey (baseEnv { keySource = "int main() { return 1; }\n" }))
  , ("negative-header-bytes-change",
      cppCacheKey baseEnv
        /= cppCacheKey (baseEnv { keyHeaders = [(storeRoot "h" </> "h.h", "#define H 2\n")] }))
  , ("negative-define-value-change",
      cppCacheKey baseEnv
        /= cppCacheKey (baseEnv { keyDefines = [("FOO", "2"), ("BAR", "x")] }))
  ]
  where
    isHexLower c = ('0' <= c && c <= '9') || ('a' <= c && c <= 'f')

-- ---------------------------------------------------------------------------
-- Runner
-- ---------------------------------------------------------------------------

runLeg :: (String, Bool) -> IO Bool
runLeg (label, passed) = do
  putStrLn ((if passed then "PASS " else "FAIL ") ++ label)
  pure passed

main :: IO ()
main = do
  let localLegs =
        producerLegs ++ execLegs ++ wrapperLegs ++ linkerLegs ++ cacheLegs
      retainedLegs = wrapperSupportChecks ++ linkerSupportChecks
      directLegs =
        [ ("regression-direct-wrapper-executables",
            wrapperSupportExecutables wRoots wWrapper (storeRoot "clang" ++ "\n")
              (unlines
                [ "#!/bound/bash"
                , "    responseFile=$(" ++ wMktemp ++ " \"${TMPDIR:-/tmp}/cc-params.XXXXXX\")"
                , "    trap '" ++ wRemove ++ " -f -- \"$responseFile\"' EXIT"
                , "    " ++ wCompiler ++ " \"@$responseFile\""
                , "    exec " ++ wCompiler ++ " \\"
                ])
              ("    readarray -d '' params < <(\"" ++ wExpand ++ "\" \"$@\")\n")
              == Right [wMktemp, wRemove, wCompiler, wExpand])
        , ("regression-direct-linker-executables",
            linkerSupportExecutables lRoots lWrapper
              (unlines
                [ "#!/bound/bash"
                , "    PATH=\"" ++ storeRoot "coreutils" </> "bin" ++ "\""
                , "        if dir2=$(realpath -s \"$dir\"); then"
                , "        if dir2=$(realpath -s \"$dir\"); then"
                , "    responseFile=$(" ++ lMktemp ++ " \"${TMPDIR:-/tmp}/ld-params.XXXXXX\")"
                , "    trap '" ++ lRemove ++ " -f -- \"$responseFile\"' EXIT"
                , "    " ++ lLinker ++ " \"@$responseFile\""
                , "    " ++ lLinker ++ " \\"
                ])
              ("    readarray -d '' params < <(\"" ++ lExpand ++ "\" \"$@\")\n")
              == Right [lMktemp, lRemove, lRealpath, lLinker, lExpand])
        ]
  localResults <- mapM runLeg localLegs
  retainedResults <- mapM runLeg retainedLegs
  directResults <- mapM runLeg directLegs
  let results = localResults ++ retainedResults ++ directResults
      labels = map fst (localLegs ++ retainedLegs ++ directLegs)
      passCount = length (filter id results)
      failCount = length results - passCount
      refusalCount =
        length (filter (\(label, ok) -> ok && isRefusalLabel label) (zip labels results))
  putStrLn ("B3CHECK pass=" ++ show passCount ++ " fail=" ++ show failCount
    ++ " refusals=" ++ show refusalCount)
  putStrLn ("PerfNativeFrontendToolsB3Check: " ++ show passCount ++ " checks passed")
  if failCount == 0 then pure () else exitFailure
  where
    isRefusalLabel label = take (length ("negative-" :: String)) label == "negative-"
