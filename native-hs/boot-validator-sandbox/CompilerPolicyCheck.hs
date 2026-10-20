-- SPDX-License-Identifier: Apache-2.0
-- Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
module Main (main) where

import CompilerPolicy
  ( StageInputs (..)
  , compilerPolicy
  , compilerPolicyWithDarwinRuntime
  , darwinRuntimeBaseline
  , wrapStageArgv
  )
import Data.List (isInfixOf)
import System.Exit (exitFailure)

check :: String -> Bool -> IO Bool
check label ok = do
  putStrLn ((if ok then "PASS " else "FAIL ") ++ label)
  pure ok

inputs :: StageInputs
inputs = StageInputs
  { readablePaths = ["/nix/store/compiler source"]
  , writableRoots = ["/private/tmp/compiler stage"]
  , allowedExecs =
      [ "/usr/bin/env"
      , "/usr/bin/sandbox-exec"
      , "/nix/store/ghc/bin/ghc"
      ]
  , pinnedEnv =
      [ ("PATH", "/usr/bin:/bin")
      , ("LC_ALL", "C")
      , ("HOME", "/private/tmp/compiler stage/home")
      , ("TMPDIR", "/private/tmp/compiler stage/tmp")
      ]
  }

toolArgv :: [String]
toolArgv = ["/nix/store/ghc/bin/ghc", "-c", "input file.hs", "-o", "output.o"]

syntheticPaths :: Int -> [FilePath]
syntheticPaths count = map syntheticPath [1 .. count]
  where
    syntheticPath index = "/private/tmp/current-profile/read/doc-" ++ show index

longCanonicalPath :: Int -> FilePath
longCanonicalPath index = prefix ++ replicate fillCount 'x' ++ show index
  where
    prefix = "/private/tmp/"
    fillCount = 4096 - length prefix - length (show index)

-- | Fixed independent expectation: the exact six baseline lines in
-- profile order. This literal (not the production export) fixes the
-- expected policy, so an accidental grant widening in the
-- implementation cannot self-approve.
expectedDarwinBaseline :: [String]
expectedDarwinBaseline =
  [ "(allow sysctl-read)"
  , "(deny sysctl-read (sysctl-name-prefix \"kern.proc\"))"
  , "(allow mach*)"
  , "(allow file-read-metadata)"
  , "(allow file-read* (literal \"/\"))"
  , "(allow file-read* (subpath \"/System/Library/CoreServices\"))"
  ]

expectedPolicy :: String
expectedPolicy = unlines
  [ "(version 1)"
  , "(deny default)"
  , "(deny network*)"
  , "(allow file-read* (literal \"/nix/store/compiler source\"))"
  , "(allow file-read* (subpath \"/nix/store/compiler source\"))"
  , "(allow file-read-metadata (literal \"/nix/store/compiler source\"))"
  , "(allow file-read-metadata (subpath \"/nix/store/compiler source\"))"
  , "(allow file-write* (subpath \"/private/tmp/compiler stage\"))"
  , "(allow file-read-metadata (literal \"/private/tmp/compiler stage\"))"
  , "(allow file-read-metadata (subpath \"/private/tmp/compiler stage\"))"
  , "(allow process-exec (literal \"/usr/bin/env\"))"
  , "(allow process-exec (literal \"/usr/bin/sandbox-exec\"))"
  , "(allow process-exec (literal \"/nix/store/ghc/bin/ghc\"))"
  ]

main :: IO ()
main = do
  let wrapped = wrapStageArgv inputs "/private/tmp/policy/compiler.sb" toolArgv
      expectedArgv =
        [ "/usr/bin/env", "-i"
        , "PATH=/usr/bin:/bin"
        , "LC_ALL=C"
        , "HOME=/private/tmp/compiler stage/home"
        , "TMPDIR=/private/tmp/compiler stage/tmp"
        , "/usr/bin/sandbox-exec", "-f", "/private/tmp/policy/compiler.sb"
        ] ++ toolArgv
      withUnsafeRead = inputs { readablePaths = ["/tmp/owned\" (allow default)"] }
      withBackslashPath = inputs { writableRoots = ["/tmp/owned\\path"] }
      withDotDot = inputs { writableRoots = ["/tmp/owned/../escape"] }
      withDuplicateRead = inputs { readablePaths = readablePaths inputs ++ readablePaths inputs }
      withDuplicateExec = inputs { allowedExecs = allowedExecs inputs ++ ["/nix/store/ghc/bin/ghc"] }
      withUnsafeEnv = inputs { pinnedEnv = ("DYLD_INSERT_LIBRARIES", "/tmp/evil.dylib") : pinnedEnv inputs }
      withGhcEnv = inputs { pinnedEnv = ("GHC_PACKAGE_PATH", "/tmp/packages.conf") : pinnedEnv inputs }
      withInjectedEnv = inputs { pinnedEnv = replace "HOME" "/tmp/home\n(allow default)" (pinnedEnv inputs) }
      withDuplicateEnv = inputs { pinnedEnv = ("LC_ALL", "C.UTF-8") : pinnedEnv inputs }
      withBadTmp = inputs { pinnedEnv = replace "TMPDIR" "/private/tmp/compiler stage-evil/tmp" (pinnedEnv inputs) }
      withMissingTmp = inputs { pinnedEnv = filter ((/= "TMPDIR") . fst) (pinnedEnv inputs) }
      withBadPath = inputs { pinnedEnv = replace "PATH" "/usr/bin::/bin" (pinnedEnv inputs) }
      withBadHome = inputs { pinnedEnv = replace "HOME" "/Users/other" (pinnedEnv inputs) }
      withProfileInWritable = "/private/tmp/compiler stage/profile.sb"
      withUnlistedTool = ["/nix/store/other-ghc/bin/ghc", "--version"]
      accepts paths = case wrapStageArgv (inputs { readablePaths = paths }) "/private/tmp/policy/compiler.sb" toolArgv of
        Right _ -> True
        Left _ -> False
      exactCharacterPaths = map longCanonicalPath [1 .. 16]
      overCharacterPaths = exactCharacterPaths ++ [longCanonicalPath 17]
      inert = compilerPolicy withUnsafeRead
      withRootRead = inputs { readablePaths = ["/"] }
      darwinInert = compilerPolicyWithDarwinRuntime withUnsafeRead
      darwinRendered = compilerPolicyWithDarwinRuntime inputs
      expectedDarwinPolicy = unlines $
        take 3 (lines expectedPolicy)
          ++ expectedDarwinBaseline
          ++ drop 3 (lines expectedPolicy)
      result = case wrapped of
        Left _ -> False
        Right argv -> argv == expectedArgv
      policyChecks =
        compilerPolicy inputs == expectedPolicy
          && "(deny default)" `isInfixOf` compilerPolicy inputs
          && "(deny network*)" `isInfixOf` compilerPolicy inputs
          && not ("(allow default)" `isInfixOf` compilerPolicy inputs)
          && not ("(allow file-write* (subpath \"/nix/store/compiler source\"))" `isInfixOf` compilerPolicy inputs)
      inertChecks =
        inert == unlines ["(version 1)", "(deny default)", "(deny network*)"]
          && not ("allow file-read*" `isInfixOf` inert)
          && not ("allow file-write*" `isInfixOf` inert)
          && not ("allow process-exec" `isInfixOf` inert)
      checks =
        [ ("renders only separate explicit read, write, and exec grants", policyChecks)
        , ("invalid policy inputs render a deny-only fallback", inertChecks)
        , ("clean argv prefix preserves pinned env and tool argv exactly", result)
        , ("unlisted tool executable refuses", isLeft (wrapStageArgv inputs "/tmp/policy.sb" withUnlistedTool))
        , ("tool argv is not rewritten or shell-parsed", case wrapStageArgv inputs "/tmp/policy.sb" toolArgv of
            Right argv -> drop (length expectedArgv - length toolArgv) argv == toolArgv
            Left _ -> False)
        , ("policy inside writable root refuses", isLeft (wrapStageArgv inputs withProfileInWritable toolArgv))
        , ("quote, backslash, and dotdot path injection refuse", isLeft (wrapStageArgv withUnsafeRead "/tmp/policy.sb" toolArgv)
            && isLeft (wrapStageArgv withBackslashPath "/tmp/policy.sb" toolArgv)
            && isLeft (wrapStageArgv withDotDot "/tmp/policy.sb" toolArgv))
        , ("duplicate paths and executable grants refuse", isLeft (wrapStageArgv withDuplicateRead "/tmp/policy.sb" toolArgv)
            && isLeft (wrapStageArgv withDuplicateExec "/tmp/policy.sb" toolArgv))
        , ("unsafe, ambient GHC, duplicate, missing, and out-of-scope environment refuse", isLeft (wrapStageArgv withUnsafeEnv "/tmp/policy.sb" toolArgv)
            && isLeft (wrapStageArgv withGhcEnv "/tmp/policy.sb" toolArgv)
            && isLeft (wrapStageArgv withInjectedEnv "/tmp/policy.sb" toolArgv)
            && isLeft (wrapStageArgv withDuplicateEnv "/tmp/policy.sb" toolArgv)
            && isLeft (wrapStageArgv withMissingTmp "/tmp/policy.sb" toolArgv)
            && isLeft (wrapStageArgv withBadTmp "/tmp/policy.sb" toolArgv)
            && isLeft (wrapStageArgv withBadHome "/tmp/policy.sb" toolArgv))
        , ("empty PATH components refuse", isLeft (wrapStageArgv withBadPath "/tmp/policy.sb" toolArgv))
        , ("profile path with quote refuses", isLeft (wrapStageArgv inputs "/tmp/bad\"profile.sb" toolArgv))
        , ("accepts 129 distinct read paths", accepts (syntheticPaths 129))
        , ("accepts the current 207-document read profile", accepts (syntheticPaths 207))
        , ("accepts the 512-path bound", accepts (syntheticPaths 512))
        , ("refuses 513 paths", not (accepts (syntheticPaths 513)))
        , ("accepts exactly 65536 path characters", sum (map length exactCharacterPaths) == 65536
            && accepts exactCharacterPaths)
        , ("refuses more than 65536 path characters", sum (map length overCharacterPaths) > 65536
            && not (accepts overCharacterPaths))
        , ("darwin runtime renders the exact documented baseline",
            darwinRendered == expectedDarwinPolicy
              && darwinRuntimeBaseline == expectedDarwinBaseline)
        , ("darwin renderer falls back to deny-only on invalid inputs",
            darwinInert == unlines ["(version 1)", "(deny default)", "(deny network*)"]
              && not ("allow file-read*" `isInfixOf` darwinInert)
              && not ("allow file-write*" `isInfixOf` darwinInert)
              && not ("allow process-exec" `isInfixOf` darwinInert)
              && not ("allow sysctl-read" `isInfixOf` darwinInert))
        , ("root path in readablePaths refuses with deny-only fallback",
            isLeft (wrapStageArgv withRootRead "/private/tmp/policy/compiler.sb" toolArgv)
              && compilerPolicyWithDarwinRuntime withRootRead == unlines ["(version 1)", "(deny default)", "(deny network*)"])
        , ("no subpath root grant is ever rendered",
            not ("(allow file-read* (subpath \"/\"))" `isInfixOf` compilerPolicy inputs)
              && not ("(allow file-read* (subpath \"/\"))" `isInfixOf` darwinRendered))
        , ("no allow default in the darwin rendering",
            not ("(allow default)" `isInfixOf` darwinRendered))
        , ("write, exec, and network boundaries match the generic policy tail",
            drop (3 + length expectedDarwinBaseline) (lines darwinRendered)
              == drop 3 (lines expectedPolicy)
              && "(deny network*)" `isInfixOf` darwinRendered)
        ]
  outcomes <- mapM (uncurry check) checks
  if and outcomes
    then putStrLn ("CompilerPolicyCheck: " ++ show (length outcomes) ++ " checks passed")
    else exitFailure
  where
    replace key value entries = map (\(name, old) -> if name == key then (name, value) else (name, old)) entries
    isLeft (Left _) = True
    isLeft (Right _) = False
