-- SPDX-License-Identifier: Apache-2.0
-- Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
-- | Frontend seam policy check (module Main, source only, unrun):
-- the Darwin frontend renderer appends exactly one process-fork
-- grant to the Darwin runtime rendering, invalid inputs stay
-- deny-only, and the compiler stage wiring carries the child-tmp
-- read without widening. Pure in-memory assertions only; the only
-- IO performed is printing results.
module Main (main) where

import CompilerFrontendPipePolicy (frontendPipeFdReadRule)
import CompilerPolicy
  ( StageInputs (..)
  , compilerPolicy
  , compilerPolicyWithDarwinFrontend
  , compilerPolicyWithDarwinRuntime
  , wrapStageArgv
  )
import Data.List (isInfixOf, nub)
import Jstg.Json (JVal (..))
import SourceToJar (JarRequest (..), compilerStageInputs)
import StagePolicyIO (StageEnv, withStagedFrontendPolicy)
import SupervisedCapture (CaptureCaps (..))
import System.Exit (exitFailure)
import System.FilePath ((</>), takeDirectory)

check :: String -> Bool -> IO Bool
check label ok = do
  putStrLn ((if ok then "PASS " else "FAIL ") ++ label)
  pure ok

-- | Valid hand-built frontend inputs (HOME pinned inside the
-- writable root, TMPDIR inside the writable root, like the
-- existing file's `inputs` fixture).
frontendInputs :: StageInputs
frontendInputs = StageInputs
  { readablePaths = ["/private/tmp/frontend-src"]
  , writableRoots = ["/private/tmp/frontend stage"]
  , allowedExecs =
      [ "/usr/bin/env"
      , "/usr/bin/sandbox-exec"
      , "/private/tmp/frontend stage/frontend"
      ]
  , pinnedEnv =
      [ ("PATH", "/usr/bin:/bin")
      , ("LC_ALL", "C")
      , ("HOME", "/private/tmp/frontend stage/home")
      , ("TMPDIR", "/private/tmp/frontend stage/tmp")
      ]
  }

-- | The single frontend-only numeric-FD read-data line, mirrored as a
-- test-local literal so the production helper cannot self-approve
-- a widened grant.
fdLine :: String
fdLine = "(allow file-read-data (regex #\"^/dev/fd/[0-9]+$\"))"

-- | Fixed independent expectation: the exact Darwin runtime
-- rendering for the fixture above (header, fixed macOS baseline,
-- read/write/exec lines) plus exactly one fork line followed by
-- exactly one numeric-FD read-data line last. This literal (not a
-- production export) fixes the expected bytes, so
-- a grant widening in the implementation cannot self-approve.
expectedFrontendPolicy :: String
expectedFrontendPolicy = unlines
  [ "(version 1)"
  , "(deny default)"
  , "(deny network*)"
  , "(allow sysctl-read)"
  , "(deny sysctl-read (sysctl-name-prefix \"kern.proc\"))"
  , "(allow mach*)"
  , "(allow file-read-metadata)"
  , "(allow file-read* (literal \"/\"))"
  , "(allow file-read* (subpath \"/System/Library/CoreServices\"))"
  , "(allow file-read* (literal \"/private/tmp/frontend-src\"))"
  , "(allow file-read* (subpath \"/private/tmp/frontend-src\"))"
  , "(allow file-read-metadata (literal \"/private/tmp/frontend-src\"))"
  , "(allow file-read-metadata (subpath \"/private/tmp/frontend-src\"))"
  , "(allow file-write* (subpath \"/private/tmp/frontend stage\"))"
  , "(allow file-read-metadata (literal \"/private/tmp/frontend stage\"))"
  , "(allow file-read-metadata (subpath \"/private/tmp/frontend stage\"))"
  , "(allow process-exec (literal \"/usr/bin/env\"))"
  , "(allow process-exec (literal \"/usr/bin/sandbox-exec\"))"
  , "(allow process-exec (literal \"/private/tmp/frontend stage/frontend\"))"
  , "(allow process-fork)"
  , "(allow file-read-data (regex #\"^/dev/fd/[0-9]+$\"))"
  ]

-- | Fixed deny-only bytes shared by the generic fallback.
denyOnlyPolicy :: String
denyOnlyPolicy = unlines ["(version 1)", "(deny default)", "(deny network*)"]

frontendUnsafeRead :: StageInputs
frontendUnsafeRead = frontendInputs { readablePaths = ["/tmp/owned\" (allow default)"] }

frontendBackslashPath :: StageInputs
frontendBackslashPath = frontendInputs { writableRoots = ["/tmp/owned\\path"] }

frontendDotDot :: StageInputs
frontendDotDot = frontendInputs { writableRoots = ["/tmp/owned/../escape"] }

frontendDuplicateRead :: StageInputs
frontendDuplicateRead =
  frontendInputs { readablePaths = readablePaths frontendInputs ++ readablePaths frontendInputs }

badFrontendInputs :: [StageInputs]
badFrontendInputs =
  [ frontendUnsafeRead
  , frontendBackslashPath
  , frontendDotDot
  , frontendDuplicateRead
  ]

policyPath :: FilePath
policyPath = "/private/tmp/frontend-policy/frontend.sb"

toolArgv :: [String]
toolArgv = ["/usr/bin/env", "-i"]

frontendStage :: FilePath
frontendStage = "/private/tmp/frontend stage"

frontendSource :: FilePath
frontendSource = "/private/tmp/frontend-src/Main.hs"

frontendGhcDir :: FilePath
frontendGhcDir = "/private/tmp/frontend stage/ghc"

frontendJstgDir :: FilePath
frontendJstgDir = "/private/tmp/frontend stage/jstg"

-- | Well-formed request over absolute owned-style fixture paths,
-- mirroring the base request in SourceToJarCheck (no digest
-- provider, fixed fixture schema document).
frontendReq :: JarRequest
frontendReq = JarRequest
  { jrHome = Nothing
  , jrDigestProvider = Nothing
  , jrSchema = JStr "fixture"
  , jrMaxJstgBytes = 1048576
  , jrSupervisor = "/bin/true"
  , jrTimeoutSecs = 5
  , jrCpuSecs = 5
  , jrCaps = CaptureCaps 4096 4096 4096 4096
  , jrSource = frontendSource
  , jrSourceDisplay = frontendSource
  , jrDriverCwd = takeDirectory frontendSource
  , jrOutput = "/private/tmp/frontend-out/program.jar"
  , jrOpt = "-O0"
  , jrFrontendChecks = []
  , jrPrune = False
  , jrSaveMainJstg = Nothing
  , jrCompileOnly = False
  , jrExtraSources = []
  , jrFrontendArgs = []
  , jrOutputDir = Nothing
  , jrHidir = Nothing
  , jrOdir = Nothing
  , jrHiedir = Nothing
  , jrOutputExplicit = False
  }

frontendEnv :: StageEnv
frontendEnv = (["/private/tmp/frontend-tools", "/private/tmp/frontend-libs"], "/usr/bin:/bin")

supInvocation :: FilePath
supInvocation = "/bin/true"

supTarget :: FilePath
supTarget = "/usr/bin/true"

frontendInvocation :: FilePath
frontendInvocation = "/private/tmp/frontend-tools/frontend"

frontendTarget :: FilePath
frontendTarget = "/private/tmp/frontend-tools/frontend.real"

asmExecs :: [FilePath]
asmExecs = ["/private/tmp/frontend-tools/as", "/private/tmp/frontend-tools/ld"]

wiredInputs :: StageInputs
wiredInputs =
  compilerStageInputs frontendInvocation frontendTarget supInvocation supTarget
    frontendReq frontendSource frontendJstgDir frontendGhcDir frontendStage asmExecs frontendEnv

-- | Symlinked entry fixture: @.run/@-style layout where the entry
-- path (@dirA@) differs from the resolved target (@dirB@) while the
-- driver cwd stays @dirA@. The wired inputs must grant all three
-- source roots without widening anything else.
symlinkReq :: JarRequest
symlinkReq = frontendReq
  { jrSource = "/private/tmp/frontend-src/Main.hs"
  , jrDriverCwd = "/private/tmp/frontend-src"
  }

symlinkInputs :: StageInputs
symlinkInputs =
  compilerStageInputs frontendInvocation frontendTarget supInvocation supTarget
    symlinkReq "/private/tmp/real-src/Main.hs" frontendJstgDir frontendGhcDir frontendStage asmExecs frontendEnv

-- | API presence only: the staged-frontend entry must exist with
-- the staged-policy shape. Referenced (never applied): no IO
-- legs run.
stagedFrontendEntry :: FilePath -> StageInputs -> ((StageInputs, FilePath) -> IO a) -> IO (Either String a)
stagedFrontendEntry = withStagedFrontendPolicy

main :: IO ()
main = do
  let frontendRendered = compilerPolicyWithDarwinFrontend frontendInputs
      darwinRendered = compilerPolicyWithDarwinRuntime frontendInputs
      genericRendered = compilerPolicy frontendInputs
      badDenyOnly bad =
        compilerPolicyWithDarwinFrontend bad == compilerPolicy bad
          && compilerPolicy bad == denyOnlyPolicy
          && not ("fork" `isInfixOf` compilerPolicyWithDarwinFrontend bad)
          && not ("dev/fd" `isInfixOf` compilerPolicyWithDarwinFrontend bad)
          && not ("allow file-read*" `isInfixOf` compilerPolicyWithDarwinFrontend bad)
          && not ("allow process-exec" `isInfixOf` compilerPolicyWithDarwinFrontend bad)
      readPaths = readablePaths wiredInputs
      writes = writableRoots wiredInputs
      execs = allowedExecs wiredInputs
      childTmp = frontendStage </> "child-tmp"
      execLines = [line | line <- lines frontendRendered, "(allow process-exec" `isInfixOf` line]
      checks =
        [ ("frontend renderer appends fork then exactly one fd line",
            frontendRendered == darwinRendered ++ "(allow process-fork)\n"
              ++ "(allow file-read-data (regex #\"^/dev/fd/[0-9]+$\"))\n"
              && frontendRendered == expectedFrontendPolicy)
        , ("fd helper carries exactly the one fd line",
            frontendPipeFdReadRule == [fdLine])
        , ("fd read occurs exactly once in the frontend rendering",
            length (filter (== fdLine) (lines frontendRendered)) == 1)
        , ("fd read absent from generic, darwin-runtime, and deny-only renderings",
            not (fdLine `elem` lines genericRendered)
              && not (fdLine `elem` lines darwinRendered)
              && not ("dev/fd" `isInfixOf` genericRendered)
              && not ("dev/fd" `isInfixOf` darwinRendered)
              && not ("dev/fd" `isInfixOf` denyOnlyPolicy)
              && all (\bad -> not ("dev/fd" `isInfixOf` compilerPolicy bad)
                && not ("dev/fd" `isInfixOf` compilerPolicyWithDarwinRuntime bad)
                && not ("dev/fd" `isInfixOf` compilerPolicyWithDarwinFrontend bad)) badFrontendInputs)
        , ("frontend rendering retains the network denial",
            "(deny network*)" `isInfixOf` frontendRendered
              && not ("allow network" `isInfixOf` frontendRendered))
        , ("original renderers carry no fork grant",
            not ("(allow process-fork)" `isInfixOf` darwinRendered)
              && not ("(allow process-fork)" `isInfixOf` genericRendered))
        , ("invalid inputs fall back to deny-only without fork",
            all badDenyOnly badFrontendInputs)
        , ("generic outputs stay fork-free on valid and invalid inputs",
            not ("process-fork" `isInfixOf` genericRendered)
              && not ("process-fork" `isInfixOf` darwinRendered)
              && all (\bad -> not ("process-fork" `isInfixOf` compilerPolicy bad)
                && not ("process-fork" `isInfixOf` compilerPolicyWithDarwinRuntime bad)) badFrontendInputs)
        , ("stage inputs carry the child-tmp read without widening",
            readPaths == ["/private/tmp/frontend-src", "/private/tmp/frontend stage/ghc",
              "/private/tmp/frontend stage/child-tmp", "/private/tmp/frontend-tools",
              "/private/tmp/frontend-libs"]
              && childTmp `elem` readPaths
              && takeDirectory frontendSource `elem` readPaths
              && frontendStage `notElem` readPaths
              && frontendStage `notElem` writes
              && (frontendStage </> "frontend-policy") `notElem` readPaths
              && writes == [frontendJstgDir, frontendGhcDir, childTmp]
              && length readPaths == length (nub readPaths))
        , ("symlinked entry grants symlink, cwd, and target roots without widening",
            let symlinkReads = readablePaths symlinkInputs
                symlinkWrites = writableRoots symlinkInputs
            in "/private/tmp/frontend-src" `elem` symlinkReads
              && "/private/tmp/real-src" `elem` symlinkReads
              && childTmp `elem` symlinkReads
              && frontendStage `notElem` symlinkReads
              && frontendStage `notElem` symlinkWrites
              && symlinkWrites == [frontendJstgDir, frontendGhcDir, childTmp]
              && length symlinkReads == length (nub symlinkReads)
              && "/" `notElem` symlinkReads)
        , ("rendered frontend policy denies network with finite exec",
            "(deny network*)" `isInfixOf` frontendRendered
              && not ("allow network" `isInfixOf` frontendRendered)
              && length execLines == length (allowedExecs frontendInputs))
        , ("allowed execs pass through the finite pinned chain",
            execs == nub ([supInvocation, supTarget, frontendInvocation, frontendTarget,
              "/usr/bin/env", "/usr/bin/sandbox-exec"] ++ asmExecs))
        , ("invalid frontend inputs refuse argv wrapping",
            all (\bad -> isLeft (wrapStageArgv bad policyPath toolArgv)) badFrontendInputs)
        , ("staged frontend entry exposes the staged-policy shape",
            stagedFrontendEntry `seq` True)
        ]
  outcomes <- mapM (uncurry check) checks
  if and outcomes
    then putStrLn ("CompilerFrontendPolicyCheck: " ++ show (length outcomes) ++ " checks passed")
    else exitFailure
  where
    isLeft (Left _) = True
    isLeft (Right _) = False
