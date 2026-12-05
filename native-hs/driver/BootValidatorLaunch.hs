-- SPDX-License-Identifier: Apache-2.0
-- Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
-- | Runnable launch argv for the compiler-owned Java validator CLI.
--
-- 'buildArgv' in BootValidatorCli is NOT a runnable Java command: it has no
-- classpath or main class. This module assembles the exact pinned-JDK
-- invocation from the actual ValidatorCli driver route, mirroring the
-- established scripts pattern (java, -Xmx, -cp, main class, args):
-- pinned JDK java, "-Xmx" heap, "-cp" over the caller-bound entries,
-- main class ghcjvm.compiler.driver.ValidatorCli, then the exact deadline
-- flag and absolute documents. No process is spawned here and no Python
-- wrapper is involved. Classpath entries are caller-bound (build trees or
-- the installed resource-relative libexec/ghc-jvm/jvm/*.jar); historical
-- tmp paths are never hardcoded. Unix ":" separates entries on every
-- supported runner.
module BootValidatorLaunch
  ( LaunchSpec (..)
  , validatorMainClass
  , buildLaunchArgv
  , buildVersionArgv
  , validateLaunchSpec
  ) where

import BootValidatorCli (CliContract (..), validateContractInputs)

-- | Caller-bound launch facts. 'launchClasspath' must include both the
-- compiler classes (ValidatorCli driver) and the validator classes
-- (engine), in that order; the future supervised caller binds the exact
-- R5-built artifacts.
data LaunchSpec = LaunchSpec
  { launchJava :: !FilePath
  , launchMaxHeap :: !String
  , launchClasspath :: ![FilePath]
  } deriving (Eq, Show)

-- | The actual ValidatorCli driver route. Never a wrapper or an alias.
validatorMainClass :: String
validatorMainClass = "ghcjvm.compiler.driver.ValidatorCli"

-- | Preflight for every launch shape, including the version query:
-- the Java binary, heap flag and classpath bindings are caller facts
-- and must be valid before any process is spawned. 'buildVersionArgv'
-- performs no validation itself, so callers must run this first.
validateLaunchSpec :: LaunchSpec -> Either String ()
validateLaunchSpec spec
  | null (launchJava spec) = Left "java binary path must be nonempty"
  | null (launchMaxHeap spec) = Left "max heap must be nonempty"
  | null (launchClasspath spec) = Left "at least one classpath entry is required"
  | any null (launchClasspath spec) = Left "classpath entries must be nonempty"
  | otherwise = Right ()

-- | Runnable argv for the contract query: same launch shape, --version
-- instead of documents. The CLI answers before requiring a deadline or
-- documents, so no contract validation applies here.
buildVersionArgv :: LaunchSpec -> [String]
buildVersionArgv spec =
  [ launchJava spec
  , "-Xmx" ++ launchMaxHeap spec
  , "-cp"
  , joinClasspath (launchClasspath spec)
  , validatorMainClass
  , "--version"
  ]

-- | Exact runnable argv. Contract/document validation is shared with
-- 'buildArgv', so the two shapes can never disagree on admission.
buildLaunchArgv :: LaunchSpec -> CliContract -> [FilePath] -> Either String [String]
buildLaunchArgv spec contract documents = do
  validateContractInputs contract documents
  classpath <- case launchClasspath spec of
    [] -> Left "at least one classpath entry is required"
    entries
      | any null entries -> Left "classpath entries must be nonempty"
      | otherwise -> Right (joinClasspath entries)
  heap <- case launchMaxHeap spec of
    [] -> Left "max heap must be nonempty"
    heap -> Right heap
  Right ([launchJava spec, "-Xmx" ++ heap, "-cp", classpath, validatorMainClass,
    "--deadline-ms", show (cliDeadlineMs contract)] ++ documents)

-- Note [B3 Native Driver Boot Perf]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- Classpath rendering is one 'ShowS' difference-list pass: the old
-- right-nested @(entry ++ ":" ++ joinClasspath rest)@ spelling kept
-- one stack frame and one intermediate string per entry. The
-- rendered bytes are identical.
joinClasspath :: [FilePath] -> String
joinClasspath entries = build entries ""
  where
    build [] = id
    build [entry] = showString entry
    build (entry : rest) = showString entry . showChar ':' . build rest
