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
  | '\0' `elem` launchJava spec = Left "java binary path must be NUL-free"
  | null (launchMaxHeap spec) = Left "max heap must be nonempty"
  | not (validMaxHeap (launchMaxHeap spec))
      = Left "max heap must be a positive JVM heap size such as 512m or 1g"
  | null (launchClasspath spec) = Left "at least one classpath entry is required"
  | any null (launchClasspath spec) = Left "classpath entries must be nonempty"
  | any hasSeparatorOrNul (launchClasspath spec)
      = Left "classpath entries must not contain ':' or NUL"
  | otherwise = Right ()
  where
    hasSeparatorOrNul entry = ':' `elem` entry || '\0' `elem` entry

-- | JVM heap token shape: decimal digits plus one optional suffix
-- letter (@k@/@K@/@m@/@M@/@g@/@G@), with a positive numeric part.
-- Anything else (spaces, signs, embedded flags) would otherwise ride
-- inside the single @-Xmx@ argv word.
validMaxHeap :: String -> Bool
validMaxHeap heap = case digits of
    [] -> False
    _ -> all isDigit digits && positive && suffixOk
  where
    (digits, suffix) = case reverse heap of
      (c : rest) | c `elem` "kKmMgG" -> (reverse rest, [c])
      _ -> (heap, [])
    suffixOk = case suffix of
      [] -> True
      [_] -> True
      _ -> False
    isDigit c = c >= '0' && c <= '9'
    positive = foldl (\acc c -> acc * 10 + toInteger (fromEnum c - fromEnum '0')) (0 :: Integer) digits > 0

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
  validateLaunchSpec spec
  validateContractInputs contract documents
  Right ([launchJava spec, "-Xmx" ++ launchMaxHeap spec, "-cp",
      joinClasspath (launchClasspath spec), validatorMainClass,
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
