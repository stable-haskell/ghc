-- SPDX-License-Identifier: Apache-2.0
-- Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
-- | A small macOS launch prefix for a caller-bound, read-only validator.
--
-- This module only validates argv shape and supplies fixed profile bytes. It
-- cannot establish that paths are caller-owned, that the profile is outside
-- writable child directories, or that Java/JDK/classpath inputs are bound.
-- Callers must bind those inputs, check supportedDarwin, and keep the existing
-- supervisor, capture, environment and resource limits around the launched
-- process. The profile denies every file write so aliases and path traversal
-- do not create writable exceptions.
module BootValidatorSandbox
  ( validatorReadOnlyPolicy
  , wrapValidatorArgv
  ) where

import System.FilePath (isAbsolute, normalise, splitDirectories)

validatorReadOnlyPolicy :: String
validatorReadOnlyPolicy = unlines
  [ "(version 1)"
  , "(allow default)"
  , "(deny network*)"
  , "(deny file-write*)"
  ]

maxPathChars :: Int
maxPathChars = 4096

maxArgChars :: Int
maxArgChars = 4096

maxArgCount :: Int
maxArgCount = 256

maxArgvChars :: Int
maxArgvChars = 65536

hasNul :: String -> Bool
hasNul = any (== '\0')

-- Lexical only: this rejects dot and dotdot components and non-normal
-- separators, but it does not resolve symlinks or prove the path names
-- the caller-bound file. Callers keep that responsibility.
canonicalAbsolute :: FilePath -> Bool
canonicalAbsolute path =
  not (null path)
    && length path <= maxPathChars
    && not (hasNul path)
    && isAbsolute path
    && normalise path == path
    && ".." `notElem` splitDirectories path

validToolArgv :: [String] -> Bool
validToolArgv argv = case argv of
  [] -> False
  executable : args ->
    isAbsolute executable
      && length argv <= maxArgCount
      && all validArg argv
      && sum (map length argv) <= maxArgvChars
      && all (not . null) args
  where
    validArg arg =
      not (null arg)
        && length arg <= maxArgChars
        && not (hasNul arg)

-- | Prefix an absolute Java tool argv with the fixed sandbox command.
-- Paths are preserved exactly; callers remain responsible for resolving and
-- binding the profile and all Java inputs before launch.
wrapValidatorArgv :: FilePath -> [String] -> Either String [String]
wrapValidatorArgv profile argv
  | not (canonicalAbsolute profile) = Left "profile path must be canonical, absolute, NUL-free, and at most 4096 characters"
  | not (validToolArgv argv) = Left "tool argv must start with an absolute executable and contain bounded, nonempty, NUL-free arguments"
  | otherwise = Right ("/usr/bin/sandbox-exec" : "-f" : profile : argv)
