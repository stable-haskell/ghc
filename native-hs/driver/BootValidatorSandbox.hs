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

-- B3: fused bound/NUL scan. The old shape traversed each argument
-- up to three times ('length', 'hasNul', 'sum'/'map'); this pass
-- counts characters and rejects NUL in one left-to-right walk,
-- failing fast past either bound.
boundedNulFree :: Int -> String -> Bool
boundedNulFree bound = go 0
  where
    go :: Int -> String -> Bool
    go n _
      | n > bound = False
    go _ [] = True
    go _ ('\0' : _) = False
    go n (_ : rest) = go (n + 1) rest

-- Lexical only: this rejects dot and dotdot components and non-normal
-- separators, but it does not resolve symlinks or prove the path names
-- the caller-bound file. Callers keep that responsibility.
canonicalAbsolute :: FilePath -> Bool
canonicalAbsolute path =
  not (null path)
    && boundedNulFree maxPathChars path
    && isAbsolute path
    && normalise path == path
    && last path /= '/'
    && ".." `notElem` splitDirectories path

validToolArgv :: [String] -> Bool
validToolArgv argv = case argv of
  [] -> False
  executable : args ->
    isAbsolute executable && checkArgs 0 0 (executable : args)
  where
    -- B3: single fused validation pass counting argv entries and
    -- total characters while checking each argument once. The old
    -- shape ran four separate traversals ('length', 'all validArg',
    -- 'sum'/'map length', 'all (not . null)') over the same list.
    checkArgs :: Int -> Int -> [String] -> Bool
    checkArgs count chars []
      = count <= maxArgCount && chars <= maxArgvChars
    checkArgs count chars (arg : rest)
      = validArg arg && checkArgs (count + 1) (chars + length arg) rest
    validArg arg =
      not (null arg)
        && length arg <= maxArgChars
        && boundedNulFree maxArgChars arg

-- | Prefix an absolute Java tool argv with the fixed sandbox command.
-- Paths are preserved exactly; callers remain responsible for resolving and
-- binding the profile and all Java inputs before launch.
wrapValidatorArgv :: FilePath -> [String] -> Either String [String]
wrapValidatorArgv profile argv
  | not (canonicalAbsolute profile) = Left "profile path must be canonical, absolute, NUL-free, and at most 4096 characters"
  | not (validToolArgv argv) = Left "tool argv must start with an absolute executable and contain bounded, nonempty, NUL-free arguments"
  | otherwise = Right ("/usr/bin/sandbox-exec" : "-f" : profile : argv)
