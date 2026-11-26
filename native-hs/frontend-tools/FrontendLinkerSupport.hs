-- SPDX-License-Identifier: Apache-2.0
-- Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
-- | Finite executable dependencies of the current pinned Nix ld wrapper.
--
-- A shebang describes the interpreter, not commands executed by the script.
-- The pinned @ld@ behind GHC's @Merge objects command@ is the same kind of
-- immutable store script as the pinned clang assembler: it SOURCES its
-- @nix-support/*.bash@ helpers (reads only, never exec grants) and spawns
-- exactly four executables -- response-file creation (@mktemp@),
-- response-file cleanup (@rm@), the rpath canonicalizer (@realpath@,
-- PATH-pinned to the paired coreutils bin), and the real @bin/ld@ behind
-- @"@$responseFile"@ (response-file default) with a direct @bin/ld@
-- fallback -- plus the response argument helper both wrappers share
-- (@expand-response-params@ from the existing @nix-support/utils.bash@).
-- Recognize those five literal call sites. This is a profile adapter, not
-- a shell parser or a promise that arbitrary wrappers are supported.
-- Unknown shapes refuse. Neither shell text nor the runtime read closure
-- becomes an executable-directory grant.
--
-- Assignment lines (@linker=...@), echo diagnostics, @source@ lines, and
-- @$(< file)@ reads are NOT exec sites and never become grants: only the
-- exact literal call sites below are recognized, and every recognized
-- path must stay inside the recorded runtime read roots. The bare
-- @realpath@ call resolves through the wrapper's own pinned @PATH@,
-- which must name the same coreutils @bin@ dir as the paired
-- creation/cleanup tools; no ambient lookup is consulted.
--
-- The caller owns bounded reads, immutable-store provenance, executable and
-- symlink checks, interpreter traversal and policy staging. Every invocation
-- AND resolved executable must remain in the recorded runtime read roots.
module FrontendLinkerSupport
  ( linkerSupportFiles
  , linkerSupportExecutables
  ) where

import Data.Char (isAlphaNum, isAscii)
import Data.List (stripPrefix)
import FrontendWrapperSupport (maxWrapperBytes, supportPathBound)
import System.FilePath ((</>), normalise, splitDirectories, takeDirectory)

storeRoot :: FilePath -> Maybe FilePath
storeRoot path = case splitDirectories path of
  "/" : "nix" : "store" : name : rest
    | normalise path == path
    , not (null rest)
    , all (\p -> not (null p) && p /= "." && p /= "..") rest
    , all (\c -> isAscii c && (isAlphaNum c || c `elem` "/+-_.?=")) path
    , let (hash, tailName) = splitAt 32 name
    , length hash == 32
    , all (`elem` "0123456789abcdfghijklmnpqrsvwxyz") hash
    , '-' : nonempty <- tailName
    , not (null nonempty)
    -> Just ("/nix/store" </> name)
  _ -> Nothing

-- | Support metadata for the pinned ld wrapper: the wrapper must be
-- @bin/ld@ in a recorded immutable runtime root. Returns the wrapper
-- itself (the bounded text the caller reads) and the existing
-- @nix-support/utils.bash@ carrying the shared response helper. The
-- real linker needs no separate metadata record: the response-link and
-- fallback call sites must name the same @bin/ld@ path instead.
linkerSupportFiles :: [FilePath] -> FilePath -> Either String (FilePath, FilePath)
linkerSupportFiles roots wrapper = case [root | root <- roots, wrapper == root </> "bin/ld"] of
  [root]
    | supportPathBound roots wrapper ->
        Right (wrapper, root </> "nix-support/utils.bash")
  _ -> Left "ld wrapper is not bin/ld in a recorded immutable runtime root"

stripSuffix :: String -> String -> Maybe String
stripSuffix suffix value = reverse <$> stripPrefix (reverse suffix) (reverse value)

-- Indentation is insignificant; all other bytes at a selected call site are
-- exact. Duplicate sites refuse instead of choosing one arbitrarily.
literal :: String -> String -> String -> String -> Either String FilePath
literal label prefix suffix text =
  case [rest | line <- lines text,
               Just rest <- [stripPrefix prefix (dropWhile (== ' ') line)]] of
    [rest] -> case stripSuffix suffix rest of
      Just path -> Right path
      Nothing -> Left (label ++ " call has an unsupported shape")
    _ -> Left (label ++ " call must appear exactly once")

linkerCall :: String -> Either String FilePath
linkerCall text = case
  [path | line <- lines text,
          let trimmed = dropWhile (== ' ') line,
          Just path <- [stripSuffix " \"@$responseFile\"" trimmed],
          take 11 path == "/nix/store/"] of
  [path] -> Right path
  _ -> Left "underlying linker response-file call must appear exactly once"

-- | The direct fallback is a bare invocation (no @exec@ prefix), unlike
-- the clang fallback: the observed line is @<store>/bin/ld@ with a
-- space-backslash continuation. Only a store path qualifies; shell
-- builtins such as @printf@ end with the same continuation but never
-- match the store prefix.
linkerFallback :: String -> Either String FilePath
linkerFallback text = case
  [path | line <- lines text,
          let trimmed = dropWhile (== ' ') line,
          Just path <- [stripSuffix " \\" trimmed],
          take 11 path == "/nix/store/"] of
  [path] -> Right path
  _ -> Left "underlying linker direct call must appear exactly once"

-- | The wrapper pins @PATH@ to a store @bin@ dir before the rpath loop;
-- the observed line names exactly one store path. A later @PATH@
-- restore to a shell variable never matches the store prefix.
pathPin :: String -> Either String FilePath
pathPin text = case
  [path | line <- lines text,
          let trimmed = dropWhile (== ' ') line,
          Just rest <- [stripPrefix "PATH=\"" trimmed],
          Just path <- [stripSuffix "\"" rest],
          take 11 path == "/nix/store/"] of
  [path] -> Right path
  _ -> Left "linker PATH pin must appear exactly once"

-- | The pinned wrapper canonicalizes rpath dirs in two branches with
-- byte-identical bare @realpath -s@ lines; the pair is required as one
-- shape so a removed or rewritten canonicalizer refuses instead of
-- silently dropping the grant.
rpathRealpath :: String -> Either String ()
rpathRealpath text = case
  [() | line <- lines text,
        dropWhile (== ' ') line == "if dir2=$(realpath -s \"$dir\"); then"] of
  [(), ()] -> Right ()
  _ -> Left "linker rpath realpath calls must appear exactly twice"

-- | Recognize the five literal ld support executables: response-file
-- creation (@mktemp@ with the @ld-params@ template), response-file
-- cleanup (@rm@), the rpath canonicalizer (@realpath@ through the
-- wrapper's pinned @PATH@), the real linker (response-link and
-- fallback naming the SAME @bin/ld@ path), and the shared response
-- argument helper. The creation/cleanup pair and the @PATH@ pin must
-- name the same recorded coreutils @bin@ dir; every returned path must
-- stay support-path-bound.
linkerSupportExecutables
  :: [FilePath] -> FilePath -> String -> String
  -> Either String [FilePath]
linkerSupportExecutables roots wrapper wrapperText utilsText = do
  _ <- linkerSupportFiles roots wrapper
  require (length wrapperText <= maxWrapperBytes && length utilsText <= maxWrapperBytes)
    "ld wrapper support text exceeds its bound"
  mktemp <- literal "mktemp" "responseFile=$("
    " \"${TMPDIR:-/tmp}/ld-params.XXXXXX\")" wrapperText
  remove <- literal "response-file cleanup" "trap '"
    " -f -- \"$responseFile\"' EXIT" wrapperText
  pin <- pathPin wrapperText
  _ <- rpathRealpath wrapperText
  require (pin == takeDirectory mktemp)
    "linker PATH pin must be the paired coreutils bin"
  let realpath = pin </> "realpath"
  invoked <- linkerCall wrapperText
  fallback <- linkerFallback wrapperText
  expand <- literal "response argument helper" "readarray -d '' params < <(\""
    "\" \"$@\")" utilsText
  require (invoked == fallback)
    "linker call sites disagree on the underlying linker"
  require (hasBinName invoked "ld")
    "unsupported underlying linker name"
  require (sameToolRoot mktemp "mktemp" remove "rm")
    "response-file creation and cleanup are not the paired coreutils paths"
  require (hasBinName expand "expand-response-params")
    "unsupported response argument helper name"
  let paths = [mktemp, remove, realpath, invoked, expand]
  require (all (supportPathBound roots) paths)
    "ld wrapper executable is outside recorded runtime roots"
  pure paths
  where
    require True _ = Right ()
    require False why = Left why
    hasBinName path name = case storeRoot path of
      Just root -> path == root </> "bin" </> name
      Nothing -> False
    sameToolRoot first firstName second secondName =
      hasBinName first firstName && hasBinName second secondName
        && storeRoot first == storeRoot second
