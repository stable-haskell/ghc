-- SPDX-License-Identifier: Apache-2.0
-- Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
-- | Finite executable dependencies of the current pinned Nix clang wrapper.
--
-- A shebang describes the interpreter, not commands executed by the script.
-- The installed-Hello failure retained on 2026-10-23 denied mktemp; the same
-- immutable wrapper also names rm, the underlying compiler and the response
-- argument helper. Recognize those four literal call sites and the existing
-- orig-cc record. This is a profile adapter, not a shell parser or a promise
-- that arbitrary wrappers are supported. Unknown shapes refuse. Neither shell
-- text nor the runtime read closure becomes an executable-directory grant.
--
-- The caller owns bounded reads, immutable-store provenance, executable and
-- symlink checks, interpreter traversal and policy staging. Every invocation
-- AND resolved executable must remain in the recorded runtime read roots.
module FrontendWrapperSupport
  ( wrapperSupportFiles
  , wrapperSupportExecutables
  , supportPathBound
  , maxWrapperBytes
  ) where

import Data.Char (isAscii, isAlphaNum)
import Data.List (stripPrefix)
import System.FilePath ((</>), normalise, splitDirectories)

maxWrapperBytes :: Int
maxWrapperBytes = 262144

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

supportPathBound :: [FilePath] -> FilePath -> Bool
supportPathBound roots path = case storeRoot path of
  Just root -> root `elem` roots
  Nothing -> False

wrapperSupportFiles :: [FilePath] -> FilePath -> Either String (FilePath, FilePath)
wrapperSupportFiles roots wrapper = case storeRoot wrapper of
  Just root
    | root `elem` roots && wrapper == root </> "bin/clang" ->
        Right (root </> "nix-support/orig-cc", root </> "nix-support/utils.bash")
  _ -> Left "clang wrapper is not bin/clang in a recorded immutable runtime root"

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

compilerCall :: String -> Either String FilePath
compilerCall text = case
  [path | line <- lines text,
          let trimmed = dropWhile (== ' ') line,
          Just path <- [stripSuffix " \"@$responseFile\"" trimmed],
          take 11 path == "/nix/store/"] of
  [path] -> Right path
  _ -> Left "underlying clang response-file call must appear exactly once"

wrapperSupportExecutables
  :: [FilePath] -> FilePath -> String -> String -> String
  -> Either String [FilePath]
wrapperSupportExecutables roots wrapper origCC wrapperText utilsText = do
  _ <- wrapperSupportFiles roots wrapper
  require (length wrapperText <= maxWrapperBytes && length utilsText <= maxWrapperBytes)
    "clang wrapper support text exceeds its bound"
  compilerRoot <- case lines origCC of
    [root] | length root <= 512 -> Right root
    _ -> Left "orig-cc must contain one bounded store root"
  let compiler = compilerRoot </> "bin/clang"
  require (storeRoot compiler == Just compilerRoot && supportPathBound roots compiler)
    "orig-cc is not a recorded top-level runtime root"
  mktemp <- literal "mktemp" "responseFile=$("
    " \"${TMPDIR:-/tmp}/cc-params.XXXXXX\")" wrapperText
  remove <- literal "response-file cleanup" "trap '"
    " -f -- \"$responseFile\"' EXIT" wrapperText
  invoked <- compilerCall wrapperText
  fallback <- literal "underlying clang fallback" "exec " " \\" wrapperText
  expand <- literal "response argument helper" "readarray -d '' params < <(\""
    "\" \"$@\")" utilsText
  require (invoked == compiler && fallback == compiler)
    "clang call sites disagree with orig-cc"
  require (sameToolRoot mktemp "mktemp" remove "rm")
    "response-file creation and cleanup are not the paired coreutils paths"
  require (hasBinName expand "expand-response-params")
    "unsupported response argument helper name"
  let paths = [mktemp, remove, compiler, expand]
  require (all (supportPathBound roots) paths)
    "clang wrapper executable is outside recorded runtime roots"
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
