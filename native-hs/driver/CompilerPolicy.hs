-- SPDX-License-Identifier: Apache-2.0
-- Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
-- | Render a deny-default compiler policy and its argv prefix.
--
-- This module validates lexical properties only. The caller must canonicalize
-- every path once and verify that it names the intended object (including
-- symlink resolution), establish ownership/modes/emptiness for writable roots
-- and the policy file's parent, keep the policy file outside writable roots,
-- and bind the pinned environment to trusted inputs. In particular, this
-- module cannot prove that a path is caller-owned or that a root is narrow.
--
-- Policy paths use a deliberately conservative quoted-string subset: spaces
-- and ordinary printable characters are preserved, while quote, backslash,
-- and control characters are refused. No shell is involved in the argv
-- prefix. The wrapper clears the ambient environment and preserves the
-- caller's validated tool argv exactly.
module CompilerPolicy
  ( StageInputs (..)
  , compilerPolicy
  , compilerPolicyWithDarwinRuntime
  , compilerPolicyWithDarwinFrontend
  , darwinRuntimeBaseline
  , wrapStageArgv
  ) where

import CompilerFrontendPipePolicy (frontendPipeFdReadRule)
import Data.Char (isControl, isAscii)
import Data.List (isPrefixOf)
import qualified Data.Map.Strict as Map
import qualified Data.Set as Set
import System.FilePath (isAbsolute, normalise, splitDirectories)

data StageInputs = StageInputs
  { readablePaths :: ![FilePath]
  , writableRoots :: ![FilePath]
  , allowedExecs :: ![FilePath]
  , pinnedEnv :: ![(String, String)]
  } deriving (Eq, Show)

envExecutable :: FilePath
envExecutable = "/usr/bin/env"

sandboxExecutable :: FilePath
sandboxExecutable = "/usr/bin/sandbox-exec"

maxPathChars :: Int
maxPathChars = 4096

maxArgChars :: Int
maxArgChars = 4096

maxArgCount :: Int
maxArgCount = 256

maxArgvChars :: Int
maxArgvChars = 65536

maxPathCount :: Int
maxPathCount = 512

maxPathListChars :: Int
maxPathListChars = 65536

maxEnvCount :: Int
maxEnvCount = 32

maxEnvValueChars :: Int
maxEnvValueChars = 4096

hasNul :: String -> Bool
hasNul = any (== '\0')

hasControl :: String -> Bool
hasControl = any isControl

-- | A canonical-looking absolute path. This is intentionally a lexical test;
-- the caller must additionally resolve and bind the filesystem object.
validAbsolutePath :: FilePath -> Bool
validAbsolutePath path =
  not (null path)
    && length path <= maxPathChars
    && isAbsolute path
    && normalise path == path
    && (path == "/" || not (lastIsSeparator path))
    && ".." `notElem` splitDirectories path
    && not (hasNul path)
    && not (hasControl path)
  where
    lastIsSeparator value = case reverse value of
      '/' : _ -> True
      _ -> False

-- | Values interpolated into SBPL are accepted only when they need no SBPL
-- escaping. Refusal is safer than interpreting caller text as policy syntax.
validProfilePath :: FilePath -> Bool
validProfilePath path =
  validAbsolutePath path
    && path /= "/"
    && all safeProfileChar path
  where
    safeProfileChar char = isAscii char && char /= '"' && char /= '\\'

-- | Duplicate probe over a path list: exactly the old quadratic
-- duplicate-scan verdict, decided by one set-insertion pass.
hasNoDuplicates :: [FilePath] -> Bool
hasNoDuplicates paths = Set.size (Set.fromList paths) == length paths

validPathList :: [FilePath] -> Bool
validPathList paths =
  length paths <= maxPathCount
    && sum (map length paths) <= maxPathListChars
    && not (null paths)
    && all validProfilePath paths
    && hasNoDuplicates paths

-- | True when the first canonical path is the second path or lies beneath it.
-- Decided without allocating the @root ++ "/"@ prefix per comparison.
withinRoot :: FilePath -> FilePath -> Bool
withinRoot path root =
  path == root
    || (root `isPrefixOf` path && sepAt (drop (length root) path))
  where
    sepAt ('/' : _) = True
    sepAt _ = False

validEnvName :: String -> Bool
validEnvName name = name `elem` ["PATH", "LANG", "LC_ALL", "HOME", "TMPDIR"]

validEnvValue :: String -> Bool
validEnvValue value =
  not (null value)
    && length value <= maxEnvValueChars
    && not (hasNul value)
    && not (hasControl value)

envNames :: StageInputs -> [String]
envNames = map fst . pinnedEnv

validPathEnv :: Map.Map String String -> Bool
validPathEnv envMap = case Map.lookup "PATH" envMap of
  Nothing -> False
  Just pathValue ->
    let entries = splitOn ':' pathValue
    in not (null entries) && all validPathEntry entries
  where
    validPathEntry path = validAbsolutePath path && path /= "/"

validHomeEnv :: StageInputs -> Map.Map String String -> Bool
validHomeEnv inputs envMap = case Map.lookup "HOME" envMap of
  Nothing -> True
  Just home ->
    validAbsolutePath home
      && home /= "/"
      && any (withinRoot home) (readablePaths inputs ++ writableRoots inputs)

validTmpEnv :: StageInputs -> Map.Map String String -> Bool
validTmpEnv inputs envMap = case Map.lookup "TMPDIR" envMap of
  Nothing -> False
  Just tmp ->
    validAbsolutePath tmp
      && any (withinRoot tmp) (writableRoots inputs)

validPinnedEnv :: StageInputs -> Bool
validPinnedEnv inputs =
  let entries = pinnedEnv inputs
      names = envNames inputs
      values = map snd entries
      -- One shared map for the three named lookups below: the duplicate
      -- rejection first keeps this exactly the old association-list
      -- verdict (duplicate names refuse before any lookup runs).
      envMap = Map.fromList entries
  in not (null entries)
      && length entries <= maxEnvCount
      && Set.size (Set.fromList names) == length names
      && all validEnvName names
      && all validEnvValue values
      && sum (map (\(name, value) -> length name + length value + 1) entries) <= 16384
      && ("LANG" `elem` names || "LC_ALL" `elem` names)
      && validPathEnv envMap
      && validHomeEnv inputs envMap
      && validTmpEnv inputs envMap

splitOn :: Char -> String -> [String]
splitOn delimiter = go []
  where
    go current [] = [reverse current]
    go current (char : rest)
      | char == delimiter = reverse current : go [] rest
      | otherwise = go (char : current) rest

validStageInputs :: StageInputs -> Bool
validStageInputs inputs =
  validPathList (readablePaths inputs)
    && validPathList (writableRoots inputs)
    && validPathList (allowedExecs inputs)
    && envExecutable `elem` allowedExecs inputs
    && sandboxExecutable `elem` allowedExecs inputs
    && validPinnedEnv inputs

validArgv :: [String] -> Bool
validArgv argv = case argv of
  [] -> False
  executable : args ->
    validAbsolutePath executable
      && length argv <= maxArgCount
      && all validArg argv
      && sum (map length argv) <= maxArgvChars
      && all (not . null) args
  where
    validArg arg =
      not (null arg)
        && length arg <= maxArgChars
        && not (hasNul arg)

validProfileLocation :: StageInputs -> FilePath -> Bool
validProfileLocation inputs profile =
  validProfilePath profile
    && not (any (withinRoot profile) (writableRoots inputs))

quotePath :: FilePath -> String
quotePath path = "\"" ++ path ++ "\""

readRule :: FilePath -> [String]
readRule path =
  [ "(allow file-read* (literal " ++ quotePath path ++ "))"
  , "(allow file-read* (subpath " ++ quotePath path ++ "))"
  , "(allow file-read-metadata (literal " ++ quotePath path ++ "))"
  , "(allow file-read-metadata (subpath " ++ quotePath path ++ "))"
  ]

writeRule :: FilePath -> [String]
writeRule root =
  [ "(allow file-write* (subpath " ++ quotePath root ++ "))"
  , "(allow file-read-metadata (literal " ++ quotePath root ++ "))"
  , "(allow file-read-metadata (subpath " ++ quotePath root ++ "))"
  ]

execRule :: FilePath -> String
execRule executable = "(allow process-exec (literal " ++ quotePath executable ++ "))"

-- | Shared deny-led header: every rendered policy starts here, and the
-- deny-only fallback is exactly this block. Shared so the generic and
-- Darwin renderers cannot drift apart; outputs are byte-identical to
-- the previous inline literals.
policyHeader :: [String]
policyHeader = ["(version 1)", "(deny default)", "(deny network*)"]

-- | The deny-only fallback for malformed inputs.
denyOnlyPolicy :: String
denyOnlyPolicy = unlines policyHeader

renderPolicy :: StageInputs -> String
renderPolicy inputs = unlines $
  policyHeader
    ++ concatMap readRule (readablePaths inputs)
    ++ concatMap writeRule (writableRoots inputs)
    ++ map execRule (allowedExecs inputs)

-- | A malformed input set renders an inert policy. The launch wrapper also
-- refuses it, but this keeps callers of the pure renderer fail-closed.
compilerPolicy :: StageInputs -> String
compilerPolicy inputs
  | validStageInputs inputs = renderPolicy inputs
  | otherwise = denyOnlyPolicy

-- | FIXED macOS Darwin runtime baseline, mirrored from the established
-- Goal 0005 'jvm_sandbox.py' rules. This is the documented platform
-- prerequisite set, applied as one group: the current pair measurement
-- (complete profile runs; omit-root-only fails pre-JVM) proves root
-- necessity within the whole profile, not each line individually
-- necessary. Order matters (a later rule wins): the 'kern.proc' deny
-- follows the 'sysctl-read' allow, so hardware telemetry reads keep
-- working while that one sysctl prefix is denied.
--
-- Bounds carried from the established profile (see 'jvm_sandbox.py'):
-- the 'kern.proc' prefix deny blocks the JDK 'ProcessHandle' route
-- only — process and command-line visibility through other routes is
-- still observed, and broad 'mach*' reach is UNQUALIFIED for native
-- frontend/TH/plugin children (the historical Loader allowlist
-- rationale does not carry over). 'file-read-metadata' is global and
-- unscoped; '/' itself is listable through the root literal but only
-- as itself (a literal, never a subpath); CoreServices reads are
-- content reads of system version data. Outside the named inputs, the
-- fixed root listing, and CoreServices, CONTENT reads still refuse;
-- writes, network, and pinned-exec denials are unchanged. This grants
-- the documented platform prerequisites — it is not stronger
-- confinement and not a release qualification.
darwinRuntimeBaseline :: [String]
darwinRuntimeBaseline =
  [ "(allow sysctl-read)"
  , "(deny sysctl-read (sysctl-name-prefix \"kern.proc\"))"
  , "(allow mach*)"
  , "(allow file-read-metadata)"
  , "(allow file-read* (literal \"/\"))"
  , "(allow file-read* (subpath \"/System/Library/CoreServices\"))"
  ]

renderDarwinRuntimePolicy :: StageInputs -> String
renderDarwinRuntimePolicy inputs = unlines $
  policyHeader
    ++ darwinRuntimeBaseline
    ++ concatMap readRule (readablePaths inputs)
    ++ concatMap writeRule (writableRoots inputs)
    ++ map execRule (allowedExecs inputs)

-- | The production macOS current-profile renderer: the SAME validation
-- and deny-only fallback as 'compilerPolicy', plus the fixed Darwin
-- runtime baseline above. The generic 'compilerPolicy' stays the
-- baseline-free strict seam; callers choose explicitly. Never add "/"
-- to 'readablePaths' to obtain the root literal: 'readRule' would emit
-- a subpath grant over the whole filesystem, and validation refuses
-- "/" in path lists fail-closed.
compilerPolicyWithDarwinRuntime :: StageInputs -> String
compilerPolicyWithDarwinRuntime inputs
  | validStageInputs inputs = renderDarwinRuntimePolicy inputs
  | otherwise = denyOnlyPolicy

-- | Frontend-only macOS current-profile renderer: EXACTLY the Darwin
-- runtime policy above plus one appended @(allow process-fork)@
-- line followed by the single numeric-FD read-data line from
-- 'frontendPipeFdReadRule'. Valid inputs render the same bytes as
-- 'compilerPolicyWithDarwinRuntime' with the fork line followed by
-- the numeric-FD line last;
-- invalid inputs render the existing deny-only fallback with NO
-- fork line and NO numeric-FD line. Reversible candidate: the generic
-- 'compilerPolicy' and
-- 'compilerPolicyWithDarwinRuntime' outputs are byte-unchanged, and
-- only the frontend staging call selects this renderer.
compilerPolicyWithDarwinFrontend :: StageInputs -> String
compilerPolicyWithDarwinFrontend inputs
  | validStageInputs inputs = renderDarwinRuntimePolicy inputs ++ "(allow process-fork)\n" ++ unlines frontendPipeFdReadRule
  | otherwise = denyOnlyPolicy

-- | Prefix the tool argv with a clean environment and one sandbox invocation.
-- Values are argv elements, not shell text; the original tool argv is retained.
wrapStageArgv :: StageInputs -> FilePath -> [String] -> Either String [String]
wrapStageArgv inputs profile argv
  | not (validStageInputs inputs) = Left "stage inputs contain invalid paths or an unsafe pinned environment"
  | not (validProfileLocation inputs profile) = Left "policy path must be canonical, absolute, safe, and outside writable roots"
  | not (validArgv argv) = Left "tool argv must be absolute and contain bounded, nonempty, NUL-free arguments"
  | not (hasAllowedExecutable (allowedExecs inputs) argv) = Left "tool executable is not in the explicit executable allowlist"
  | otherwise = Right $
      [envExecutable, "-i"]
        ++ map renderEnv (pinnedEnv inputs)
        ++ [sandboxExecutable, "-f", profile]
        ++ argv
  where
    renderEnv (name, value) = name ++ "=" ++ value
    hasAllowedExecutable allowed args = case args of
      executable : _ -> executable `elem` allowed
      [] -> False
