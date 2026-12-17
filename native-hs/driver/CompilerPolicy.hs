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
  , compilerPolicyWithDarwinFrontendFd
  , darwinRuntimeBaseline
  , wrapStageArgv
  , maxPathCount
  , withinRoot
    -- * Total path-list scanners (single strict pass each)
  , scanPaths
  , validPathList
  ) where

import CompilerFrontendPipePolicy (frontendPipeFdReadRule, frontendPipeFdReadRuleFor)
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

-- Note [B3 Driver Sub-B3 Policy Perf]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- The input-size-dependent validation and rendering loops in this
-- module are linearized without changing a single verdict, byte, or
-- refusal:
--
-- * 'validPathList' decides count, total bytes, and per-path
--   validity in one explicit strict recursion ('scanPaths') instead
--   of four separate traversals ('length', 'sum'\/'map', 'all', plus
--   the 'length' inside the probe); duplication stays with the
--   'hasNoDuplicates' set-insertion probe, so the whole verdict costs
--   three traversals instead of six.
-- * 'validPinnedEnv' walks count, total bytes, name\/value validity,
--   the LANG\/LC_ALL presence bit, and the name set in one strict
--   pass instead of six traversals; the association map for the
--   PATH\/HOME\/TMPDIR lookups is still built once, as before.
-- * 'validArgv' fuses the count, byte-total, and per-argument checks
--   into one strict pass with one 'length' per argument instead of
--   three traversals.
-- * 'renderPolicy' and 'renderDarwinRuntimePolicy' emit through one
--   right-nested 'ShowS' spine instead of an intermediate concatenated
--   rule list plus 'unlines'; outputs are byte-identical.
--
-- No flag, no toggle, no benchmark-name rule: every rule is keyed on
-- list\/set shapes and literal spellings only.

-- | One explicit strict recursion collecting the path-list
-- statistics the verdict shares: element count, total bytes, and the
-- conjunction of per-path validity. Duplication stays with the
-- 'hasNoDuplicates' set-insertion probe below, so the whole verdict
-- costs three traversals instead of six.
-- See Note [B3 Driver Sub-B3 Policy Perf].
scanPaths :: [FilePath] -> (Int, Int, Bool)
scanPaths = go (0, 0, True)
  where
    go :: (Int, Int, Bool) -> [FilePath] -> (Int, Int, Bool)
    go acc [] = acc
    go acc (path : rest) =
      let acc' = step acc path
      in acc' `seq` go acc' rest
    step (count, total, ok) path =
      let count' = count + 1
          total' = total + length path
          ok' = ok && validProfilePath path
      in count' `seq` total' `seq` ok' `seq` (count', total', ok')

-- | Darwin alias canonicalization for comparisons only (rendered
-- policies keep the caller's spelling): @\/tmp@, @\/var@ and @\/etc@
-- are symlinks to their @\/private@ forms, so lexical equality
-- without this mapping both refuses a @TMPDIR@\/@HOME@ spelled
-- @\/tmp\/...@ under a @\/private\/tmp\/...@ root and accepts a
-- profile spelled through the alias of a writable root. Other
-- symlinks still require the caller's filesystem binding (see the
-- module header); this mapping never widens a grant.
canonicalAlias :: FilePath -> FilePath
canonicalAlias path
  | path == "/tmp" = "/private/tmp"
  | "/tmp/" `isPrefixOf` path = "/private/tmp" ++ drop 4 path
  | path == "/var" = "/private/var"
  | "/var/" `isPrefixOf` path = "/private/var" ++ drop 4 path
  | path == "/etc" = "/private/etc"
  | "/etc/" `isPrefixOf` path = "/private/etc" ++ drop 4 path
  | otherwise = path

-- | Duplicate probe over a path list: exactly the old quadratic
-- duplicate-scan verdict, decided by one set-insertion pass, over
-- alias-canonical forms so @\/tmp\/x@ and @\/private\/tmp\/x@
-- collide as the duplicate they are.
hasNoDuplicates :: [FilePath] -> Bool
hasNoDuplicates paths =
  Set.size (Set.fromList (map canonicalAlias paths)) == length paths

-- | Fused verdict over a path list: count, total bytes, and
-- per-path validity from one shared strict left fold, plus the
-- set-insertion duplicate probe. Verdicts are identical to the old
-- 'length'\/'sum'\/'all'\/duplicate-probe conjunction, including
-- refusal on the empty list. See Note [B3 Driver Sub-B3 Policy Perf].
validPathList :: [FilePath] -> Bool
validPathList paths = case scanPaths paths of
  (count, total, ok)
    | count == 0 -> False
    | count > maxPathCount -> False
    | total > maxPathListChars -> False
    | not ok -> False
    | otherwise -> hasNoDuplicates paths

-- | True when the first canonical path is the second path or lies beneath it.
-- Decided without allocating the @root ++ "/"@ prefix per comparison.
-- Both sides are alias-canonicalized first (see 'canonicalAlias').
withinRoot :: FilePath -> FilePath -> Bool
withinRoot path root = go (canonicalAlias path) (canonicalAlias root)
  where
    go p r
      | r == "/" = "/" `isPrefixOf` p
      | otherwise =
          p == r
            || (r `isPrefixOf` p && sepAt (drop (length r) p))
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

validPathEnv :: Map.Map String String -> Bool
validPathEnv envMap = case Map.lookup "PATH" envMap of
  Nothing -> False
  Just pathValue ->
    let entries = splitOn ':' pathValue
    in not (null entries) && all validPathEntry entries && hasNoDuplicates entries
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

-- | One explicit strict recursion over the pinned environment:
-- entry count, total name\/value bytes, name\/value validity, the
-- LANG\/LC_ALL presence bit, and the name set for the duplicate
-- probe, in a single pass instead of six traversals. Verdicts are
-- identical to the old conjunction, including refusal on the empty
-- environment. See Note [B3 Driver Sub-B3 Policy Perf].
scanEnv :: [(String, String)] -> (Int, Int, Bool, Bool, Bool, Set.Set String)
scanEnv = go (0, 0, True, True, False, Set.empty)
  where
    go :: (Int, Int, Bool, Bool, Bool, Set.Set String)
       -> [(String, String)]
       -> (Int, Int, Bool, Bool, Bool, Set.Set String)
    go acc [] = acc
    go acc (entry : rest) =
      let acc' = step acc entry
      in acc' `seq` go acc' rest
    step (count, total, namesOk, valuesOk, hasLang, nameSet) (name, value) =
      let count' = count + 1
          total' = total + length name + length value + 1
          namesOk' = namesOk && validEnvName name
          valuesOk' = valuesOk && validEnvValue value
          hasLang' = hasLang || name == "LANG" || name == "LC_ALL"
          nameSet' = Set.insert name nameSet
      in count' `seq` total' `seq` namesOk' `seq` valuesOk' `seq` hasLang' `seq`
         (count', total', namesOk', valuesOk', hasLang', nameSet')

validPinnedEnv :: StageInputs -> Bool
validPinnedEnv inputs =
  let entries = pinnedEnv inputs
      -- One shared map for the three named lookups below: the duplicate
      -- rejection first keeps this exactly the old association-list
      -- verdict (duplicate names refuse before any lookup runs).
      envMap = Map.fromList entries
      (count, total, namesOk, valuesOk, hasLang, nameSet) = scanEnv entries
  in count > 0
      && count <= maxEnvCount
      && Set.size nameSet == count
      && namesOk
      && valuesOk
      && total <= 16384
      && hasLang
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

-- | The pinned launcher executables ('envExecutable' and
-- 'sandboxExecutable', the fixed prefix every wrapped stage runs
-- through) may not live at or beneath a writable root: a stage that
-- can write there could replace the very launcher the profile relies
-- on. Staged tool executables under a stage root remain allowed --
-- that is the established staged-frontend shape. Refusal is
-- fail-closed in every renderer and in 'wrapStageArgv' via
-- 'validStageInputs'.
noExecUnderWritable :: StageInputs -> Bool
noExecUnderWritable inputs =
  not (any (\exe -> any (withinRoot exe) (writableRoots inputs))
            [envExecutable, sandboxExecutable])

validStageInputs :: StageInputs -> Bool
validStageInputs inputs =
  validPathList (readablePaths inputs)
    && validPathList (writableRoots inputs)
    && validPathList (allowedExecs inputs)
    && noExecUnderWritable inputs
    && envExecutable `elem` allowedExecs inputs
    && sandboxExecutable `elem` allowedExecs inputs
    && validPinnedEnv inputs

-- | Fused single-pass argv verdict: element count, byte total, and
-- the per-argument checks in one strict traversal with one 'length'
-- per argument instead of three traversals. Verdicts are identical
-- to the old conjunction, including the executable absolute-path
-- gate and the empty-argv refusal.
-- See Note [B3 Driver Sub-B3 Policy Perf].
validArgv :: [String] -> Bool
validArgv argv = case argv of
  [] -> False
  executable : _ ->
    validAbsolutePath executable && go (0 :: Int) (0 :: Int) argv
  where
    go count chars [] = count <= maxArgCount && chars <= maxArgvChars
    go count chars (arg : rest) =
      let n = length arg
          count' = count + 1
          chars' = chars + n
      in count' `seq` chars' `seq`
         not (null arg) && n <= maxArgChars && not (hasNul arg) && not (hasControl arg)
           && go count' chars' rest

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

-- | Render lines through one right-nested 'ShowS' spine instead of
-- an intermediate concatenated rule list plus 'unlines':
-- byte-identical output (every line terminated by exactly one
-- newline, including the empty policy). See Note [B3 Driver Sub-B3
-- Policy Perf].
renderPolicyLines :: [String] -> ShowS
renderPolicyLines = foldr (\line rest -> (line ++) . ('\n' :) . rest) id

-- | Fold one rule list into a 'ShowS' tail, preserving order.
-- See Note [B3 Driver Sub-B3 Policy Perf].
emitRuleList :: (a -> [String]) -> [a] -> ShowS -> ShowS
emitRuleList rule paths rest =
  foldr (\path acc -> renderPolicyLines (rule path) . acc) rest paths

-- | Shared rule-body spine for the two renderers: read rules, write
-- rules, then exec rules, each in input order.
-- See Note [B3 Driver Sub-B3 Policy Perf].
emitPolicyBody :: StageInputs -> ShowS
emitPolicyBody inputs =
  emitRuleList readRule (readablePaths inputs)
    (emitRuleList writeRule (writableRoots inputs)
      (emitRuleList singleExec (allowedExecs inputs) id))
  where
    singleExec exec = [execRule exec]

renderPolicy :: StageInputs -> String
renderPolicy inputs = (renderPolicyLines policyHeader . emitPolicyBody inputs) ""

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
renderDarwinRuntimePolicy inputs =
  ( renderPolicyLines policyHeader
    . renderPolicyLines darwinRuntimeBaseline
    . emitPolicyBody inputs
  ) ""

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

-- | Per-descriptor frontend renderer for composable pipes: the Darwin
-- frontend profile narrowed to one validated numeric descriptor (see
-- 'frontendPipeFdReadRuleFor'). An out-of-range descriptor refuses to
-- the same deny-only fallback as invalid stage inputs -- no fork line
-- and no numeric-FD line are rendered. Existing renderers above are
-- byte-unchanged.
compilerPolicyWithDarwinFrontendFd :: Int -> StageInputs -> String
compilerPolicyWithDarwinFrontendFd fd inputs
  | not (validStageInputs inputs) = denyOnlyPolicy
  | otherwise = case frontendPipeFdReadRuleFor fd of
      Just rule -> renderDarwinRuntimePolicy inputs ++ "(allow process-fork)\n" ++ unlines rule
      Nothing -> denyOnlyPolicy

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
