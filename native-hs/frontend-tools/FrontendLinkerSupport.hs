{-# LANGUAGE BangPatterns #-}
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
--
-- See Note [B3 Frontend Tools Perf] in FrontendProducer.
-- Note [W185 Multimod unit words]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- Each @-unit @@<file>@ response file holds one home unit's flags plus
-- its module targets, split the GHC response-file way (blank separation
-- with single\/double-quote and backslash handling, owned by the
-- response reader). The helpers below mirror the driver's
-- @_partition_unit_words@ contract (@scripts\/ghc_jvm.py@): value-taking
-- flags (GHC @SepArg@\/@HasArg@ shapes plus the unit-only
-- @-this-package-name@, @-working-dir@, and @-o@ spellings) consume the
-- next word -- even dash-led -- so @-this-unit-id b@ never leaks its
-- @b@ into the targets; the @=@-joined spelling and every other
-- dash-led word rides whole as one flag; a lone @-@ stays a target
-- word (GHC's stdin marker, reported loudly downstream). The flag
-- tables mirror @_FRONTEND_VALUE_FLAGS@, @_UNIT_VALUE_FLAGS@, and
-- @_OPT_BARE_FLAGS@ exactly; drift between the two languages is
-- policed by the w185 triad's differential corpus.
--
-- A unit graph with two home units claiming the same @-this-unit-id@
-- is never compiled: 'checkDuplicateUnitIds' refuses it fail-closed
-- before any session starts, so no unit silently shadows another.
module FrontendLinkerSupport
  ( linkerSupportFiles
  , linkerSupportExecutables
  , partitionUnitWords
  , unitIdsOf
  , checkDuplicateUnitIds
  , frontendValueFlags
  , unitValueFlags
  , optBareFlags
  ) where

import Data.Char (isAscii, isAlphaNum)
import Data.List (isPrefixOf, sort, stripPrefix)
import FrontendWrapperSupport (maxWrapperBytes, supportPathBound)
import System.FilePath ((</>), normalise, splitDirectories, takeDirectory)

storeRoot :: FilePath -> Maybe FilePath
storeRoot path = case splitDirectories path of
  "/" : "nix" : "store" : name : rest
    | normalise path == path
    , not (null rest)
    , all goodComp rest
    -- B3: the ASCII\/allowed-character scan is one early-exit pass
    -- instead of two separate 'all' traversals; the hash spelling uses
    -- range checks instead of a per-character 'elem' probe.
    , validPathChars path
    , let (hash, tailName) = splitAt 32 name
    , length hash == 32
    , all isNix32 hash
    , '-' : nonempty <- tailName
    , not (null nonempty)
    -> Just ("/nix/store" </> name)
  _ -> Nothing
  where
    goodComp p = not (null p) && p /= "." && p /= ".."

-- | B3: single early-exit left-to-right pass over the path bytes.
validPathChars :: String -> Bool
validPathChars [] = True
validPathChars (c : cs) =
  (isAscii c && (isAlphaNum c || isStorePathChar c)) && validPathChars cs
  where
    isStorePathChar d =
      d == '/' || d == '+' || d == '-' || d == '_' || d == '.'
        || d == '?' || d == '='

-- | B3: nix-base32 without @e@, @o@, @t@, @u@ as range checks: one
-- comparison chain per character instead of an 'elem' rescan.
isNix32 :: Char -> Bool
isNix32 c =
  ('0' <= c && c <= '9')
    || ('a' <= c && c <= 'd')
    || ('f' <= c && c <= 'i')
    || ('j' <= c && c <= 'n')
    || ('p' <= c && c <= 's')
    || ('v' <= c && c <= 'z')

-- | Support metadata for the pinned ld wrapper: the wrapper must be
-- @bin/ld@ in a recorded immutable runtime root. Returns the wrapper
-- itself (the bounded text the caller reads) and the existing
-- @nix-support/utils.bash@ carrying the shared response helper. The
-- real linker needs no separate metadata record: the response-link and
-- fallback call sites must name the same @bin/ld@ path instead.
linkerSupportFiles :: [FilePath] -> FilePath -> Either String (FilePath, FilePath)
linkerSupportFiles roots wrapper = case storeRoot wrapper of
  Just root
    -- B3: one strict counting pass over the roots replaces the guard
    -- comprehension; the exact singleton verdict is preserved
    -- (duplicate recorded roots still refuse, as before).
    | wrapper == root </> "bin/ld"
    , rootMatches root roots == 1
    , supportPathBound roots wrapper ->
        Right (wrapper, root </> "nix-support/utils.bash")
  _ -> Left "ld wrapper is not bin/ld in a recorded immutable runtime root"

-- | B3: single strict left pass counting recorded roots equal to the
-- candidate instead of building the full match list.
rootMatches :: FilePath -> [FilePath] -> Int
rootMatches root = go 0
  where
    -- Total: explicit strict recursion over roots (no bare 'foldl'').
    go :: Int -> [FilePath] -> Int
    go !n [] = n
    go !n (candidate : rest)
      | candidate == root = go (n + 1) rest
      | otherwise = go n rest

-- | B3: suffix probe without the double-'reverse' allocation: compare
-- the trailing segment in one pass and keep the shared prefix.
stripSuffix :: String -> String -> Maybe String
stripSuffix suffix value =
  let lv = length value
      ls = length suffix
  in if ls > lv
      then Nothing
      else case stripPrefix suffix (drop (lv - ls) value) of
        Just _ -> Just (take (lv - ls) value)
        Nothing -> Nothing

-- | B3: single-pass exact-once line selection with early duplicate
-- exit: at most the first hit is retained and the scan stops as soon
-- as a second hit appears, instead of building the full match list.
-- Verdicts are identical (exactly one hit succeeds).
selectOnce :: String -> (String -> Maybe String) -> String -> Either String String
selectOnce what pick text = finish (go (0 :: Int) Nothing (lines text))
  where
    finish :: (Int, Maybe String) -> Either String String
    finish (1, Just hit) = Right hit
    finish _ = Left what
    go :: Int -> Maybe String -> [String] -> (Int, Maybe String)
    go n found _
      | n > 1 = (n, found)
    go n found [] = (n, found)
    go n found (line : rest) = case pick (dropWhile (== ' ') line) of
      Just hit -> case found of
        Just _ -> go (n + 1) found rest
        Nothing ->
          let n' = n + 1
          in n' `seq` go n' (Just hit) rest
      Nothing -> go n found rest

-- Indentation is insignificant; all other bytes at a selected call site are
-- exact. Duplicate sites refuse instead of choosing one arbitrarily.
literal :: String -> String -> String -> String -> Either String FilePath
literal label prefix suffix text = do
  rest <- selectOnce (label ++ " call must appear exactly once") (stripPrefix prefix) text
  case stripSuffix suffix rest of
    Just path -> Right path
    Nothing -> Left (label ++ " call has an unsupported shape")

linkerCall :: String -> Either String FilePath
linkerCall text = selectOnce
  "underlying linker response-file call must appear exactly once"
  pick
  text
  where
    pick trimmed = case stripSuffix " \"@$responseFile\"" trimmed of
      Just path | "/nix/store/" `isPrefixOf` path -> Just path
      _ -> Nothing

-- | The direct fallback is a bare invocation (no @exec@ prefix), unlike
-- the clang fallback: the observed line is @<store>/bin/ld@ with a
-- space-backslash continuation. Only a store path qualifies; shell
-- builtins such as @printf@ end with the same continuation but never
-- match the store prefix.
linkerFallback :: String -> Either String FilePath
linkerFallback text = selectOnce
  "underlying linker direct call must appear exactly once"
  pick
  text
  where
    pick trimmed = case stripSuffix " \\" trimmed of
      Just path | "/nix/store/" `isPrefixOf` path -> Just path
      _ -> Nothing

-- | The wrapper pins @PATH@ to a store @bin@ dir before the rpath loop;
-- the observed line names exactly one store path. A later @PATH@
-- restore to a shell variable never matches the store prefix.
pathPin :: String -> Either String FilePath
pathPin text = selectOnce
  "linker PATH pin must appear exactly once"
  pick
  text
  where
    pick trimmed = case stripPrefix "PATH=\"" trimmed of
      Just rest -> case stripSuffix "\"" rest of
        Just path | "/nix/store/" `isPrefixOf` path -> Just path
        _ -> Nothing
      Nothing -> Nothing

-- | The pinned wrapper canonicalizes rpath dirs in two branches with
-- byte-identical bare @realpath -s@ lines; the pair is required as one
-- shape so a removed or rewritten canonicalizer refuses instead of
-- silently dropping the grant.
--
-- B3: one strict counting pass with early exit past two instead of
-- building the full match list; verdicts are identical.
rpathRealpath :: String -> Either String ()
rpathRealpath text = case go (0 :: Int) (lines text) of
  2 -> Right ()
  _ -> Left "linker rpath realpath calls must appear exactly twice"
  where
    go :: Int -> [String] -> Int
    go n _
      | n > 2 = n
    go n [] = n
    go n (line : rest)
      | dropWhile (== ' ') line == "if dir2=$(realpath -s \"$dir\"); then" = go (n + 1) rest
      | otherwise = go n rest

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
      -- B3: one sorted copy and one 'storeRoot' parse per path; the
      -- per-path probes below share them instead of rescanning the
      -- roots and re-parsing the store root at every site.
      sorted = sort roots
      inRoots path = case storeRoot path of
        Just root -> orderedMember sorted root
        Nothing -> False
      atBin path name = case storeRoot path of
        Just root -> path == root </> "bin" </> name
        Nothing -> False
  invoked <- linkerCall wrapperText
  fallback <- linkerFallback wrapperText
  expand <- literal "response argument helper" "readarray -d '' params < <(\""
    "\" \"$@\")" utilsText
  require (invoked == fallback)
    "linker call sites disagree on the underlying linker"
  require (atBin invoked "ld")
    "unsupported underlying linker name"
  require (atBin mktemp "mktemp" && atBin remove "rm"
    && storeRoot mktemp == storeRoot remove)
    "response-file creation and cleanup are not the paired coreutils paths"
  require (atBin expand "expand-response-params")
    "unsupported response argument helper name"
  let paths = [mktemp, remove, realpath, invoked, expand]
  require (all inRoots paths)
    "ld wrapper executable is outside recorded runtime roots"
  pure paths
  where
    require True _ = Right ()
    require False why = Left why

-- | B3: ordered single-pass membership over one sorted copy with
-- early exit (a sorted copy is O(N log N); the probe stops at the
-- first element past the target) instead of a repeated 'elem'
-- rescan. Verdicts are identical to 'elem'.
orderedMember :: [FilePath] -> FilePath -> Bool
orderedMember [] _ = False
orderedMember (x : xs) target = case compare target x of
  EQ -> True
  GT -> orderedMember xs target
  LT -> False

-- | GHC value-taking flags mirrored from @_FRONTEND_VALUE_FLAGS@
-- (@scripts\/ghc_jvm.py@, which mirrors @compiler\/GHC\/Driver\/Session.hs@).
--
-- See Note [W185 Multimod unit words].
frontendValueFlags :: [String]
frontendValueFlags =
  [ "-package", "-package-id", "-package-db", "-package-env"
  , "-hide-package", "-trust", "-distrust", "-ignore-package"
  , "-main-is", "-this-unit-id", "-with-rtsopts"
  , "-outputdir", "-odir", "-hidir", "-stubdir", "-dumpdir"
  , "-hiedir", "-hpcdir", "-tmpdir"
  , "-ohi", "-osuf", "-odsuf"
  , "-fplugin", "-fplugin-opt", "-fplugin-library", "-ffrontend-opt"
  , "-dinline-check", "-drule-check"
  , "-pgmL"
  ]

-- | Unit-only value-taking flags mirrored from @_UNIT_VALUE_FLAGS@: the
-- unit's package name, its relative-path offset (space form; the
-- @=@-joined form rides whole), and its own link\/output name (a
-- frontend detail, never the driver's @-o@).
--
-- See Note [W185 Multimod unit words].
unitValueFlags :: [String]
unitValueFlags = ["-this-package-name", "-working-dir", "-o"]

-- | Bare @-opt<phase>@ flags mirrored from @_OPT_BARE_FLAGS@ (GHC
-- @HasArg@: @-optc arg@ or glued @-optcarg@, plus the @=@-joined
-- spelling). Only the exact bare spelling takes a separate value.
--
-- See Note [W185 Multimod unit words].
optBareFlags :: [String]
optBareFlags =
  [ "-optlm", "-optlo", "-optlc", "-optlas", "-opti", "-optL"
  , "-optP", "-optJSP", "-optCmmP", "-optF", "-optc", "-optcxx"
  , "-opta", "-optl", "-optwindres"
  ]

-- | Split expanded unit words into @(flags, targets)@. Value-taking
-- flags consume the next word exactly like GHC's @SepArg@\/@HasArg@ --
-- even dash-led -- so @-this-unit-id b@ never leaks its @b@ into the
-- targets. The @=@-joined spelling and every other dash-led word rides
-- whole as one flag; a lone @-@ counts as a target word.
--
-- See Note [W185 Multimod unit words].
partitionUnitWords :: [String] -> ([String], [String])
partitionUnitWords = go [] []
  where
    go flags targets [] = (reverse flags, reverse targets)
    go flags targets (word : rest)
      | isValueFlag word, (val : rest') <- rest =
          go (val : word : flags) targets rest'
      | isDash word = go (word : flags) targets rest
      | otherwise = go flags (word : targets) rest
    isValueFlag w =
      w `elem` frontendValueFlags || w `elem` unitValueFlags || w `elem` optBareFlags
    isDash w = case w of
      '-' : _ : _ -> True
      _ -> False

-- | Collect @-this-unit-id@ values across one unit's flag words, in
-- order. The space form consumes the next word (even dash-led, exactly
-- like GHC's @SepArg@); the @=@-joined form contributes its suffix. A
-- trailing lone flag names no id here -- the frontend reports GHC's
-- own missing-argument error downstream.
--
-- See Note [W185 Multimod unit words].
unitIdsOf :: [String] -> [String]
unitIdsOf [] = []
unitIdsOf ("-this-unit-id" : val : rest) = val : unitIdsOf rest
unitIdsOf ("-this-unit-id" : []) = []
unitIdsOf (word : rest)
  | "-this-unit-id=" `isPrefixOf` word =
      drop (length "-this-unit-id=") word : unitIdsOf rest
  | otherwise = unitIdsOf rest

-- | Refuse a unit graph that claims one @-this-unit-id@ twice: the
-- second claim names the offender. Order is preserved on success.
--
-- See Note [W185 Multimod unit words].
checkDuplicateUnitIds :: [String] -> Either String [String]
checkDuplicateUnitIds ids = go ids []
  where
    go [] _ = Right ids
    go (x : xs) seen
      | x `elem` seen =
          Left ("duplicate -this-unit-id across home units: " ++ show x)
      | otherwise = go xs (x : seen)
