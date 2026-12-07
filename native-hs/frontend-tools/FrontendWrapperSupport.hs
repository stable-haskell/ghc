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
--
-- See Note [B3 Frontend Tools Perf] in FrontendProducer.
-- Note [W185 Multiunit frontend forwarding]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- Upstream @testlib.simple_build@'s units branch emits @--make@ with one
-- @-unit @@<file>@ pair per home unit (for example @-unit @@unitB@ or
-- @-unit @@t25139/u1@). The helpers below mirror the driver's
-- @_split_unit_pairs@\/@_is_unit_file_value@ contract
-- (@scripts\/ghc_jvm.py@): strict @@@file@ grammar validation plus
-- adjacent pair splitting, fail-closed. A bare unit id without @@@@
-- names no expandable file, and dash-led, absolute, traversing, empty,
-- or control-byte-carrying values never reach the filesystem: they
-- refuse with a reason instead. Anything that is not an exact @-unit@
-- pair (including the @=@-joined spelling, which has no GHC @SepArg@
-- precedent) rides into the leftovers for the caller's usage-error
-- path, exactly like the driver lane.
module FrontendWrapperSupport
  ( wrapperSupportFiles
  , wrapperSupportExecutables
  , supportPathBound
  , maxWrapperBytes
  , isUnitFileValue
  , splitUnitPairs
  ) where

import Data.Char (isAscii, isAlphaNum)
import Data.List (isPrefixOf, sort, stripPrefix)
import System.FilePath ((</>), normalise, splitDirectories)

maxWrapperBytes :: Int
maxWrapperBytes = 262144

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

-- | Whether @value@ is a @-unit @@<file>@ response-file reference:
-- exactly @@@@ followed by a relative path whose components share the
-- single directory-component grammar @[A-Za-z0-9_][A-Za-z0-9_.\-]*@.
-- No NUL\/CR\/LF, no whitespace, never dash-led (a flag is never eaten
-- as the file), never absolute, and no @.@ \/ @..@ \/ empty components
-- (no traversal out of the invocation directory).
--
-- See Note [W185 Multiunit frontend forwarding].
isUnitFileValue :: String -> Bool
isUnitFileValue ('@' : rest) = validUnitRelPath rest
isUnitFileValue _ = False

-- | The relative path behind a @-unit @@<file>@ reference: nonempty,
-- never dash-led or absolute, free of whitespace and control bytes,
-- with every @/@-separated component in the unit grammar.
validUnitRelPath :: String -> Bool
validUnitRelPath [] = False
validUnitRelPath path@(c : _)
  = c /= '-'
    && c /= '/'
    && all validUnitByte path
    && all validUnitComp (splitComps path)

-- | Bytes admitted anywhere in a unit file reference: anything but
-- whitespace and control bytes (@/@ rides as the separator; structure
-- is checked per component).
validUnitByte :: Char -> Bool
validUnitByte c
  = c /= '\0' && c /= '\r' && c /= '\n' && c /= ' ' && c /= '\t'

-- | One @/@-separated component: @[A-Za-z0-9_][A-Za-z0-9_.\-]*@. The
-- head class excludes @.@ and @-@, so @.@, @..@, and empty components
-- (from @\/\/@, a leading @/@, or a trailing @/@) all refuse.
validUnitComp :: String -> Bool
validUnitComp [] = False
validUnitComp (c : cs) = validUnitHead c && all validUnitTail cs

validUnitHead :: Char -> Bool
validUnitHead c = isAscii c && (isAlphaNum c || c == '_')

validUnitTail :: Char -> Bool
validUnitTail c = validUnitHead c || c == '.' || c == '-'

-- | Split a relative path on @/@ keeping empty components (so @a\/\/b@
-- refuses in 'validUnitComp' instead of silently collapsing).
splitComps :: String -> [String]
splitComps "" = [""]
splitComps s = case break (== '/') s of
  (comp, []) -> [comp]
  (comp, _ : rest) -> comp : splitComps rest

-- | Pull adjacent @-unit <value>@ pairs out of frontend extras.
-- Returns the unit values in order plus the remaining flags untouched.
-- A trailing lone @-unit@ or an empty value refuses with the missing
-- wording; a value that is not a @@@<file>@ reference refuses with
-- guidance. Anything else rides into the leftovers, fail-open
-- nowhere: the caller owns the usage-error path.
--
-- See Note [W185 Multiunit frontend forwarding].
splitUnitPairs :: [String] -> Either String ([String], [String])
splitUnitPairs = go [] []
  where
    go units rest [] = Right (reverse units, reverse rest)
    go units rest ("-unit" : value : toks)
      | null value = Left missingUnitValue
      | not (isUnitFileValue value) = Left (badUnitValue value)
      | otherwise = go (value : units) rest toks
    go _ _ ["-unit"] = Left missingUnitValue
    go units rest (tok : toks) = go units (tok : rest) toks

missingUnitValue :: String
missingUnitValue =
  "-unit needs one nonempty value, got a trailing -unit with nothing after it"

badUnitValue :: String -> String
badUnitValue value =
  "-unit needs a @file response-file value like @unitB, got: " ++ show value

supportPathBound :: [FilePath] -> FilePath -> Bool
supportPathBound roots path = case storeRoot path of
  -- B3: one sorted copy, one ordered probe; identical verdicts.
  Just root -> orderedMember (sort roots) root
  Nothing -> False

wrapperSupportFiles :: [FilePath] -> FilePath -> Either String (FilePath, FilePath)
wrapperSupportFiles roots wrapper = case storeRoot wrapper of
  Just root
    -- B3: one sorted copy probed once instead of a per-root guard
    -- comprehension; the 'elem' verdict is preserved exactly
    -- (duplicate recorded roots still admit, as before).
    | orderedMember (sort roots) root && wrapper == root </> "bin/clang" ->
        Right (root </> "nix-support/orig-cc", root </> "nix-support/utils.bash")
  _ -> Left "clang wrapper is not bin/clang in a recorded immutable runtime root"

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

compilerCall :: String -> Either String FilePath
compilerCall text = selectOnce
  "underlying clang response-file call must appear exactly once"
  pick
  text
  where
    pick trimmed = case stripSuffix " \"@$responseFile\"" trimmed of
      Just path | "/nix/store/" `isPrefixOf` path -> Just path
      _ -> Nothing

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
  require (storeRoot compiler == Just compilerRoot && inRoots compiler)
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
  require (atBin mktemp "mktemp" && atBin remove "rm"
    && storeRoot mktemp == storeRoot remove)
    "response-file creation and cleanup are not the paired coreutils paths"
  require (atBin expand "expand-response-params")
    "unsupported response argument helper name"
  let paths = [mktemp, remove, compiler, expand]
  require (all inRoots paths)
    "clang wrapper executable is outside recorded runtime roots"
  pure paths
  where
    require True _ = Right ()
    require False why = Left why
