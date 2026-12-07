-- SPDX-License-Identifier: Apache-2.0
-- Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
-- | Pure assembler exec-chain policy for the sandboxed frontend child.
--
-- U9 evidence: the accepted frontend shells out to the pinned @clang@
-- assembler through @posix_spawnp@ (PATH lookup), and the sandbox
-- denied it with EPERM because the stage @allowedExecs@ named only
-- the supervisor, the frontend, and the sandbox tools. The pinned
-- clang is a store script (@#!@ interpreter line), so the exact
-- chain -- the tool spelling plus each derived interpreter,
-- outermost first -- must be granted explicitly and finitely.
--
-- This module performs NO IO and grants nothing itself: the caller
-- (SourceToJar) owns every filesystem observation -- first-hit probe
-- across the recorded tools dirs (regular file plus executable bit,
-- mirroring the installer seed test), bounded head reads, and
-- canonicalization through 'resolveExecTarget'. The helpers here
-- decide only the pure policy: the pinned assembler name, the chain
-- depth bound, and one chain-step parse. A missing, unusable, or
-- overlong chain refuses fail-closed at the call site; it never
-- surfaces as a sandbox spawn EPERM.
--
-- Observed-at-use versus trusted: this policy validates chain SHAPE
-- only. Which store roots are trusted stays an installer/discovery
-- obligation (producer seeds, digest binding); nothing here invents
-- a tool, consults ambient PATH, or guesses a layout.
--
-- See Note [B3 Frontend Tools Perf] in FrontendProducer.
-- Note [W185 Unit relative-path normalization]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- A @-unit @@<file>@ unit's module targets and @-i@ dirs are relative
-- paths resolved against the unit's @-working-dir@ offset (or the
-- invocation directory when the unit names none), the way GHC offsets
-- relative paths (@augmentByWorkingDirectory@). The helpers below do
-- the pure lexical layer of that resolution: collapse duplicate
-- separators, drop single dots, resolve interior double dots, and
-- refuse fail-closed what cannot name a file below its anchor --
-- absolute paths, empty spellings, NUL\/CR\/LF bytes, and @..@
-- escapes above the anchor. Existence stays the caller's IO (first-hit
-- probe across the recorded tools dirs, mirroring the assembler
-- chain); nothing here touches the filesystem or invents a tool.
module FrontendExecBinding
  ( assemblerName
  , linkerMergeName
  , maxChainDepth
  , ChainStep (..)
  , chainStep
  , normalizeUnitRelPath
  , anchorUnitPath
  ) where

import Data.Char (isSpace)
import Data.List (intercalate)
import System.FilePath (takeFileName)

-- | Declared GHC assembler driver spawned by the accepted frontend
-- through @--make -no-link@ codegen. The repo build tree already
-- contracts @$TOOLS_DIR/clang@, and GHC resolves the builder through
-- the pinned stage PATH, so the binding mirrors that exact PATH-order
-- first hit. This names the lookup only; existence, usability, and
-- the chain itself are established by the caller per run.
assemblerName :: String
assemblerName = "clang"

-- | Declared GHC merge-objects driver spawned by the accepted frontend
-- through the @Merge objects command@ setting. The pinned value is the
-- bare name @ld@, resolved through the same PATH-order first hit across
-- the recorded tools dirs as the assembler. Existence, usability, and
-- the chain itself are established by the caller per run with the same
-- 'chainStep' and 'maxChainDepth' machinery.
linkerMergeName :: String
linkerMergeName = "ld"

-- | Maximum chain links: the tool invocation plus at most three
-- interpreters. The observed pinned chain is two (clang wrapper plus
-- its store bash); the bound leaves room for one intermediate
-- wrapper without opening an unbounded walk. Anything deeper
-- refuses instead of truncating silently.
maxChainDepth :: Int
maxChainDepth = 4

-- | One pure chain-step decision for a single observed target head:
-- a direct binary needs no further entry; an absolute interpreter
-- (or an absolute @env@ payload) is the next link; a relative @env@
-- payload is returned for the caller to resolve through the same
-- first-hit probe that found the tool (PATH-order, no ambient
-- lookup). Malformed lines refuse with a reason naming the defect.
data ChainStep
  = ChainBinary
  | ChainNext FilePath
  | ChainEnvPayload String
  deriving (Eq, Show)

-- | Parse at most the first line of observed head bytes. A @CRLF@
-- carriage is stripped by word-splitting; an empty, relative, or
-- payload-less line refuses. Only the first line is ever consulted,
-- so later content cannot widen the grant.
--
-- B3: the first-line fields are extracted in one left-to-right pass
-- (stop at newline, split on 'isSpace' runs) instead of 'takeWhile'
-- plus 'words' re-traversal. 'isSpace' treats @\\r@ as a separator
-- exactly like 'words', so the CRLF semantics are unchanged.
chainStep :: String -> Either String ChainStep
chainStep bytes
  | not (isBang bytes) = Right ChainBinary
  | otherwise = case firstLineFields (drop 2 bytes) of
      [] -> Left "empty shebang line"
      (interp : rest)
        | takeFileName interp == "env" -> case rest of
            [] -> Left "env shebang without payload"
            (payload : _) -> Right (ChainEnvPayload payload)
        | isAbsolute interp -> Right (ChainNext interp)
        | otherwise -> Left ((showString "non-absolute script interpreter: " . showString interp) "")
  where
    isBang ('#' : '!' : _) = True
    isBang _ = False
    isAbsolute ('/' : _) = True
    isAbsolute _ = False

-- | Lexically normalize a unit-relative path: collapse duplicate
-- separators, drop single dots, resolve interior double dots against
-- the components already seen. Refuses fail-closed on empty spellings,
-- absolute paths, NUL\/CR\/LF bytes, and @..@ escapes above the anchor;
-- a spelling that names nothing below its anchor (such as @.@ alone)
-- refuses as well. The result never starts with @.\/@ and never
-- contains @\/\/@, @\/.\/@, or @\/..\/@.
--
-- See Note [W185 Unit relative-path normalization].
normalizeUnitRelPath :: String -> Either String String
normalizeUnitRelPath [] = Left "unit path is empty"
normalizeUnitRelPath path@('/' : _)
  = Left ("unit path must be relative, got absolute: " ++ show path)
normalizeUnitRelPath path
  | any isBadByte path =
      Left ("unit path carries a forbidden byte: " ++ show path)
  | otherwise = case push [] (splitRel path) of
      Left why -> Left why
      Right [] -> Left ("unit path names no file below its anchor: " ++ show path)
      Right comps -> Right (intercalate "/" comps)
  where
    isBadByte c = c == '\0' || c == '\r' || c == '\n'
    push acc [] = Right (reverse acc)
    push acc (c : cs)
      | null c || c == "." = push acc cs
      | c == ".." = case acc of
          [] -> Left ("unit path escapes its anchor: " ++ show path)
          _ : bs -> push bs cs
      | otherwise = push (c : acc) cs

-- | Split a relative path on @/@ keeping empty and dot components for
-- 'normalizeUnitRelPath' to judge (collapsing happens there, refusing
-- instead of guessing when the spelling escapes its anchor).
splitRel :: String -> [String]
splitRel "" = [""]
splitRel s = case break (== '/') s of
  (comp, []) -> [comp]
  (comp, _ : rest) -> comp : splitRel rest

-- | Anchor a normalized unit-relative spelling under a base offset:
-- the empty base is the invocation directory, any other base is a
-- unit @-working-dir@ offset that must itself normalize cleanly. The
-- joined spelling is normalized once more, so a base plus a relative
-- spelling can never smuggle an escape past the anchor.
--
-- See Note [W185 Unit relative-path normalization].
anchorUnitPath :: String -> String -> Either String String
anchorUnitPath base rel = do
  cleanBase <- if null base then Right "" else normalizeUnitRelPath base
  cleanRel <- normalizeUnitRelPath rel
  case cleanBase of
    "" -> Right cleanRel
    _ -> normalizeUnitRelPath (cleanBase ++ "/" ++ cleanRel)

-- | B3: single-pass first-line field splitter. Consumes characters
-- until the newline (or end of input); fields are maximal non-'isSpace'
-- runs, so separators -- including @\\r@ -- never leak into a field.
firstLineFields :: String -> [String]
firstLineFields = splitFields
  where
    splitFields [] = []
    splitFields ('\n' : _) = []
    splitFields (c : cs)
      | isSpace c = splitFields cs
      | otherwise = let (field, rest) = spanField cs in (c : field) : splitFields rest
    spanField [] = ([], [])
    spanField s@(c : cs)
      | c == '\n' = ([], s)
      | isSpace c = ([], cs)
      | otherwise = let (field, rest) = spanField cs in (c : field, rest)
