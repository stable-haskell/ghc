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
module FrontendExecBinding
  ( assemblerName
  , linkerMergeName
  , maxChainDepth
  , ChainStep (..)
  , chainStep
  ) where

import System.FilePath (isAbsolute, takeFileName)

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
chainStep :: String -> Either String ChainStep
chainStep bytes
  | take 2 bytes /= "#!" = Right ChainBinary
  | otherwise = case words (takeWhile (/= '\n') (drop 2 bytes)) of
      [] -> Left "empty shebang line"
      (interp : rest)
        | takeFileName interp == "env" -> case rest of
            [] -> Left "env shebang without payload"
            (payload : _) -> Right (ChainEnvPayload payload)
        | isAbsolute interp -> Right (ChainNext interp)
        | otherwise -> Left ("non-absolute script interpreter: " ++ interp)
