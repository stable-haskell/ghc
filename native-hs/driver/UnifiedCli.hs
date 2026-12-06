-- SPDX-License-Identifier: Apache-2.0
-- | Unified @ghc@ dispatch library: one in-process entrypoint for the
-- compiler pipeline and the resident daemon surfaces.
--
-- Daemon-shaped argv ('GHC.Driver.Daemon.classifyDaemonArgs') serves
-- the matching surface in-process through the linked daemon
-- implementation -- never by spawning an external @ghcd@ binary and
-- never through a Python subprocess. Any other argv shape is a
-- compiler invocation owned by the in-process compile pipeline.
-- See Note [Unified GHC dispatch].
module UnifiedCli
  ( unifiedVersion
  , unifiedUsage
  , UnifiedCmd (..)
  , classifyUnifiedArgs
  , CompilerJob (..)
  , daemonTokens
  , hasDaemonToken
  , classifyUnifiedEither
  , compilerJobOf
  ) where

import GHC.Driver.Daemon
  ( DaemonMode
  , classifyDaemonArgs
  , daemonUsage
  , ghcdVersion
  )
import UnifiedBackend
  ( UnifiedBackend
  , selectBackend
  )

-- Note [Unified GHC dispatch]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~
-- The unified @ghc@ binary folds the @ghcd@ daemon split in-process
-- (INV-COMP-007 Phase A): @ghc --lsp@, @--dap@, @--mcp [--seed FILE]...@,
-- @--version@, @--health@ and @--self-check@ classify to 'RunDaemon'
-- and are served by the same linked implementation as the legacy
-- @ghcd@ spellings, so CLI/LSP/DAP/MCP protocol parity holds by
-- construction (one classifier, one set of identity strings; see
-- Note [Unified daemon dispatch] in 'GHC.Driver.Daemon').
--
-- Everything else classifies to 'RunCompiler' and stays inside the
-- unified process: the dispatch layer performs no process spawn at
-- all (no @System.Process@, no Python interpreter), so the external
-- @ghcd@ binary split and the Python subprocess dependency are
-- eliminated structurally, not by convention. A bare @--daemon@
-- supervisor token is refused by both spellings today (it classifies
-- to neither a daemon mode nor a valid compile) pending the Phase-B
-- supervised resident; see Note [Unified daemon dispatch].
--
-- Callers render refusals ('Left') to stderr and exit nonzero without
-- starting any surface or compilation.
--
-- Phase A2 adds a fail-closed strict layer on top of the lenient
-- legacy fold without changing it: 'classifyUnifiedEither' maps
-- daemon shapes to 'Right (RunDaemon _)' and clean compiler argv to
-- 'Right (RunCompiler argv)' like the legacy
-- 'classifyUnifiedArgs', but argv carrying any daemon-only token
-- without matching a daemon shape (combined modes like @--lsp --dap@,
-- a daemon flag beside compiler operands, a bare or dangling
-- @--seed@, a bare @--daemon@) answers 'Left unifiedUsage', and
-- compiler argv carrying two distinct backend stubs (see Note
-- [Unified backend stubs] in 'UnifiedBackend') answers 'Left' naming
-- both spellings. 'compilerJobOf' resolves the same compiler argv to
-- a 'CompilerJob' carrying the selected backend alongside the raw
-- argv for the in-process compile pipeline. The legacy
-- 'classifyUnifiedArgs' keeps its total passthrough shape (every
-- non-daemon argv, including a bare @--daemon@ token and unknown
-- flags the compiler owns, answers 'RunCompiler') so the Phase-A
-- contract and its triad keep holding; new unified-@ghc@ entrypoints
-- use the strict layer. Both layers perform no spawn and read no
-- files; selection is pure and total.

-- | Version line: the single source is the daemon contract, so
-- @ghc --version@ and @ghcd --version@ print identical bytes.
unifiedVersion :: String
unifiedVersion = ghcdVersion

-- | Usage line: the single source is the daemon contract. Compiler
-- operands are owned by the compile pipeline; this line covers the
-- daemon fold that this module classifies.
unifiedUsage :: String
unifiedUsage = daemonUsage

-- | Classified unified invocation: 'RunDaemon' is served in-process
-- by the linked daemon implementation; 'RunCompiler' carries the raw
-- argv for the in-process compile pipeline.
-- See Note [Unified GHC dispatch].
data UnifiedCmd
  = RunDaemon DaemonMode
  | RunCompiler [String]
  deriving (Eq, Show)

-- | Classify raw unified-@ghc@ argv. Daemon-shaped argv answers
-- 'RunDaemon'; anything else (including a bare @--daemon@ token and
-- unknown flags, which are the compiler's to refuse with its own
-- diagnostic) answers 'RunCompiler' with the argv untouched.
-- Total: no shape throws and no refusal exits here; the compiler
-- pipeline owns its own diagnostics.
-- See Note [Unified GHC dispatch].
classifyUnifiedArgs :: [String] -> UnifiedCmd
classifyUnifiedArgs args = case classifyDaemonArgs args of
  Right mode -> RunDaemon mode
  Left _notDaemon -> RunCompiler args

-- | Classified compilation: the selected backend plus the untouched
-- argv (backend flags included) for the compile pipeline.
-- See Note [Unified GHC dispatch].
data CompilerJob = CompilerJob
  { cjBackend :: !UnifiedBackend
  , cjArgv :: ![String]
  } deriving (Eq, Show)

-- | Every token that only ever belongs to a daemon shape. Any argv
-- that carries one without matching a daemon shape is a mixed mode,
-- never a compilation.
-- See Note [Unified GHC dispatch].
daemonTokens :: [String]
daemonTokens =
  ["--daemon", "--lsp", "--dap", "--mcp", "--version", "--health", "--self-check", "--seed"]

-- | True when argv carries any daemon-only token.
-- See Note [Unified GHC dispatch].
hasDaemonToken :: [String] -> Bool
hasDaemonToken args = any (`elem` daemonTokens) args

-- | Strict fail-closed classification for unified-@ghc@ entrypoints.
-- Daemon-shaped argv answers 'Right (RunDaemon mode)'; clean
-- compiler argv answers 'Right (RunCompiler argv)' with the argv
-- untouched; mixed shapes answer 'Left unifiedUsage' and compiler
-- argv with two distinct backend stubs answers 'Left' naming both
-- spellings. Total: no shape throws and no refusal exits here.
-- See Note [Unified GHC dispatch].
classifyUnifiedEither :: [String] -> Either String UnifiedCmd
classifyUnifiedEither args = case classifyDaemonArgs args of
  Right mode -> Right (RunDaemon mode)
  Left _notDaemon
    | hasDaemonToken args -> Left unifiedUsage
    | otherwise -> case selectBackend args of
        Left conflict -> Left conflict
        Right _backend -> Right (RunCompiler args)

-- | Resolve compiler argv to the selected backend plus the untouched
-- argv for the in-process compile pipeline. Daemon-shaped argv is the
-- caller's to route to 'RunDaemon' first; this function only resolves
-- the backend selection.
-- See Note [Unified GHC dispatch].
compilerJobOf :: [String] -> Either String CompilerJob
compilerJobOf args = case selectBackend args of
  Left conflict -> Left conflict
  Right backend -> Right (CompilerJob backend args)
