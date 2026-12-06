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
  ) where

import GHC.Driver.Daemon
  ( DaemonMode
  , classifyDaemonArgs
  , daemonUsage
  , ghcdVersion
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
