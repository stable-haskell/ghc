-- SPDX-License-Identifier: Apache-2.0
-- Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
-- | Shared resident-daemon argv contract for the unified single binary.
--
-- 'classifyDaemonArgs' is the single source of truth for the accepted
-- @ghcd@\/@ghc@ daemon shapes; both the legacy @ghcd@ entrypoint and
-- the unified @ghc@ dispatch ('UnifiedCli') classify through it, so
-- protocol parity is structural rather than copied.
-- See Note [Unified daemon dispatch].
module GHC.Driver.Daemon
  ( ghcdVersion
  , ghcdHealth
  , daemonUsage
  , mcpProtocolVersion
  , DaemonMode (..)
  , classifyDaemonArgs
  , seedsOf
  ) where

-- Note [Unified daemon dispatch]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- The accepted daemon argv shapes are exactly one mode flag (@--daemon@,
-- @--lsp@, @--dap@, or @--mcp@, the latter additionally accepting any
-- number of @--seed FILE@ pairs) or exactly one probe flag (@--version@,
-- @--health@, or @--self-check@). Anything else (unknown flags, extra
-- positionals, combined modes like @--lsp --dap@, a bare @--seed@
-- without @--mcp@, or a dangling @--seed@ operand) is refused
-- fail-closed: 'classifyDaemonArgs' answers 'Left' with the usage
-- line and the caller exits nonzero without starting any surface.
--
-- @--daemon@ names the supervised resident supervisor. The spelling is
-- accepted in this shared contract so every binary spelling agrees
-- (both the legacy @ghcd@ entrypoint and the unified @ghc@ dispatch
-- serve it identically, so parity holds by construction; see
-- Note [Unified GHC dispatch] in 'UnifiedCli'); the supervised
-- resident body itself arrives later, and the entrypoint serves the
-- token with one deterministic ready line until then.
--
-- The identity strings below are defined once here: the @--version@,
-- @--health@ and MCP @initialize@ envelopes render byte-identical
-- bytes whichever binary spells them.

-- | Version line printed by @--version@.
ghcdVersion :: String
ghcdVersion = "ghcd 0.1.0.0 (GHC 9.14, JSTG 3.0, RTS 1.0, JVM 25)"

-- | Health line printed by @--health@: the resident surfaces behind
-- the single binary. Deterministic; no surface is started.
ghcdHealth :: String
ghcdHealth = "ghcd health: ok (lsp dap mcp)"

-- | Usage line printed on fail-closed refusal.
daemonUsage :: String
daemonUsage = "usage: ghcd (--daemon | --lsp | --dap | --mcp [--seed FILE]... | --version | --health | --self-check)"

-- | MCP protocol version spoken by @--mcp@ @initialize@.
mcpProtocolVersion :: String
mcpProtocolVersion = "2025-06-18"

-- | Classified daemon invocation. 'DaemonMcp' carries the ordered
-- seed files; every other mode carries no operands.
-- See Note [Unified daemon dispatch].
data DaemonMode
  = DaemonSupervisor
  | DaemonLsp
  | DaemonDap
  | DaemonMcp [FilePath]
  | DaemonVersion
  | DaemonHealth
  | DaemonSelfCheck
  deriving (Eq, Show)

-- | Classify raw argv. 'Right' names the in-process mode to serve;
-- 'Left' carries the usage line for a fail-closed refusal.
-- See Note [Unified daemon dispatch].
classifyDaemonArgs :: [String] -> Either String DaemonMode
classifyDaemonArgs ["--daemon"] = Right DaemonSupervisor
classifyDaemonArgs ["--lsp"] = Right DaemonLsp
classifyDaemonArgs ["--dap"] = Right DaemonDap
classifyDaemonArgs ("--mcp" : rest) = case seedsOf rest of
  Just seeds -> Right (DaemonMcp seeds)
  Nothing -> Left daemonUsage
classifyDaemonArgs ["--version"] = Right DaemonVersion
classifyDaemonArgs ["--health"] = Right DaemonHealth
classifyDaemonArgs ["--self-check"] = Right DaemonSelfCheck
classifyDaemonArgs _other = Left daemonUsage

-- | Parse @[--seed FILE]...@; 'Nothing' on any other shape (a dangling
-- @--seed@, an unknown flag, or a stray positional).
-- See Note [Unified daemon dispatch].
seedsOf :: [String] -> Maybe [FilePath]
seedsOf [] = Just []
seedsOf ("--seed" : f : xs) = (f :) <$> seedsOf xs
seedsOf _noPair = Nothing
