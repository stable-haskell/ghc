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
  , backendNames
  , canonicalBackend
  ) where

import Data.Char (isControl)
import Data.List (isPrefixOf, nub)

-- Note [Unified daemon dispatch]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- The accepted daemon argv shapes are exactly one mode flag (@--lsp@,
-- @--dap@, or @--mcp@, the latter additionally accepting any number
-- of @--seed FILE@ pairs) or exactly one probe flag (@--version@,
-- @--health@, or @--self-check@). Anything else (unknown flags, extra
-- positionals, combined modes like @--lsp --dap@, a bare @--seed@
-- without @--mcp@, or a bare @--daemon@ supervisor token) is refused
-- fail-closed: 'classifyDaemonArgs' answers 'Left' with the usage
-- line and the caller exits nonzero without starting any surface.
-- (The bare @--daemon@ supervisor token stays refused pending the
-- Phase-B supervised resident; both entrypoints refuse it identically,
-- so parity holds by construction. See Note [Unified GHC dispatch]
-- in 'UnifiedCli'.)
--
--
-- Note [Seed operands are file names]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- @--mcp --seed --dap@ used to classify as 'DaemonMcp' ["--dap"]: the
-- dangling @--seed@ silently swallowed the next flag as a file name, so
-- a typo started the MCP surface and later failed (or worse, read a
-- file literally named @--dap@). 'seedsOf' now refuses an empty
-- operand and any operand starting with @--@; a file with such a name
-- is still reachable as @./--name@. Both entrypoints share this
-- classifier, so parity holds by construction.
--
-- The identity strings below are defined once here: the @--version@,
-- @--health@ and MCP @initialize@ envelopes render byte-identical
-- bytes whichever binary spells them.
--
--
-- Note [Seed operands are well-formed paths]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- A seed operand reaches the filesystem. A NUL byte truncates the path
-- at the C boundary (so @a.ws\0evil@ would silently open @a.ws@), and
-- other C0\/DEL control characters corrupt the one-line usage and
-- diagnostic renderings. Operands longer than 'maxSeedOperand' (the
-- common @PATH_MAX@) cannot name a file and are refused before any
-- surface starts. 'validSeedOperand' therefore rejects control
-- characters and over-long operands in addition to the rules in
-- Note [Seed operands are file names].
--
--
-- Note [Seed lists are bounded and duplicate-free]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- Each @--seed FILE@ pair loads a workspace file into the MCP surface.
-- Repeating the same operand would load (and index) the file twice and
-- hide a scripting mistake, and an unbounded pair list lets one argv
-- pin arbitrary startup work. 'seedsOf' therefore refuses a repeated
-- operand (compared byte-for-byte; @./a.ws@ and @a.ws@ stay distinct
-- spellings) and more than 'maxSeedCount' pairs, fail-closed, before
-- any surface starts.

-- | Version line printed by @--version@.
ghcdVersion :: String
ghcdVersion = "ghcd 0.1.0.0 (GHC 9.14, JSTG 3.0, RTS 1.0, JVM 25)"

-- | Health line printed by @--health@: the resident surfaces behind
-- the single binary. Deterministic; no surface is started.
ghcdHealth :: String
ghcdHealth = "ghcd health: ok (lsp dap mcp)"

-- | Usage line printed on fail-closed refusal.
daemonUsage :: String
daemonUsage = "usage: ghcd (--lsp | --dap | --mcp [--seed FILE]... | --version | --health | --self-check)"

-- | MCP protocol version spoken by @--mcp@ @initialize@.
mcpProtocolVersion :: String
mcpProtocolVersion = "2025-06-18"

-- Note [W275 unified target dispatch]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- The canonical backend vocabulary lives here, once, so every door of
-- the unified @exe:ghc@ agrees: the @--backend@\/@--target@ registry
-- probe, resident-mode trailing qualifiers, the @--target=@ compile
-- door, @--make@, and the @--to-target=@ pipe stage all canonicalise
-- through 'canonicalBackend' before any pipeline runs. Before w275
-- the probe table lived in the entrypoint and the compile doors used
-- the pipeline's narrower spelling table, so spellings the probe
-- accepted (@ncg@, @wasm@, @jvm25@, @llvm-phaseB@, the triples) were
-- refused at compile time -- and @ncg@, first-class in @--info@,
-- could not compile at all. 'backendNames' is the canonical registry
-- order; the entrypoint maps @ncg@ onto the host native target (see
-- Note [W275 unified target dispatch] in GhcdMain).
-- See Note [Unified CLI dispatch].

-- | Canonical backend names in registry order.
backendNames :: [String]
backendNames = ["ncg", "llvm", "jvm", "clr", "wasmgc"]

-- | Canonical backend name for a spelling/alias, 'Nothing' if unknown.
-- See Note [W275 unified target dispatch].
canonicalBackend :: String -> Maybe String
canonicalBackend s = case s of
  "ncg" -> Just "ncg"
  "llvm" -> Just "llvm"
  "llvm-bc" -> Just "llvm"
  "llvm-phaseB" -> Just "llvm"
  "jvm" -> Just "jvm"
  "jvm-jar" -> Just "jvm"
  "jvm25" -> Just "jvm"
  "jvm-unknown-java25" -> Just "jvm"
  "clr" -> Just "clr"
  "cil-dll" -> Just "clr"
  "clr10" -> Just "clr"
  "clr-unknown-clr10" -> Just "clr"
  "wasmgc" -> Just "wasmgc"
  "wasm-gc" -> Just "wasmgc"
  "wasm" -> Just "wasmgc"
  "wasm32-unknown-wasmgc" -> Just "wasmgc"
  _other -> Nothing

-- | Classified daemon invocation. 'DaemonMcp' carries the ordered
-- seed files; every other mode carries no operands.
-- See Note [Unified daemon dispatch].
data DaemonMode
  = DaemonLsp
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
-- Repeated operands and over-long lists are refused.
-- See Note [Seed lists are bounded and duplicate-free].
seedsOf :: [String] -> Maybe [FilePath]
seedsOf args = do
  seeds <- pairs args
  if length seeds <= maxSeedCount && length (nub seeds) == length seeds
    then Just seeds
    else Nothing
  where
    pairs [] = Just []
    pairs ("--seed" : f : xs)
      | validSeedOperand f = (f :) <$> pairs xs
    pairs _noPair = Nothing

-- | A seed operand must name a well-formed file path.
-- See Note [Seed operands are file names] and
-- Note [Seed operands are well-formed paths].
validSeedOperand :: FilePath -> Bool
validSeedOperand f =
  not (null f)
    && not (isPrefixOf "--" f)
    && not (any isControl f)
    && length f <= maxSeedOperand

-- | Longest accepted seed operand, in characters.
-- See Note [Seed operands are well-formed paths].
maxSeedOperand :: Int
maxSeedOperand = 4096

-- | Most @--seed@ pairs accepted on one command line.
-- See Note [Seed lists are bounded and duplicate-free].
maxSeedCount :: Int
maxSeedCount = 256
