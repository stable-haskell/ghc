-- SPDX-License-Identifier: Apache-2.0
-- | Entry point for the unified single-binary @ghc@ driver: classify
-- argv once, then serve in-process or forward to the underlying GHC
-- driver. See 'GHC.Driver.UnifiedCli'.
--
-- Goal 0037 Phase C1 adds the in-process backend surface to the
-- Phase-A resident fold: @--list-targets@ (and its @--list-backends@
-- alias) renders every linked-in leg, while @--target LEG...@ (and
-- its @--backend@ alias) negotiates one dispatch through the
-- linked-in 'GHC.Driver.Backend.JVM' descriptor. Every other argv
-- keeps its Phase-A meaning via 'GHC.Driver.UnifiedCli.runUnified',
-- so @--daemon@, @serve@, @--lsp@, @--dap@, @--mcp@, @--version@,
-- @--health@, @--self-check@, and the compile passthrough behave
-- byte-identically to Phase A.
-- See Note [Single-binary target dispatch].
module Main (main) where

import qualified GHC.Driver.Backend.CLR as Clr
import qualified GHC.Driver.Backend.JVM as Jvm
import qualified GHC.Driver.Backend.LLVM as Llvm
import qualified GHC.Driver.Backend.NCG as Ncg
import qualified GHC.Driver.Backend.Registry as Registry
import qualified GHC.Driver.Backend.WasmGC as WasmGC
import qualified GHC.Driver.UnifiedDapMcp as DapMcp
import qualified GHC.Driver.UnifiedLsp as Lsp
import GHC.Driver.UnifiedCli (runUnified, serveResolvePkgs, serveShowFlags)
import System.Environment (getArgs)
import System.Exit (ExitCode (..), exitWith)
import System.IO (hPutStrLn, stderr)

-- Note [Single-binary target dispatch]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- One argv spells exactly one surface. The three Phase-C1 backend
-- shapes (@--list-targets@, @--list-backends@, @--target LEG...@,
-- @--backend LEG...@) are served here in-process from the linked-in
-- leg and service libraries; a @--target@\/@--backend@ with no legs,
-- or with legs the linked-in descriptor refuses, fails closed on
-- stderr with zero stdout bytes and a nonzero exit. Every other argv
-- -- including @--daemon@, @serve@, @--lsp@, @--dap@, @--mcp@, and
-- every compiler invocation -- delegates untouched to
-- 'GHC.Driver.UnifiedCli.runUnified', so the Phase-A resident
-- contract and its refusal shapes stay byte-identical.
--
-- The @--list-targets@ rendering names each linked leg once: the
-- five-row backend dispatch ('Jvm.renderBackendDispatch' over the
-- closed spelling set), the registry's canonical leg order, the
-- per-leg capability constants, the resident service names, and two
-- live linkage flags computed from the leg predicates (never
-- hardcoded), so a leg-descriptor drift breaks the output
-- instead of silently shipping a stale plan.
--
-- Note [D1 flags and package-db surfaces]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- Phase D1 serves two more shapes in-process before the Phase-A
-- fallback, reusing the serving functions from
-- 'GHC.Driver.UnifiedCli' (see Note [D1 flags and package-db
-- wiring] there for the full contract):
--
-- * @--show-flags [FLAG]...@ renders the closed Phase-C2 flag summary
--   in-process (response-file expansion included).
-- * @--resolve-pkgs PRESENTER [--db DIR]... [-- PKGFLAG]...@
--   resolves package visibility over @.conf@ units under the
--   @UNIFIED_GHC_PKG_EPOCH@ expected-epoch binding.
--
-- Both take operands, so they match here as head-plus-tail shapes
-- (unlike the exact-match Phase-A probes and @--list-targets@); every
-- other argv keeps its earlier meaning untouched.

-- | Classify and serve; propagate the resident exit code.
-- See Note [Single-binary target dispatch].
-- See Note [D1 flags and package-db surfaces].
main :: IO ()
main = do
  args <- getArgs
  case args of
    ["--list-targets"] -> serveListTargets
    ["--list-backends"] -> serveListTargets
    "--target" : legs -> serveTargetDispatch "--target" legs
    "--backend" : legs -> serveTargetDispatch "--backend" legs
    "--show-flags" : rest -> serveShowFlags rest >>= exitWith
    "--resolve-pkgs" : rest -> serveResolvePkgs rest >>= exitWith
    _other -> runUnified args >>= exitWith

-- | Serve @--list-targets@ (and @--list-backends@): render every
-- linked-in leg in-process.
-- See Note [Single-binary target dispatch].
serveListTargets :: IO ()
serveListTargets =
  case renderSingleBinTargets of
    Left err -> do
      hPutStrLn stderr ("unified-ghc: " ++ err)
      exitWith (ExitFailure 1)
    Right text -> do
      putStr text
      exitWith ExitSuccess

-- | Serve @--target LEG...@ (and @--backend LEG...@): negotiate one
-- dispatch through the linked-in backend descriptor, failing closed
-- on a missing or refused leg list.
-- See Note [Single-binary target dispatch].
serveTargetDispatch :: String -> [String] -> IO ()
serveTargetDispatch flag [] = do
  hPutStrLn stderr ("unified-ghc: " ++ flag ++ " wants at least one leg (want ncg|llvm|jvm|clr|wasmgc)")
  exitWith (ExitFailure 1)
serveTargetDispatch _flag legs =
  case Jvm.dispatchBackends legs of
    Left err -> do
      hPutStrLn stderr ("unified-ghc: " ++ err)
      exitWith (ExitFailure 1)
    Right kinds -> do
      putStr (Jvm.renderBackendDispatch kinds)
      exitWith ExitSuccess

-- | Every backend spelling the single binary negotiates, in source
-- order (the descriptors sort to canonical registry order).
-- See Note [Single-binary target dispatch].
allLegSpellings :: [String]
allLegSpellings = ["ncg", "llvm", "jvm", "clr", "wasmgc"]

-- | Render the @--list-targets@ plan bytes from the linked-in leg
-- and service libraries. 'Left' is unreachable unless a leg contract
-- drifts; callers fail closed on it.
-- See Note [Single-binary target dispatch].
renderSingleBinTargets :: Either String String
renderSingleBinTargets = do
  kinds <- Jvm.dispatchBackends allLegSpellings
  legs <- mapM Registry.parseBackendLeg allLegSpellings
  Right
    ( "backends:\n"
        ++ Jvm.renderBackendDispatch kinds
        ++ unlines
          [ "registry: " ++ unwords (map Registry.backendLegName legs)
          , "llvm-archs: " ++ unwords Llvm.supportedLlvmArchs
          , "ncg-archs: " ++ unwords Ncg.supportedNcgArchs
          , "clr-runtimes: " ++ unwords Clr.supportedClrRuntimes
          , "wasmgc-abis: " ++ unwords WasmGC.supportedWasmGCABIs
          , "services: " ++ unwords [DapMcp.dapServiceName, DapMcp.mcpServiceName]
          , "dap-capabilities: " ++ unwords DapMcp.supportedDapCapabilities
          , "mcp-tools: " ++ unwords DapMcp.supportedMcpTools
          , "lsp-frame-limit: " ++ show Lsp.maxLspFrameBytes
          , "legs-linked: " ++ show (length kinds)
          , "spawns-subprocess: " ++ renderFlag c1SpawnsSubprocess
          ]
    )

-- | 'True' when any linked-in leg lowers in a toolchain subprocess
-- (must stay 'False' per INV-COMP-006). Computed live from the
-- linked predicates, never hardcoded.
-- See Note [Single-binary target dispatch].
c1SpawnsSubprocess :: Bool
c1SpawnsSubprocess =
  Jvm.backendKindEmitsSubprocess Jvm.JVM
    || DapMcp.dapMcpSpawnsSubprocess

-- | Render a linkage flag as @yes@\/@no@.
-- See Note [Single-binary target dispatch].
renderFlag :: Bool -> String
renderFlag True = "yes"
renderFlag False = "no"
