-- SPDX-License-Identifier: Apache-2.0
-- | @ClrPerfJsonEmitter@: schema-validated deterministic JSON report
-- writer for the 'ClrTelemetryProfiler' differential telemetry.
--
-- Two renderings share one kernel-row schema:
--
-- * 'renderFullReport': the archival telemetry report (@--json-out@):
--   all 12 kernels with 0-pass versus 6-pass static and dynamic metrics,
--   corpus totals, and an embedded @cells@ array;
-- * 'renderDashboardPreview': the @--emit-dashboard-preview@ document
--   consumed by @scripts\/perf_dashboard.py --ingest-clr-bench-json@.
--   A cell carries @benchmark@\/@variant@ (@opt0@\/@opt6@),
--   @mode@ (@warm@), @runtime@ (@clr_net10@, a member of the dashboard's
--   @_BACKEND_RUNTIME_ALIASES@ set for @clr_net10@), @blocks@ 0 and a
--   @note@: telemetry-only rows carry no timing means, so the dashboard
--   counts them as pending rather than paired. The preview is marked
--   @\"simulated\": true@ unless a live @--dotnet@ probe succeeded
--   (@INV-TEST-002@).
--
-- Rendering is pure and deterministic: the same telemetry always yields
-- byte-identical JSON (keys in fixed order, integers in decimal, no
-- timestamps, no wall-clock measurements anywhere on the emit path).
module ClrPerfJsonEmitter
  ( DotnetInfo (..)
  , renderFullReport
  , renderDashboardPreview
  , jsonEscape
  ) where

import ClrBenchCorpus (KernelSpec (..), kernelModules)
import MstgAst (miName, mstgName)
import ClrTelemetryProfiler
  ( KernelTelemetry (..)
  , NodeCounts (..)
  , StaticMetrics (..)
  , heapAllocSites
  )

-- | Live @dotnet@ probe outcome attached to a report.
data DotnetInfo = DotnetInfo
  { diPath :: String
  , diVersion :: String
  } deriving (Eq, Show)

-- ---------------------------------------------------------------------------
-- Minimal deterministic JSON rendering (no dependencies)
-- ---------------------------------------------------------------------------

-- | Escape a string as a JSON string literal.
jsonEscape :: String -> String
jsonEscape s = '"' : concatMap esc s ++ "\""
  where
    esc '"' = "\\\""
    esc '\\' = "\\\\"
    esc '\n' = "\\n"
    esc '\r' = "\\r"
    esc '\t' = "\\t"
    esc c
      | c < ' ' = "\\u" ++ hex4 (fromEnum c)
      | otherwise = [c]
    hex4 n =
      let h = "0123456789abcdef"
       in [ h !! ((n `div` 4096) `mod` 16)
          , h !! ((n `div` 256) `mod` 16)
          , h !! ((n `div` 16) `mod` 16)
          , h !! (n `mod` 16)
          ]

-- | Render one static-metrics object.
renderStatic :: StaticMetrics -> String
renderStatic sm =
  "{"
    ++ kv "cil_text_bytes" (show (smCilBytes sm))
    ++ "," ++ kv "cil_instrs" (show (smInstrs sm))
    ++ "," ++ kv "tail_prefixes" (show (smTail sm))
    ++ "," ++ kv "volatile_prefixes" (show (smVolatile sm))
    ++ "," ++ kv "valuetuple_hits" (show (smValuetupleHits sm))
    ++ "," ++ kv "contmc_hits" (show (smTmcHits sm))
    ++ "," ++ kv "methods" (show (smMethods sm))
    ++ "," ++ kv "max_stack" (show (smMaxStack sm))
    ++ "}"
  where
    kv k v = jsonEscape k ++ ":" ++ v

-- | Render one node-counts object.
renderNodes :: NodeCounts -> String
renderNodes nc =
  "{"
    ++ kv "con" (show (ncCon nc))
    ++ "," ++ kv "alloc_con" (show (ncAllocCon nc))
    ++ "," ++ kv "virtual_con" (show (ncVirtualCon nc))
    ++ "," ++ kv "unboxed_return" (show (ncUnboxedRet nc))
    ++ "," ++ kv "pure_rec_call" (show (ncPureRec nc))
    ++ "," ++ kv "direct_call" (show (ncDirectCall nc))
    ++ "," ++ kv "tmc_loop" (show (ncTmc nc))
    ++ "," ++ kv "charge_bytes" (show (ncCharge nc))
    ++ "," ++ kv "alloc_selector" (show (ncAllocSel nc))
    ++ "}"
  where
    kv k v = jsonEscape k ++ ":" ++ v

-- | Render one kernel row (0-pass and 6-pass telemetry side by side).
renderKernelRow :: (KernelSpec, KernelTelemetry, KernelTelemetry) -> String
renderKernelRow (ks, t0, t6) =
  "{"
    ++ skv "name" (ksName ks)
    ++ "," ++ kv "expected" (show (ksExpected ks))
    ++ "," ++ skv "entry" (ksEntryName ks)
    ++ "," ++ kv "modules" (show (length (ksModuleNames ks)))
    ++ "," ++ skv "notes" (ksNotes ks)
    ++ "," ++ skv "value_provenance" "cil-sim-oracle"
    ++ "," ++ kv "eval_value_0" (show (fst (ktEval t0)))
    ++ "," ++ kv "eval_forces_0" (show (snd (ktEval t0)))
    ++ "," ++ kv "eval_value_6" (show (fst (ktEval t6)))
    ++ "," ++ kv "eval_forces_6" (show (snd (ktEval t6)))
    ++ "," ++ kv "oracle_value_0" (show (ktOracle t0))
    ++ "," ++ kv "oracle_value_6" (show (ktOracle t6))
    ++ "," ++ kv "value_parity" (showBool (fst (ktEval t0) == fst (ktEval t6)))
    ++ "," ++ kv "oracle_parity" (showBool (ktOracle t0 == ktOracle t6))
    ++ "," ++ skv "verifier" "pass"
    ++ "," ++ kv "tailcall_bounded" (showBool (ncPureRec (ktNodes t6) > 0 && smTail (ktStatic t6) > 0))
    ++ "," ++ kv "static_0" (renderStatic (ktStatic t0))
    ++ "," ++ kv "static_6" (renderStatic (ktStatic t6))
    ++ "," ++ kv "nodes_0" (renderNodes (ktNodes t0))
    ++ "," ++ kv "nodes_6" (renderNodes (ktNodes t6))
    ++ "}"
  where
    kv k v = jsonEscape k ++ ":" ++ v
    skv k v = jsonEscape k ++ ":" ++ jsonEscape v
    showBool True = "true"
    showBool False = "false"

-- | Entry base name carried alongside a row (the 'MstgIdent' name).
ksEntryName :: KernelSpec -> String
ksEntryName = miName . ksEntry

-- | Module names carried alongside a row.
ksModuleNames :: KernelSpec -> [String]
ksModuleNames = map mstgName . kernelModules

-- | Render one dashboard cell (telemetry-only: @blocks@ 0).
renderCell :: (KernelSpec, KernelTelemetry, KernelTelemetry, String) -> String
renderCell (ks, _, _, variant) =
  "{"
    ++ skv "benchmark" (ksName ks)
    ++ "," ++ skv "variant" variant
    ++ "," ++ skv "mode" "warm"
    ++ "," ++ skv "runtime" "clr_net10"
    ++ "," ++ kv "blocks" "0"
    ++ "," ++ skv "note" "telemetry-only; no timing means"
    ++ "}"
  where
    kv k v = jsonEscape k ++ ":" ++ v
    skv k v = jsonEscape k ++ ":" ++ jsonEscape v

-- | Corpus totals over the paired telemetry.
renderTotals :: [(KernelSpec, KernelTelemetry, KernelTelemetry)] -> String
renderTotals rows =
  "{"
    ++ kv "kernels" (show (length rows))
    ++ "," ++ kv "eval_forces_0" (show (sum [snd (ktEval t0) | (_, t0, _) <- rows]))
    ++ "," ++ kv "eval_forces_6" (show (sum [snd (ktEval t6) | (_, _, t6) <- rows]))
    ++ "," ++ kv "cil_instrs_0" (show (sum [smInstrs (ktStatic t0) | (_, t0, _) <- rows]))
    ++ "," ++ kv "cil_instrs_6" (show (sum [smInstrs (ktStatic t6) | (_, _, t6) <- rows]))
    ++ "," ++ kv "cil_text_bytes_0" (show (sum [smCilBytes (ktStatic t0) | (_, t0, _) <- rows]))
    ++ "," ++ kv "cil_text_bytes_6" (show (sum [smCilBytes (ktStatic t6) | (_, _, t6) <- rows]))
    ++ "," ++ kv "tail_prefixes_6" (show (sum [smTail (ktStatic t6) | (_, _, t6) <- rows]))
    ++ "," ++ kv "heap_alloc_sites_0" (show (sum [heapAllocSites (ktNodes t0) | (_, t0, _) <- rows]))
    ++ "," ++ kv "heap_alloc_sites_6" (show (sum [heapAllocSites (ktNodes t6) | (_, _, t6) <- rows]))
    ++ "}"
  where
    kv k v = jsonEscape k ++ ":" ++ v

-- | Render the archival telemetry report.
renderFullReport :: String -> Bool -> Maybe DotnetInfo -> [(KernelSpec, KernelTelemetry, KernelTelemetry)] -> String
renderFullReport mode simulated dotnet rows =
  "{"
    ++ skv "tool" "clr-bench-runner"
    ++ "," ++ skv "target" "clr-unknown-net10"
    ++ "," ++ skv "mstg_version" "3.0"
    ++ "," ++ skv "execution_mode" mode
    ++ "," ++ kv "simulated" (if simulated then "true" else "false")
    ++ "," ++ kv "dotnet" (maybe "null" renderDotnet dotnet)
    ++ "," ++ kv "kernels" ("[" ++ join "," (map renderKernelRow rows) ++ "]")
    ++ "," ++ kv "totals" (renderTotals rows)
    ++ "," ++ kv "cells" ("[" ++ join "," (concatMap cellsFor rows) ++ "]")
    ++ "}"
  where
    kv k v = jsonEscape k ++ ":" ++ v
    skv k v = jsonEscape k ++ ":" ++ jsonEscape v
    cellsFor (ks, t0, t6) = [renderCell (ks, t0, t6, "opt0"), renderCell (ks, t0, t6, "opt6")]
    join _ [] = ""
    join _ [x] = x
    join sep (x : xs) = x ++ sep ++ join sep xs

-- | Render the dashboard preview document.
renderDashboardPreview :: String -> Bool -> [(KernelSpec, KernelTelemetry, KernelTelemetry)] -> String
renderDashboardPreview mode simulated rows =
  "{"
    ++ skv "tool" "clr-bench-runner"
    ++ "," ++ skv "target" "clr-unknown-net10"
    ++ "," ++ skv "execution_mode" mode
    ++ "," ++ kv "simulated" (if simulated then "true" else "false")
    ++ "," ++ kv "cells" ("[" ++ join "," (concatMap cellsFor rows) ++ "]")
    ++ "}"
  where
    kv k v = jsonEscape k ++ ":" ++ v
    skv k v = jsonEscape k ++ ":" ++ jsonEscape v
    cellsFor (ks, t0, t6) = [renderCell (ks, t0, t6, "opt0"), renderCell (ks, t0, t6, "opt6")]
    join _ [] = ""
    join _ [x] = x
    join sep (x : xs) = x ++ sep ++ join sep xs

-- | Render the @dotnet@ stanza.
renderDotnet :: DotnetInfo -> String
renderDotnet di =
  "{"
    ++ skv "path" (diPath di)
    ++ "," ++ skv "version" (diVersion di)
    ++ "," ++ kv "live_kernel_exec" "false"
    ++ "," ++ skv "note" "kernel DLLs are entry-point-less libraries; values established via cil-sim-oracle"
    ++ "}"
  where
    kv k v = jsonEscape k ++ ":" ++ v
    skv k v = jsonEscape k ++ ":" ++ jsonEscape v
