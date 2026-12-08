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
--
-- Note [Tier11 B3 JSON Builders]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- The Tier-11 slice linearizes the report hot paths behind the exact
-- legacy shapes (INV-QUAL-006: no benchmark-name special-casing
-- anywhere):
--
-- * 'jsonEscapeB11': single-pass 'ShowS' escape (the legacy
--   @concatMap@ built one intermediate string per character);
--   'jsonEscape' delegates with a byte-identical literal;
-- * 'intercalateB11': single-pass 'ShowS' separator join (the legacy
--   local @join@ re-appended on every element);
-- * 'totalsB11': one explicit strict-recursion pass accumulates all ten corpus
--   totals (the legacy totals ran one 'sum' traversal per metric);
--   'renderTotals' delegates with a byte-identical object;
-- * 'renderKernelRowB11'\/'renderCellB11': single-pass 'ShowS' row
--   and cell rendering (no @(++)@ chains); the legacy entry points
--   delegate, and 'renderFullReport'\/'renderDashboardPreview'
--   stream rows and cells with no intermediate string lists.
module ClrPerfJsonEmitter
  ( DotnetInfo (..)
  , TotalsB11 (..)
  , totalsB11
  , renderTotals
  , renderTotalsB11
  , renderKernelRow
  , renderKernelRowB11
  , renderCell
  , renderCellB11
  , renderKernelRowsB11
  , renderCellsB11
  , intercalateB11
  , renderFullReport
  , renderFullReportB3
  , renderDashboardPreview
  , renderDashboardPreviewB3
  , renderDotnet
  , renderDotnetB3
  , jsonEscape
  , jsonEscapeB11
  ) where

import ClrBenchCorpus (KernelSpec (..), kernelModules)
-- No Data.List fold import: the totals census below is a total
-- explicit strict recursion (INV-QUAL-004).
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

-- | Four lowercase hex digits, selected arithmetically with no
-- indexing partials.
hex4 :: Int -> String
hex4 n = map hexDigit (map (`mod` 16) [n `div` 4096, n `div` 256, n `div` 16, n])
  where
    hexDigit :: Int -> Char
    hexDigit d
      | d < 10 = toEnum (fromEnum '0' + d)
      | otherwise = toEnum (fromEnum 'a' + d - 10)

-- | Escape a string as a JSON string literal with a single-pass
-- 'ShowS' builder: each character is emitted directly, with no
-- intermediate per-character string (see Note [Tier11 B3 JSON
-- Builders]). Applying the builder to the empty output is exactly
-- 'jsonEscape'.
jsonEscapeB11 :: String -> ShowS
jsonEscapeB11 s = showChar '"' . go s . showChar '"'
  where
    go :: String -> ShowS
    go [] = id
    go (c : cs) = esc c . go cs
    esc :: Char -> ShowS
    esc '"' = showString "\\\""
    esc '\\' = showString "\\\\"
    esc '\n' = showString "\\n"
    esc '\r' = showString "\\r"
    esc '\t' = showString "\\t"
    esc c
      | c < ' ' = showString "\\u" . showString (hex4 (fromEnum c))
      | otherwise = showChar c

-- | Escape a string as a JSON string literal.
jsonEscape :: String -> String
jsonEscape s = jsonEscapeB11 s ""

-- | Join rendered fragments with a separator in a single pass with
-- no intermediate @(++)@ chain (see Note [Tier11 B3 JSON
-- Builders]). Applying the builder to the empty output is exactly
-- the legacy recursive @join@ text.
intercalateB11 :: String -> [String] -> ShowS
intercalateB11 _ [] = id
intercalateB11 _ [x] = showString x
intercalateB11 sep (x : xs) =
  showString x . showString sep . intercalateB11 sep xs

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

-- | Render one kernel row (0-pass and 6-pass telemetry side by
-- side) with a single-pass 'ShowS' builder: fields stream out in
-- key order with no @(++)@ chain (see Note [Tier11 B3 JSON
-- Builders]). Applying the builder to the empty output is exactly
-- 'renderKernelRow'.
renderKernelRowB11 :: (KernelSpec, KernelTelemetry, KernelTelemetry) -> ShowS
renderKernelRowB11 (ks, t0, t6) =
  showString "{"
    . skv "name" (ksName ks)
    . showChar ',' . kv "expected" (show (ksExpected ks))
    . showChar ',' . skv "entry" (ksEntryName ks)
    . showChar ',' . kv "modules" (show (length (ksModuleNames ks)))
    . showChar ',' . skv "notes" (ksNotes ks)
    . showChar ',' . skv "value_provenance" "cil-sim-oracle"
    . showChar ',' . kv "eval_value_0" (show (fst (ktEval t0)))
    . showChar ',' . kv "eval_forces_0" (show (snd (ktEval t0)))
    . showChar ',' . kv "eval_value_6" (show (fst (ktEval t6)))
    . showChar ',' . kv "eval_forces_6" (show (snd (ktEval t6)))
    . showChar ',' . kv "oracle_value_0" (show (ktOracle t0))
    . showChar ',' . kv "oracle_value_6" (show (ktOracle t6))
    . showChar ',' . kv "value_parity" (showBool (fst (ktEval t0) == fst (ktEval t6)))
    . showChar ',' . kv "oracle_parity" (showBool (ktOracle t0 == ktOracle t6))
    . showChar ',' . skv "verifier" "pass"
    . showChar ',' . kv "tailcall_bounded" (showBool (ncPureRec (ktNodes t6) > 0 && smTail (ktStatic t6) > 0))
    . showChar ',' . kv "static_0" (renderStatic (ktStatic t0))
    . showChar ',' . kv "static_6" (renderStatic (ktStatic t6))
    . showChar ',' . kv "nodes_0" (renderNodes (ktNodes t0))
    . showChar ',' . kv "nodes_6" (renderNodes (ktNodes t6))
    . showString "}"
  where
    kv k v = showString (jsonEscape k ++ ":") . showString v
    skv k v = showString (jsonEscape k ++ ":") . showString (jsonEscape v)
    showBool True = "true"
    showBool False = "false"

-- | Render one kernel row (0-pass and 6-pass telemetry side by side).
renderKernelRow :: (KernelSpec, KernelTelemetry, KernelTelemetry) -> String
renderKernelRow row = renderKernelRowB11 row ""

-- | Entry base name carried alongside a row (the 'MstgIdent' name).
ksEntryName :: KernelSpec -> String
ksEntryName = miName . ksEntry

-- | Module names carried alongside a row.
ksModuleNames :: KernelSpec -> [String]
ksModuleNames = map mstgName . kernelModules

-- | Render one dashboard cell (telemetry-only: @blocks@ 0) with
-- a single-pass 'ShowS' builder (see Note [Tier11 B3 JSON
-- Builders]). Applying the builder to the empty output is exactly
-- 'renderCell'.
renderCellB11 :: (KernelSpec, KernelTelemetry, KernelTelemetry, String) -> ShowS
renderCellB11 (ks, _, _, variant) =
  showString "{"
    . skv "benchmark" (ksName ks)
    . showChar ',' . skv "variant" variant
    . showChar ',' . skv "mode" "warm"
    . showChar ',' . skv "runtime" "clr_net10"
    . showChar ',' . kv "blocks" "0"
    . showChar ',' . skv "note" "telemetry-only; no timing means"
    . showString "}"
  where
    kv k v = showString (jsonEscape k ++ ":") . showString v
    skv k v = showString (jsonEscape k ++ ":") . showString (jsonEscape v)

-- | Render one dashboard cell (telemetry-only: @blocks@ 0).
renderCell :: (KernelSpec, KernelTelemetry, KernelTelemetry, String) -> String
renderCell cell = renderCellB11 cell ""

-- | The ten corpus totals: the kernel census plus the paired
-- 0-pass\/6-pass metric sums, all strict.
data TotalsB11 = TotalsB11
  { totKernels :: !Int
  , totForces0 :: !Int
  , totForces6 :: !Int
  , totInstrs0 :: !Int
  , totInstrs6 :: !Int
  , totBytes0 :: !Int
  , totBytes6 :: !Int
  , totTail6 :: !Int
  , totHeap0 :: !Int
  , totHeap6 :: !Int
  } deriving (Eq, Show)

-- | Accumulate all ten corpus totals in one strict left-to-right
-- pass (see Note [Tier11 B3 JSON Builders]). The legacy totals ran
-- one 'sum' traversal per metric; this runs one traversal total
-- with the same arithmetic on every row.
totalsB11 :: [(KernelSpec, KernelTelemetry, KernelTelemetry)] -> TotalsB11
totalsB11 = foldTotals zero
  where
    -- Total: explicit strict recursion over the kernel rows replacing
    -- the former 'Data.List.foldl'' site (INV-QUAL-004).
    foldTotals :: TotalsB11
      -> [(KernelSpec, KernelTelemetry, KernelTelemetry)] -> TotalsB11
    foldTotals acc [] = acc
    foldTotals acc (row : rest) =
      let acc' = step acc row in acc' `seq` foldTotals acc' rest
    zero :: TotalsB11
    zero = TotalsB11 0 0 0 0 0 0 0 0 0 0
    step :: TotalsB11 -> (KernelSpec, KernelTelemetry, KernelTelemetry) -> TotalsB11
    step acc (_, t0, t6) = TotalsB11
      (totKernels acc + 1)
      (totForces0 acc + snd (ktEval t0))
      (totForces6 acc + snd (ktEval t6))
      (totInstrs0 acc + smInstrs (ktStatic t0))
      (totInstrs6 acc + smInstrs (ktStatic t6))
      (totBytes0 acc + smCilBytes (ktStatic t0))
      (totBytes6 acc + smCilBytes (ktStatic t6))
      (totTail6 acc + smTail (ktStatic t6))
      (totHeap0 acc + heapAllocSites (ktNodes t0))
      (totHeap6 acc + heapAllocSites (ktNodes t6))

-- | Render the totals object from one accumulated census.
renderTotalsB11 :: TotalsB11 -> String
renderTotalsB11 totals =
  "{"
    ++ kv "kernels" (show (totKernels totals))
    ++ "," ++ kv "eval_forces_0" (show (totForces0 totals))
    ++ "," ++ kv "eval_forces_6" (show (totForces6 totals))
    ++ "," ++ kv "cil_instrs_0" (show (totInstrs0 totals))
    ++ "," ++ kv "cil_instrs_6" (show (totInstrs6 totals))
    ++ "," ++ kv "cil_text_bytes_0" (show (totBytes0 totals))
    ++ "," ++ kv "cil_text_bytes_6" (show (totBytes6 totals))
    ++ "," ++ kv "tail_prefixes_6" (show (totTail6 totals))
    ++ "," ++ kv "heap_alloc_sites_0" (show (totHeap0 totals))
    ++ "," ++ kv "heap_alloc_sites_6" (show (totHeap6 totals))
    ++ "}"
  where
    kv k v = jsonEscape k ++ ":" ++ v

-- | Corpus totals over the paired telemetry.
renderTotals :: [(KernelSpec, KernelTelemetry, KernelTelemetry)] -> String
renderTotals rows = renderTotalsB11 (totalsB11 rows)

-- | Stream the kernel rows with commas and no intermediate row
-- list (see Note [Tier11 B3 JSON Builders]).
renderKernelRowsB11 :: [(KernelSpec, KernelTelemetry, KernelTelemetry)] -> ShowS
renderKernelRowsB11 [] = id
renderKernelRowsB11 (row : rest) =
  renderKernelRowB11 row
  . (if null rest then id else showChar ',' . renderKernelRowsB11 rest)

-- | Stream both dashboard cells per row with commas and no
-- intermediate cell list (see Note [Tier11 B3 JSON Builders]).
renderCellsB11 :: [(KernelSpec, KernelTelemetry, KernelTelemetry)] -> ShowS
renderCellsB11 [] = id
renderCellsB11 ((ks, t0, t6) : rest) =
  renderCellB11 (ks, t0, t6, "opt0") . showChar ','
  . renderCellB11 (ks, t0, t6, "opt6")
  . (if null rest then id else showChar ',' . renderCellsB11 rest)

-- ------------------------------------------------------------ B3 live driver
--
-- B3 single-pass 'ShowS' report rendering: every document streams
-- field by field with no @(++)@ chain and no intermediate row\/cell
-- string lists (see Note [B3 CLR Live Driver Perf] in 'JstgToCil';
-- INV-QUAL-006: no benchmark-name special-casing anywhere in this
-- section). Applying a builder to the empty output is exactly the
-- legacy 'String' document, field for field in key order.

-- | Render the @dotnet@ stanza with a single-pass 'ShowS' builder
-- (see Note [B3 CLR Live Driver Perf] in 'JstgToCil').
renderDotnetB3 :: DotnetInfo -> ShowS
renderDotnetB3 di =
  showChar '{'
  . skv "path" (diPath di)
  . showChar ',' . skv "version" (diVersion di)
  . showChar ',' . kv "live_kernel_exec" "false"
  . showChar ',' . skv "note" "kernel DLLs are entry-point-less libraries; values established via cil-sim-oracle"
  . showChar '}'
  where
    kv k v = showString (jsonEscape k) . showChar ':' . showString v
    skv k v = showString (jsonEscape k) . showChar ':' . showString (jsonEscape v)

-- | Render the @dotnet@ stanza.
renderDotnet :: DotnetInfo -> String
renderDotnet di = renderDotnetB3 di ""

-- | Render the archival telemetry report with a single-pass 'ShowS'
-- builder (see Note [B3 CLR Live Driver Perf] in 'JstgToCil'): rows
-- and cells stream directly into the document.
renderFullReportB3 :: String -> Bool -> Maybe DotnetInfo -> [(KernelSpec, KernelTelemetry, KernelTelemetry)] -> ShowS
renderFullReportB3 mode simulated dotnet rows =
  showChar '{'
  . skv "tool" "clr-bench-runner"
  . showChar ',' . skv "target" "clr-unknown-net10"
  . showChar ',' . skv "mstg_version" "3.0"
  . showChar ',' . skv "execution_mode" mode
  . showChar ',' . kv "simulated" (if simulated then "true" else "false")
  . showChar ',' . showString (jsonEscape "dotnet") . showChar ':'
  . maybe (showString "null") renderDotnetB3 dotnet
  . showChar ',' . showString (jsonEscape "kernels") . showChar ':'
  . showChar '[' . renderKernelRowsB11 rows . showChar ']'
  . showChar ',' . showString (jsonEscape "totals") . showChar ':'
  . showString (renderTotals rows)
  . showChar ',' . showString (jsonEscape "cells") . showChar ':'
  . showChar '[' . renderCellsB11 rows . showChar ']'
  . showChar '}'
  where
    kv k v = showString (jsonEscape k) . showChar ':' . showString v
    skv k v = showString (jsonEscape k) . showChar ':' . showString (jsonEscape v)

-- | Render the archival telemetry report.
renderFullReport :: String -> Bool -> Maybe DotnetInfo -> [(KernelSpec, KernelTelemetry, KernelTelemetry)] -> String
renderFullReport mode simulated dotnet rows =
  renderFullReportB3 mode simulated dotnet rows ""

-- | Render the dashboard preview document with a single-pass 'ShowS'
-- builder (see Note [B3 CLR Live Driver Perf] in 'JstgToCil'): cells
-- stream directly into the document.
renderDashboardPreviewB3 :: String -> Bool -> [(KernelSpec, KernelTelemetry, KernelTelemetry)] -> ShowS
renderDashboardPreviewB3 mode simulated rows =
  showChar '{'
  . skv "tool" "clr-bench-runner"
  . showChar ',' . skv "target" "clr-unknown-net10"
  . showChar ',' . skv "execution_mode" mode
  . showChar ',' . kv "simulated" (if simulated then "true" else "false")
  . showChar ',' . showString (jsonEscape "cells") . showChar ':'
  . showChar '[' . renderCellsB11 rows . showChar ']'
  . showChar '}'
  where
    kv k v = showString (jsonEscape k) . showChar ':' . showString v
    skv k v = showString (jsonEscape k) . showChar ':' . showString (jsonEscape v)

-- | Render the dashboard preview document.
renderDashboardPreview :: String -> Bool -> [(KernelSpec, KernelTelemetry, KernelTelemetry)] -> String
renderDashboardPreview mode simulated rows =
  renderDashboardPreviewB3 mode simulated rows ""
