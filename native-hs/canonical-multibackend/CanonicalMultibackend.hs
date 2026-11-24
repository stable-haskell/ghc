-- SPDX-License-Identifier: Apache-2.0
-- | The canonical multi-backend benchmark runner contract (Track F).
--
-- All benchmark backends (@CoreCLR 10@, @WasmGC on Wasmtime 47@, @LLVM
-- Phase B@) are driven from the exact same canonical @.hs@ benchmark
-- and NoFib sources through the shared in-tree frontend:
--
-- @
-- canonical benchmarks\/suite\/** and NoFib .hs
--   -> GHC -> StgToMstg -> MstgLint -> MstgOpt
--   -> target backend writer
--     (ClassFileWriter \/ CilDllWriter \/ WasmGcBinaryWriter \/ LLVM bitcode)
--   -> UnifiedMultiTargetLink
-- @
--
-- implemented by 'UnifiedInTreePipeline.compileInTreeModules',
-- 'UnifiedInTreePipeline.applyInTreeOpt' and
-- 'UnifiedInTreePipeline.linkInTreeTargets' (see
-- @native-hs\/unified-mstg-driver\/UnifiedInTreePipeline.hs@).
--
-- The shared paired-native oracle rule: every backend campaign cell
-- reports @native_mean_ns@ equal to the canonical Temurin native
-- reference for the same cell and mode (the identical @ghc -O2@
-- native binary), stamped
-- @native_reused_from = \"canonical-temurin-shared-oracle\"@. Any cell
-- a backend cannot yet compile or run from canonical @.hs@ MUST be
-- reported honestly as @unsupported-canonical-gap@ (backend keys clear
-- to @None@ on ingest, INV-TEST-001..003 intact) and NEVER silently
-- substituted with a hand-written kernel or a weakened oracle.
--
-- The hand-authored standalone kernel corpora below are deprecated
-- once the canonical pipeline covers their cells (see
-- 'standaloneCorpora'); they remain in-tree only as buildable
-- history, not as measurement sources.
module CanonicalMultibackend
  ( BackendTarget (..)
  , allBackends
  , backendId
  , backendRuntime
  , benchSummaryFile
  , nofibSummaryFile
  , oracleStamp
  , skipClassification
  , canonicalCellId
  , pipelineStages
  , standaloneCorpora
  ) where

-- | The three Track F backends.
data BackendTarget
  = ClrNet10
  -- ^ CoreCLR 10 (RyuJIT).
  | WasmGcWasmtime47
  -- ^ WasmGC executed by Wasmtime 47.
  | LlvmPhaseB
  -- ^ LLVM Phase B pipeline.
  deriving (Eq, Ord, Show, Enum, Bounded)

-- | All backends in canonical order.
allBackends :: [BackendTarget]
allBackends = [minBound .. maxBound]

-- | Perf-history backend id (@clr_net10@, ...).
backendId :: BackendTarget -> String
backendId ClrNet10 = "clr_net10"
backendId WasmGcWasmtime47 = "wasmgc_wasmtime47"
backendId LlvmPhaseB = "llvm_phaseb"

-- | Campaign summary @runtime@ token for this backend.
backendRuntime :: BackendTarget -> String
backendRuntime ClrNet10 = "clr_net10"
backendRuntime WasmGcWasmtime47 = "wasmgc_wasmtime47"
backendRuntime LlvmPhaseB = "llvm_phaseb"

-- | Regenerated (canonical-oracle) bench summary path for this backend.
benchSummaryFile :: BackendTarget -> FilePath
benchSummaryFile ClrNet10 = "docs/reports/clr-net10-bench-summary.json"
benchSummaryFile WasmGcWasmtime47 = "docs/reports/wasmgc-wasmtime47-bench-summary.json"
benchSummaryFile LlvmPhaseB = "docs/reports/llvm-phaseb-expanded-bench-summary.json"

-- | Provenance-stamped NoFib summary path for this backend.
nofibSummaryFile :: BackendTarget -> FilePath
nofibSummaryFile ClrNet10 = "docs/reports/clr-net10-nofib-summary.json"
nofibSummaryFile WasmGcWasmtime47 = "docs/reports/wasmgc-wasmtime47-nofib-summary.json"
nofibSummaryFile LlvmPhaseB = "docs/reports/llvm-phaseb-nofib-summary.json"

-- | The shared-oracle stamp every canonical bench cell must carry.
-- Must match @STAMP@ in @scripts\/canonicalize_multibackend_natives.py@.
oracleStamp :: String
oracleStamp = "canonical-temurin-shared-oracle"

-- | Honest-skip classification for cells with no canonical native.
-- Must match @SKIP_CLASSIFICATION@ in the canonicalizer script.
skipClassification :: String
skipClassification = "unsupported-canonical-gap"

-- | Canonical cell id: @family:variant@ (for example @\"fib:default\"@).
canonicalCellId :: String -> String -> String
canonicalCellId family variant = family ++ ":" ++ variant

-- | The shared-frontend pipeline stages every backend must lower through.
pipelineStages :: [String]
pipelineStages =
  [ "GHC STG (post-unarise, pinned matching GHC)"
  , "StgToMstg.exportMstgModule"
  , "MstgLint.lintModule (fail closed)"
  , "MstgOpt.runMstgPipeline (default full pipeline)"
  , "target backend writer (ClassFileWriter / CilDllWriter / WasmGcBinaryWriter / LLVM bitcode)"
  , "UnifiedMultiTargetLink.linkModules"
  ]

-- | Retired standalone kernel corpora: @(backend, corpus module,
-- status)@. Status is @deprecated-once-covered@: the corpus stays
-- buildable history but must no longer source measurements for cells
-- the canonical pipeline covers.
standaloneCorpora :: [(String, String, String)]
standaloneCorpora =
  [ ("clr_net10", "ClrLiveKernelsTier1/Tier2/Tier2b/Tier3/Tier4", "deprecated-once-covered")
  , ("wasmgc_wasmtime47", "WasmGcLiveBenchCorpus", "deprecated-once-covered")
  , ("llvm_phaseb", "LlvmPhaseBExpandedCorpus/Corpus2/Corpus3", "deprecated-once-covered")
  ]
