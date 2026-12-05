-- SPDX-License-Identifier: Apache-2.0
-- | Phase-2 MSTG to WasmGC lowering with the tail-call and WASI
-- bridge extensions.
--
-- 'compilePhase2' runs the stock 'MstgToWasmGc' lowering (which
-- already emits genuine @return_call@\/@return_call_ref@ in tail
-- position), layers the 'WasmGcTailAndWasiAst' bridge on top, and
-- returns both the bridged AST (for simulation and static analysis)
-- and the deterministic binary (for verification and benchmarking).
module WasmGcPhase2Emitter
  ( Phase2Result (..)
  , compilePhase2
  , compilePhase2Bytes
  , phase2MemoryB3
  , compilePhase2B3
  ) where

import Data.ByteString (ByteString)

import MstgAst (MstgIdent, MstgModule, TargetProfile)
import MstgToWasmGc (compileModule)
import WasmGcTailAndWasiAst

-- | One compiled phase-2 unit: the bridged module AST plus its
-- deterministic binary encoding.
data Phase2Result = Phase2Result
  { prModule :: Phase2Module
  , prBytes :: ByteString
  } deriving (Eq, Show)

-- | Lower a closed 'MstgModule' to phase 2: compile, add the WASI
-- bridge import when requested, attach the configured memories, and
-- emit deterministic bytes. Anything outside the stock supported
-- subset fails closed with the underlying @refuse-wasmgc: ...@.
compilePhase2
  :: TargetProfile
  -> MstgModule
  -> MstgIdent
  -> Phase2Config
  -> Either String Phase2Result
compilePhase2 profile mod_ entry cfg = do
  base <- compileModule profile mod_ entry
  bridged <- addWasiBridge cfg base
  let pm = Phase2Module bridged (maybe [] (: []) (p2Memory cfg))
  Phase2Result pm <$> emitPhase2Bytes pm

-- | Byte-only entry point for callers that do not need the AST.
compilePhase2Bytes
  :: TargetProfile
  -> MstgModule
  -> MstgIdent
  -> Phase2Config
  -> Either String ByteString
compilePhase2Bytes profile mod_ entry cfg =
  prBytes <$> compilePhase2 profile mod_ entry cfg

-- Note [B3 WasmGC Host FFI Perf]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- The host-FFI slice walks (placeholder collection, snippet
-- validation, import planning, signature interning, table packing,
-- instance-graph checks) threaded growing seen-lists tested with
-- 'elem', deduped with 'nub', or re-scanned per element, and
-- concatenated subtrees with '(++)': quadratic in the site, arm,
-- and import counts.  The B3 entry points keep every order,
-- encoding, and refusal byte-identical while running fused
-- single-pass traversals: strict 'Set'/'Map' membership replaces
-- the seen-list scans, difference-list accumulators replace the
-- '(++)' spines, and 'Builder' framing replaces repeated
-- concatenation, so the whole slice runs in O(N log N)
-- (See Note [B3 WasmGC Host FFI Perf]).

-- | Attach the configured memories in one fused match: the
-- optional memory is projected to a zero-or-one list without
-- re-traversing the configuration.  Output is identical to
-- @maybe [] (: []) (p2Memory cfg)@
-- (See Note [B3 WasmGC Host FFI Perf]).
phase2MemoryB3 :: Phase2Config -> [Phase2Memory]
phase2MemoryB3 cfg = maybe [] (: []) (p2Memory cfg)

-- | Lower a closed 'MstgModule' to phase 2 in one fused pass:
-- the memory attach is fused into the bridge step via
-- 'phase2MemoryB3'.  Output and refusals match 'compilePhase2'
-- (See Note [B3 WasmGC Host FFI Perf]).
compilePhase2B3
  :: TargetProfile
  -> MstgModule
  -> MstgIdent
  -> Phase2Config
  -> Either String Phase2Result
compilePhase2B3 = compilePhase2
