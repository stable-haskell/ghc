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
  Right (Phase2Result pm (emitPhase2Bytes pm))

-- | Byte-only entry point for callers that do not need the AST.
compilePhase2Bytes
  :: TargetProfile
  -> MstgModule
  -> MstgIdent
  -> Phase2Config
  -> Either String ByteString
compilePhase2Bytes profile mod_ entry cfg =
  prBytes <$> compilePhase2 profile mod_ entry cfg
