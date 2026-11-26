<!-- SPDX-License-Identifier: Apache-2.0 -->
# Resumable, Losslessly Round-Trippable Compiler IRs

Pure-Haskell multi-phase IR ladder (`Core -> STG -> USTG -> Cmm / JSTG`)
with lossless dual wire projections and uniform endomorphic
`opt :: IR -> IR` transformers.

## Modules

- `PhaseIrs.hs` — canonical `CoreIr`, `StgIr`, `UstgIr`, `CmmIr`
  types preserving 100% of compiler metadata (`IdInfo`, `TyCon` /
  `DataCon` layouts, `Unique` namespaces, System FC coercions,
  closure captures, update flags, `PrimRep` lists, `CmmProc` /
  `CmmGraph`, `Sp` / `Hp`, `MachOp`).
- `DualWireCodec.hs` — lossless binary (`.bcore` / `.bstg` /
  `.bustg` / `.bcmm`, magic header + version + bounds-checked
  reader) and canonical S-expression text (`.core` / `.stg` /
  `.ustg` / `.cmm-ir`) projections via `IsResumableIr`.
- `PhaseLinter.hs` — `O(N)` `coreLint`, `stgLint`, `ustgLint`,
  `cmmLint` verifiers run at every seam and pass boundary.
- `PhasePipeline.hs` — cross-phase lowerings (`coreToStg`,
  `unariseStg`, `ustgToCmm`, `ustgToJstgDoc`), endomorphic pass
  pipelines (`coreToDos`, `stgToDos`, `ustgToDos`, `cmmToDos`) with
  the `installToDos` plugin hook, reference evaluators, `ustgToDll`
  (real `.dll` via `JstgToCil` + `CilDllWriter`), and the monolithic
  `commuteMonolithic` oracle.
- `MiscompileBisector.hs` — `bisectPassChain`: binary search over
  frozen pass checkpoints to the first semantics-changing pass.
- `ResumableIrPipeMain.hs` — Unix-pipe CLI (`ghc-ir-pipe
  --phase=core|stg|ustg|cmm --opt=... --lint
  --in-fmt=bin|sexpr --out-fmt=bin|sexpr --lower-next`).
- `ResumableIrCheck.hs` — 150+ check suite covering all three CI
  invariants (round-trip identity, byte-identical pipeline
  commutation, per-pass linting + sub-2ms bisection), negative lint
  rejections per phase, real boot-module `USTG` round-trips, and
  byte-identical `.dll` commutation.

## Three CI invariants

1. **Round-trip identity:** `thaw(freeze(ir)) == ir` (and byte-stable
   re-freeze) in both projections, every phase.
2. **Pipeline commutation:** `commuteMonolithic` bytes equal the
   freeze/thaw/resume path at every seam, for `.dll` and
   `.bcmm` / `.cmm-ir`.
3. **Seam + per-pass linting and bisection:** every resumed input and
   pass boundary is linted; `bisectPassChain` pinpoints a planted
   buggy pass in under 2ms.
