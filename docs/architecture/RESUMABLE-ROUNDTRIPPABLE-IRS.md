<!-- SPDX-License-Identifier: Apache-2.0 -->
# Lofty Goal: Resumable, Losslessly Round-Trippable Compiler IRs

- **Status:** long-horizon compiler architecture goal
- **Date:** 2026-11-14
- **Owner:** Moritz Angermann <moritz@zw3rk.com>
- **Related documents:**
  - [`UNIFIED-DESIGN.md`](UNIFIED-DESIGN.md) — driver phase pipeline & `jstg`/`mstg` stdin/stdout commutation model
  - [`MSTG-MANAGED-STG-RATIONALE.md`](MSTG-MANAGED-STG-RATIONALE.md) — `MSTG-Core` and `MSTG-Opt` self-contained IR contracts
  - [`LLVM-BITCODE-AND-POST-STG-BACKEND-PLAN.md`](LLVM-BITCODE-AND-POST-STG-BACKEND-PLAN.md) — binary bitcode IR stage

---

## 1. Motivation & Problem Statement

`[Verified Fact]` GHC has rich internal intermediate representations (`Core`, `STG`, `Unarised STG`, `Cmm`), yet in upstream GHC they are **write-only debug dumps** (`-ddump-simpl`, `-ddump-stg-final`, `-ddump-cmm`):

- Pretty-printed dumps strip `Unique` namespaces, `IdInfo` (`DemandSig`, `CprSig`, `Arity`, `OneShotInfo`, `TagSig`, `CafInfo`, `InlinePragma`, `Unfolding`), `TyCon`/`DataCon` representation tables, coercion witnesses, and foreign stubs.
- Historical *External Core* (removed in GHC 7.8) failed because it maintained a separate, manually synchronized surface syntax and parser that constantly drifted from in-memory `CoreExpr` / `ModGuts`.
- Even `.cmm` only parses handwritten RTS primitives — GHC **cannot** read back the `Cmm` it dumps from `-ddump-cmm`!

Because passes only communicate via implicit in-memory `HscEnv` / `UniqSupply` / `CgGuts` state:
1. **Every compiler test is forced to be an end-to-end `.hs` test:** Testing a single late pass (`unarise`, `SpecConstr`, `MstgOpt`, codegen) requires running `Parser → Renamer → Typechecker → Desugarer → Simplifier` first — making tests slow and fragile whenever an unrelated earlier pass perturbs its output.
2. **Pass-level bisection, fuzzing, and bug-shrinking are crippled:** You cannot isolate a miscompilation to one pass by piping the exact serialized pre-pass IR into that single pass and shrinking the IR directly.

---

## 2. Target Architecture: Unix-Pipe Composability + Zero-Cost Monolithic In-Memory Fast Path

Extend the phase-resumability pattern already proven at our `JSTG`/`MSTG` seam ([`UNIFIED-DESIGN.md`](UNIFIED-DESIGN.md) §3) to **every major IR boundary in GHC**, while keeping the default monolithic `ghc` in-memory pointer handoff 100% untouched (zero serialization overhead during normal builds):

```text
Monolithic fast path (default `ghc -O2 -c Main.hs` — zero serialization, pure in-memory AST handoff):
  Frontend ──► Core ──► (Core->Core)* ──► Core2Stg ──► (STG->STG)* ──► Stg2Mstg ──► (MSTG->MSTG)* ──► Codegen

Equivalent piped sub-program / per-IR endomorphic `opt` invocation (byte-identical final `.class` / `.dll` / `.bc` / `.o`):
  ghc --emit-core  - Main.hs                     \
  | ghc -x core    --opt-core  -                 \
  | ghc -x core    --core2stg  -                 \
  | ghc -x stg     --opt-stg=cse,unarise -       \
  | ghc -x ustg    --stg2mstg  -                 \
  | ghc -x mstg    --opt-mstg=lambda-lift,tmc -  \
  | custom-mstg-pass                             \
  | ghc -x mstg    --opt-mstg=virtual-con,simd - \
  | ghc -x mstg    -c - -o Main.o
```

Every compiler IR `IR_k` (`Core`, `STG`, `USTG`, `MSTG`, `Cmm`, `Bitcode`) uniformly separates **cross-IR lowering morphisms** (`IR_k -> IR_{k+1}`) from **composable endomorphic `opt :: IR_k -> IR_k` pass pipelines** (`Core2Core`, `Stg2Stg`, `Mstg2Mstg`, `Cmm2Cmm`, `Bitcode2Bitcode`), exposed symmetrically via **both** in-memory GHC plugin hooks (`installCoreToDos`, `installStgToDos`, `installMstgToDos`, `installCmmToDos`) and standalone `stdin -> stdout` CLI/pipe transformers (`--opt-core`, `--opt-stg`, `--opt-mstg`, `--opt-cmm`) verified before and after every pass by `-d<ir>-lint`.

---

## 3. Design Rules (Avoiding the Fate of GHC 7.8 *External Core*)

1. **Self-Contained Module Envelope (No Ambient `HscEnv` Re-Inference):**
   - Each serialized IR unit carries an explicit, minimal **local environment header**: referenced `TyCon`/`DataCon` representation layouts, external imported binder signatures (`Arity`, `Strictness`, `TagSig`, `CallingConv`), deterministic local binder IDs (eliminating `UniqSupply` non-determinism!), `ForeignStubs`, and module identity.
   - Resuming at `-x stg` or `-x mstg` requires **zero `.hi` package-database chasing** unless a pass explicitly requests cross-module unfoldings.

2. **One Canonical AST, Dual Lossless Projection (Binary Framing + Text/S-Expr):**
   - Never maintain a second "external" AST type that can drift from the compiler's real IR.
   - Derive **one lossless codec** (`Freeze`/`Thaw`) directly from the compiler's IR types with two wire encodings of the exact same schema:
     - **Compact binary stream** (`.bcore`, `.bstg`, `.bustg`, `.bmstg`, `.bcmm`) for sub-millisecond Unix `stdin | stdout` piping; and
     - **Deterministic textual / S-expression / canonical JSON projection** (`.core`, `.stg`, `.ustg`, `.mstg`, `.cmm-ir`) for human-readable golden tests, `git diff`, and syntax-aware delta-debugging (`creduce` / `ghc-reduce`).

3. **Three Non-Negotiable Laws (Mechanically Checked in CI, Phased Back-to-Front):**
   - **Law 1 — Round-Trip Identity:** `thaw(freeze(ir)) === ir` and `freeze(thaw(bytes)) === bytes` (including every `IdInfo` / `OptFacts` / coercion / `TagSig` field — verified automatically across all `207` `boot-archive` modules).
   - **Law 2 — Pipeline Commutation (Backend-First Rollout):** Monolithic `ghc -O2 -c M.hs` **must emit byte-identical object/bytecode** to breaking the pipeline at resumable IR seams and resuming from disk or `stdin | stdout` pipes (`INV-COMP-001`, deterministic emission). Roll out strict byte-identical commutation **back-to-front** — starting from Day 1 on the self-contained backend seams (**`USTG → MSTG-Core → MSTG-Opt → ClassFile / CIL / Bitcode`**) where typechecker/rule closures are absent, and then extending outward to `STG` and canonical `Core` checkpoints (`core-prep` / post-simplifier) using deterministic scoped binder numbering so internal `Core2Core` unfolding/rule cache state never blocks initial adoption.
   - **Law 3 — Verifier/Linter at Every Seam:** Every resumable phase begins with an `O(N)` structural + type/rep verifier (`CoreLint`, `StgLint`, `UstgLint`, `MstgVerify`, `CmmLint`) so malformed or fuzzed inputs fail closed with a source-spanned diagnostic rather than panicking downstream codegen.

---

## 4. Payoffs Across Testing, Debugging, and Multi-Backend Velocity

- **Sub-millisecond surgical unit tests per pass:** Test `CoreOpt` rules, `unarise` edge cases, `GHC.Mstg.Optimize` (`TmcLoop`, `RegionVirtualCon`, `$unboxed`), `ClassFileWriter.hs`, `CilDllWriter.hs`, or `LlvmBitcodeWriter.hs` directly on 15-line `.core` / `.ustg` / `.mstg` fixtures without running the Haskell typechecker or worrying that an upstream simplifier tweak silently invalidated what the test actually exercises.
- **Property-based fuzzing & differential IR interpreters:** Generate well-typed random `Core` / `USTG` / `MSTG` programs with QuickCheck/Hedgehog and check `evalIR(before) == evalIR(pass(before)) == runTarget(codegen(pass(before)))` per pass!
- **Instant miscompilation bisection & shrinking:** Dump all pipeline stages on a failing package module, find the exact single pass `P_i` where `evalIR(IR_i) != evalIR(IR_{i+1})`, and shrink `IR_i` standalone in seconds.
