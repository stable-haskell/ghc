<!-- SPDX-License-Identifier: Apache-2.0 -->
# Lofty Goal: Content-Addressed Core/MSTG Pipeline, JFR Causal Telemetry, and Zero-Leak Hot Evaluation

- **Status:** long-horizon compiler & runtime architecture plan
- **Date:** 2026-11-17
- **Owner:** Moritz Angermann <moritz@zw3rk.com>
- **Related documents:**
  - [`lode/2026-11-16-content-addressed-ghc-jvm-architecture-spec.md`](../../lode/2026-11-16-content-addressed-ghc-jvm-architecture-spec.md) — verbatim reference specification & design provenance
  - [`RESUMABLE-ROUNDTRIPPABLE-IRS.md`](RESUMABLE-ROUNDTRIPPABLE-IRS.md) — lossless `Freeze`/`Thaw` & uniform `opt :: IR -> IR` seams
  - [`MSTG-MANAGED-STG-RATIONALE.md`](MSTG-MANAGED-STG-RATIONALE.md) — `MSTG-Core` and `MSTG-Opt` self-contained IR contracts
  - [`UNIFIED-DESIGN.md`](UNIFIED-DESIGN.md) — compiler driver, `ghcd` daemon, and packaging pipeline
  - [`../adr/0012-jvm-execution-abi-and-verifier-sandbox.md`](../adr/0012-jvm-execution-abi-and-verifier-sandbox.md) — explicit `Fiber` stack ABI & `Loader.check` sandbox allowlist
  - [`../adr/0013-thunk-and-blackhole-jmm-protocol.md`](../adr/0013-thunk-and-blackhole-jmm-protocol.md) — lock-free `VarHandle` thunk/blackhole & `throwTo` revert protocol

---

## 1. Objectives & Fit with `jvm-ghc`

`[Decision]` Extend `jvm-ghc`'s resumable `Core`/`JSTG`(`MSTG`) pipeline and persistent compiler daemon (`ghcd`) with a **two-tier content-addressed compilation, linking, and telemetry layer** optimized for sub-millisecond incremental human/AI iteration:

1. **Sub-Millisecond Definition-Level Turnaround:** Address normalized `Core` and `JSTG`/`MSTG` Strongly Connected Components (SCCs) by 256-bit cryptographic hashes (`H_sem` and `H_mstg`) so editing or synthesizing a single helper never triggers module-wide `.hi` recompilation cascades or full-JAR relinking.
2. **Causal Laziness Attribution & Space-Leak Oracles in JFR:** Attribute CPU, heap allocation, and thunk-chain depth to **both** the lexical producer (`lexicalCostCenterId`) and the downstream consumer (`forcingCostCenterId`) via low-overhead JDK Flight Recorder (JFR) events, and fail runaway lazy-accumulator tests early with actionable producer/consumer diagnostics.
3. **Zero-Metaspace-Leak Hot Evaluation at Full JIT Speed:** Load transient candidate SCCs into a warm verification JVM via weak hidden classes (`MethodHandles.Lookup.defineHiddenClassWithClassData`, omitting `ClassOption.STRONG`) wired through `CONSTANT_Dynamic`, so HotSpot C2 / Graal JIT constant-folds cross-hash calls while discarded candidates unload automatically on GC.

---

## 2. Reuse Matrix: What `jvm-ghc` Already Ships

`[Verified Fact]` Several foundational pieces of [`2026-11-16-content-addressed-ghc-jvm-architecture-spec.md`](../../lode/2026-11-16-content-addressed-ghc-jvm-architecture-spec.md) (§4.3, §5.1, §5.3, §6) are already implemented in `jvm-ghc` and must be reused rather than duplicated:

| Spec Requirement | Existing `jvm-ghc` Component | Reuse / Delta |
| :--- | :--- | :--- |
| Generic primitive/ref ADT runtime carriers (`Con0..ConN`, zero per-ADT `.class` bloat) | [`Con.java`](../../jvm/rts/src/ghcjvm/rts/Con.java) (`Con.W1`, `W2`, `R1`, `R2`, `W1R1`, array fallback; 16–24 B under `-XX:+UseCompactObjectHeaders`) | **Reuse directly.** Map `(H_adt, tyIdx, conTag)` onto existing `Info` descriptors + shared `Con.*` carriers. |
| Lock-free `VarHandle` SMP blackholing, deterministic `<<loop>>`, waiter parking, and post-WHNF free-var clearing | [`Thunk.java`](../../jvm/rts/src/ghcjvm/rts/Thunk.java) + [`ThunkUpdate.java`](../../jvm/rts/src/ghcjvm/rts/ThunkUpdate.java) (sealed 24–32 B `Thunk`, ADR 0013 L1–L6 JMM protocol) | **Reuse directly.** Do **not** introduce a second `ghc.jvm.runtime.Thunk` hierarchy; attach cost-center metadata to `Info` (§3.2). |
| JDK 25 `java.lang.classfile` & pure-Haskell `.class` emission (`INV-COMP-006`) | [`Codegen.java`](../../jvm/compiler/src/ghcjvm/compiler/Codegen.java) + [`ClassFileWriter.hs`](../../native-hs/ghc-jvm-pure/src/GhcJvm/Pure/ClassFileWriter.hs) | **Extend** with an optional `--link-mode=cas-condy` emission mode alongside standard AOT `.jar` packaging. |
| Weak hidden-class templates + `BSM_CLASS_DATA` (`ConstantBootstraps.classData`) | [`PapSpecializer.java`](../../jvm/rts/src/ghcjvm/rts/PapSpecializer.java) | **Generalize pattern** into `CasHiddenLoader` for per-SCC codegen blobs (§3.3). |
| Persistent warm compiler daemon (`ghcd`) & lossless `MSTG -> MSTG` IR round-trip | [`PureCompilerDaemon.hs`](../../native-hs/ghc-jvm-pure/app/PureCompilerDaemon.hs), [`JstgOpt.java`](../../jvm/compiler/src/ghcjvm/compiler/opt/JstgOpt.java), [`Writer.java`](../../jvm/compiler/src/ghcjvm/compiler/Writer.java) | **Plug CAS directly** into `ghcd` + `JstgOpt` between `Reader` and `Codegen`. |

---

## 3. Three Normative Adaptations to `jvm-ghc` Invariants

The illustrative Java snippets in §5 of the reference spec assume a simplified Java-call-stack evaluator. To preserve `jvm-ghc`'s non-negotiable architectural invariants (`AGENTS.md`), implementation MUST apply three adaptations:

### 3.1 Explicit `Fiber` Stack Instead of Java-Stack `Thunk.force()` (`INV-STACK-001..005`)

- **Why the raw spec snippet conflicts:** Recursive `Thunk.force() -> compute() -> unwrapIndirections()` on the Java call stack makes Java frames load-bearing for Haskell evaluation, violates `INV-STACK-001..003` (breaking `ContinuationCapture` / `cloneStack#` and safe-point root snapshots), and turns deep thunk chains into host `StackOverflowError` (`INV-STACK-005`).
- **`[Decision]` `jvm-ghc` design:**
  1. Keep all thunk entry on `Dispatcher` + `Fiber`'s explicit `ThunkUpdate` frame stack, paired with our existing bounded `$direct` / `$sdirect` / `$jvmDirect` (`MAX_JVM_DIRECT_DEPTH = 64`, `Capability.tailBudget`) accelerators (`INV-STACK-004`).
  2. Maintain `int activeThunkUpdateDepth` directly on `Fiber` (incremented on `ThunkUpdate` push, decremented on update/unwind). When `activeThunkUpdateDepth > maxAllowedThunkDepth` in verification mode, emit `ghcjvm.SpaceLeakDetectedEvent(producerCostCenterId, consumerCostCenterId, depth)` and raise a deterministic structured diagnostic **in $O(1)$ without consuming Java stack frames**.

### 3.2 `Fiber`-Owned Blackholes & Zero-Byte `Info.lexicalCostCenterId` (`INV-RTS-001..004`, `INV-HEAP-001`)

- **Why the raw spec snippet conflicts:** Binding blackhole ownership to `Thread.currentThread()` and parking carrier/virtual threads directly via `LockSupport.park` bypasses Haskell `Fiber` scheduling (`INV-RTS-001`) and breaks `throwTo` asynchronous exception masking, interruptibility, and L3/L4 blackhole revert (`INV-RTS-002`, `ADR 0013`). In addition, adding a `final long lexicalCostCenterId` field to every `Thunk` instance would add `+8 B` to millions of heap thunks (`24 B -> 32 B`).
- **`[Decision]` `jvm-ghc` design:**
  1. Keep `Fiber` as the sole blackhole owner and waiter currency via `Thunk.java` / `Capability` parking.
  2. Store `public final long lexicalCostCenterId` (truncated 64-bit hash of `(H_mstg, bindingOrd)`) on the **static `Info` table** (`Info.java`), adding **`0` bytes per heap `Thunk` or `Con` instance**.
  3. Add `long currentCostCenterId` on `Fiber`: entering a `Thunk` pushes/installs `thunk.info.lexicalCostCenterId` onto the `ThunkUpdate` slot on `Fiber`'s stack and restores the caller's `currentCostCenterId` on normal return, exception unwind (`CatchFrame`), and delimited continuation capture/restore (`PromptFrame`).

### 3.3 Sandboxed `CONSTANT_Dynamic` Linking via `Loader.java` (`ADR 0012 §1a`, `INV-COMP-005`, `INV-FFI-001..002`)

- **Why raw arbitrary `classDataAt(..., MethodHandle.class, ...)` needs gating:** Generated guest bytecode runs inside `Loader.check`'s deterministic verifier allowlist (`ADR 0012 §1a`): guest `.class` files may not hold unrestricted `MethodHandle` capabilities, touch host filesystem/network APIs, or leak raw `Closure`/`Thunk` objects across an unverified Java boundary (`INV-COMP-005`, `INV-HEAP-005`).
- **`[Decision]` `jvm-ghc` design:**
  1. Introduce a dedicated RTS bootstrap `ghcjvm.rts.CasLinkBootstrap` (authorized via an explicit `docs/adr/0031-*.md` amendment to `Loader.RTS_ALLOWLIST` before Slice 2 merges) that resolves cross-SCC `Info` / `$sdirect` / `$jvmDirect` targets from hidden-class `classData` **after** `Loader.check` has verified the hidden class's bytecode.
  2. Load candidate SCCs via `defineHiddenClassWithClassData(bytes, verifiedDeps, true)` **with `ClassOption.STRONG` omitted**, and enforce the existing bounded wall-time, heap-allocation (`AllocationCounterOps`), fuel, and no-network/restricted-FS sandbox on every hot evaluation run.

---

## 4. Two-Tier Hashing (`H_sem`, `H_mstg`) & Canonical SCC Encoding

1. **Semantic Hash (`H_sem` at Desugared / Pre-Inlining Core):**
   - Computed over $\alpha$-normalized De Bruijn `Core` SCCs with `SourceNote` ticks stripped into a sidecar `SymbolDictionary` (`costCenterId -> (Unit, Module, OccName, SrcSpan, H_sem)`).
   - Keys immutable verification receipts (QuickCheck/property pass certificates) and cross-SCC optimization summaries (`StrictnessSig`, `CprSig`, `TagSig`, `OptFacts`, unfolding), eliminating `.hi` invalidation cascades.
2. **Backend Codegen Hash (`H_mstg` at Normalized `JSTG`/`MSTG`):**
   - Computed over post-`JstgOpt` minimal Tarjan SCCs:
     - Local binders (`Closure.args`, `LetE`, `CaseE`, `Alt.binders`) map to scoped De Bruijn indices;
     - External cross-SCC references map to `ExtRef(H_dep, projIdx)`;
     - Mutually recursive SCCs (`k >= 2`) sort canonically by `preHash` with `SelfEdge` sentinel + 1D Weisfeiler-Lehman partition-refinement tie-breaking when two members have isomorphic pre-hashes, then encode intra-SCC edges as `MutualRef(0..k-1)`.
   - ADTs (`TyCon` SCCs) hash structurally with De Bruijn type-variable indices and an opt-in `NominalTag` salt on human-locked boundary types so domain `newtype`s (`Usd` vs. `Eur`) never alias accidentally, while typeclass dictionaries hash through the ordinary value-SCC pipeline.
   - Keys verified `.class` bytecode blobs in the Content-Addressable Store (CAS), keeping monolithic AOT `.jar` builds 100% deterministic and byte-identical when `--link-mode=aot` (default) is selected.

---

## 5. Phased Implementation Slices (`BUILD` Track)

Each slice is independently runnable, preserves existing AOT `.jar` behavior by default, and ships with a focused acceptance check:

- **Slice 1 — Canonical `MSTG` SCC Hasher & Lossless CAS Store (`H_mstg` + `SymbolSidecar`):**
  - Implement Tarjan minimal-SCC partitioning, De Bruijn local binder canonicalization, `SourceNote` span extraction into `SymbolSidecar`, and 256-bit content hashing (with Weisfeiler-Lehman tie-breaking on symmetric mutual recursion) over `Jstg.Doc` (`jvm/compiler/src/ghcjvm/compiler/cas/` and pure-Haskell mirror in `ghc-jvm-pure`).
  - *Acceptance oracle:* Swapping declaration order of `evenN`/`oddN`, renaming local binders, or shifting line numbers produces identical `(H_mstg, projIdx)` across synthetic fixtures and all `207` `boot-archive` modules while preserving exact `SrcSpan` lookup in `SymbolSidecar`.
- **Slice 2 — `ADR 0031` + `CasLinkBootstrap` + Zero-Leak Weak Hidden-Class Hot Evaluator (`ghcd --eval-cas`):**
  - Propose and accept `ADR 0031` extending `Loader.RTS_ALLOWLIST` for `CasLinkBootstrap`; emit `--link-mode=cas-condy` per-SCC hidden classes wired via `defineHiddenClassWithClassData` (weak, no `ClassOption.STRONG`) inside a resident JVM worker managed by `ghcd`.
  - *Acceptance oracle:* Mutating 5,000 candidate expressions in a single long-lived JVM executes at C2 JIT speed (`CONSTANT_Dynamic` fold verified), passes `Loader.check` + sandbox isolation, and unloads discarded hidden classes under GC without Metaspace growth.
- **Slice 3 — Zero-Byte `Info.lexicalCostCenterId`, `Fiber` Causal JFR Events, and Space-Leak Oracle:**
  - Add `lexicalCostCenterId` to `Info.java` (`0 B` heap overhead per `Thunk`), `currentCostCenterId` + `activeThunkUpdateDepth` to `Fiber.java` (preserved across `ThunkUpdate`, `CatchFrame`, and `PromptFrame`), and JFR events (`ThunkForceEvent`, `SpaceLeakDetectedEvent`, chunk-periodic `SymbolDictionaryEvent`).
  - *Acceptance oracle:* Lazy `foldl (+) 0 [1..N]` vs. strict `foldl' (+) 0 [1..N]` fixture deterministically triggers `SpaceLeakDetectedEvent` at configured threshold `K` naming both the lexical thunk producer and forcing consumer with resolved human `Module.function (file:line)` spans, with `< 1%` warm benchmark overhead when JFR threshold/oracle is disabled.
- **Slice 4 — Frontend `H_sem` Core Hashing & Invalidation-Free Cross-SCC Summary/Verification Cache:**
  - Add pre-inlining `Core` `H_sem` canonical hashing to `ghc-jvm-frontend` / `ghcd`, caching `{OptFacts, Unfolding, H_mstg, PropertyReceipt}` by `H_sem` so downstream SCCs inline and unbox across hash boundaries with zero `.hi` cascade recompilation.
  - *Acceptance oracle:* Editing an unreferenced sibling function in a multi-module package causes `0` downstream SCC recompilations; α-equivalent edits hit `H_sem` in `< 1 ms`.

---

## 6. Follow-On Frontend Track: Dissolving `.hs` Modules & `.hs-boot` via Declaration-Level SCC Parallelism

Slices 1–4 dissolve `.hs -> .o` **after** typechecking (`Core` `H_sem` and `MSTG` `H_mstg`), while GHC's frontend (`Parse -> Rn -> Tc`) still schedules whole `.hs` modules along `ModGraph`. Lifting SCC granularity all the way to **top-level surface declarations** completes the architecture:

1. **Eliminate `.hs-boot` / `.hi-boot` (`{-# SOURCE #-}`):**
   - `.hs-boot` exists solely because legacy GHC's dependency graph has *files* as vertices rather than *declarations*. Parsing all unit files in parallel first and building one unit-wide declaration dependency graph lets cross-file type cycles (`A.T <-> B.U`) and cross-file value cycles (`A.f <-> B.g`) form ordinary multi-file Tarjan `DeclSCC`s — feeding directly into Slice 4 (`H_sem`) and Slice 1 (`H_mstg` `MutualRef(0..k-1)`) with zero `.hs-boot` duplication. Legacy `.hs-boot` files and `{-# SOURCE #-}` pragmas degrade to optional signature assertions for unmodified upstream packages.
2. **Saturate All CPU Cores via Fine-Grained Top-Level Item Compilation (`DeclSCC` Work-Stealing):**
   - **What Slices 1 & 4 already solve:** Once in `Core`/`MSTG`, every minimal Tarjan SCC is already an independent content-addressed compilation unit (`H_sem -> Core2Core -> MSTG -> JstgOpt -> H_mstg -> Codegen`), so backend optimization and `.class`/`.bc`/native `CodeAtom` emission parallelize per-SCC across all cores without god-module bottlenecks.
   - **What lifting to `Rn`/`Tc` unlocks:** Separating unit-wide **type/class/instance header checking** from **binding RHS typechecking** — and using **explicit top-level type signatures (`f :: A -> B`) as typecheck cut-points** — allows callers of `f` to typecheck concurrently with `f`'s RHS body on independent cores (joining on `f`'s `H_sem` unfolding summary only at `Core2Core` inlining time, or in `< 1 ms` on a CAS hit).
   - **Determinism & staging fences:** Typeclass instance environments are sealed per unit after header checking so coherence never depends on worker scheduling; unannotated bindings (no top-level signature) retain inferred-type DAG edges; Template Haskell splices (`$(...)`) fence only on the transitive `DeclSCC` cone required to hot-evaluate the splice via Slice 2 weak hidden classes in `ghcd`.

