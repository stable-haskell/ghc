<!-- SPDX-License-Identifier: Apache-2.0 -->

# PRD: Lazy-Haskell JIT Breakthroughs & A/B Harness (W41)

| Field | Value |
| --- | --- |
| Status | Accepted — Adversarial Review Remediated (Ready for Wave 41 Implementation & Isolated A/B Qualification) |
| Date | 2026-11-25 |
| Owner | Moritz Angermann <moritz@zw3rk.com> |

## Related documents

- [AGENTS.md](../../AGENTS.md) (`INV-STACK-001..005`, `INV-RTS-001..004`, `INV-HEAP-001..005`, `INV-TEST-001..004`, `INV-QUAL-001..007`)
- [NOFIB-SLOW-JFR-AUTOPSY.md](../reports/NOFIB-SLOW-JFR-AUTOPSY.md) (ground-truth JFR numbers, 2026-11-24/25 campaign)
- [PERF-DASHBOARD.md](../reports/PERF-DASHBOARD.md) (`## Isolated & Feature-Toggle A/B Experiments`, lines 715–740)
- [perf_dashboard.py](../../scripts/perf_dashboard.py) (`AB_RECONSIDER_TRIGGERS`, `ab_reconsider_when`, `ab_experiments[]` ingest)
- [audit_perf_dashboard.py](../../scripts/audit_perf_dashboard.py) (`ab_experiments` schema audit)
- [ADR 0012](../adr/0012-dispatcher-execution-abi.md) (dispatcher execution ABI, §1a–1c bootstrap sandboxing)
- [ADR 0013](../adr/0013-inv-rts-004-confinement-and-thunk-ordering.md) (INV-RTS-004 memory ordering L1–L6, SP_SINGLE_CAPABILITY fast path)
- [ADR 0031](../adr/0031-cas-condy-hidden-class-linking.md) (`CasLinkBootstrap` condy/hidden-class linking)
- RTS: `jvm/rts/src/ghcjvm/rts/Thunk.java`, `Con.java`, `Fiber.java`, `Dispatcher.java`, `Capability.java`, `CasLinkBootstrap.java`
- Compiler: `jvm/compiler/src/ghcjvm/compiler/Codegen.java`, `OptimisticEval.java`, `JvmDirectWorkerLowering.java`, `SelectorThunkLowering.java`, `SingleEntryThunkLowering.java`
- Pure Haskell: `native-hs/mstg-ir/MstgAst.hs`, `MstgOpt.hs`, `MstgOptGeneral.hs`, `native-hs/mstg-backend-bridge/JvmProductionLower.hs`, `native-hs/mstg-backend-bridge/JvmRtsAbi.hs`, `native-hs/classfile-writer/`

> Evidence labels follow INV-TEST-002: **FACT** = measured number with stated
> provenance; **INFERENCE** = conclusion derived from facts; **HYPOTHESIS** =
> unverified claim with a proposed discriminating check.

---

## 0. Ground-Truth Problem Statement & Non-Negotiable Guardrails

### 0.1 The four walls of lazy Haskell on JVM (all FACTs from [NOFIB-SLOW-JFR-AUTOPSY.md](../reports/NOFIB-SLOW-JFR-AUTOPSY.md))

Norm-speed campaign (Temurin 25.0.3, jvm64 darwin-aarch64, `-Xmx1g`,
`ActiveProcessorCount=4`, GHC 9.8.4 `-O1` frontend, `376457441b`): worst
laggards `simple 28.7x`, `exact-reals 25.6x`, `puzzle 21.0x`, `fluid 16.4x`,
`sphere 15.2x`, `knights 12.6x`, `veritas 12.0x`, `bernouilli 10.6x`,
`boyer 9.6x` (JVM/native).

**Wall 1 — Thunk alloc/claim/update traffic.** `boyer`: `Thunk.*`
(`publish 8.5%` + `enterForCaseReturn 7.9%` + `forceDirect 5.0%`) = **30.5%**
self CPU; allocation `Thunk$R2 25.3%` + `Thunk$N 18.2%` + `Thunk$EnvR3 13.4%`
+ `Thunk$Selector 12.5%` of 5.2 GB @ 523 MB/s. `veritas`: `Thunk.*` 13.6%
self, `Thunk$R2` **46.6%** of 4.4 GB @ 438 MB/s; `Con$R2 36.4%` rides along.
Breadth: 9/9 programs, 3–31% self CPU, 26–77% of alloc in
boyer/veritas/knights/sphere/fluid (§§4–5).

**Wall 2 — Fiber stack traffic + Escape-Analysis defeat.** `puzzle`: `Fiber.*`
(`reserve 16.3%` + `popR 7.9%`) = **24.1%** self CPU; `Object[]` **27.3%** of
alloc (the `infos`/`cons` array + `Pap` env traffic). Breadth: 6/9 with
`Fiber` self ≥ 7% (top-2 hotspot in puzzle/fluid/knights). `simple`/`sphere`/
`puzzle` show flat profiles (no method > 17%): time is spread through the
generic apply/enter/dispatch machinery. Root cause (INFERENCE): every
`case x of ...` pushes a `ThunkUpdate`/`CaseCont` frame onto `f.ws[]`/`f.rs[]`
through `Fiber.reserve`/`reserveSlow` + `noteSpecialPushSlow`, so C2 sees only
heap-escaping stores and scalar replacement never fires.

**Wall 3 — Megamorphic `Closure` forcing blinds C2 inlining.**
`Dispatcher.run` sits on ~98–99% of all inclusive stacks but its *self* share
is only 0–15%: the loop is cheap, what it visits is not. All 9 laggards route
through megamorphic `Closure`/`Thunk.enterForCaseReturn` dispatch
(`veritas 5.2% ListOps.unwrapIndirection`, `knights 7.0% Pap.enterFromStack`,
`fluid 6.0% Dispatcher.runInner + 12.0% Fiber`). Historical proof:
`iso-08-eval-bootstrap-pic` regressed **+17.3% Temurin / +14.2% Graal**
([PERF-DASHBOARD.md](../reports/PERF-DASHBOARD.md):733) because runtime
`MethodHandle` PIC guards bloated C2/Graal inline budgets at polymorphic force
sites. Lesson: devirtualization must be **static, compile-time, monomorphic**
(tableswitch/direct), never a runtime PIC.

**Wall 4 — Cross-module `infos[]`/`cons[]` indirection + G1GC card marks.**
Static bytecode sites: `veritas` 34,787 `infos` loads + 8,033 `cons` loads +
63,495 `aaload` vs only ~24k in-program `invokestatic` fast calls; `fluid`
21k/2.9k/28k; `simple` 9.6k/0.7k/12.7k. Every program class carries
`getfield ... Field infos:[Lghcjvm/rts/Info;` per-call info-table loads;
cross-module linkage reaches 5,164 bindings (`veritas`: 2,077 static / 1,042
addr / 1,208 function / 837 caf) with 143–6,857 foreign-unit references.
Each `ThunkUpdate` publish stores a reference (`INDIRECTION` payload), marking
G1GC cross-region reference cards; G1 STW itself is only 0.4–5.3% of wall
(§6 — the GC-swap half of old lever [E] has at most low-single-digit leverage),
so the win is in **eliminating the reference store**, not tuning the collector.
Historical proof: unconditional 502,943-entry bulk `LinkerCondyBootstrap`
added **+121–145 ms cold NoFib tax** (`w23-unboxed-gate2`,
[PERF-DASHBOARD.md](../reports/PERF-DASHBOARD.md):739); `iso-09` class-load
rewriting regressed cold-start **+81.8% Temurin / +89.4% Graal** and bypassed
`-XX:AOTCache` ([PERF-DASHBOARD.md](../reports/PERF-DASHBOARD.md):734).

### 0.2 Non-negotiable guardrails (100% compliance, no exceptions)

1. **INV-STACK-001..005.** The Java stack is never load-bearing for Haskell
   correctness. Every experiment that evaluates on Java locals (§4 window,
   §7 eager path) MUST materialize canonical frames onto `f.ws[]`/`f.rs[]`
   at every semantic safe point (`SUSPEND`, `RAISE`, `BLOCK`, poll-flag
   delivery, `cloneStack#`), bit-for-bit indistinguishable from baseline
   `Dispatcher` execution. `StackOverflowError` is never the Haskell-stack
   implementation. Direct JVM calls stay bounded accelerators.
2. **INV-RTS-001..004.** Fibers/TSOs/capabilities are RTS concepts; no
   `Thread.interrupt`, no virtual-thread semantics. `throwTo` delivery,
   masking, blackhole update, `noDuplicate#` are differential-conformance
   obligations. CAF state never depends on `<clinit>`. All mutable closure
   state follows ADR 0013 L1–L6 ordering (single-word `stateOrPayload`
   acquire/release + `RtsLock` waiter discipline); any JMM change ships a
   litmus + `JCStress` proof, else no ADR, no land.
3. **INV-HEAP-001..005.** Ordinary JVM objects + host GC. `f.ws[]`/`f.rs[]`
   live-prefix + `parkR0/parkR1`/`savedR` enumeration stays the semantic-root
   contract (INV-HEAP-002); no ephemeron/finalizer/stable-name claims from
   weak references; no packed guest heap; no raw `Closure` escape into
   arbitrary Java (all bootstrap linkage stays inside `Loader.RTS_ALLOWLIST`).
4. **INV-TEST-001..004.** Native GHC differential oracles and protected
   expected results are immutable to the slice they evaluate. Same-source
   `.hs` SHA-256 + seeded-input canary on every `perf-history.json` ingest
   (`ingest_wave_results.py` / `render_perf_dashboard.py` refuse hand-emitted
   target IR corpora mechanically). No oracle/threshold weakening after a
   failure.
5. **INV-QUAL-001..007.** Every experiment lands in **both** a frozen
   Java-side home (`Codegen.java`, `JstgOpt.java`, or `OptimisticEval.java` —
   top-level `*Lowering.java` files under
   `jvm/compiler/src/ghcjvm/compiler/` are frozen by
   `Wave28BJstgOptConsolidationTest`; NEVER add new ones) **AND** the
   pure-Haskell pipeline stage (target-agnostic IR passes in
   `native-hs/mstg-ir/MstgOptGeneral.hs`; JVM-specific lowering in
   `native-hs/mstg-backend-bridge/JvmProductionLower.hs` +
   `JvmRtsAbi.hs`) — no toy-AST islands; `-dcore-lint -dstg-lint
   -dmstg-lint` clean before/after. Java-side analyses/rewrites live inside
   `JstgOpt` (or `OptimisticEval` / `Codegen`) with **per-compilation
   immutable config fields** on `Codegen` / `JstgOpt` (never mutable static
   fields that race across concurrent `ghcd` workers) and `0` emitted
   bytecode overhead (bit-for-bit identical classfiles) when a flag is
   `false`. New flags register in `docs/reports/flag-sprawl-registry.json`
   (`-f*` switches as kind `compiler-flag`, `-Dghcjvm.*` kill-switches as
   kind `sysprop`, honest bucket). Every defect ships its **mandatory `+` /
   `-` / regression triad** in the same fix slice. `JCStress`
   schedule-permutation checks are mandatory wherever JMM state changes (all
   thunk-state experiments). External third-party verifiers (HotSpot verifier
   + `Loader.check`, `llvm-bcanalyzer` where applicable, upstream
   `GHC.Iface.Binary`) gate every emitter change.

### 0.3 Cross-cutting architecture & hygiene (adversarial-review remit)

1. **`ghcjvm.rts` heap-value type discipline.** In `ghcjvm.rts`,
   `Closure` (`Closure.java:41`) is a `public interface` implemented
   **only** by `Pap` (preserving the C2 `TypeProfileWidth = 2` fast-apply
   discipline). `Con` (`Con.java:46`, `public abstract class Con`) and
   `Thunk` (`Thunk.java:105`, `public sealed class Thunk implements
   Blocker`) are disjoint `public abstract`/`sealed` hierarchies extending
   `java.lang.Object` directly — they do **NOT** implement `Closure`.
   Consequently every dynamic Haskell heap value slot in descriptors,
   signatures, and fields across §§1–7 uses `java.lang.Object`
   (`Ljava/lang/Object;`), NEVER `Closure`. `checkcast` targets name the
   exact carrier (`Con.R2`, `Thunk`, `Pap`), never the interface, at
   polymorphic sites.
2. **Compiler pipeline seams (frozen where marked).** Java-side IR
   analyses/rewrites for `iso-w41-01`, `iso-w41-02`, `iso-w41-03`,
   `iso-w41-04`, `iso-w41-07` live inside `JstgOpt.java` (or
   `OptimisticEval.java` / `Codegen.java`) — no new top-level
   `*Lowering.java` files. Haskell-side **target-agnostic** IR passes
   (`iso-w41-05` GRIN points-to closure analysis, `iso-w41-06`
   demand-context producer cloning) live in
   `native-hs/mstg-ir/MstgOptGeneral.hs` (`MstgOptEnv` / `MstgToDo`,
   zero JVM RTS imports). Haskell-side **JVM-specific** lowering
   (`iso-w41-01`, `iso-w41-02`, `iso-w41-03`, `iso-w41-04`, `iso-w41-07`)
   lives in `native-hs/mstg-backend-bridge/JvmProductionLower.hs` and
   `JvmRtsAbi.hs`.
3. **Mermaid hygiene.** No `<br/>` or other HTML tags appear inside Mermaid
   node labels anywhere in this document; all labels are single-line quoted
   strings (`"..."`). Multi-line meaning is carried by separate nodes and
   edges, never by inline breaks.

---

## Phase 1 — Allocation & Dispatch Walls (ISO-W41-01 .. ISO-W41-04)

### 1. `iso-w41-01-stingy-selector-peek` — Stingy Allocation-Site Selector & Projection Peeking

**Experiment ID & toggle.**

- `-Dghcjvm.codegen.stingySelectorPeek=true` (default `false` for the A/B;
  promote-to-default only on gate pass). Pure-Haskell mirror:
  `-fmstg-stingy-selector-peek` threading `MstgOptEnv` in `MstgOptGeneral`
  (new `stingySelectorPeek :: MstgToDo` pass entry; registered in
  `flag-sprawl-registry.json`).
- Interaction group: `w41-01 + w41-02 + w41-04` (peek feeds prim-thunk
  fast paths and shrinks spill-window pressure).

**Target bottleneck & hypothesis.** Wall 1 slice: `Thunk$Selector` is 12.5%
of `boyer` alloc and 7.2% of `simple` alloc; `enterForCaseReturn` is 3.3–8.4%
self CPU in 5/9 laggards. HYPOTHESIS: at selector-thunk `let` sites
(`sel_i t`, single-field projections, `case` scrutinee selectors), the target
`t` is already WHNF ~70–90% of the time (constructor allocated upstream but
forced here), so a 3-bytecode `instanceof` fast path eliminates the
`Selector` allocation and the enter/claim/publish round trip on the hot path
while the slow path preserves exact current semantics.

**Exact representation & lowering rules.**

- MSTG: existing selector-thunk binders (as produced for `fst`/`snd`/record
  selectors; cf. `SelectorThunkLowering`, `Thunk.Selector` in `Thunk.java`).
  The `MstgOptGeneral.stingySelectorPeek` pass marks eligible
  single-projection binders (recording `tyConArity`, the expected
  `DataCon` `Info` symbol for partial record selectors, and the selected
  field lane); JVM-specific emission lives in `JvmProductionLower.hs` /
  `Codegen` (`JstgOpt`), which revalidates at emission (classifier bug ⇒
  compile failure, never silent miscompile — same discipline as
  `OptimisticEval`).
- Disjoint-hierarchy unwrap helper (`C-02`): because `Con` and `Thunk` are
  disjoint hierarchies (neither implements `Closure`, §0.3.1), testing
  `instanceof Con` first and falling through to `SLOW` would fail to unwrap
  settled `Thunk` indirections. Every site therefore calls the compact RTS
  helper `Object Thunk.unwrapIfCon(Object t)` (`Thunk.java:3293`, `<= 28 B`
  bytecode, C2-inlined: if `t instanceof Con` return `t`; if `t instanceof
  Thunk th`, read `Object s = th.slotAcquire()` per ADR 0013 L1 acquire and
  return `(s instanceof Con) ? s : t`; else return `t`). `unwrapIfCon`
  performs the exact ADR 0013 L1 `slotAcquireOf` (`STATE_OR_PAYLOAD`
  acquire on single-carrier, plain load under `isSingleCarrierFast()`),
  returns unevaluated `Thunk`s untouched with zero mutation on
  `UNEVAL_SENTINEL` / `Fiber` / `ContendedBlackhole` / `ApStack` /
  `RaiseClosure`, and unwraps settled indirections to `Con`.
- Normative bytecode per site (`let p = case t of K ... -> f_i`, Codegen;
  `FreqInlineSize <= 325 B` guard: the fast path is ~12 B, never outlined;
  all heap slots are `java.lang.Object`, §0.3.1):

  ```
  aload t
  invokestatic Thunk.unwrapIfCon(Object)Object -> u   // C2-inlined, <= 28 B
  // Single-constructor product types (tyConArity == 1, or proven exhaustive
  // 1-alt SelectorThunkLowering Spec with no default alt):
  //   u instanceof Con.<Shape> c -> extract c.<field> directly
  // Multi-constructor sums (tyConArity > 1, partial record selector):
  //   (u instanceof Con.<Shape> c) && (c.info == expectedConInfo)
  //   exact DataCon Info reference equality (if_acmpeq)
  u instanceof Con.<Shape> c   // shape-specialized per known layout
  ifeq LAZY_ALLOC
  [sum types only:] aload c ; getfield info ; expectedConInfo ; if_acmpeq PROJECT else LAZY_ALLOC
  PROJECT: aload c ; getfield r<k>   // selected lane only; boxing word lane
                                     // via Con.boxInt/Con.boxWord ONLY if p
                                     // is polymorphic Object; reference lanes
                                     // stay raw (c.r<i> may itself be a lazy Thunk)
  goto DONE
  LAZY_ALLOC: new <normal lazy Thunk>(lazyInfo, t, ...) ; astore p_slot
              // the standard compiled lazy thunk for sel_i t — NEVER
              // Thunk.Selector (which assumes single-constructor projection
              // and faults on fieldIndex >= refCount), NEVER throwing at
              // let-allocation time, NEVER entering/forcing
  DONE:
  ```

- If `u` is unevaluated **OR** `u` is a `Con` of a **different** constructor
  (`c.info != expectedConInfo`), control branches to `LAZY_ALLOC`, which
  allocates the normal lazy `Thunk` so `RecSelError` is raised *only* if `p`
  is later forced. `let y = selB (A 1 2) in 42` therefore evaluates to `42`
  (wrong-constructor `Con` takes `LAZY_ALLOC`, never forced, never raised).
- `Loader.RTS_ALLOWLIST`: no new entries (only `invokestatic
  Thunk.unwrapIfCon`, `checkcast`/`getfield` on already-allowlisted
  `ghcjvm/rts/Con*` shapes, and `if_acmpeq` on `Info` references).
- C2 guardrails: fast path contains no call (post-inline), no allocation,
  no fence beyond the existing L1 acquire; stays well under
  `FreqInlineSize`; monomorphic `checkcast` per shape-specialized site.
- **NEVER push `ThunkUpdate` at a `let` site & NEVER mark `p` as
  `knownWhnf` (`C-02`):** a `let` binding allocation site binds `p` in a
  local/slot without evaluating `c.r_i` (which may itself still be an
  unevaluated `Thunk`), so no `ThunkUpdate` frame is pushed — pushing one
  would corrupt `Fiber.rs[]` without an active evaluation. `Codegen`
  explicitly removes `p.slot()` from `m.knownWhnf` at the `DONE` merge
  label, because a `Con` field extracted from a `Con` can still be an
  unevaluated `Thunk` (storing it directly is still sound and fixes space
  leaks even when `c.r_i` is lazy, unlike `Thunk.Selector.tryShorten`,
  which must decline `field instanceof Thunk`).

**Soundness proof.**

- *Laziness / bottom preservation (`C-01`/`C-02`).* The fast path fires
  **only** when `u = unwrapIfCon(t)` is an evaluated `Con` of the **exact**
  expected `DataCon` (single-constructor `instanceof`, or multi-constructor
  `instanceof` **plus** `c.info == expectedConInfo`). `fst (1, undefined)`
  still never touches the second field (only the selected lane is read);
  `let p = error "boom" in 42` never evaluates `p` (an unevaluated `Thunk`
  takes `LAZY_ALLOC`, allocating the normal lazy thunk exactly as today —
  never forced at `let` time). Strictness proof obligation: the
  `unwrapIfCon` + (`Info` guard) sequence must precede any field read;
  reading a field of an unevaluated thunk, or projecting a field out of a
  wrong-constructor `Con` sharing the same physical carrier class (e.g.
  `Con.R2` for both `Left2` and `Right2`), is a compile-time `MstgLint`
  error. `Thunk.Selector` is used on the `LAZY_ALLOC` path **only** for
  proven exhaustive 1-alt selectors with no `default` alt (its
  `fieldIndex >= refCount` fault is unsound for 2-alt partial selectors).
- *Imprecise exceptions.* `1 \`div\` 0` inside an unforced target stays
  unforced (`LAZY_ALLOC` path); a `Con` carrying a bottom field that is *not*
  selected stays bottom-preserving (projection only); a wrong-constructor
  `Con` on a partial record selector takes `LAZY_ALLOC`, so `RecSelError`
  is raised only if `p` is later forced — never eagerly at `let`-allocation
  time (which would violate non-strictness on `let y = selB (A 1 2) in 42`).
- *Blackhole / `noDuplicate#` / `<<loop>>`.* Self-blackhole (`x` under
  evaluation selecting from `x`) takes SLOW (blackhole ⇒ not settled-Con),
  entering the standard `Thunk.Selector.tryShorten`/update path with its
  `<<loop>>` detection intact. `noDuplicate#` thunks are never peeked-shortened.
- *`cloneStack#` / continuation capture.* Peek performs no prompt/frame
  capture; SLOW path pushes the standard frame, so prompt delimiters see the
  identical frame sequence.
- *GC reachability (INV-HEAP-002).* Fast path adds no new roots (locals only,
  consumed in the same straight-line region); SLOW path publishes the standard
  update frame before any interruptible work (INV-STACK-002).

**Test matrix (INV-QUAL-003/007).**

- Regression: `fst (1, undefined) == 1`; `let p = error "boom" in 42 == 42`;
  `let y = selB (A 1 2) in 42 == 42` (wrong-constructor `Con` on a partial
  record selector takes `LAZY_ALLOC`, never forced — guards `C-01` eager-`RecSelError`
  and wrong-field projection); `let y = selB (A 1 2) in y` raises `RecSelError`
  on demand; selector over self-blackhole raises `<<loop>>` (differential vs
  native GHC); bytecode assertion that no `let` site pushes `ThunkUpdate`
  and that `p.slot()` is absent from `m.knownWhnf` at `DONE` (guards `C-02`).
- `+`: nested selectors (`fst (fst ((1,2),(3,4)))`), selector over settled
  indirection chain (settled `Thunk` unwrapped by `unwrapIfCon`, fast path
  taken), record/projection corpus from `nofib/spectral/simple`,
  shape-specialized `R1/R2/W1/W1R1` sites; multi-constructor sums sharing one
  carrier (`data T = A x y | B z w` over `Con.R2`) projecting the correct
  field per `c.info` guard on both constructors.
- `-`: selector over `error`, over `1 \`div\` 0`, over blackholed thunk under
  `throwTo` storm, over `ApStack` suspension (must take `LAZY_ALLOC`, must not
  shorten); partial selector over `Nothing`/`[]` (`Con.C0` vs expected `R2`)
  takes `LAZY_ALLOC` without `IOOBE`/`recSelError` at `let` time.
  `JCStress`: not required (no JMM state change — read-only peek + L1
  acquire); `throwTo` schedule-permutation check required (safe-point frame
  equivalence).

### 2. `iso-w41-02-unboxed-prim-thunk` — `Thunk.PrimResult` Unboxed Scalar-Result Thunks

**Experiment ID & toggle.**

- `-Dghcjvm.codegen.unboxedPrimThunk=true` (default `false` for the A/B;
  per-compilation immutable `Codegen` config field, never a mutable static).
  Pure-Haskell mirror: `-fmstg-unboxed-prim-thunk` (demand-slip tagging of
  scalar-result binders in `MstgOptGeneral`; JVM-specific carrier emission in
  `native-hs/mstg-backend-bridge/JvmProductionLower.hs` + `JvmRtsAbi.hs`).

**Target bottleneck & hypothesis.** Wall 1 + Wall 4 slice: `Con$W1` is
13.8–17.9% of alloc in `simple`/`sphere`; every scalar thunk result allocates
a `Thunk` (claim/update) **and** a `Con.W1` box on publish, with the publish
reference store dirtying G1GC cards. HYPOTHESIS: statically typed
scalar-result thunks (`Int`/`Word`/`Char`/`Int64#`/`Addr#`-offset and
`Double`/`Float` as `Double.doubleToRawLongBits` /
`Float.floatToRawIntBits` in one shared `long val`, zero megamorphism tax)
publish the primitive with a release store and **zero `Con` allocation +
zero G1GC reference card-table barrier** on the monomorphic scalar force
path, removing both the box alloc and the card mark.

**Exact representation & lowering rules (`C-03`).**

- New RTS carrier (`C-03`): `Thunk.W1` **already exists** (`Thunk.java:1454`)
  as the 1-word-capture thunk — the new class is therefore named **`final
  class Thunk.PrimResult extends Thunk`** (added to `Thunk`'s `permits`
  list and to `Loader.RTS_ALLOWLIST`). There is deliberately **no**
  separate `ThunkD1`: `Double`/`Float` share the same `long val` via
  `doubleToRawLongBits` / `longBitsToDouble` (`Float` via
  `floatToRawIntBits` / `intBitsToFloat` on the low 32 bits).
- **Exact 32-byte compact-object layout** (under
  `-XX:+UseCompactObjectHeaders`): `8 B` header + `Info info` (`4 B`
  compressed oop) + `Object stateOrPayload` (`4 B` compressed oop) + `long
  val` (`8 B`) + `Object capR0` (`4 B` compressed oop) + `4 B` alignment =
  **exactly `32 B`**. No per-instance `boxedCache` or `conInfo` reference
  field is permitted (any extra `4 B` oop overflows the `3 B` slack to
  `40 B` and re-introduces a G1GC card-marking write barrier on publish).
- **Capture representation without `Env` array regression:** before
  `SETTLED_PRIM` is published, `long val` holds up to 1 captured word
  (`w0`) and `Object capR0` holds up to 1 captured ref (`r0`, cleared to
  `null` on publish for `INV-HEAP-002` GC liveness) — so `(1,0)` and
  `(1,1)` captures allocate **zero** `Env`/`long[]` (`+48 B` regression
  avoided: `loadEnv` reads `w0` at claim time, and `val` is overwritten
  with the result only immediately before `SETTLED_PRIM` publication, after
  evaluation has succeeded and can never revert to `UNEVAL_SENTINEL`). When
  `nw > 1 || nr > 1`, `capR0` holds the shared `Env`. If async `throwTo`
  interrupts evaluation, the `ApStack` written to `stateOrPayload` owns
  resumption, so `val`/`capR0` remain safe (`C-03` fix: capture words live
  in the thunk, resumption lives in `ApStack` — never aliased).
- **Zero-byte polymorphic boxing via static `Info` (`C-03`):** attach
  `public final Info resultConInfo` + `public final byte primBoxKind`
  (`BOX_CON_W1`, `BOX_INT_CACHE`, `BOX_CHAR_CACHE`, `BOX_WORD`,
  `BOX_DOUBLE`, `BOX_FLOAT`) to the **static** `Info` descriptor (`0 B`
  per heap `PrimResult` instance).
- Caller lanes:
  - Monomorphic scalar force site `long Thunk.PrimResult.forceLong(Fiber
    f)`: fast check `if (t.slotAcquire() == SETTLED_PRIM) return (long)
    VAL_VH.getOpaque(t);` — **0 B `Con` allocation, 0 G1GC reference
    card-table barriers**. On `UNEVAL_SENTINEL`, runs
    `bN$primThunk(Fiber f, Thunk.PrimResult self)`, writes
    `VAL_VH.setOpaque(t, rawBits)`, clears `capR0 = null`, and publishes
    `SETTLED_PRIM` (`setRelease` iff `isSingleCarrierFast()` per ADR 0013
    Amendment P1 `Thunk.java:3841`, else `SLOT_VH.compareAndSet(claim,
    SETTLED_PRIM)` + wake `BlackHoleQueue`).
  - Synchronous/asynchronous exception states (`RaiseClosure`,
    `ApStack`, `BlackHoleQueue`) live in `stateOrPayload` using the exact
    existing `Thunk` state machine (`INV-RTS-002`: memoized sync
    exceptions, async `ApStack` resumption).
  - Polymorphic callers NEVER observe raw `SETTLED_PRIM`: override
    `Thunk.PrimResult.enter(Fiber f)` and
    `Thunk.PrimResult.publish(Object v)` so polymorphic `Thunk.enter`,
    `CaseCont`, and `Thunk.unwrapIfCon` box on demand via
    `info.boxPrim(bits)` (`Con.boxInt` / `Con.boxChar` hit the `INTLIKE` /
    `CHARLIKE` static caches at **0 B**; otherwise `new
    Con.W1(info, val)` without caching a reference on the thunk). A
    `ThunkUpdate` frame observing a `PrimResult` therefore always sees a
    `Con`, never the private sentinel — no `ClassCastException`
    (`ThunkUpdate.java:70` reads through the override).
- `SingleEntry`/free-var clearing: `clearEnv` on final publish identical to
  base `Thunk` (uniform clearing, ADR 0013 §A3); one-shot thunks use the
  same non-updating enter path with `val` read-through.
- C2 guardrails: `forceLong` is a leaf (`<= 32 B`); `val` is read
  exclusively via `VAL_VH` after the acquire — no card mark, no allocation,
  PEA-friendly; a single `PrimResult` receiver slot consumes only one C2
  type-profile entry (no `ThunkD1` megamorphism tax).

**Soundness proof.**

- *JMM (ADR 0013 L1–L6; `M-01`).* Access `long val` exclusively via
  `VarHandle`: `VAL_VH.setOpaque(this, bits)` **before**
  `setRelease`/`CAS` of `stateOrPayload = SETTLED_PRIM`, and
  `VAL_VH.getOpaque(this)` **after** `slotAcquire() == SETTLED_PRIM`.
  This is 100% data-race-free (JLS §17.4.5 happens-before:
  `setOpaque(val) ->hb setRelease/CAS(SETTLED_PRIM) ->hb
  getAcquire(SETTLED_PRIM) ->hb getOpaque(val)`), closes the JLS §17.7
  64-bit word-tearing loophole, and emits zero extra instructions on
  `aarch64` and `x86_64` (`getOpaque`/`setOpaque` compile to plain
  `ldr`/`str`). Gate on `RtsSwitchPoints.isSingleCarrierFast()` (carrier
  thread identity included, ADR 0013 §A4/§C1) — never a bare
  `SP_SINGLE_CAPABILITY` check — so off-carrier/test threads never race
  plain stores against CAS. Multi-carrier uncontended publish writes `val`
  before the release `STATE_OR_PAYLOAD.compareAndSet`; contended
  publish/drain/revert run under `RtsLock` (L3/L4). Amend ADR 0013
  explicitly per `INV-RTS-004`; litmus: extend `ThunkPayloadLitmusCheck`
  with a `PrimResult` torn-word plant (must observe 0 torn `val` in 2 M
  trials) + a `JCStress` acquire/release visibility litmus.
- *Async exceptions (`throwTo`/INV-RTS-002).* Revert path identical to base:
  witness-CAS under `RtsLock`, waiters woken, no permanent BH (L4). A
  `throwTo` arriving mid-evaluation reverts to `UNEVALUATED`; `val` is stale
  but unreadable (state gate), overwritten on re-evaluation.
- *Bottom / imprecise exceptions.* `1 \`div\` 0` in a `PrimResult` body
  raises on force (same as boxed); `const 42 (1 \`div\` 0)` never forces ⇒
  never raises.
- *Blackhole / `noDuplicate#`.* Same claim machine as base `Thunk`;
  entering own blackhole raises `<<loop>>`; `noDuplicate#` marks respected
  (no share-shortening of `val` across claimed copies).
- *GC (INV-HEAP-002).* `capR0` cleared to `null` on publish; `val` is never
  a root. Box-on-demand sites are ordinary allocations with standard
  liveness.

**Test matrix.**

- Regression: scalar thunk forced twice returns identical bits; `throwTo`
  revert then re-force recomputes (no stale `val` leak — assert via
  counter-incrementing body); polymorphic `Thunk.enter` on a settled
  `PrimResult` returns an equal `Con` (never throws `ClassCastException` —
  guards `C-03`); layout assertion: `PrimResult` instance size `== 32 B`
  under compact headers (guards `C-03` byte math).
- `+`: `Int`/`Word`/`Char`/`Double`/`Float` conformance corpus, `Double`
  NaN-bit preservation (`doubleToRawLongBits` round-trip, incl. negative
  NaN), nested unboxed lets from `nofib/spectral/exact-reals` small-int
  shapes; `(1,0)`/`(1,1)` captures allocate 0 `Env` (allocation-counter
  assertion); `INTLIKE`/`CHARLIKE` cache hits allocate 0 B.
- `-`: `1 \`div\` 0` in `PrimResult` body raises on force only; `error` in
  float body; blackhole self-force `<<loop>>`; contender storm (N-way
  concurrent force ⇒ exactly one evaluation, all observers see identical
  `val`).
- `JCStress` (mandatory): `PrimResultPublishRace` (concurrent force
  observers), `PrimResultThrowToRevert` (revert vs claimant),
  `PrimResultNaNBits` (bit-identity under race),
  `PrimResultValVisibility` (opaque/acquire-release publication on ARM64).
  Modes: default + `-XX:-UseCompressedOops` + compact headers.

### 3. `iso-w41-03-hot-condy-info-con0` — Hot-Edge `CONSTANT_Dynamic` Cross-Module `Info` & Singleton `Con0` Constant Folding

**Experiment ID & toggle.**

- `-Dghcjvm.codegen.hotCondyInfoCon0=true` (default `false` for the A/B;
  orthogonal to `-Dghcjvm.codegen.linkerCondy` bulk mode, which stays
  opt-in; per-compilation immutable `Codegen` config field, never a mutable
  static). MSTG mirror: `-fmstg-hot-condy` (hot-edge marker pass in
  `MstgOptGeneral`, ranked by static loop-nesting × call-frequency weight;
  JVM-specific emission in `JvmProductionLower.hs`; cold edges keep the
  `getfield infos[]` + `aaload` path).
- New Codegen caps (`M-02`): gate every condy emission per class on
  **`condyCount < 256 && cpBuilder.currentCount() < 60_000`**
  (deterministic priority: `Con0` singletons first, then static call count
  desc; cold overflow edges spill cleanly to the existing
  `ImportBootstrap` / `infos[]` path — hard fail-closed, never a
  `65,535` CP-overflow compile failure). Verified on the `veritas` `43k`-edge
  stress test without `65,535` CP overflow.

**Target bottleneck & hypothesis.** Wall 4 slice: `veritas` executes 43k
static `infos`/`cons`/`aaload` sites; `fluid` 24k; `simple` 10k. HYPOTHESIS:
emitting `CONSTANT_Dynamic` (`ldc` via an allowlisted bootstrap) **selectively**
for hot/referenced cross-module `Info` descriptors + cross-module `Con0`
singletons (`[]`, `Nothing`, `True`, `False`, `()`, `EQ`) lets C2 treat them as
compile-time constants and fold the indirection, while the per-class cap keeps
constant-pool growth (≈ edges × ~2 entries) two orders of magnitude below the
502,943-entry `w23-unboxed-gate2` cold-tax disaster and keeps Leyden
`-XX:AOTCache` clean.

**Exact representation & lowering rules.**

- Eligibility (all must hold; else legacy `infos[]` path):
  1. Edge is cross-module (`ImportBootstrap`-resolvable `FUNCTION` target or
     link-manifest `static`/`addr` entry), OR a `Con0` singleton import
     (`[]`/`Nothing`/`True`/`False`/`()`/`EQ` by `Info` identity).
  2. Static hotness: site in a loop-nest or call-count ≥ `HOT_EDGE_MIN_CALLS`
     from lowering stats; `Con0` singletons always eligible (fold to constant).
  3. Cap: class condy-entry count `< MAX_CONDY_SLOTS`; deterministic
     priority: `Con0` singletons first, then by static call count desc.
- Strict AOT/JAR vs `--eval-cas` bootstrap separation (`C-04`): in
  `Loader.java` (`L751–775`) and `LinkerCondyBootstrap.java`, the AOT/JAR
  `LinkerCondyBootstrap.bootstrap` takes **3 `CONSTANT_String` static args
  `(String unit, String module, String symbol)`** (resolving both `Info`
  descriptors and settled `Con.C0` singletons through the immutable
  `VALUES`/`INFOS` tables), whereas `CasLinkBootstrap`
  (`CasLinkBootstrap.java:83`) takes **1 `CONSTANT_Integer depSlot`**
  reading hidden-class `classData(lookup)` (which is `null` for AOT/JAR
  classes loaded via `Loader.defineClass`). `LinkerCondyBootstrap`'s static
  `ConcurrentHashMap` strongly roots `Info`/`Object`, which would leak weak
  hidden classes in `ghcd --eval-cas` (ADR 0031). Normative rule:
  - In standard AOT / JAR compilation (`--link-mode=dynamic`, the default),
    emit `CONSTANT_Dynamic` backed by
    **`ghcjvm/rts/LinkerCondyBootstrap.bootstrap` with the existing
    `(unit, module, symbol)` 3-`String` static args** (already allowlisted
    by `Loader.check`; `-XX:AOTCache` clean). **No new bootstrap owner**,
    **no `MethodHandle`/`MethodType`/`Class`/nested-`Dynamic` static args**.
    `ldc` replaces `aload infos; iconst; aaload; checkcast`.
  - In `ghcd --eval-cas` (`--link-mode=cas-condy`), keep using
    **`ghcjvm/rts/CasLinkBootstrap.condyInfo` / `condyClosure` with `1`
    `CONSTANT_Integer depSlot`** via per-SCC `classData`, so weak
    hidden-class Metaspace unloading stays 100% intact (`0` entries from
    `--eval-cas` classes ever land in `LinkerCondyBootstrap.INFOS` /
    `VALUES`).
  - Explicit invariant: standard-`LinkerCondyBootstrap` AOT classes cache
    the resolved `Info`/`Con.C0` once in their JVM Constant Pool
    (JVMS §5.4.3.6), so hot-reloading requires `CasLinkBootstrap` hidden
    classes — never mutating `LinkerCondyBootstrap` bindings in place.
- Canonical singleton identity (`M-02`): for cross-module 0-field `DataCon`
  singletons (`True`, `False`, `[]`, `Nothing`, `()`, `EQ`), emit the
  resolution against the **defining module's canonical singleton symbol**
  (`ghc-internal:GHC.Internal.Types.True`, etc. — never `Con.of0(tag)`,
  whose anonymous `Info` (`name == null`) breaks `unpackClosure#`,
  `whereFrom#`, and `isGuestStatic()`), so `==` reference identity on
  `Con.C0` singletons holds globally across all JARs. Deduplicate identical
  `(symbol, type)` condy CP entries once per class, so `K` call sites to the
  same `Info`/`Con0` consume **1** condy slot, not `K`.
- `Loader.RTS_ALLOWLIST`: unchanged (reuses the `LinkerCondyBootstrap`
  allowlist entries + descriptors already accepted under ADR 0012 §1a /
  Wave 22B, plus the existing `CasLinkBootstrap` allowlist entries for
  `--link-mode=cas-condy`). `Loader.check` refuses any AOT condy entry not
  carrying exactly the 3-`String` static args on `LinkerCondyBootstrap`,
  and any CAS condy entry not carrying exactly the 1-`Integer` static arg
  on `CasLinkBootstrap` — same negative gates as 22B/ADR 0031.
- C2/Graal guardrails: resolved condy = compile-time constant ⇒ inlined
  straight into the caller; cold-start bound: ≤ 256 entries/class ≈
  ~1,000–1,280 CP entries (4–5 CP entries per edge) vs 503k bulk (measured
  cold-tax ceiling test required: ≤ +5 ms/class vs bulk-mode baseline).
- Leyden: condy entries are standard CP entries resolved through RTS-verified
  tables; `-XX:AOTCache` archiving exercised in the A/B (cold + AOT-cache
  cells must stay green — the explicit lesson of `iso-09`).

**Soundness proof.**

- *Linking (`C-04`/`M-02`).* Resolution goes exclusively through
  RTS-verified linkage tables (same as Wave 22B manifest pairing for AOT,
  per-SCC `CasClassData` for `--eval-cas` — never crossed); targets
  registered after the caller links resolve identically to the `infos[]`
  path (differential check: condy-vs-legacy resolution identity on all 207
  boot-archive modules). AOT condy never publishes into weak-hidden-class
  paths and CAS condy never publishes into `LinkerCondyBootstrap` static
  maps (Metaspace-leak litmus: `--eval-cas` hidden-class unload observed
  after SCC eviction).
- *`INV-RTS-003`.* No `<clinit>`: condy resolution publishes into the
  caller's already-constructed `infos[]`/`cons[]` tables or final fields set
  in the constructor; CAF/mutable state stays RTS-owned.
- *Bottom / exceptions / blackhole.* Condy only names `Info` descriptors and
  already-evaluated `Con0` singletons — forcing behavior is unchanged; no
  evaluation is moved earlier.
- *GC.* Condy-resolved constants are ordinary reachable references with the
  same liveness as the `infos[]` slots they replace.

**Test matrix.**

- Regression: bulk-`linkerCondy` cold-tax repro — jar with > 256 eligible
  edges must cap at 256 condy entries (assert via `javap -v` CP count) and
  stay within cold budget; class already near the CP ceiling (≥ 60,000
  entries) emits 0 condy and keeps the `infos[]` path; `iso-09`-style
  AOT-cache run must archive clean; `--eval-cas` run resolves hot edges via
  `CasLinkBootstrap` with `classData != null` (guards `C-04`).
- `+`: `veritas`/`fluid`/`simple` hot-edge programs (assert ≥ 80% of dynamic
  `infos` loads fold — JFR/`-XX:+PrintInlining` spot check); all six `Con0`
  singletons resolve to identical (`==`) canonical singletons across JARs
  (reference-identity assertion, guards `M-02`); `veritas` 43k-edge stress
  test compiles without `65,535` CP overflow.
- `-`: forged condy (non-allowlisted owner, `MethodHandle` static arg,
  `condyInfo` behind `invokedynamic`, AOT-shaped `depSlot` arg on
  `LinkerCondyBootstrap`, CAS-shaped 3-`String` args on `CasLinkBootstrap`)
  refused by `Loader.check` (negative gate corpus from Wave 22B extended
  with per-site fuzz: bit-flip/truncation of the condy entry ⇒
  deterministic `LinkageError`, 0 crashes/hangs).
- `JCStress`: not required (link-time constants, no mutable JMM state).

### 4. `iso-w41-04-bounded-lazy-spill-window` — Pre-Staged Top-Down `evalWhnf` Capability Window (`MAX_WINDOW = 16`) + Bounce-Before-Side-Effect `Fiber` Materialization

**Experiment ID & toggle.**

- `-Dghcjvm.codegen.boundedLazySpillWindow=true` (default `false`;
  per-compilation immutable `Codegen` config field, never a mutable
  static). `-Dghcjvm.codegen.spillWindowDepth=16` (tunable; invariant: `1
  <= depth <= 16`; out-of-range ⇒ fail-closed to legacy dispatch). MSTG
  mirror: `-fmstg-spill-window` (marks `case`-scrutinee force sites
  eligible; JVM-specific window emission in `JvmProductionLower.hs`;
  `MstgLint` verifies window-entry/exit pairing).

**Target bottleneck & hypothesis.** Wall 2 slice: `Fiber.reserve 16.3%` +
  `popR 7.9%` in `puzzle`; `reserveSlow`/`noteSpecialPushSlow` top-5 in
  `fluid`/`veritas`; `Object[]` up to 27% of alloc. HYPOTHESIS: ~70–90% of
  `case x of ...` scrutinees are already WHNF (immediate `instanceof Con`
  true) and most of the remainder are short uncontended thunk chains, so a
  bounded Java-local evaluation window eliminates **all** `Fiber` stack
  traffic on the common path while the bounce-before-side-effect protocol
  keeps the suspending path bit-for-bit identical to baseline — unlocking C2
  escape analysis / scalar replacement for non-suspending `Con` returns
  (they never touch the heap).

**Why bottom-up inner-to-outer `Fiber` pushing after `SUSPEND_SENTINEL` was unsound (`C-05`/`C-06`/`C-07`).** The superseded draft specified that each active Java frame in the window, inner-to-outer, pushes its canonical frame onto `f.ws[]`/`f.rs[]` during Java unwind. That design is unsound for four independent reasons:
1. `Fiber.ws[]`/`rs[]` grow upward (`0` = oldest outer frame at bottom, `rsp - 1` = newest inner frame at top). For nested window activations `F_outer -> F_mid -> F_inner`, baseline stack order is `[F_outer, F_mid, F_inner <- top]`; pushing during Java unwind (which returns `F_inner` first) writes `[F_inner (bottom), F_mid, F_outer <- top]` — **completely inverting the Haskell continuation and `ThunkUpdate` stack**.
2. Mutating `ws[]`/`rs[]` *after* `MVar.take` called `Fiber.park()` races with foreign capabilities waking the fiber (`Fiber.java:149` `WE-1`) — post-`park` mutation is cross-thread data corruption.
3. `Fiber.raise()` synchronously executes `tryUnwindZeroUpdateFast` *before* Java unwinds, stranding unpushed `ThunkUpdate` blackholes: a `Thunk` claimed in a Java local (with `f.topUpdateRsp` never updated) is neither updated with `RaiseClosure` (`W7-3`) nor reverted (ADR 0013 L4) when the bulk-clear runs first — it wedges permanently in `BLACKHOLE` (`INV-RTS-002`).
4. `control0#` / `cloneStack#` synchronously walk `Fiber.rs[]` inside `F_inner` (`ContinuationCapture`, `StackClone`); an unmaterialized window is invisible to them, and `ContinuationCapture` rejects `ThunkUpdate` above a `PromptFrame`.

**Exact calling convention & state machine (sound `INV-STACK-001..005` design — top-down `Capability` staging window, `MAX_WINDOW = 16`).**

1. **Entry guards:** a `case`-scrutinee force site is window-eligible only when **all** hold: `info.isNoPrompts()` (`SP_NO_PROMPTS` — zero `prompt#`/`control0#`/`cloneStack#` reachable in the static cone, reusing `ContinuationCapture` / `ShadowFrameLowering` metadata), `!CausalJfrTelemetry.isEnabledFast()`, `!DapRuntimeGate.isActive()`, `f.pollFlags == 0`, and `f.canReserveFast(MAX_WINDOW * MAX_FRAME_WORDS, MAX_WINDOW * MAX_FRAME_REFS, MAX_WINDOW)`. At every eligible site Codegen emits:
   ```
   if (x instanceof Con c) goto ARM_DISPATCH(c)   // ~70-90%: 0 Fiber touches
   else return evalWhnf(f, x, depth=0)             // bounded window entry
   ```
   (`x` has static type `Object`, never a fictional `isVal()` method; the single `instanceof Con` is the same shape C2 already folds.)
2. **Top-down staging slots on `Capability` (NOT `Fiber.rs[]`, preserving C2 Escape Analysis):** each `Capability` holds tiny thread-local staging arrays `Info[] stageInfo = new Info[16]` and `Thunk[] stageThunk = new Thunk[16]` (`stageDepth` passed as `int depth` in registers `0..15`). Local `Con` values that stay in Java locals inside `evalWhnf` are NEVER written to `Fiber.rs[]` on the fast path, so HotSpot C2 / Graal Escape Analysis scalar-replaces `Con.R2`/`Just` allocations to `0 B`.
3. **Companion `bN$thunkWhnf(Fiber f, Thunk self, int depth)`:** when `evalWhnf` forces an unevaluated `Thunk` at `depth < 16` whose `Info` carries a `thunkWhnf` entry (emitted only for pure/non-parking thunk bodies, mirroring `$jvmDirect`, rejecting `prompt#`/`control0#`/`stg_cloneMyStackzh`/blocking ops inside the worker):
   - Claim `self` (`claimFast`). Record `cap.stageThunk[depth] = self` (top-down at index `depth`).
   - Invoke `self.evalWhnf(f, depth + 1)`.
   - On normal WHNF return (`res != BOUNCE_SENTINEL`): clear `cap.stageThunk[depth] = null`, call `self.publish(res)`, and return `res` in a CPU register.
4. **Bounce-before-side-effect protocol (`BOUNCE_SENTINEL`):** inside `evalWhnf`, **NO** blocking op (`MVar`, `STM`, `threadDelay`), synchronous `Fiber.raise`, `prompt#`/`control0#`/`cloneStack#`, or `depth == 16` / `pollFlags != 0` / `--fuel == 0` executes `Fiber.park()` or `Fiber.raise()` while window frames are unmaterialized. Instead, at the bounce trigger (`F_inner`), immediately materialize staged frames **top-down (`i = 0 .. depth - 1`)** onto `Fiber` via `f.pushUpdate(cap.stageThunk[i])` + caller continuation frames in exact outer-to-inner stack order (`0` first, `depth - 1` last — identical to `Dispatcher`), clear `cap.stageThunk[0..depth-1]`, set `f.next` to the canonical `Code` for the triggering operation (which *then* executes `MVar.take` / `Fiber.raise` / scheduler yield on the canonical `Dispatcher` loop with a 100% materialized `Fiber` stack), and return `BOUNCE_SENTINEL` straight back out to `Dispatcher`.
- Bounds: window locals are a fixed-size Java-locals tuple (depth ≤ 16 ⇒ register-allocatable); recursion deeper than 16 bounces through the standard path (never `StackOverflowError` — the depth counter forces bounce materialization first, INV-STACK-005).
- C2 guardrails: window loop is straight-line + one uncommon-trap per exit; uncommon traps outline to the existing slow path so `FreqInlineSize <= 325 B` / `MaxInlineSize` budgets hold on the hot loop.

**Why `iso-07a-top-stack-cache` crashed and why this does not**
([PERF-DASHBOARD.md](../reports/PERF-DASHBOARD.md):730 — unilateral 0/3
crashes on `exception-catch-unwind:{sync,cancel-O0}` plus +6.7% warm
regression). `iso-07a` cached live scalar tops in Java statics/locals
(`topR0..3`) **across** `RAISE` range-unwind: the unwinder did not know about
the cached slots, so exception unwinding restored a `Fiber` state missing the
cached tops. This experiment caches **nothing across a safe point**: the
unwind protocol materializes every window-local into canonical frames
*before* `Dispatcher` observes `RAISE`/`BLOCK`/poll, so the unwinder,
`catch#` range search, and `cloneStack#` capture see exactly the baseline
frame list. The `RAISE` arm is the first litmus: window + `catch#` + rethrow
must reproduce baseline `rs[]` contents slot-for-slot (asserted in tests).

**Soundness proof (INV-STACK-001..005).**

- *INV-STACK-001/002/003.* At every semantic safe point (loop back-edge that
  can observe poll, any return to `Dispatcher`, any unwind) all live Haskell
  state is on `f.ws[]`/`f.rs[]`; Java locals and `Capability` staging slots
  hold state only *between* safe points (bounded accelerator,
  INV-STACK-004). The materialization order proof is by induction on window
  depth (mechanically checked: depth-N window + trigger ⇒ frame list equals
  N nested baseline enters, `0..N-1` top-down identical to `Dispatcher`
  order).
- *INV-STACK-004.* Recursion, suspension, stack inspection, allocation slow
  paths, async delivery, scheduler transitions all force the bounce
  materialization. `Fiber.park` and `Fiber.raise` never execute while window
  frames are unmaterialized (`C-05`/`C-06`).
- *`throwTo` (INV-RTS-002).* `pollFlags != 0` check at every window
  iteration; the bounce trigger materializes top-down *before* delivery, so
  delivery runs on the materialized fiber with full mask/interruptibility
  semantics; single-stepping a `throwTo` into depth-9 of a window must equal
  delivery at the equivalent baseline program point (differential schedule
  test).
- *Bottom / imprecise exceptions.* Window only forces what baseline would
  force at that `case` (the scrutinee chain); `const 42 (1 \`div\` 0)` with
  the divergent thunk *outside* the forced chain is untouched. Raising
  inside the window bounces first and the canonical `Code` raises on the
  materialized fiber (never swallowed, never duplicated, no stranded
  blackholes — `C-06`).
- *`noDuplicate#` / blackhole.* Contended claim inside the window (CAS
  failure / `ContendedBlackhole` observed) ⇒ immediate bounce materialize +
  park-or-share path; entering own blackhole bounces then raises `<<loop>>`
  on the materialized fiber.
- *`prompt#`/`control0#`/`cloneStack#` (`C-07`).* Window entry requires
  `isNoPrompts()`; any dynamic prompt/control/clone operation bounces first
  and runs against the 100% canonical explicit stack, so
  `ContinuationCapture` and `StackClone` observe exactly the baseline frame
  list (byte-compare of framewalk).

**Test matrix.**

- Regression: `exception-catch-unwind:{sync,cancel-O0}` (the `iso-07a`
  killers) 3/3 green with window on; window-depth-16 overflow program
  (17-deep thunk chain) bounces and produces identical stdout + identical
  framewalk hash (guards `C-05` inversion: assert staged `pushUpdate` order
  is `0..depth-1` outer-to-inner).
- `+`: `puzzle`/`knights`/`simple` (Fiber-heavy) A/B expecting Fiber-self
  drop; depth-boundary programs (depths 0/1/15/16/17); `catch#` inside,
  across, and outside the window; `MVar` block + wake inside window
  (bounce-then-park, never park-while-unmaterialized).
- `-`: `throwTo` storm at every window depth (0..16, injected via poll-flag
  harness); `prompt#`/`control0#` capture and `cloneStack#` capture
  mid-window (bounce first, canonical stack observed); allocation-failure
  slow path mid-window; blackhole contention mid-window; `raise#`
  mid-window with an outer `CatchFrame` (no stranded `BLACKHOLE` — guards
  `C-06`) — all must materialize top-down + complete with byte-identical
  stdout, 0 crashes.
- `JCStress` (mandatory): `SpillWindowPollRace` (poll-flag set vs window
  iteration), `SpillWindowClaimRace` (contended claim mid-window),
  `SpillWindowRaiseUnwind` (RAISE vs concurrent waiter wake),
  `SpillWindowStageOrder` (staged `stageThunk[0..depth-1]` materializes in
  outer-to-inner order under concurrent bounce).

---

## Phase 2 — Static Devirtualization, Demand & Speculation (ISO-W41-05 .. ISO-W41-07)

### 5. `iso-w41-05-grin-points-to-eval-devirt` — Boquist-Style Whole-Program `MSTG 3.0` Closure-Tag Points-To Analysis & Polymorphic `eval` Devirtualization

**Experiment ID & toggle.**

- `-Dghcjvm.codegen.grinPointsToEvalDevirt=true` (default `false`).
  Pure-Haskell home (INV-QUAL-001: analysis lives in Haskell):
  `-fmstg-points-to-devirt` enabling `MstgOptGeneral.pointsToDevirt`
  (constraint solver over closed-world `MSTG 3.0`); Codegen consumes the
  solver's per-force-site decision attributes and revalidates bounds at
  emission.

**Target bottleneck & hypothesis.** Wall 3 slice: megamorphic `Closure`
forcing at `case`/`enterForCaseReturn` sites defeats C2 inlining everywhere
(diffuse trampoline spread in `simple`/`sphere`/`puzzle`/`knights`).
HYPOTHESIS: a whole-program 0-CFA/Andersen-subset solver over closed-world
MSTG computes, for each polymorphic force site, a small target set; emitting
a **static** `tableswitch` (or monomorphic direct dispatch for `|targets| =
1`) lets C2 inline thunk bodies directly into `case` arms — succeeding where
`iso-08` failed because the dispatch decision moves from a runtime
`MethodHandle` PIC to compile-time bytecode.

**Exact representation & lowering rules.**

- Solver input: closed-world `MSTG 3.0` whole program (`MstgModule`s after
  `LambdaLiftPass`) with an explicit open-world soundness lattice (`M-03`):
  seed `TOP` (`UNKNOWN_EXTERNAL`, the conservative top — sound
  over-approximation, never unsound monomorphization) on (a) arguments of
  exported library functions when not sealing an executable `Main.main`,
  (b) results of `MutVar#` / `MVar#` / `TVar#` / `Array#` / `SmallArray#` /
  `Weak#` (`deRefWeak#`) reads unless closed-module heap-cell points-to
  proves otherwise, (c) `unsafeCoerce#` / `anyToAddr#` / FFI upcalls /
  `Typeable` casts, and (d) `ghcd --eval-cas` hot-patchable SCC boundaries.
  Cross-SCC points-to specialization is disabled in `--eval-cas` unless
  `H_mstg` keys include callee `InfoId` sets. FFI/import-unknown/
  higher-order-unknown boundaries likewise seed `UNKNOWN_EXTERNAL`.
- Constraint system (Andersen subset à la Boquist GRIN points-to):
  `pts(v) ⊆ InfoId` per binder-site value; copy/apply/constructor rules
  standard; solved by worklist to fixpoint. Complexity bound: solver aborts
  to `UNKNOWN_EXTERNAL` per-site (not whole-program) when the constraint
  count exceeds `POINTS_TO_BUDGET = 1_000_000` — bounded compile time.
- Emission rule (checked by Codegen AND `MstgLint`; violation ⇒ compile
  failure): emit the devirtualized `eval` sequence **only** when
  `|thunkTargets(v)| <= 3` **and** total `|pts(v)| <= 4` (`conTargets(v)`
  ride along). Normative bytecode per force site (`C-08` — never a bare
  `bN$direct` call on an unevaluated `Thunk`, never a `tableswitch` on
  `Thunk` `Info.tag`, which is always `0`):
  1. `if (v instanceof Con c)` → jump directly to `CASE_DISPATCH(c)`
     (`0` virtual call).
  2. Else `Thunk t = (Thunk) v; Object s = t.slotAcquire();`: if `s
     instanceof Con c` → jump directly to `CASE_DISPATCH(c)` (`0` virtual
     call on already-forced shared thunks); if `s != UNEVAL_SENTINEL`
     (blackhole / `RaiseClosure` / `ApStack` / chained `Thunk`) → jump to
     `DEFAULT_SLOW` (`Thunk.enterForCaseReturn`).
  3. Only when `s == UNEVAL_SENTINEL`: chain up to `3` exact `Info`
     reference guards (`if (t.info == expectedInfo_k)`, `if_acmpeq`, 1–3
     checks — static direct inlining target for C2):
     - For `SingleEntry` thunks (`ISO-03A`): load env, `t.clearEnv()`,
       and inline-call the body, jumping straight to `CASE_DISPATCH`.
     - For shared updatable thunks: `Object claim = t.tryClaimInline(f);
       if (claim != null) { Object res = MyMod.bA$whnf(f,
       (Thunk.<Shape>) t); if (res == BOUNCE) return SUSPEND;
       t.publish(claim, res); c = (Con) res; goto CASE_DISPATCH; }`
       (claim + publish preserved: 100% call-by-need sharing, blackhole
       cycle detection, and ADR 0013 JMM ordering intact).
  4. **Mandatory sound fallback (`else`):** any `BlackHoleQueue`,
     `RaiseClosure`, `ApStack`, or unseen `Info` (open-world safety) falls
     through to canonical `Thunk.enterForCaseReturn(f, t, contInfo)` —
     always retained, even for `|targets| == 1` (guarded monomorphic
     inlining, never an unguarded cast).
  Per-arm body ≤ 48 B per force site including the guard chain, keeping the
  whole site C2-inlinable; default arm is the outlined uncommon trap.
- `Loader.RTS_ALLOWLIST`: no new entries (direct calls target already-linked
  `$direct` methods via `ImportBootstrap` or same-class `invokestatic`).
- C2 guardrails: `tableswitch` with ≤ 3 dense arms → `tableswitch` stays
  on; per-arm callee ≤ `FreqInlineSize`; default arm is the uncommon trap
  (outlined). Explicit anti-`iso-08` guard: no `MethodHandle`, no
  `MutableCallSite`, no runtime guard chain at force sites.

**Soundness proof.**

- *Conservativity.* `UNKNOWN_EXTERNAL` top means any site the solver cannot
  bound keeps the legacy path; monomorphization applies only to proven
  subsets. Higher-order/FFI inflow can only grow `pts(v)` past the bound ⇒
  falls back to polymorphic (fail-safe direction).
- *Bottom / exceptions / blackhole (`C-08`).* Dispatch selects on the
  forced value: the scrutinee is still claimed/entered/published exactly once
  through the standard claim machine (shared thunks memoized — no
  exponential re-evaluation, no `call-by-name` blowup on `let x = expensive
  in x + x`); only the *continuation* dispatch is specialized.
  `<<loop>>` (self-blackhole detected at claim), `noDuplicate#` /
  `unsafePerformIO` single-eval (`INV-RTS-002`), and imprecise exceptions
  are unaffected (no evaluation moved earlier, no `clearEnv`-wiped `slot0`
  ever read — the `UNEVAL_SENTINEL` gate precedes every env load, so no NPE).
- *Separate compilation / open world (`M-03`).* Solver runs on the closed
  world at link time; if a target `Info` is absent (late-registered
  cross-JAR edge, mutable-cell inflow, `--eval-cas` hot-swap), the site
  degrades to the mandatory `DEFAULT_SLOW` polymorphic path (same discipline
  as `ImportBootstrap` fallback, ADR 0012 §1c). `StableName#`
  (`makeStableName#`) still observes the `Thunk`/`Con` object identity (`v`
  is still allocated and published, so `StableName#` stays sound).
- *GC.* No new roots; switch is control flow.

**Test matrix.**

- Regression: `iso-08`-killer `higher-order-pap:opaque-pap` must not regress
  (was +38.1% under PICs); shared-thunk memoization check (`let x =
  expensive in x + x` forces `expensive` exactly once — guards `C-08`
  call-by-need); polymorphic site with 5 targets keeps the legacy path
  (assert via bytecode inspection: no guard chain emitted, `DEFAULT_SLOW`
  only).
- `+`: monomorphic hot force sites (`tail-sum:int64`-shaped loops, `-11.1%`
  was the PIC ceiling — static must meet-or-beat without the polymorphic
  cost); 2- and 3-target sites with inlined arms; already-forced shared
  thunks dispatch with 0 virtual calls (settled-indirection `slotAcquire`
  fast lane); closed-world `nofib` programs where ≥ 50% of dynamic forces
  hit specialized arms.
- `-`: open-world module (FFI inflow, `MutVar#` read, `unsafeCoerce#`,
  `--eval-cas` SCC) ⇒ all affected sites legacy; adversarial higher-order
  store (target set oscillates across the bound between compilations ⇒
  deterministic fallback, byte-identical stdout); solver-budget-exceeded
  module ⇒ per-site fallback, compilation still succeeds; `BlackHoleQueue`
  / `RaiseClosure` / `ApStack` states always take `DEFAULT_SLOW`.
  `JCStress`: not required (no JMM state change; analysis is compile-time).

### 6. `iso-w41-06-demand-producer-cloning` — Split `f$cpr` (Constructed Product Unboxing) & `f$strictFields` (Demand-Guided Field-Strict Producer Cloning)

**Experiment ID & toggle.**

- `-Dghcjvm.codegen.demandProducerCloning=true` (default `false`;
  per-compilation immutable `Codegen` config field, never a mutable
  static). Pure-Haskell home: `-fmstg-producer-clone`
  (`MstgOptGeneral.producerClone` demand-summary + cloning pass, zero JVM
  RTS imports; JVM-specific worker emission in `JvmProductionLower.hs`).
  Clone-size budget: `CLONE_BUDGET = 200` MSTG IR nodes per cloned sibling
  (over-budget ⇒ no clone, caller keeps `f$lazy`).

**Target bottleneck & hypothesis.** Wall 1 + Wall 2 slice: small/medium
functions constructing ADTs with lazy thunk fields (`Pair e1 e2`, `Just e1`,
`(:)` spine cells) allocate a `Thunk` per field that the caller immediately
forces on all arms (`boyer`/`veritas` allocate 25–47% `Thunk$R2` + 17–36%
`Con$R2`). HYPOTHESIS: when a static demand summary shows callers force those
fields on all arms, splitting the transformation into a semantics-free
outer-box unboxing (`f$cpr`, valid under `catch#` and non-termination) plus
a strictly-gated field-strict clone (`f$strictFields`, valid only under
proven all-continuation strict demand with evaluation-order preservation)
removes the field thunks *and* their downstream `Fiber` update traffic,
without inlining the (possibly large) producer body at each call site.

**Exact representation & lowering rules (`C-09`/`M-04`: two orthogonal mechanisms).**

1. **`f$cpr` (Spine / Outer-Box Unboxing via `$unboxed` `Ret*`).** When `f`
   constructs a fresh outer ADT (`Just e`, `(a, b)`, `(:)` head/tail) on
   returning paths and the caller immediately `case`-scrutinizes `f args`,
   `f$cpr` returns the unboxed tag + raw fields (`a`, `b` stay lazy `Thunk`s
   if non-trivial) without allocating the outer `Con`. Requires **only**
   that the rewritten call site sits directly in a `CaseE` scrutinee — `0`
   change to field laziness or evaluation order, hence `100%`
   semantics-identical even under `catch#` and non-termination.
2. **`f$strictFields` (Field-Strict Producer Clone).** Emits a companion
   worker where field `i` is evaluated strictly inside the producer **ONLY**
   when **both** hold at the rewritten call site (per-function, per-field
   strictness over the `MSTG 3.0` call graph, using existing `@strictness@`
   advisory facts on `MstgModule`, `MstgAst.hs:225`):
   - Caller strictness analysis proves field `i` has strict `1*`/`S`
     demand across **100% of continuation branches** after the `case`,
     with **zero intervening `catch#`, `maskAsyncExceptions#`, or
     `RealWorld#` `IO`-token steps** before field `i` is demanded
     (partial-branch demand such as `case f x of Just y -> if cond then 0
     else y` keeps field `y` lazy — `f$lazy` is used); AND
   - For multi-field products `(e_0, e_1)`, every earlier
     strictly-evaluated field `e_j` (`j < i`) is either `okForSpeculation`
     / terminating (may raise imprecise exceptions — GHC semantics permits
     commuting those — but cannot diverge infinitely) OR the caller forces
     the fields in the exact same evaluation order (preventing `let (a, b)
     = (loop, error "e") in b` from turning a catchable `error` into an
     infinite loop).
   - Recursive spine cloning (`map`/`filter`) applies **only** to
     strict-spine consumers (`foldl'`, `length`, `sum`) where every
     recursive tail cell is strictly forced before returning — never under
     `take`/`head`-shaped partial-spine consumers (a tail-strict
     `map$strictSpine` would diverge on `take 5 (map (+1) [1..])`).
   - All open, higher-order, and exported call sites continue calling the
     original `f` untouched (`M-04`: rewriting is **per-caller**, keeping
     `f$lazy` exported for unknown/lazy callers — cloning never requires a
     closed world).
- Clone shape: `f$lazy` (original, unchanged ABI) + `f$cpr` /
  `f$strictFields` siblings that (a) evaluate strict fields inline, and (b)
  return multi-slot unboxed values where the representation allows
  (`W1R1`/`W2` carrier lanes; else returns the strict `Con` directly with no
  field thunks). Call-site rewrite (strict-context only): `f x` ⇒
  `f$cpr`/`f$strictFields x` when the caller's demand covers all cloned
  fields.
- Anti-bloat: `CLONE_BUDGET = 200` IR nodes per sibling; at most **one**
  strict sibling per function per demand pattern (no `f$strictFields1/2/...`
  explosion — two distinct demand patterns ⇒ keep `f$lazy` for the colder
  one); cross-module propagation only through `ImportBootstrap`-compatible
  `$direct` signatures (lane check exact, else local `f$lazy`).
- C2 guardrails: `f$cpr`/`f$strictFields` bodies are straight-line
  constructor assembly + unboxed lanes — the shapes
  `$jvmDirect`/`$unboxed` already prove inlinable.

**Soundness proof.**

- *Laziness (the hard direction, `C-09`).* `f$cpr` changes no evaluation
  order (outer box only) and is valid under `catch#`/divergence by
  construction. `f$strictFields` is valid **only** under proven
  100%-continuation strict demand with no intervening `catch#` and with the
  cross-field ordering rule above: the strict sibling forces exactly what
  every rewritten caller would force, in an order that preserves
  catchable-exception-before-divergence. `const 42 (f x)` (result
  unused/divergent-use) never rewrites (demand absent ⇒ `f$lazy`). This
  resolves the Tier-1 contradiction: `f$strictFields` field evaluation is
  **not** restricted to `OptimisticEval` Tier-1 total RHSs (which `Codegen`
  already evaluates eagerly for `0` new elision) — it covers
  partial/raising RHSs (`div`, `error`) exactly when the two gating
  conditions hold.
- *Space behavior.* Strict sibling may hold fields live earlier (strictness
  change is intended); proven-demand restriction bounds the residency delta
  to values the program would evaluate anyway on that path. (Documented in
  the user-visible strictness note; differential heap-profile check on
  `nofib` guards against pathological retention — promotion criterion
  includes `< 2%` worst-cell regression.)
- *Exceptions / blackhole / `noDuplicate#`.* Field evaluation order in
  `f$strictFields` follows caller order (or speculation-safe source order);
  `<<loop>>` via self-reference keeps `f$lazy` (recursive self-demand ⇒ no
  clone). `noDuplicate#` fields never cloned-strict.
- *GC.* Fewer thunks ⇒ fewer roots; strict fields are ordinary locals.

**Test matrix.**

- Regression: `let xs = f x in 42` (unused) must not evaluate `f`'s fields
  (divergent-field variant: `f x = (1 \`div\` 0, x)` called as `const 42 (f
  1)` stays `42`); `case f x of Just y -> if cond then 0 else y` with lazy
  `y` uses `f$cpr` (outer box unboxed, `y` stays a thunk — guards `C-09`
  partial-branch demand); `catch (evaluate (case f () of (a, b) -> b \`seq\`
  a \`seq\` a + b)) handler` with `f () = (loop (), error "boom")` still
  catches `"boom"` (guards `C-09` cross-field ordering); partial-demand
  caller keeps `f$lazy` (assert all applicable symbols exist, right one
  called — bytecode check).
- `+`: `f$cpr` on `Pair`/`Just` producers with all-arms demand
  (outer-`Con` alloc → 0, fields stay lazy); `f$strictFields` on
  all-continuation-strict fields (field-thunk alloc → 0); strict-spine `map`
  under `foldl'`/`sum` (spine-thunk alloc → 0); cross-module strict call
  (lane-exact `$direct` rewrite).
- `-`: strict-spine `map` under `take 5` ⇒ no spine clone (guards `M-04`);
  open-world caller (unknown demand) ⇒ no rewrite; over-budget body
  (≥ 200 nodes) ⇒ no clone; mixed-demand callers (one strict, one lazy) ⇒
  siblings coexist correctly; `error`-field with lazy caller ⇒ lazy;
  intervening `catch#` between `case` and field demand ⇒ lazy.
  `JCStress`: not required (no new mutable JMM state; evaluation timing only).

### 7. `iso-w41-07-indy-optimistic-eval-v2` — JIT-Adaptive `invokedynamic` + `MutableCallSite` Fault-Reverting Optimistic Evaluation v2 (`SpeculativeEvalBootstrap` v2)

**Experiment ID & toggle.**

- `-Dghcjvm.codegen.optimisticEvalV2=true` (default `false`; coexists with
  v1 `OptimisticEval` Tier-1/2 static analysis — v2 covers the dynamic,
  profile-guided remainder; per-compilation immutable `Codegen` config
  field, never a mutable static). Force-ratio sampler always on under the
  flag; negligible steady-state cost by construction (see below).
  Pure-Haskell mirror: eligibility analysis in `MstgOptGeneral`;
  JVM-specific `specFast`/`specLazy` helper emission in
  `JvmProductionLower.hs`.

**Target bottleneck & hypothesis.** Wall 1 slice (the v1 remainder):
`OptimisticEval` proves only *statically* total RHS total; the large middle
class — non-effectful `let x = rhs` sites that are *dynamically* total
(divisor almost never zero, branch almost never taken) — still allocates a
`Thunk` per site. HYPOTHESIS: compiling eligible sites as `invokedynamic`
(`MutableCallSite` initialized to `eagerBounded`) captures the common case at
near-zero cost, reverts to an exact `Thunk` on fault, and permanently flips
cold sites to `lazyAlloc` via the sampler — so steady-state C2 code has **zero
branch cost** for hot-eager sites and zero eager cost for cold sites.

**Exact representation & lowering rules.**

- Eligibility (Codegen static pre-check, same totality vocabulary as
  `OptimisticEval` + divergence-freedom): non-recursive `let x = rhs` where
  `rhs` is non-effectful (no FFI/IO/MVar/STM/primop-write/`raise#`/recursive
  reference) but *not* statically total (guarded div, case on not-yet-proven
  input, bounded loop ≤ `budget`). Effectful/doubted ⇒ plain lazy `Thunk`
  (unchanged).
- Linkage — extend the **existing** Wave 32E `SpeculativeEvalBootstrap`
  (`C-11`; `SpeculativeEvalBootstrap.java:88`, already in
  `Loader.RTS_ALLOWLIST`, with `SpeculationProfiler.java`): keep
  `Loader.check`'s strict sandbox rule (`1` `CONSTANT_Integer siteId`
  static BSM argument — zero guest `MethodHandle` CP entries, zero
  `Supplier` lambda allocations). Extend `SpeculativeEvalBootstrap.bootstrap`
  + `Loader.check` from `()Ljava/lang/Object;` to general capture
  signatures `(Lghcjvm/rts/Fiber;JJ...Ljava/lang/Object;...)Ljava/lang/Object;`,
  resolving `lookup.lookupClass()`'s compiler-emitted static helpers
  `b<siteId>$specFast` and `b<siteId>$specLazy` inside the BSM via the
  caller's trusted `MethodHandles.Lookup` (zero guest `MethodHandle`
  static args). Initial target: `warmupProbe` (see sampler below), then
  `eagerBounded` with `budget = 16` ticks (bounded fuel: at most 16 loop
  iterations / 16 nested eager steps, then `BOUNCE`).
- **Strict side-effect & thunk-claim ban inside `specFast` (`C-11`):**
  forbid all `RealWorld#`/`MutVar#`/`MVar#`/`TVar#`/`MutableByteArray#`/
  `Addr#`-write/FFI/`raiseIO#` primops AND **forbid claiming or entering
  any outer unevaluated `Thunk`** during `specFast` (read-only
  `Thunk.unwrapIfCon` peek only; encountering an unevaluated `Thunk`
  immediately aborts to `$specLazy`). Track speculative allocation bytes in
  a local counter and add to `f.unchargedAllocBytes` *only* on commit — a
  16-tick eager run that aborts while its result is later discarded leaks
  no `unsafePerformIO`/`noDuplicate#` effects, no blackhole mutations, and
  no allocation-charge skew.
- Fault protocol — NEVER force on fault (`C-10`): on `SpeculativeAbort`
  (fuel == 0, `ArithmeticException` `1 \`div\` 0`, `ErrorCall` / `raise#`,
  unevaluated-thunk encounter, or `pollFlags != 0`), the `let` fallback
  MUST **ONLY allocate and return `new Thunk.<Shape>(lazyInfo, captures...)`
  unevaluated** — NEVER enter/force it at the `let` site. In `const 42 (1
  \`div\` 0)`, `eagerBounded` catches `ArithmeticException`, allocates the
  unevaluated `Thunk` for `1 \`div\` 0`, binds it, `const 42` ignores it,
  and returns `42`. Only if downstream code later forces that `Thunk` does
  `divZeroError` raise. Semantics are then *exactly* lazy from that point
  on (zero claim, zero entry at the fault site).
- Sampler + flip — warmup consumption probe (`N = 16`) & batched
  `syncAll` (`M-05`): because a raw `Con` returned by `eagerBounded` cannot
  observe whether downstream code ever read it, each site's
  `MutableCallSite` initializes to **`warmupProbe`** for the first `N = 16`
  calls, allocating a lightweight `ProbeThunk` that increments `allocated`
  on creation and `forced` on first `enter()`. At call 16: if `forced >= 14
  && aborts == 0`, flip target to `eagerBounded` (with a `1/1024` periodic
  re-probe or instant flip to `lazyAlloc` if cumulative `aborts / evals >
  2%`); otherwise flip directly to `lazyAlloc` (`0` wasted work).
  **Never call `MutableCallSite.syncAll` unbatched per site** (per-site
  `syncAll` triggers a global HotSpot `VM_Deoptimize` safepoint storm):
  enqueue flipped `MutableCallSite`s into a lock-free ring in
  `SpeculationProfiler` and flush `MutableCallSite.syncAll(batch)` at
  capability yield / every `64` flips (delayed visibility between
  semantically identical `warmupProbe`/`eagerBounded`/`lazyAlloc` is 100%
  sound). Post-flip steady state: one `invokedynamic` → direct
  `eagerBounded`/`lazyAlloc` handle = **zero steady-state branch cost in
  C2** (falls through to the same code the static path would compile).
- C2 guardrails: `warmupProbe`/`eagerBounded` targets are small leaves
  (budget loop + uncommon-trap exits); `lazyAlloc` target is the legacy
  allocation path; `MutableCallSite` is stable in steady state (no
  megamorphic churn — the explicit anti-`iso-08` property: at most **two**
  flips per site per run, `warmupProbe → eagerBounded/lazyAlloc` then
  optionally `eagerBounded → lazyAlloc`, never oscillating).

**Soundness proof.**

- *Bottom preservation (critical invariant, inherited from `OptimisticEval`
  + extended).* The eager path may only run code the static pre-check
  admitted; any escape (exception/BOUNCE/fuel/unevaluated-thunk) allocates
  the identical unevaluated `Thunk` and returns it **without entering** —
  evaluation is deferred lazily, never skipped, never duplicated observably,
  never forced at the `let` site (`C-10`). Non-termination inside budget:
  `BOUNCE` ⇒ lazy thunk ⇒ same divergence as baseline (divergence
  preserved, not introduced: a site that diverges under eager evaluation
  within 16 ticks diverges under lazy too — the thunk is still entered only
  if demanded).
- *Imprecise exceptions.* `1 \`div\` 0` under eager evaluation throws
  `ArithmeticException` inside the adapter ⇒ caught ⇒ unevaluated thunk
  allocated + returned ⇒ raises exactly where baseline raises (only if
  forced). `const`-dropped divergent thunks never fault (never entered).
- *Effects (`C-11`).* Effectful RHS never admitted (static pre-check);
  `specFast` additionally bans all `RealWorld#`/mutable-state primops AND
  claiming/entering outer thunks, so an aborted-then-discarded speculation
  leaks no `unsafePerformIO`/`noDuplicate#` effects; budget loop contains no
  safepoint-skipping construct — `pollFlags` checked on every eager step,
  `throwTo` delivery allocates the thunk + delivers on the thunk path.
- *Blackhole / `noDuplicate#`.* Eager evaluation never claims (read-only
  `unwrapIfCon` peek); on fault the allocated thunk goes through the
  standard claim machine only when later forced; self-blackhole under eager
  evaluation ⇒ `SpeculativeAbort` ⇒ lazy thunk ⇒ `<<loop>>` exactly as
  baseline when forced.
- *GC.* Pre-fault eager locals are Java-locals-only between safe points
  (bounded accelerator, INV-STACK-004); speculative allocation bytes are
  charged to `f.unchargedAllocBytes` only on commit; post-fault the
  materialized thunk + update frame are canonical roots.

**Test matrix.**

- Regression: `const 42 (1 \`div\` 0) == 42` (eager fault ⇒ unevaluated
  thunk allocated, never entered at the `let` site, dropped — guards
  `C-10`); `let x = 1 \`div\` 0 in x` raises `divZeroError` on demand (not
  dropped); divergent `let x = loop 0 in 42 == 42` (fuel BOUNCE ⇒ lazy ⇒
  dropped).
- `+`: dynamically-total sites (guarded-div with non-zero divisor at runtime,
  case-on-input monomorphic at runtime) run eager in steady state (assert via
  allocation counters: ~0 `Thunk` alloc on hot loop); `warmupProbe` with
  16/16 forced + 0 aborts flips to `eagerBounded`; sampler flip verified:
  site with 50% consumption flips to `lazyAlloc` and stays (no oscillation —
  assert bounded `setTarget` count in trace).
- `-`: effectful RHS (MVar read, FFI call) never gets `indy` (bytecode
  assertion); outer-unevaluated-`Thunk` encounter inside `specFast` aborts
  to `$specLazy` without claiming (blackhole/effect-leak assertion, guards
  `C-11`); abort-storm site flips to `lazyAlloc` and stays flipped;
  `throwTo` into in-flight eager evaluation delivers exactly once with
  byte-identical stdout; `MutableCallSite.syncAll` batching under contention
  (hammer: 0 lost flips, 0 torn targets, 0 unbatched per-site `syncAll` —
  guards `M-05`).
- `JCStress` (mandatory): `IndyFlipVisibility` (flip vs concurrent caller —
  caller sees either valid target, never torn), `EagerFaultMaterialize`
  (concurrent fault + force ⇒ single evaluation),
  `WarmupProbeCount` (allocated/forced counters exact under contention).

---

## 8. Dashboard A/B Experiment Registry & Periodic Epoch Re-Evaluation Architecture

### 8.1 `ab_experiments[]` — backwards-compatible schema (`SCHEMA_VERSION = 1`, Detector `A7`)

All 7 new experiments (`iso-w41-01` .. `iso-w41-07`) **and** the existing
`opt-in` / conditionally-deferred experiments (`iso-01-scalar-return-abi`,
`iso-02b-immediate-return-cont`, `iso-04b-caf-bootstrap`, `iso-06-tmc`,
`iso-07c-generational-zgc`) are tracked in `docs/reports/perf-history.json`
under `ab_experiments[]` with this backwards-compatible entry schema
(`C-12`: `schema_version` stays `1` and `scale` stays `"log10"`
(`perf_dashboard.py:57`); all required `upsert_ab_experiment` fields
(`"id"`, `"timestamp"`, `"commit"`, `"label"`, `"verdict"`, `"notes"`)
(`perf_dashboard.py:2854`) are retained; `AB_VERDICTS` stays lowercase
(`"promote"`, `"opt-in"`, `"reject"`) with `"pending"` added for
not-yet-measured entries; every other addition is an **optional** key, so
older readers ignore it and `load_history` never rejects it. All keys are
enforced by `audit_perf_dashboard.py` Detector **`A7`** (`ab_experiments`
staleness & schema/provenance check — `audit_perf_dashboard.py` currently
validates only `snapshots[]`) + `perf_dashboard.py --ingest-ab`
validation, INV-TEST-001: validators are implementation slices' auditors
and must refuse malformed entries fail-closed):

```jsonc
{
  "id": "iso-w41-04",                        // required (existing)
  "timestamp": "2026-11-25T00:00:00Z",       // required (existing)
  "commit": "376457441b",                    // required (existing)
  "label": "bounded-lazy-spill-window",      // required (existing)
  "verdict": "opt-in",                       // required: promote | opt-in | reject | pending (all lowercase)
  "notes": "…",                              // required (existing)
  "flag": "-Dghcjvm.codegen.boundedLazySpillWindow=true",  // existing (exact toggle)
  "compiler_epoch": ["mstg-3.0", "single-carrier-thunk", "o2-run325", "lazy-spill-window"],  // optional: lowering/RTS epochs measured under
  "last_eval_commit": "376457441b",          // optional: full commit evaluated
  "staleness_state": "fresh",                // optional: fresh | stale-needs-reeval
  "reeval_triggers": ["spill-window-depth-retune", "jstg-lambdalift-shifts-call-depth"],      // optional: list[str] machine-checkable epoch tags
  "suite_manifest_sha256": "e3b0c44d…",      // optional: INV-TEST-004 per-cell rollup (M-09)
  "eval_history": [],                        // optional: list[dict] of past evaluations
  "interaction_group": ["iso-w41-01", "iso-w41-02", "iso-w41-04"],  // optional: pairwise/combo A/B runs
  "reconsider_when": "Re-evaluate when …",   // optional human-readable (kept; triggers are the machine side)
  "base_geomean": 14.4, "exp_geomean": 14.0  // existing measurement payload (unchanged)
}
```

Semantics:

- `verdict` (lowercase only): `pending` (registered, awaiting first
  measurement) | `opt-in` (kept available, default off) | `promote`
  (default-on, recorded promotion commit) | `reject` (falsified;
  `reeval_triggers` empty only with a `DO_NOT_RECONSIDER` justification
  quoting the falsifying evidence, e.g. `iso-07a` crashes).
- `compiler_epoch`: the lowering/RTS epochs the measurement was taken under
  (extends the existing `AB_RECONSIDER_TRIGGERS` map keys with
  machine-checkable tags so `--check-stale-ab` compares epochs, not grep).
- `reeval_triggers` + `staleness_state`: epoch tags that automatically flip
  an entry to **`stale-needs-reeval`** when any trigger lands in a newer
  evaluation's `compiler_epoch` (e.g. `iso-02b` re-runs when
  `jstg-lambdalift` or `$jvmDirect`-register-pressure epochs land;
  `iso-07c-generational-zgc` re-runs when `fusion-scalar-boxing-strip`
  lands).
- `interaction_group`: combo A/B runs execute the group jointly
  (`w41-01 + w41-02 + w41-04`) **in addition to** isolated runs, never
  instead of them (isolated attribution is the promotion basis; combos detect
  non-additivity only) — and, before flipping multiple `promote` winners to
  default `-O2` on `master`, through the cumulative stacked gate (`M-08`,
  §8.2).
- `suite_manifest_sha256`: INV-TEST-004 per-cell provenance rollup (`M-09`,
  §8.2) — refused on ingest when missing or mismatched against the
  canonical `.hs` (`benchmarks/suite/**` or upstream `nofib/**`) +
  seeded-canary receipts.

### 8.2 Automated re-evaluation runner

New surface (both names supported; same implementation):

- `scripts/run_ab_reeval.py` (planned thin wrapper — does not exist in
  tree yet) and `perf_dashboard.py --check-stale-ab` (list entries whose
  `reconsider_triggers ∩ newer compiler_epoch_tags ≠ ∅`) plus
  `perf_dashboard.py --reeval-ab <id>` (run one entry's full gate).

Measurement rig (shared-native ABBA paired, byte-identical stdout enforced
per fork — the existing JFR rig's `byte-identity per run` discipline;
`perf_dashboard.py`'s paired `ABBA` (`B -> T -> T -> B`, `>= 5` blocks)
block-bootstrap `95% CI` computed on **both** the `(target / native)` ratio
and direct `jvm_ms`):

1. **Temurin 25 Warm (39-cell)** — paired `Base vs Exp`, block-bootstrap CI.
2. **GraalVM 25 Warm (39-cell)** — same.
3. **NoFib fast gate (9-laggard)** → on pass, **full 114-program Gate 2** —
   Temurin and GraalVM, same ABBA pairing.

Strict longitudinal `snapshots[]` isolation (`M-07`): isolated A/B
experiments and `run_ab_reeval.py` runs MUST **NEVER** append entries to
`perf-history.json`'s `snapshots[]` array (which records `master` commits
only — the longitudinal dashboard invariant); they update **only**
`ab_experiments[]` and each entry's `eval_history[]`. Detector `A7` refuses
any ingest that appends a non-`master` snapshot from an A/B run.

Paired block-bootstrap statistical decision rules (`M-06`; align with
`perf_dashboard.py`'s paired ABBA block-bootstrap `95% CI` on both ratio
and `jvm_ms`):

- **`promote`:** geomean delta `<= -2.0%` with `95% CI upper < 0.0%` on
  either 39-cell suite warm or NoFib (Temurin 25 **and** GraalVM 25), AND
  zero benchmark cell carries a statistically significant regression
  (`95% CI lower > +3.0%` on both ratio and `jvm_ms` with
  `|Δjvm_ms| > 5 ms`), AND `< +5%` `boot-phase-timing` compile-time/RSS
  delta.
- **`opt-in`:** significant win (`<= -5.0%`, `95% CI upper < 0%`) on a
  well-defined workload class (`-O2` whole-program), neutral elsewhere,
  registered as `keep-user` in `flag-sprawl-registry.json`.
- **`reject`:** noise (`95% CI` straddles `0` with `|Δ| < 1.5%`) or a
  statistically significant regression; toggle stays `OFF` (or moves to
  `retire-dead` unless an explicit `reconsider_when` compiler-epoch
  dependency exists).
- `0` crashes and `100%` byte-identical stdout hold on every rig leg in all
  cases. Cold-start / AOT-cache legs for `iso-w41-03` (Leyden `-XX:AOTCache`
  clean, cold delta within budget); `--allow-cell-regression <cell>`
  exemptions recorded in `snapshot["method"]["allowed_cell_regressions"]`
  (existing mechanism, not weakened).

Cumulative stacked interaction gate (`M-08`): before flipping multiple
`promote` winners to default `-O2` on `master`, run a **cumulative stacked
A/B check** (`baseline` → `+winner_1` → `+winner_1+winner_2` …) verifying
C2 `FreqInlineSize <= 325 B` / `MaxInlineSize` budgets do not negatively
interfere when combined (stacked deltas must satisfy the same `promote`
rule at every prefix; any prefix that regresses blocks the whole stack).

Per-cell provenance rollup (`M-09`): per INV-TEST-004, every measured cell
carries its own `canonical_source_sha256` + seeded-canary receipt; the
`ab_experiments[]` entry's `suite_manifest_sha256` is the SHA-256 over the
sorted `cell_id:canonical_source_sha256` lines. `-f*` switches register as
kind `compiler-flag` and `-Dghcjvm.*` kill-switches as kind `sysprop` in
`docs/reports/flag-sprawl-registry.json`.

Every re-evaluation updates `last_eval_commit`, `compiler_epoch`,
`staleness_state`, `reeval_triggers`, `suite_manifest_sha256`, and the
entry's `eval_history[]` (never `snapshots[]`, per `M-07`), plus the
[PERF-DASHBOARD.md](../reports/PERF-DASHBOARD.md) A/B table row (verdict,
reconsider-when, key deltas) in the same ingest — dashboard and history can
never disagree.

### 8.3 Maps

**The 7 breakthroughs → the 4 lazy-evaluation walls:**

```mermaid
flowchart LR
  W1["Wall 1: Thunk alloc, claim, update"]
  W2["Wall 2: Fiber stack traffic, EA defeat"]
  W3["Wall 3: Megamorphic dispatch blinds C2"]
  W4["Wall 4: infos-cons indirection, G1GC cards"]
  E1["iso-w41-01: stingy selector peek"]
  E2["iso-w41-02: unboxed prim thunk"]
  E3["iso-w41-03: hot condy info and con0"]
  E4["iso-w41-04: top-down evalWhnf window"]
  E5["iso-w41-05: points-to devirt"]
  E6["iso-w41-06: f-cpr plus f-strictFields"]
  E7["iso-w41-07: indy optimistic eval v2"]
  E1 --> W1
  E2 --> W1
  E2 --> W4
  E3 --> W4
  E4 --> W2
  E1 --> W2
  E5 --> W3
  E6 --> W1
  E6 --> W2
  E7 --> W1
```

**Continuous A/B → epoch-trigger → re-evaluation → promote/retire lifecycle:**

```mermaid
flowchart TB
  AB["A/B Experiment registry"]
  EP["New Compiler Epoch"]
  CK["check-stale-ab: triggers meet new epochs"]
  RE["Re-evaluation runner: warm 39-cell plus NoFib Gate 2"]
  G{"Block-bootstrap gate: promote, opt-in, or reject"}
  SG{"Stacked gate for multiple winners"}
  PR["promote: default-on plus record commit"]
  OP["stay opt-in or pending with next triggers"]
  RJ["reject: falsified plus evidence"]
  AB --> CK
  EP --> CK
  CK -- "stale-needs-reeval" --> RE
  RE --> G
  G -- "promote single" --> PR
  G -- "neutral" --> OP
  G -- "regress or noise" --> RJ
  PR --> SG
  SG -- "stack clean" --> AB
  OP --> AB
```

### 8.4 Acceptance of this PRD

This PRD is implemented when, for each of `iso-w41-01..07`: the flag exists in
its §0.3 item 2 home (`JstgOpt`/`Codegen`/`OptimisticEval` per-compilation config
for `iso-w41-01..04,07`; `MstgOptGeneral` for `iso-w41-05,06` plus
`JvmProductionLower.hs`/`JvmRtsAbi.hs` JVM lowering) with
`-dcore-lint -dstg-lint -dmstg-lint` clean; the entry exists in
`ab_experiments[]` with all §8.1 keys validated by `audit_perf_dashboard.py`
Detector `A7`;
the `+`/`-`/regression triad (+ `JCStress` where marked mandatory) is green;
at least one full ABBA rig leg (§8.2) has run with byte-identical stdout; and
`flag-sprawl-registry.json` registers the new `compiler-flag`s. No `git
commit` is part of this PRD-writing step.
