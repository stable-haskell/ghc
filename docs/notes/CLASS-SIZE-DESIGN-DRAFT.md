<!-- SPDX-License-Identifier: Apache-2.0 -->
# CLASS-SIZE design note (DRAFT): splitting oversized `<init>`/classes

- Status: DRAFT for governor review. No implementation in this slice.
- Rev 2 addresses verdict `CLASS-SIZE-NOTE-64152a58`
  (ACCEPT-WITH-REVISIONS): CS-1/2/4/6 plus the operator
  rulings (no-shard fast path; separate run-shard constant).
- Base: `78041f1f` (batch-3 master). Branch:
  `agent/grok/hello-class-size-note`. Worktree:
  `/Users/angerman/Projects/zw3rk/jvm-ghc-wt-hello-class-size-note`.
- Scope: the three AC15 `Code length` refusals — `Classes` 159036,
  `Ix` 67072, `Data.Data` 148045 (combination-only). Decide whether
  a class-sharding rule is needed and state it.
- Normative inputs read: `coord/notes/AC15-HELLO-LINK-ONLY-78041f1f.md`
  (jvm-ghc-gates), evidence `/tmp/ac15-*.log`, the `<init>`/class
  emission path below, JVM class-file limits (JVMS via
  `ClassLimits.java`).

## 1. Measured sizes (all re-measured on this tree)

Corpus: the AC15 fresh `jstg-2.1-draft` export
(`/tmp/ac15-build/x0b-export/jstg/`, 207 docs, plus
`hello/Main.jstg.json`). Compiler built from this worktree at
`78041f1f` (offline, `javac`, no nix build):

```sh
WT=/Users/angerman/Projects/zw3rk/jvm-ghc-wt-hello-class-size-note
javac -d /tmp/classize-build/rts $(find "$WT/jvm/rts/src" -name "*.java")
javac -cp /tmp/classize-build/rts -d /tmp/classize-build/compiler \
  $(find "$WT/jvm/compiler/src" -name "*.java")
```

Per-doc command shape (AC15 `=== CMD ===` equivalent, `timeout`-wrapped):

```sh
CP=/tmp/classize-build/compiler:/tmp/classize-build/rts
timeout 120 java -Xmx1g -cp "$CP" ghcjvm.compiler.Main \
  --jar OUT.jar DOC.jstg.json
```

| Case | Program | rc | `<init>` Code length | Limit × |
|---|---|---|---|---|
| `GHC.Internal.Classes` per-doc | 1 doc | 3 | **159036** | 2.43× |
| `GHC.Internal.Ix` per-doc | 1 doc | 3 | **67072** | 1.02× |
| `GHC.Internal.Data.Data` per-doc | 1 doc | 0 | 56455 (fits; 86% of limit) | 0.86× |
| `GHC.Internal.Data.Data` in 204-combine | 204 docs | 3 | **148045** | 2.26× |
| `GHC.Internal.Show` per-doc | 1 doc | 3 | n/a (repr refusal, unrelated) | — |

All three `Code length` figures reproduce the AC15 evidence
byte-identically (AC15 `/tmp/ac15-compile-per-doc-fresh.log:590,6711`
and `/tmp/ac15-hello-link-full.log:351`). Verbatim re-measured
diagnostics:

```text
ghc-jvm-compiler: hs/ghc-internal/GHC/Internal/Classes: class emission failed: Code length 159036 is outside the allowed range in <init>(Info[],Object[],Info[])void
ghc-jvm-compiler: hs/ghc-internal/GHC/Internal/Ix: class emission failed: Code length 67072 is outside the allowed range in <init>(Info[],Object[],Info[])void
ghc-jvm-compiler: hs/ghc-internal/GHC/Internal/Data/Data: class emission failed: Code length 148045 is outside the allowed range in <init>(Info[],Object[],Info[])void
```

204-combine doc set: all 207 fresh docs minus the 3 per-doc
failures (`Classes`, `Ix`, `Show`); `Main` is unit `main` and is
compiled separately, then merged at JAR level (as in AC15 step 2).
Re-measured combine rc: 3.

Refusal counts (program-sensitive admission — the growth mechanism):

| Case | Refusals | Source |
|---|---|---|
| `Classes` per-doc | 137 | re-measured (`classes-perdoc.log`) |
| `Ix` per-doc | 72 | AC15 log lines 6639–6711 |
| `Data.Data` per-doc | 685 | re-measured AND AC15 (agree) |
| `Data.Data` in 204-combine | 24 | re-measured AND AC15 (agree) |

JSTG census of the three docs (keys per `Reader.java:300-319`,
thunk shape per `Admission.java:107-110`):

| Doc | binds | closure | con | strings | thunk-shape |
|---|---|---|---|---|---|
| `Classes` | 5129 | 2531 | 2598 | 138 | 0 |
| `Ix` | 326 | 279 | 47 | 14 | 13 |
| `Data.Data` | 2029 | 1537 | 492 | 242 | 286 |

Emitted-class calibration (worktree build; lengths via a scratch
JDK Class-File API probe in `/tmp`, not committed):

| Class (per-doc) | blocks (bN) | `<init>` | `run` | `info` | bMax | pool | class bytes |
|---|---|---|---|---|---|---|---|
| `Data.Data` | 2259 | 56455 | 22614 | 7 | 2054 | 13904 | 566491 |
| `Types` | 42 | 1027 | 444 | 7 | 122 | 425 | 8581 |

Determinism bonus (FACT): the worktree build reproduces the AC15
per-doc jars byte-size-identically (`Types` 396202 B, `Data.Data`
155857 B).

Fitted models (two calibration points + code shape; see §3):

- `<init>` ≈ **25 B/block all-in** (Types 24.5, Data.Data 25.0:
  per-block `Info.block` straight-line code + amortized CAF loop +
  fixed prologue).
- `run` = **21 + 10·n bytes** (tableswitch 4 B/block + 6 B/block
  dispatch; predicts 441/22611 vs measured 444/22614).
- Pool ≈ **6.15 entries/block** (single point: Data.Data).

Block estimates from the `<init>` model (INFERENCE, §8):

- `Classes`: 159036 / 25 ≈ **6360 blocks** → `run` ≈ 63.6 KiB,
  pool ≈ 39K, methods ≈ 6.4K.
- `Ix`: 67072 / 25 ≈ **2680 blocks** → `run` ≈ 26.8 KiB.
- `Data.Data` in combine: 148045 / 25 ≈ **5920 blocks** →
  `run` ≈ 59.2 KiB.

## 2. Emission path (base `78041f1f`, file:line)

One module lowers to one class (`Codegen.java:57`, ADR 0012).
All paths below are `jvm/compiler/src/ghcjvm/compiler/`
unless noted.

1. `Main.java:154-205` `compileModule`: admits every binding,
   prints refusals, then the F4 retry loop: `new
   Codegen(...).compile()`; a `Codegen.Failure` **with** owner
   refuses that binding and re-emits; owner `null` (or
   already-refused) rethrows → exit 3.
2. `Codegen.java:306-356` `compile()`: assigns entry labels,
   emits entry blocks + static defs, pre-checks method count
   (`:344`, `blocks.size() + 3` — passes in all cases here),
   then `ClassFile.of().build(thisClass, this::buildClass)`
   (`:345`). The JDK Class-File API builder throws
   `IllegalArgumentException("Code length N is outside the
   allowed range in <init>...")` for an oversized method; `:348-349`
   wraps it as an **ownerless** `Failure("... class emission
   failed: ...")` → NOT F4-retryable → whole module refused.
3. `Codegen.java:370-399` `buildClass`: one private method `bN`
   per block (`:385`), then `constructor` (`:390`), `run`
   (`:391`), `info` (`:392`). Block bodies may append further
   blocks; the index loop (`:379`) runs to a fixpoint, so the
   block list is final when the constructor/run are emitted.
4. `Codegen.java:401-455` `constructor()`: a SINGLE
   `<init>(Info[],Object[],Info[])` holding a straight-line
   per-block `Info.block(...)` construction loop (`:418-431`,
   ~12 bytecode ops per block) plus a per-CAF `Thunk`
   registration loop (`:434-452`, ~13 ops per CAF).
5. `Codegen.java:457-488` `run()`: a SINGLE `run(int,Fiber)`
   holding a `tableswitch` over all labels (`:473`) plus a
   per-block `invokevirtual bN` dispatch (`:475-481`).

Hard constraint: `ClassLimits.java:18-19`
`METHOD_CODE_MAX = 65535` (JVMS §4.7.3/§4.9: `Code.code_length`
cap). `POOL_MAX = METHODS_COUNT_MAX = 65535` (`ClassLimits.java`).

Pre-check gap (FACT): `requireMethodCode` guards per-emitter
estimates (`Codegen.java:1740,1757,1891,3004` and the family
handlers) with owner attribution, but NO aggregate pre-check
exists for `<init>` or `run` — the only guard is the post-hoc
throw from inside `ClassFile.build`. The codebase anticipates
this slice (`Codegen.java:361`: "a true pre-estimate lands
with ClassEmit sharding").

RTS ABI constraint (FACT): the linker instantiates the class
reflectively — `jvm/rts/src/ghcjvm/rts/Linker.java:526`
`cls.getConstructor(Info[].class, Object[].class,
Info[].class)` — so the `<init>` signature, the `infos` array
contents, and `run(int,Fiber)` behavior are ABI and must be
preserved by any sharding.

## 3. Root cause per case (why one method / one class)

Common cause (FACT from §2 + §1): one class per module × one
`<init>` × straight-line per-block emission makes `<init>`
length linear in the admitted-block count (~25 B/block
all-in). Admission is program-sensitive: a bigger program
means fewer "not in the program" refusals, hence more
admitted closures, more blocks, and a longer `<init>`. The
failure is ownerless, so F4 per-binding degradation cannot
apply — the whole module exits 3.

- `Classes` (159036, per-doc): the biggest module — 5129
  binds, 2531 closures — and with zero thunk-shape bindings
  its `<init>` is pure per-block cost. Even alone with 137
  refusals it emits ~6360 blocks (INFERENCE), 2.43× the cap.
  Root cause: sheer admitted-block count in a single method.
- `Ix` (67072, per-doc): a small module (326 binds) with dense
  code per binding — ~279 admitted closures expand to ~2680
  blocks (INFERENCE; case-heavy `Ix` methods produce many
  return/join blocks). It exceeds the cap by only 1537 bytes
  (~60 blocks of margin). Root cause: same single-method
  linearity, thinnest margin of the three.
- `Data.Data` (148045, combination-only): per-doc fits
  (685 refusals strip cross-module bindings; measured 2259
  blocks → 56455 bytes, 86% of the cap). In the 204-combine
  only 24 refusals remain — all naming members of the 3
  excluded modules (`Classes`/`Ix`/`Show`) — so the admitted
  set roughly doubles to ~5920 blocks (INFERENCE) → 148045,
  2.26× the cap. Root cause: admission growth across the
  program boundary; the emission path is identical, the input
  program is bigger.
- `run()` is the shadow constraint (INFERENCE from the
  §1 model): projected `run` is ~63.6 KiB for `Classes`
  (survives today by ~1.9 KiB), ~59.2 KiB for in-combine
  `Data.Data`. Any admission growth past sharding breaks
  `run` next — it MUST be sharded jointly with `<init>`.
- Pool / methods-count fit with margin (INFERENCE): ~39K pool
  entries and ~6.4K methods projected for `Classes`. No
  second binding constraint is hit today.

`Show.$wintToDigit` (the third per-doc rc=3) is a
representation-mismatch refusal, not a size refusal — out of
scope (FACT: distinct diagnostic, no `Code length`).

## 4. Sharding rule (decision)

DECISION: an **intra-class method-sharding rule** for `<init>`
AND `run` is necessary and sufficient for all three cases. An
**inter-class split is NOT needed now**; its trigger is
stated below so a future slice knows exactly when to revisit.
No implementation in this slice.

### 4.1 Split criterion

- `SHARD_BLOCKS = 1818` blocks per shard (constant to live in
  `ClassLimits`; CS1-2 option b). Sufficiency is a static worst-case bound,
  not the §1 fitted average: each per-block `<init>`
  sequence (`emitBlockInfo`, `Codegen.java:538`: array
  ref via `dup`/`aload`, then 9×`ldc`, `aload_0`,
  `invokestatic`, `aastore`) costs at most **33
  B/block** (`ldc` worst case `ldc_w`, 3 B; the ninth `ldc`
  is the ADR 0018 explicit formal arity), so 1818 blocks
  cost at most 59994 B of fills plus the 1-byte `return`
  (59995 B) — under 65535 in the worst case (provable
  estimate ceiling 1983 blocks; worst-case margin ≈ 5.4
  KiB). The per-CAF sequence (`fillCafsShard`,
  `Codegen.java:581-593`; same shape inline at `:462-474`)
  costs at most 29 B/CAF and therefore MUST
  live in its own `fillCafs$<k>` methods (a requirement, not
  an option); any later change to either sequence must
  update the bound, with a unit test pinning it. Run
  sharding uses a SEPARATE constant `RUN_SHARD_BLOCKS`,
  initially 2000 (review CS-9, INFO: HotSpot excludes
  methods over 8000 B from JIT by default, so run ranges may
  later be re-tuned from a measured dispatch profile without
  touching `<init>` sharding or the byte-identity baseline).
- Shard count `K = ceil(blocks / SHARD_BLOCKS)`, computed at
  emission time from the FINAL block list (after the
  `buildClass` fixpoint loop, `Codegen.java:394-405`).
  Dynamic, never per-module fixed: post-shard admission
  growth (e.g. `Classes` joining combines) is absorbed
  automatically. Expected: `Classes` 4, `Ix` 2, in-combine
  `Data.Data` 4 (from §1 estimates).
- Modules with ≤1818 blocks keep the CURRENT single-method
  shape byte-identically (no-shard fast path, confirmed by
  operator ruling; see the S1 byte-identical gate in §6).
  Frozen changed-module list (block counts measured at base
  by the adversarial review): per-doc `Data.Data` (2259
  blocks); in-combine `Data.Data` (5814), `Generics` (2464),
  `Heap/Closures` (2149). Every other module is byte-identical.
- The CAF registration loop shards with the same rule: each
  CAF entry is assigned to the shard containing its block
  label (`cafLabels` → label is known), keeping one uniform
  label-range partition.

### 4.2 Naming

- `initInfos$<k>`: private instance method, fills `infos`
  entries for label range `[k·1818, (k+1)·1818)`.
- `fillCafs$<k>`: private instance method, registers the CAF
  entries assigned to shard `k`.
- `runRange$<k>`: private instance method, dispatches labels
  in shard `k`'s range.
- `k` is 0-based in label order. Names are deterministic
  from the (already deterministic) block order; no manifest,
  link, or RTS ABI change; `methods_count` grows by ~3K
  (negligible against 65535).

### 4.3 Call shape (ABI-preserving)

- `<init>(Info[],Object[],Info[])` keeps its EXACT signature
  (`Linker.java:526`). After the `super()` call it allocates
  the `infos` array, invokes `initInfos$0..$K-1` (each taking
  the array as a parameter — final fields are still assigned
  exactly once in `<init>` itself), `putfield`s `infos`, then
  invokes `fillCafs$0..$K-1` with the `statics` parameter,
  then returns. Array CONTENTS are identical to today.
- `run(int,Fiber)` keeps its signature and becomes a range
  dispatcher: `if (label < RUN_SHARD_BLOCKS) runRange$0 else if ...`
  (or a small quotient `tableswitch` — S1 micro-decision).
  Each `runRange$k` subtracts its base and holds a dense
  `tableswitch` over its range; behavior identical.
- Post-build assertion (fail-closed, not a refusal): after
  `ClassFile.build`, parse the built bytes (precedent:
  `estimatePoolEntries`, `Codegen.java:363-368`) and apply
  `ClassLimits.requireMethodCode` to every measured method
  `code_length` plus the existing `requirePool`. If emission
  ever exceeds the 33 B/block bound, S1 fails with an
  attributed diagnostic instead of a bare JDK throw.

### 4.4 Determinism

Shard boundaries sit at fixed label intervals over an
already-deterministic block order (document order + emission
order); identical inputs yield identical shards. JAR
determinism machinery (`ENTRY_TIME`, sorted entries,
`Main.java:47,207-219`) is untouched.

### 4.5 Stage-2 trigger (inter-class split, deferred; within ADR 0012 §1)

Stage 2 needs NO new ADR and NO Linker/manifest-protocol
change: ADR 0012 §1 already provides that "when size limits
require it, the module also has shard classes; each is a
final `Code` subclass with its own labels. The RTS linker
creates one instance of the module class, whose constructor
creates its shard instances." The real Stage-2 gaps are:
(i) the Loader must define the `Mod$…` shard classes from
the same JAR (`Loader.findClass` refuses today); (ii) the
frozen SPI emission helper `infoLoad`
(`Codegen.java:2784-2790`, `this.infos`) assumes one class,
so SPI blocks cannot move to a shard unchanged; (iii) which
class holds the Info table — `Info.code` must name the shard
instance so `f.next.code.run(...)` dispatches correctly.
Open question the ADR leaves: inner vs separate class file.
Trigger (unchanged): if a pre-build estimate exceeds
`POOL_SAFE = 60000` entries (~9750 blocks at 6.15/block) or
`METHODS_SAFE = 60000`, emission MUST refuse with a
diagnostic naming Stage 2 (shard classes under ADR 0012 §1)
instead of emitting a corrupt class. Rationale for
deferring: worst projection today is ~39K pool entries —
≥35% headroom — and shard classes are unneeded while no
module approaches the trigger.

## 5. Alternatives rejected (with reasons)

- A1 — F4-style per-binding refusal on oversize (attribute an
  owner, re-emit with fewer bindings): REJECTED. A mechanical
  emission limit would become semantic refusals; reachable
  bindings would then fail at link; blame is unassignable
  (all bindings share the one method); iteration may not
  converge to a useful program.
- A2 — table-driven `<init>` (static descriptor arrays +
  decode loop, ~100 B of code): REJECTED for now. `run()`
  still needs range dispatch regardless (two mechanisms, not
  one uniform rule); larger review surface (encoding +
  decoder); and tables do NOT relieve pool pressure either
  (names remain pool entries), so the Stage-2 trigger is
  unchanged. Revisit only if shard-count growth ever makes
  `methods_count` a concern (not projected).
- A3 — `<clinit>`-based or lazy `Info` creation: REJECTED.
  `<clinit>` has the same 64 KiB cap; lazy creation changes
  the Linker protocol and CAF timing, and relying on
  `<clinit>` for CAF semantics is forbidden (INV-RTS-003).
- A4 — one class per binding / split classes now: REJECTED
  as premature (see §4.5). Kept as Stage 2 with a numeric
  trigger, within ADR 0012 §1 (no new ADR).
- A5 — raising the limit / expecting JDK leniency: IMPOSSIBLE.
  JVMS cap, enforced by the Class-File API builder.

## 6. Implementation slice sketch with gates

- S1 — mechanism (emission-only, no RTS/manifest change),
  owned by Goal 0024 (operator D6: class-sharding slice of
  Goal 0024): implement
  `initInfos$`/`fillCafs$`/`runRange$` sharding in `Codegen`
  (`constructor`/`run`), add `SHARD_BLOCKS` (1818) and
  `RUN_SHARD_BLOCKS` (2000; envelope recorded
  in `RESOURCE-BUDGETS.md`) to `ClassLimits`, add the §4.3
  post-build assertion. Gates:
  (i) all existing compiler tests pass; (ii) BYTE-IDENTICAL
  gate — every module EXCEPT the §4.1 frozen changed-module
  list emits exactly current bytes (prove by recompiling the
  AC15 rc=0 docs and diffing jars; each listed module must
  differ ONLY in `<init>`/`run` plus the new helper methods,
  compared as parsed methods and pool, not just JAR bytes;
  Goal 0026 reproducibility: rebuild-twice identity check
  for the sharded modules); (iii) new unit tests — synthetic
  0/1/1817/1818/1819/3636/3637-block modules give `<init>`
  shard counts 1/1/1/1/2/2/3, every `<init>`/`run` ≤ 65535
  bytes, `infos` contents equal to unsharded emission,
  boundary labels (1999/2000/2001, 3999/4000/4001) dispatch
  to the right block (`run` ranges; `RUN_SHARD_BLOCKS` stays
  2000); (iv) acceptance — `Classes`/`Ix` per-doc rc 0
  and 204-combine rc 0 with sizes quoted; (v) full AC15
  census re-run shows ZERO `Code length` refusals;
  (vi) post-build assertion test — forced model drift yields
  an attributed `Failure`, not a bare JDK throw.
- S2 — coverage (after S1): re-run Hello link-only with
  `Classes`/`Ix` now IN the program (admission grows —
  re-measure every `<init>`/`run`/pool size); pool watch —
  assert pool < 60000 for all modules or open the Stage-2
  design task. S2 does not change emission.
- S3 — Stage 2, ONLY if the §4.5 trigger fires: shard
  classes within ADR 0012 §1 (Loader definition, `infoLoad`/
  SPI impact, Info-table placement).
- Deferred LOW review items (S1-slice follow-ups, not in
  this note): CS-3 (test-plan arithmetic: `K =
  max(1,ceil(n/1818))`, counts 1/1/2/2/2/3/4, add 4001 and a
  CAF-heavy synthetic); CS-5 (replace §1/§3 estimates with
  review-measured block/run figures, FACT); CS-7 (aggregate
  checks pass owner `null`; pool trigger post-build or a
  real pre-estimator; negative test); CS-10 (move
  calibration evidence to `oracle/.../evidence/` or label
  non-durable; repo-relative commands). CS-9 applied via the
  separate `RUN_SHARD_BLOCKS` constant (§4.1).

## 7. Open questions

- Q1: MOOT for sufficiency — the §4.1 static bound (≤33
  B/block worst case) proves 1818-block shards fit
  regardless of the `ldc`/`ldc_w` distribution. S1 still
  asserts shard size ≤ 60 KiB (backstop, not merely ≤ 65535)
  and derives the bound from the emitter with a unit test.
- Q2: DECIDED by operator ruling — keep the no-shard fast
  path for modules under the limit (frozen changed-module
  list, §4.1; §6(ii) gate). Always-shard is rejected (would
  churn every jar).
- Q3: `run()` range-dispatch shape — `if`-chain vs
  quotient `tableswitch`. S1 micro-decision; keep it simple
  and branch-predictable.
- Q4: the 6.15 pool-entries/block projection is a single
  point (`Data.Data`); S2 must measure `Classes`-in-combine
  pool and confirm Stage-2 headroom.
- Q5: S1 must grep the RTS for reflection over module-class
  methods (`getMethods`/`getDeclaredMethods` on `Code`
  subclasses) — only the ctor (`Linker.java:526`) plus
  `run`/`info` are assumed; new private methods must be
  invisible to the linker.

## 8. Uncertainty ledger

- FACT: the three `Code length` figures, rcs, refusal counts
  (mine re-measured; `Ix` refusals 72 from the AC15 log),
  JSTG census counts, calibration table (§1), emission-path
  citations (§2), the RTS ABI constraint, the `Show`
  out-of-scope classification.
- INFERENCE: the 25 B/block all-in model (two points, strong
  agreement), the `run` = 21+10n model (predicts both
  calibration points within 3 bytes), block/run/pool
  projections for the three failing cases (no class is
  emitted on failure, so these are estimates, not
  measurements), the ~60-block `Ix` margin conversion.
- Neither FACT-normative nor blocking: Q1–Q5 are owned by
  S1/S2 with gates that fail closed if the models drift.
