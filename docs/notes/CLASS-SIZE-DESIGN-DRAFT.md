<!-- SPDX-License-Identifier: Apache-2.0 -->
# CLASS-SIZE design note (DRAFT): splitting oversized `<init>`/classes

- Status: DRAFT for governor review. No implementation in this slice.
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
