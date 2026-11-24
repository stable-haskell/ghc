# Deep-Dive: `exception-catch-unwind:{sync,async,cancel-O0}` — Forensic Analysis & Post-Wave-14 Generic Optimization Design

- **Work order:** WO74b
- **Branch:** `docs/deep-dive-exception-catch-unwind` (worktree `wt-llvm-phase-b`), base `07d4ebf8a` (includes Wave 11–13B)
- **Wave 14 reference (read-only):** `.worktrees/wt-w29c` at `9fed0a723` + uncommitted WO-W29AU delta
- **Status labels used below (INV-TEST-002):** **FACT** = read code or measured number;
  **INFERENCE** = derived from FACTs by arithmetic or direct structural reasoning;
  **HYPOTHESIS** = plausible but not verified this session (marked as such, with a falsifier).
- **Conformance note:** every proposal preserves INV-STACK-001..005 and INV-RTS-001..004.
  No proposal uses Java `try`/`catch`, Java stack discipline, or Java-thread parking
  for Haskell semantics; all semantic state stays on the explicit `Fiber` stack at safe points.

## 0. Headline numbers (FACT: work-order brief; ratios re-verified by division)

| Variant | Native `ghc -O2` | Temurin 25 (JVM) | Gap | GraalVM 25 | CoreCLR |
|---|---|---|---|---|---|
| sync | 5.64 ms | 74.82 ms | 13.27x | 13.06x | n/a |
| async | 0.75 ms | 6.51 ms | 8.67x | 12.71x | 177.24x |
| cancel-O0 | 1.42 ms | 16.65 ms | 11.72x | 10.48x | 73.16x |

Per-round budgets (`bench.json`: `depth 64`, `rounds 2000`; INFERENCE by division):

| Variant | Native / round | JVM / round | Delta / round |
|---|---|---|---|
| sync | 2.82 us (44 ns/level) | 37.41 us (584 ns/level) | 34.59 us (540 ns/level) |
| async | 0.375 us | 3.255 us | 2.88 us |
| cancel-O0 | 0.71 us | 8.33 us | 7.62 us |

Native `sync` spends ~44 ns per bracket level; the JVM spends ~584 ns — the
~540 ns/level delta is the forensic target of §4–§5, proposals §6 P1–P3.
`async`/`cancel-O0` deltas are dominated by cross-thread coordination (§4.5–§4.6, P4).

> [!IMPORTANT]
> **Senior Review Ground-Truth Findings (`Carbon#High` Direct Audit of `Main.hs`, `CatchFrame.java`, `JvmDirectSupport.java`, & `System.Timeout`):**
> 1. **`sync` executes 65 sequential `raiseIO#` throws and 128 `catch#` frames per round (NOT 1 raise unwinding 65 levels at once) **[FACT]**:** In `Main.hs:37`, each of the 64 `bracket_ (pure ()) (modifyMVar_ cleaned (pure . (+ 1))) (frame (k - 1))` handlers catches `BenchExc`, executes `modifyMVar_` (which itself pushes `mask_` + `takeMVar` + an **`onException` `catch#` frame** + allocates `Con.W1(I#, n+1)` + pops `onException` + `putMVar`), and **re-throws `BenchExc` (`raiseIO#`)** to level `k + 1` (`CatchFrame.java:71` explicitly notes the 128-catch geometry: `64 bracket_ + 64 onException = 128 catch# × 2,000 rounds = 256,000 catch# frames` and `65 × 2,000 = 130,000 raiseIO# throws` per run!). Every rethrow calls `Fiber.raiseUser` → `unwindRangeFast()` → `tryUnwindSyncRaiseInline` (`above == -1`), plus `Con.W1(I#)` boxing in `modifyMVar_`.
> 2. **`cancel-O0` (`11.72x`) executes a live `forkIO` + `killThread#` on EVERY round via `System.Timeout.timeout` **[FACT]**:** `System.Timeout.jstg.json` lowers `timeout 5_000_000 (takeMVar done)` (`Main.hs:73`) on the non-threaded/TimerManager-fallback path to `forkIO` (`delay# 5_000_000`) wrapped in `bracket ... (uninterruptibleMask_ . killThread)` (`newUnique2` + `fork#` + `killThread#`). Thus even when the worker never times out, every round spawns **2** fibers (worker + watchdog = `4,000 forkIO`s/run) and delivers **`killThread#` (`Scheduler.throwTo` under `RtsLock`)** to cancel the `delay#`-parked watchdog fiber `2,000` times per run! Implementing a timer-wheel backed `registerTimeout` (zero watchdog `forkIO`, zero `killThread#` on normal completion, matching GHC's threaded `GHC.Event.TimerManager`) will eliminate half the `forkIO`s and **100% of the `throwTo` calls** in `cancel-O0` and every `System.Timeout.timeout` user program.
> 3. **Pure-profile `FAST_RUNTIME` / `allowUserFfi` conflation bug (`JvmDirectSupport.java:134-160`, `CatchFrame.java:54-56`) **[FACT]**:** Canonical benchmarks default to `--profile native` (`-Dghcjvm.allowUserFfi=true`), freezing `FAST_RUNTIME = true` (`MAX_JVM_DIRECT_DEPTH = 1024`) and `ALLOW_FFI_GRANTED = true`. However, under `--profile pure` (`-Dghcjvm.allowUserFfi=false`, where `run_native_vs_jvm_bench.py` does *not* pass `-Dghcjvm.fastRuntime=true`), **both** `CatchFrame.isFastOrAllowUserFfi()` and `JvmDirectSupport.FAST_RUNTIME` evaluate to `false` — disabling *all* inline `CatchFrame` fast paths (including Wave 14 `COMPILED_LAZY_HANDLER`!) and dropping `JvmDirectSupport.maxDepth()` to a per-call `Integer.parseInt(System.getProperty(..., "64"))`! Decoupling `ghcjvm.fastRuntime` (default `true` unless `-Dghcjvm.fastRuntime=false` or `f.checking`) from `ghcjvm.allowUserFfi` (FFI security boundary only) is an immediate, zero-risk Wave 15 cleanup.

## 1. Exact benchmark under test (FACT: read)

Source: [Main.hs](benchmarks/suite/tier3/exception-catch-unwind/Main.hs),
manifest [bench.json](benchmarks/suite/tier3/exception-catch-unwind/bench.json).

- `sync`: `syncRound` builds 64 nested `bracket_ (pure ()) cleanup (frame (k-1))`
  levels ending in `throwIO BenchExc`; one outer `catch` swallows `BenchExc`;
  per-level cleanup verified via `cleaned :: MVar Int` (`modifyMVar_` + `readMVar`).
  Per round: 64 `bracket_` entries/exits + 1 raise unwinding ~65 levels + 64
  `modifyMVar_` cleanups (each = MVar take + put) + 1 outer catch.
- `async`: `mask $ \restore ->` setup; per round: 3 `newEmptyMVar`, 1 `forkIO`,
  ready/ack/done barriers (`takeMVar ready`, `throwTo tid UserInterrupt`,
  `putMVar ack`, `takeMVar done`), worker `try (restore (takeMVar ack))` +
  `fromException` async-filter. Delivery lands inside `restore` (unmasked region).
- `cancel-O0`: per round: 2 `newEmptyMVar`, 1 `forkIO` spinning
  `tryTakeMVar stop` loop, `putMVar stop`, `timeout 5_000_000 (takeMVar done)`
  watchdog (fires `killThread` only on worker failure), join via `done` ack.
  The `-O0` tag denotes the unoptimized codegen profile: unspecialized closures,
  no `JvmDirect` inline budgets, full `Dispatcher` bounces.

## 2. Compiler lowering on `07d4ebf8a` (FACT: read)

### 2.1 Primop registry

`Primops.registerExceptionFamily` ([Primops.java:1015-1046](../jvm/compiler/src/ghcjvm/compiler/Primops.java#L1015)):
`raise#` Spec(1,1), `raiseIO#` Spec(2,2), `catch#` Spec(3,2) (concrete LIFTED/VOID,
[Primops.java:167](../jvm/compiler/src/ghcjvm/compiler/Primops.java#L167)),
`maskAsyncExceptions#`/`maskUninterruptible#`/`unmaskAsyncExceptions#` Spec(2,2).
All eight (incl. `killThread#`) are control effects per
[Primops.java:259-271](../jvm/compiler/src/ghcjvm/compiler/Primops.java#L259).
There is **no `throwTo#` primop** (FACT: parallel sweep grep; only RTS-side
`Scheduler.throwTo`, `MessageThrowTo`, `ThrowToBlocker` exist): library `throwTo`
lowers as ordinary code calling into the RTS. `killThread#` is a codegen-owned
blocking handler whose emitter entry is the REFUSING stub
([Primops.java:2857-2861](../jvm/compiler/src/ghcjvm/compiler/Primops.java#L2857)).

### 2.2 `catch#` emission

`ExceptionFamily.emitCatch` ([ExceptionFamily.java:166](../jvm/compiler/src/ghcjvm/compiler/ExceptionFamily.java#L166))
emits, in order:

1. `CatchFrame.standardTrampoline()` singleton load (Wave 35E canonical marker —
   one reference compare in the dispatcher instead of a per-unwind `String.endsWith`
   scan) + handler-closure local load + `Fiber.mask` getfield
   ([ExceptionFamily.java:200-206](../jvm/compiler/src/ghcjvm/compiler/ExceptionFamily.java#L200)).
2. Fused push `CatchFrame.pushCompiledWithPop(f, trampoline, handler, savedMask, popCatch)`
   under ONE atomic `reserve(1, 4)` — the compiled 1W2R frame plus its `popCatch`
   return point land together or not at all ([CatchFrame.java:147-161](../jvm/rts/src/ghcjvm/rts/CatchFrame.java#L147)).
3. Normal exit: `popCompiledInline(f, expectedPopCatch, expectedDepthRefs)`
   ([ExceptionFamily.java:233](../jvm/compiler/src/ghcjvm/compiler/ExceptionFamily.java#L233)) —
   bulk-nulls 4 ref slots + saved word, drops the special entry, probes
   pending-async behind the `no-async-throw` switchpoint, then continues inline iff
   fast-runtime granted, not checking, `fuel > 0`
   ([CatchFrame.java:173-205](../jvm/rts/src/ghcjvm/rts/CatchFrame.java#L173)).
4. Raise exit: `tryUnwindSyncRaiseInline` ([ExceptionFamily.java:263](../jvm/compiler/src/ghcjvm/compiler/ExceptionFamily.java#L263)),
   returning a signed mask depth for `MaskFrame.finishInline` (§3.3).

### 2.3 `mask*` emission

`emitMask` ([ExceptionFamily.java:341](../jvm/compiler/src/ghcjvm/compiler/ExceptionFamily.java#L341))
emits `Fiber.mask` getfield/putfield around `MaskFrame.push`
([ExceptionFamily.java:362-379](../jvm/compiler/src/ghcjvm/compiler/ExceptionFamily.java#L362))
and `MaskFrame.finishInline` on exit (§3.3). `bracket_` therefore costs one
`MaskFrame` push/pop **plus** one compiled-`CatchFrame` push/pop per level even
before any exception flows.

### 2.4 Native GHC reference (INFERENCE from documented RTS design)

`stg_catchzh` pushes a ~3-word `CatchFrame` into the contiguous TSO stack array
(zero heap allocation, L1-resident); `stg_raiseIOzh` walks `rsp` upward, running
each frame's unwind code in a tight loop with no trampoline return and no register
reload. Our geometry already mirrors this structurally (§3.1): the gap is not the
model, it is per-level constant factors (§5).

## 3. RTS anatomy on `07d4ebf8a` (FACT: read)

### 3.1 The explicit stack is already heap-free for frames (FACT — corrects the checklist)

`Fiber` carries two banked slot arrays with `wsp`/`rsp` cursors and
`committedW`/`committedR` segment bases plus `maxW`/`maxR` reserve bounds
([Fiber.java:255-270](../jvm/rts/src/ghcjvm/rts/Fiber.java#L255)).
Push/pop is `reserve` ([Fiber.java:1224](../jvm/rts/src/ghcjvm/rts/Fiber.java#L1224))
then `pushW`/`pushR`/`pushInfo`/`pushContinuation`
([Fiber.java:1380-1450](../jvm/rts/src/ghcjvm/rts/Fiber.java#L1380)).
**Neither `CatchFrame` nor `MaskFrame` ever allocates a heap object on push**:
a `catch#` installs 1 word + 4 ref slots (handler, trampoline, `COMPILED`,
`popCatch`) by array stores; a `MaskFrame` installs 1 word slot + its `Info` slot
([MaskFrame.java:29-43](../jvm/rts/src/ghcjvm/rts/MaskFrame.java#L29)).
The heap allocations on the sync path are the *payloads*, not the frames (§4.2).

A `specialWsp`/`specialRsp`/`specialInfo` side stack (`specialTop`,
`lowestCatchRsp`) records only frames whose `Code` overrides `unwind`, so a
synchronous raise can bulk-skip default-unwind ranges between specials
([Fiber.java:299-317](../jvm/rts/src/ghcjvm/rts/Fiber.java#L299)).

### 3.2 Catch entry / normal exit / raise exit

```mermaid
flowchart TD
    A["catch# site: pushCompiledWithPop\nreserve(1,4), zero heap"] --> B["run body (JvmDirect)"]
    B -->|"Abi.RETURN at expected depth"| C["popCompiledInline\n4 null-stores + popW + poll check"]
    B -->|"Abi.RAISE, f.raised set"| D{"tryUnwindSyncRaiseInline"}
    D -->|"above == 0 (nothing over popCatch)"| E["AboveZero: verify 4-slot geometry\nbulk-null, shared finishRaiseInline"]
    D -->|"above == -1 (post-unwindRangeFast)"| F["PostFast: verify lazy/compiled top\npop, shared finishRaiseInline"]
    D -->|"0 < above <= 64 refs, only\nMaskFrame / ThunkUpdate / defaultUnwind"| G["ScanSlow: verify, unwind each exactly\nlike Dispatcher, then pop catch"]
    D -->|"anything else"| H["DECLINE → Dispatcher.unwindRaise\nframe-by-frame virtual unwind"]
    C --> I{"pollFlags / hasPendingAsync?"}
    I -->|"clean"| J["continue inline, fuel--"]
    I -->|"armed"| K["fuel = 0, bounce to Dispatcher"]
```

- Guards (fail-closed, zero mutation on decline): not checking, not
  `deliveringAsync`, clean poll word, `fuel > 1`, fast-runtime gate
  (`isFastOrAllowUserFfi`, itself folded to static reads at startup),
  raised tag neither `STM_RETRY` nor `STACK_OVERFLOW`
  ([CatchFrame.java:260-330](../jvm/rts/src/ghcjvm/rts/CatchFrame.java#L260)).
- `finishRaiseInline` shared tail ([CatchFrame.java:525](../jvm/rts/src/ghcjvm/rts/CatchFrame.java#L525));
  non-inline installs go through `installHandler` ([CatchFrame.java:620](../jvm/rts/src/ghcjvm/rts/CatchFrame.java#L620)).
  Cold legs were outlined in `b48907b12` to protect HotSpot `FreqInlineSize`.
- `Dispatcher.unwindRaise` ([Dispatcher.java:495-523](../jvm/rts/src/ghcjvm/rts/Dispatcher.java#L495)):
  tight loop with inlined `MaskFrame` restore (Wave 30C), `isDefaultUnwind` via
  `Code.defaultUnwind` flag ([Dispatcher.java:551-553](../jvm/rts/src/ghcjvm/rts/Dispatcher.java#L551)),
  else virtual `top.code.unwind(f)`; async-redirect via `AsyncUnwind.run`;
  empty stack → `f.uncaught()`.

### 3.3 Mask / unmask and the async-inbox poll

`MaskFrame.finishInline` ([MaskFrame.java:82-114](../jvm/rts/src/ghcjvm/rts/MaskFrame.java#L82)):
pop-restore or skip-top verification, then the outlined `hasPendingDelivery`
probe ([MaskFrame.java:54-56](../jvm/rts/src/ghcjvm/rts/MaskFrame.java#L54):
`pollFlags != 0 || (!isNoAsyncThrow() && hasPendingAsync())`) which zeroes fuel
and bounces the dispatcher so a pending `throwTo` is delivered at exactly the
unmask boundary (INV-RTS-002). The steady-state clean path is therefore:
1 volatile `pollFlags` read + 1 static switchpoint read, short-circuiting the
virtual `hasPendingAsync` call (W35G: every enqueue retires the speculation first).

### 3.4 What a raise allocates

`HsException(tag, payload)` allocates one small object per raise
([HsException.java:52-58](../jvm/rts/src/ghcjvm/rts/HsException.java#L52);
only `STM_RETRY` has a shared carrier, [HsException.java:47](../jvm/rts/src/ghcjvm/rts/HsException.java#L47)).
Above it, `throwIO` builds the `SomeException` existential `Con` (typeRep +
payload closure) plus the `$fException…` dictionary reference. `BenchExc` itself
is a nullary constructor (static CAF, zero alloc — INFERENCE from GHC semantics;
spot-check the STG for `BenchExc` to confirm no per-throw `Con`).

### 3.5 `throwTo` / `killThread#` path (async, cancel-O0)

`Scheduler.throwTo(sender, target, ex)` ([Scheduler.java:4017](../jvm/rts/src/ghcjvm/rts/Scheduler.java#L4017)):
retires `no-async-throw`/`single-fiber-unbounded` speculation, null-checks,
owner selection under `RtsLock`, same-capability `h.throwTo` vs cross-capability
enqueue (`AsyncReq` allocation; enqueue sites e.g. [Scheduler.java:2035,2128,2269](../jvm/rts/src/ghcjvm/rts/Scheduler.java#L2035)).
Probes `target.hasPendingAsync()` gate delivery ([Scheduler.java:4211,4314,4323](../jvm/rts/src/ghcjvm/rts/Scheduler.java#L4211)).
The benchmark's `mask`/`restore`/`takeMVar` barriers add MVar take/put pairs with
VarHandle CAS + park/unpark on contention, and `cancel-O0` adds a per-round
`timeout` watchdog (TimerService registration) plus the -O0 unspecialized-closure
and full-bounce codegen profile.

## 4. Wave 14 WO-W29AU: what it fixes and what remains (FACT: read-only diff in `wt-w29c`)

In-flight delta (uncommitted, HEAD `9fed0a723`): `ExceptionFamily.java` +93,
`CatchFrame.java` +385, `Codegen.java` +224/-30ish, `Fiber.java` +5, `Primops.java` 1-line.

### 4.1 The fix: `COMPILED_LAZY_HANDLER` (elided single-use `[REF, VOID]` handlers)

- New sibling frame `COMPILED_LAZY_HANDLER` (1W3R: packed word + `c0`/`c1` capture
  lanes + handler entry `Info`) sharing `COMPILED_CODE`, hence the precomputed
  `UNWIND_CATCH` kind — every existing funnel treats it as a catch with zero changes.
- `pushCompiledLazy2WithPop` under one atomic `reserve(1, 5)`; `popCompiledLazy2Inline`
  and `tryUnwindSyncRaiseLazy2Inline` (above ∈ {-1, 0} fast shapes + shared
  `finishRaiseInline` tail); `isFrame` extended; `Fiber`'s catch-stop walk
  recognizes the lazy frame.
- Codegen: `hasElidedLocalCatchHandler`/`elidedCatchHandlers`/`emitMaterializeDirectPap`;
  the handler site invokes the `b<handler>$direct` worker with live capture locals;
  only the cold dispatcher path materializes the `Pap` once (from live locals).
- Effect: eliminates the per-`catch#` heap handler `Pap` — ≈128K bracket-handler
  `Pap`s per sync run (64 levels × 2000 rounds; INFERENCE, §5.1) that dominated
  warm allocation and GC write-barrier churn. (The brief's "~256,000" is the same
  order once per-level cleanup closures are included; §5.1.)

### 4.2 What REMAINS after Pap elision (the Wave 15+ target — all FACT-grounded)

1. **Per-level slot traffic is unchanged**: lazy push still writes 1W+5R and pops
   null 5 refs; compiled push writes 1W+4R. 128K pushes × ~10 slot writes ≈ 1.3M
   volatile-adjacent array stores per run, plus one `reserve` bounds check each.
2. **The `MaskFrame` per bracket level is untouched**: `bracket_` still pushes/pops
   a mask word + `Info` slot with a full `finishInline` verdict per level (§3.3).
3. **Lazy raise declines for any `above ∉ {-1, 0}`**: `tryUnwindSyncRaiseLazy2Inline`
   has no scan-slow leg (unlike the compiled shape's ≤64-ref `MaskFrame`/
   `ThunkUpdate`/default-unwind scan, [CatchFrame.java:390-499](../jvm/rts/src/ghcjvm/rts/CatchFrame.java#L390)).
   Any non-trivial above-run on a lazy catch falls to the dispatcher cold path and
   materializes the `Pap` exactly once per occurrence.
4. **Raise payload allocation is untouched**: `SomeException` existential `Con` +
   `HsException` per `throwIO` (§3.4).
5. **`async`/`cancel-O0` are untouched by WO-W29AU**: `forkIO` Fiber creation,
   5+ MVars per async round, `throwTo` lock+enqueue+delivery, `timeout` watchdog
   registration per cancel round, -O0 full bounces.
6. **`Primops.java` 1-liner** (`INTERNAL_SPECS` LinkedHashMap→HashMap) is registry
   startup hygiene, not hot-path.

## 5. Cost-component quantification (FACT arithmetic + labeled estimates)

### 5.1 Sync per-run allocation census (pre-Wave-14 → post-Wave-14)

| Item | Pre-W14 / run | Post-W14 / run | Note |
|---|---|---|---|
| Bracket handler `Pap`s | ~128K heap | 0 hot; ≤2K cold | 64 × 2000; cold = dispatcher declines |
| Outer-catch handler `Pap` | 2K heap | 0 (elided) or 2K | Single-use, elided when `[REF, VOID]` |
| `SomeException` Con + `HsException` | 2K + 2K heap | unchanged | 1 throw per round (§3.4) |
| Catch + Mask slot writes | ~2.6M stores | ~2.6M stores | §4.2 item 1–2; zero heap either way |
| MVar take+put pairs (cleanup) | 128K pairs | unchanged | `modifyMVar_` per level |

The "~256,000" brief figure = 128K handler `Pap`s + same-order cleanup/dictionary
closures (INFERENCE: exact split needs an allocation-counter run; the 128K term is
exact from `depth × rounds`).

### 5.2 Sync per-level time (INFERENCE from §0 deltas)

Native 44 ns/level ≈ frame push + MVar pair + amortized unwind. JVM 584 ns/level.
The ~540 ns delta decomposes (HYPOTHESIS with per-part falsifiers; order by size):

- `modifyMVar_` cleanup per level: uncontended take+put = 2 VarHandle CAS + 2
  `finishInline`-class polls + park-avoidance branches (~150–250 ns). Falsifier:
  counter run with cleanup replaced by pure counter.
- Catch + Mask push/pop slot traffic + `reserve` checks (~100–150 ns for ~14
  slot writes + 2 bounds checks + special-stack bookkeeping).
- Async-inbox polls on catch-pop and mask-finish paths: 2× (`pollFlags` volatile
  + switchpoint + `fuel--`) per level (~30–60 ns).
- Amortized unwind: 1 raise × ~65 levels per 64-level round ≈ 1 level-equivalent
  of scan+pop per level (~50–100 ns while inline; 10× on dispatcher decline).
- Raise payload alloc (amortized 1/64 per level): negligible per level (~5 ns).

### 5.3 Async / cancel-O0 (FACT structure + HYPOTHESIS split)

Per async round (Δ 2.88 us): `forkIO` (Fiber alloc + init + enqueue + capability
wakeup, no OS thread — INFERENCE from no-park observation) + 3 MVar allocs +
ready/take barriers (each a take+put pair with CAS + `throwTo` lock/enqueue/
delivery + ack/done joins). Native does the same in 375 ns with TSO queues;
the JVM delta is ~5–8 lock/CAS sections + ~6 inline-bounce/de opt guard sequences.
Per cancel round (Δ 7.62 us): spin loop of `tryTakeMVar` polls (each a CAS +
poll-probe) until `stop` lands + `timeout` watchdog TimerService
register/cancel per round (~1–2 us, HYPOTHESIS) + -O0 full-bounce codegen on every
hop. Falsifier for both: per-op counter breakdown via `AllocationCounterOps` +
funnel timestamps.

### 5.4 Why CoreCLR `async` (177x) and `cancel-O0` (73x) lag (FACT: read kernels)

The Day-1 CLR backend has no fiber scheduler: concurrency is real OS threads.

- `async`: `asyncRunMethod` ([ClrLiveKernelsTier3.hs:1380-1409](../native-hs/clr-live-bench/ClrLiveKernelsTier3.hs#L1380))
  spawns a worker **OS thread per round** (`spawnTSSite` via reflection +
  `newobj Thread`, [ClrLiveKernelsTier3.hs:364-380](../native-hs/clr-live-bench/ClrLiveKernelsTier3.hs#L364)),
  synchronizes the ready/ack/done barriers with `Monitor.Enter/Wait/Pulse`
  MVar cells ([ClrLiveKernelsTier3.hs:625-672](../native-hs/clr-live-bench/ClrLiveKernelsTier3.hs#L625)),
  and delivers `throwTo` as a `PEX` boolean flag set under the `PEXL` lock
  ([ClrLiveKernelsTier3.hs:1395-1398](../native-hs/clr-live-bench/ClrLiveKernelsTier3.hs#L1395)).
  2000 thread spawns + joins + monitor transitions per run dominate: thread
  create/teardown alone is ~10–50 us, vs 375 ns native budget per round.
- `cancel-O0`: `CancelW` spins on a `volatile` stop flag
  ([ClrLiveKernelsTier3.hs:1477-1479](../native-hs/clr-live-bench/ClrLiveKernelsTier3.hs#L1477))
  with per-round OS-thread spawn/join (`cancelWMethod`/`cancelRunMethod`,
  [ClrLiveKernelsTier3.hs:1555-1564](../native-hs/clr-live-bench/ClrLiveKernelsTier3.hs#L1555));
  contention-free but still a thread lifetime per round plus `Sleep(0)`-class
  yields in the CAS-retry template ([ClrLiveKernelsTier3.hs:703](../native-hs/clr-live-bench/ClrLiveKernelsTier3.hs#L703)).
- `sync` on CLR is competitive by contrast because `excKernel` emulates the tower
  with an explicit `int[]` frame stack and plain CIL exception-free control flow
  ([ClrLiveKernelsTier3.hs:21-26](../native-hs/clr-live-bench/ClrLiveKernelsTier3.hs#L21)) —
  no threads, no SEH. Lesson (INFERENCE): CLR needs the same cooperative-fiber
  prescription as P4, not faster threads.

## 6. Ranked generic Wave 15+ proposals (strictly pattern-free)

All four apply to *every* `catch#`/`mask#`/`throwTo` shape, not to benchmark idioms.
No handler-name matching, no arity-of-benchmark special-casing, no Java `try/catch`.

### P1 — Fold the `MaskFrame` word into the catch frame (zero `Frame` objects already; kill the *slot traffic*)

**Observation (FACT):** frames are already heap-free (§3.1); the remaining cost is
stores. Every `bracket_` level writes: catch 1W+4R (or lazy 1W+5R) + mask 1W+Info
slot, then nulls them on pop — ~14 slot writes + 2 `reserve` checks per level.

**Design:** when codegen can prove a `mask#` region is *strictly nested inside* a
compiled/lazy `catch#` with no intervening guard that observes the mask
(statically nested `mask#` inside the guarded action — a syntactic property of the
JSTG tree, not a benchmark pattern), **skip the `MaskFrame` push** and set two tag
bits in the catch frame's already-reserved saved-mask word:

| Word bit | Meaning |
|---|---|
| 0–7 | saved mask (as today) |
| 8–15 | lazy freeCount (as today) |
| 16 | nested-mask active |
| 17 | nested-mask value |

`MaskFrame.finishInline`'s skip-top leg already implements "no push, verify top"
semantics ([MaskFrame.java:95-100](../jvm/rts/src/ghcjvm/rts/MaskFrame.java#L95));
the unwind legs read the tag bits from the catch frame instead of a `MaskFrame`
slot. Unwind code checks the catch word first (one bank load already on the path),
so the mask restore is free on unwind. The `specialTop` entry for the elided mask
is never recorded (only pushed specials record, [Fiber.java:299](../jvm/rts/src/ghcjvm/rts/Fiber.java#L299)),
which also shortens every above-catch scan.

**Fallback:** any unprovable nesting emits today's push — verdict-identical.
**Invariant impact:** mask state still lives in explicit-stack words at every safe
point (INV-STACK-002/003); restore-on-unwind preserved slot-for-slot
(INV-RTS-002). **Expected:** −2 slot writes + −1 `reserve` + −1 special entry per
nested mask ≈ −80–120 ns/level on `sync` (HYPOTHESIS).

### P2 — Lazy scan-slow leg + direct handler transfer for non-empty above-runs

**Gap (FACT, §4.2 item 3):** compiled catches unwind up to 64 refs of
`MaskFrame`/`ThunkUpdate`/default-unwind frames inline; lazy catches decline for
*any* non-empty above-run, paying dispatcher + one `Pap` materialization. Deep
towers of *mixed* handlers (lazy outer, compiled inner, or vice versa) therefore
still bounce.

**Design:** mirror `tryUnwindSyncRaiseScanSlow`
([CatchFrame.java:390-499](../jvm/rts/src/ghcjvm/rts/CatchFrame.java#L390)) for
`COMPILED_LAZY_HANDLER` geometry (5-slot stride instead of 4), with one extension:
on commit, instead of returning through `popCatch` into the dispatcher, the
generated `catch#` site jumps **directly to its own `b<handler>$direct` worker**
(Wave-14 codegen already reloads the handler locally and applies it directly on
the fast path) — the `popCatch` return point becomes a cold-only trampoline:

```mermaid
flowchart LR
    R["Abi.RAISE, above = N ≤ 64\nMaskFrame/Update/default only"] --> V["verify N-ref run\n(no mutation)"]
    V --> U["unwind each with exact\nMaskFrame/ThunkUpdate effects"]
    U --> P["pop 5-slot lazy catch\n+ packed word"]
    P --> H["jump b<handler>$direct\ncaptures = live locals"]
    H --> M["MaskFrame.finishInline\nsigned depth"]
```

Bounds are the existing ones (≤64 refs, exact `Info` identity per slot,
`STM_RETRY`/`STACK_OVERFLOW` decline, async/poll/fuel gates first). The direct
jump is bounded-depth by construction (the scan bound *is* the JvmDirect bound).

**Invariant impact:** every unwound frame runs its exact `unwind` effect
(`ThunkUpdate` blackhole settlement included — INV-RTS-004, INV-HEAP-002);
`deliveringAsync` re-check trips loud on mid-commit arming (existing pattern);
no Java frames carry Haskell state (INV-STACK-001..005). **Expected:** eliminates
the last per-occurrence dispatcher bounce + `Pap` on mixed towers; `sync` normal
path unchanged (already inline), raise path −300–800 ns per declined occurrence
(HYPOTHESIS, needs counter confirmation of decline frequency).

### P3 — Scalar synchronous-raise payload fast path + empty-inbox unmask fast path

**Gap (FACT, §3.4):** every `throwIO` allocates a `SomeException` existential
`Con` + an `HsException`, even for statically-known nullary payloads (`BenchExc`).
Every unmask boundary pays a volatile `pollFlags` read + switchpoint read even
when the fiber provably never had async thrown at it.

**Design (two independent halves, both generic):**

- *Payload:* when the thrown value's type is a single-constructor type whose
  fields fit the existing register lanes (a type-level property from the JSTG
  binder, not a value pattern), codegen emits the tag into the already-reserved
  raise word lane and skips the `SomeException` `Con`; `fromException`/`catch`
  handler entry compares the tag first and only reifies the existential on
  mismatch (cold outline). `HsException` keeps its shape for the generic path.
  Nullary payloads additionally reuse the static constructor CAF (zero alloc).
- *Unmask:* the `no-async-throw` switchpoint already proves "no enqueue ever"
  (W35G: every enqueue retires it first, [MaskFrame.java:101-107](../jvm/rts/src/ghcjvm/rts/MaskFrame.java#L101)).
  Fold the probe into the `finishInline` verdict order that already exists —
  no new speculation, just one fewer bank load on the clean path by testing the
  static first (hoisted to a method-local boolean where the JIT can see it).

**Invariant impact:** payload fast path changes representation only; handlers
observe identical values (INV-RTS-001/002 unaffected); the unmask boundary still
bounces on any armed delivery because the switchpoint retirement is the enqueue
path itself. **Expected:** −1–2 small-object allocs per `throwIO` (~30–60 ns +
GC pressure); unmask −5–10 ns per boundary (HYPOTHESIS).

### P4 — Same-capability cooperative `throwTo` + `-O0` unwind fast path (JVM + CLR)

**Gap (FACT):** `Scheduler.throwTo` ([Scheduler.java:4017](../jvm/rts/src/ghcjvm/rts/Scheduler.java#L4017))
takes the lock + owner-selection + `AsyncReq` allocation uniformly, even when
sender and target share a capability and the target is runnable — the overwhelmingly
common case for `async`-style barriers. On CLR the gap is structural: one OS thread
per round (§5.4).

**Design (JVM):**

- *Same-capability short-circuit:* when `sender.cap == target.cap`, target is not
  blocked in FFI, and no `deferredAsync` is pending, deliver by direct inbox CAS +
  prompt-flag set under the existing per-fiber lock only (no `RtsLock`, no
  capability wakeup — the owning capability polls the inbox at its next safe
  point, which the barrier `takeMVar` already is). Cross-capability keeps today's
  path bit-for-bit.
- *`-O0` unwind:* the -O0 profile disables `JvmDirect` inline budgets, so every
  `catch#`/`mask#` bounces through `Dispatcher.runInner`. Add a *bounded,
  shape-checked* inline path that does not depend on optimization level: push/pop
  of the fused frames is already allocation-free; the -O0 cost is the virtual
  dispatch per hop. A single `Code.defaultUnwind`-style direct call per frame
  (monomorphic, JIT-friendly) replaces the megamorphic `top.code.unwind` on runs
  that the scan verifies as default-only — same verdict, fewer vtable misses.

**Design (CLR):** introduce a cooperative fiber scheduler on the thread pool
(capability queues of explicit-stack fibers, `Monitor.Wait/Pulse` retained only
for genuinely blocking foreign waits), replacing per-round `Thread` spawn/join
in `asyncRunMethod`/`cancelRunMethod` with fiber create/enqueue/join. `PEX`-flag
delivery becomes inbox-CAS + safe-point poll. This mirrors the JVM architecture
(§3.1) instead of tuning thread lifetimes.

```mermaid
flowchart TD
    T["throwTo sender→target"] --> S{"same capability\n+ target runnable\n+ no deferred?"}
    S -->|"yes"| F["inbox CAS + prompt flag\n(no RtsLock, no wakeup)"]
    S -->|"no"| C["today's lock + AsyncReq +\nwakeup path (unchanged)"]
    F --> P["target observes at next\nbarrier safe point"]
```

**Invariant impact:** delivery still lands at the exact unmask/entry boundary
(INV-RTS-002: the prompt flag is polled wherever `hasPendingDelivery` is);
masking/interruptibility/blackhole behavior unchanged (INV-RTS-001..004);
CLR fibers keep Haskell state off the OS stack (INV-STACK-001..005 hold by
construction). **Expected:** `async` −1–1.5 us/round (lock + wakeup removal);
`cancel-O0` −timeout-watchdog + −bounce costs; CLR `async` from 177x toward
single digits once threads leave the per-round path (all HYPOTHESIS pending
implementation).

## 7. Invariant-verification matrix

| Proposal | STACK-001..005 | RTS-001 | RTS-002 | RTS-003 | RTS-004 |
|---|---|---|---|---|---|
| P1 mask fold | words stay on Fiber | n/a | restore slot-for-slot | n/a | n/a |
| P2 lazy scan-slow | no Java state at commits | exact unwind fns | boundary bounce kept | CAF untouched | blackhole exact |
| P3 scalar payload | lanes only, reify on mismatch | values identical | boundary probe kept | n/a | n/a |
| P4 coop throwTo | inbox+CAS, poll at safe point | delivery same point | exact boundary | n/a | strip batched exactly |

Verification for each: existing differential oracles (native GHC) + protected
expected results stay authoritative (INV-TEST-001); no threshold or golden is
weakened to pass (INV-TEST-003). Per-proposal falsifiers are listed in §5–§6;
any failed falsifier reverts the proposal, not the oracle.

## 8. Acceptance and next steps

1. Land WO-W29AU; re-run `exception-catch-unwind:{sync,async,cancel-O0}` on
   Temurin 25 + GraalVM 25 to fix the post-Wave-14 baseline (expected: `sync`
   allocation cliff gone, time gap roughly halved — HYPOTHESIS).
2. Add per-op funnel counters (catch-push/pop, mask-push/pop, unwind-scan length,
   inline-vs-dispatcher verdicts, `Pap` materializations) to confirm §5.2 splits
   before sizing P1–P3.
3. Implement in rank order P2 → P1 → P3 → P4(JVM) → P4(CLR); each behind the
   existing fail-closed decline shape, each with its §7 row green.
4. Target: `sync` sub-2.5x, `async` sub-2.5x, `cancel-O0` sub-2.5x on Temurin 25;
   CLR `async`/`cancel-O0` into single digits via fibers.

*Methods: read-only inspection of `wt-w29c` (`git diff`/`git log`/file reads; nothing
modified there); local probes confined to reads of `.build/jvm/*.jar` listings
(no rebuild, no JVM micro-benchmarks were needed — all numbers are work-order
measured or derived by division). Parallel sweep agents covered compiler lowering,
RTS paths, and Wave-14/CLR; load-bearing claims above were re-verified inline
against the cited file:line bodies.*
