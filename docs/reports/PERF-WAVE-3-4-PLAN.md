# Perf Wave 3 and Wave 4: bottleneck analysis and engineering plan

_Drafted 2026-11-10 against master `176df06d7` (post-Wave-2 snapshot `000ccf3c7`).
Inputs: `docs/reports/PERF-DASHBOARD.md`, `docs/reports/NOFIB-BASELINE.md`,
`lode/PERFORMANCE-AND-ALGORITHMIC-ANALYSIS.md` (JFR profile of 2026-11-05),
`jvm/compiler/src/ghcjvm/compiler/Codegen.java`, and the RTS core
(`Fiber`, `Dispatcher`, `Thunk`, `Pap`, `Con`, `Apply`, `Info`, `Scheduler`,
`ByteArray`, `MallocOps`)._

Status of every speedup figure below: **hypothesis** (INV-TEST-002). Each is
derived from code reading plus the one existing JFR decomposition; none is a
measurement. Wave 3 item W3-0 is the measurement that confirms or retracts
them before any optimisation lands (AGENTS.md "Performance work" loop).

## 1. Where we are

| Metric | Pre-Wave-1 | Post-Wave-2 | Gain |
| --- | --- | --- | --- |
| Warm-jit geomean (33 cells) | 67.9x | 56.8x | 1.20x |
| Cold-e2e geomean | 40.1x | 26.8x | 1.50x |
| nofib geomean (101 ok) | 12.7x | not re-run | n/a |

Three facts about the post-Wave-2 snapshot shape the plan:

1. **Four cells regressed in absolute JVM time** between the two snapshots:
   `bignum-arith-show:arith` (3.58 → 6.23 ms), `integer-divmod` (136 → 314 ms),
   `collatz` (27.5 → 86.6 ms), `word-bitops:direct` (791 → 1346 ms). The
   native side also moved 2–3x on several cells (`word-bitops:direct` native
   18 → 56 ms, `collatz` 3.1 → 6.9 ms), so the campaign conditions differed.
   Both must be separated before Wave 3 claims anything (W3-0).
2. **The spread is bimodal.** Core evaluation cells sit at 12–55x. Integer,
   exceptions, threads and STM sit at 87–1201x. The second group is dominated
   by a few mechanisms (compiled `ghc-bignum`, the global `RtsLock`, inbox
   latency), not by the evaluation ABI.
3. **nofib at 12.7x is 4x better than the micro-suite** because nofib programs
   are allocation and case heavy rather than call heavy; the micro-suite
   isolates the dispatcher transfer tax that nofib amortises.

## 2. Bottleneck model (what the code does per operation)

Each item names the mechanism, the code, and what native GHC does instead.

### B1. Transfer tax on every non-tail known call

`Codegen.call` (Codegen.java:3660) emits per call: `Fiber.reserve`, one
`pushW`/`pushR` per saved local, `pushInfo`, `writeArgs` (an
`aload f; getfield w; ldc; lload; lastore` sequence per argument), `putfield
next`, `ireturn CONTINUE`. The dispatcher fast loop (Dispatcher.java, the
`ALLOW_USER_FFI && !f.checking` arm) then reads five fiber fields plus
`ArrayDeque.isEmpty`, calls `Code.run` (megamorphic across modules), hits a
`tableswitch`, and calls `b<label>`. The callee prologue reads each parameter
back (`takeR` is a virtual call that also nulls the register). The return
path repeats the bounce: `writeResults`, `RETURN`, `unwindThunkUpdates`,
`run`, `tableswitch`, return block pops the frame. Two full bounces and two
register-bank round trips per call. GHC: one `jmp`, one stack store, one
`jmp` back.

Cells: `tak` 47x, `fib` 22x, `nqueens` 25x, `tail-sum` 25x, `carry-overflow`
43x, and every nofib program. The 2026-11-05 JFR profile attributed 19.2% of
leaf CPU to `Dispatcher.runInner` and 23% to frame push/pop before Wave 1.

### B2. Evaluated-scrutinee re-entry (no pointer tagging)

`bindAndDispatch` → `enterThenCase` (Codegen.java:4540) runs for every `alg`
or `poly` case whose scrutinee is a reference and was not just returned by a
call: it spills every live local to the explicit stack, pushes a return
frame, stores the scrutinee in `r[0]`, and returns `ENTER`. The dispatcher
sees `instanceof Con`, does `unwindThunkUpdates`, re-dispatches into the
return block, which pops everything back and only then compares tags. For
strict data (`rb-tree-map`'s `T !Color !Tree ...`, `nqueens` lists, `json`
AST, `Data.Map`) nearly every scrutinee is already a `Con`, so the whole
round trip is wasted. Nested patterns (`balance B (T R (T R a ..) ..)`) pay
it once per level. GHC avoids this with pointer tags: an evaluated closure
is never entered.

### B3. Join points and case continuations bounce through the dispatcher

`materialize` (Codegen.java:4880) turns a multi-alternative case continuation
into a `JOIN` block reached by `transfer(... CONTINUE)`, and `letInline`
gives every `let-no-escape` join point its own block method. Recursive join
points go through `backedge` → `continueOrYield`. ADR 0012 §3 allows a JVM
`goto` only when source and target are in the same block method, which the
emitter never exploits for joins. Every such transfer is a full register
write, dispatcher iteration, `run`, switch, prologue read.

### B4. Thunk protocol cost

Allocation: `new Thunk(info)` (10 fields, ~56 bytes) plus `setEnv` with one
or two fresh arrays (`fillLocalThunkEnvs`, Codegen.java:2680). Entry
(`Thunk.enter`): acquire read, CAS claim (`ldaxr/stlxr` loop plus barrier on
arm64), `owner = f`, `reserve`, two pushes, env copy into registers.
Completion (`publish`): two release stores, owner clear, env release,
volatile `hasWaiters` read. GHC without eager blackholing: a plain store of
the update frame, a plain indirection write. The JVM protocol is required
by INV-RTS-004 in the multi-capability case and is correct, but it is paid
even when the scheduler runs one capability and no other carrier can ever
observe the thunk.

### B5. Allocation shapes

Specialised `Con` shapes (WT-1C) removed the array per constructor. Thunks
still carry `long[]`/`Object[]` payload arrays (two or three objects per
thunk). `I#`/`C#`/`W#` results allocate a `Con.W1` each (48.7% of bytes in
the 2026-11-05 profile). PAP saturation through `Pap.applyWord/applyRef`
allocates a `Saturated` record and copies arrays whenever
`canFastSaturate` fails.

### B6. Unknown application is one argument at a time

`genericApply` (Codegen.java:3480) pushes an `ApplyFrame` for every argument
after the first (`reserve`, `pushR`, `pushInfo` each), applies the first
through `Apply.applyRef`, which then inspects seven fiber fields
(`canFastSaturate`), walks the stack (`canSaturateFromStack`), and pops the
frames it just pushed (`enterFromStack`). GHC's `stg_ap_pp`/`stg_ap_ppp`
entry points saturate an arity-2/3 function in one jump. Cells:
`higher-order-pap:fusion` 51x, `:opaque-pap` 40x; dictionary-heavy nofib.

### B7. ByteArray monitor on every access

WT-1A restored `synchronized (pin)` on every plain lane read/write, length,
copy and compare (`c91dd1e1a`) to close sub-word RMW tears, in-flight write
loss across `pin()`, and shrink-vs-write races. An uncontended monitor
enter/exit is a CAS pair per byte access. Cells: `bytearray-compare-copy`
33–54x, `bytestring-builder-binary` 53x, `addr-scan-copy` 32x, `json` (text
and bytestring), and `bignum` (BigNat limbs live in `ByteArray#`).

### B8. Integer is compiled Haskell `ghc-bignum`

The boot closure compiles `ghc-bignum`'s native Haskell backend to JVM
bytecode: every limb operation is a `ByteArray#` primop behind B7, driven by
B1-B4 control flow. Native GHC uses GMP. Cells: `bignum-arith-show:arith`
1201x, `:show` 183x, `integer-divmod` 151x, `tail-sum:integer-tail` 42x;
nofib `rsa` 37x, `pidigits` 19x, `bernouilli`, `digits-of-e*`, `integer`,
`primetest`, `exact-reals`, `cryptarithm1` 32x.

### B9. Concurrency: one global lock and deferred inbox drains

`MVar.put/take/read` take `RtsLock.LOCK` (10 sites), as do `postToOwner`,
`applyWake`, `fork` (`allocIdLocked`, registry, enqueue), and thread census.
`Capability.drainInbox` runs every 1024 dispatcher ticks or at YIELD/BLOCK,
so a `throwTo` or wake posted to a running target waits up to 1024 blocks.
`new Fiber` allocates `long[256]` + `Object[256]` registers, two 64-slot
banks, an `ArrayDeque`, an `AtomicLong`, and a `ThreadId` under the lock.
Cells: `thread-enumerate` 530x, `exception-catch-unwind:async` 227x,
`:cancel-O0` 285x, `:sync` 56x (`bracket_` = catch + mask frames + two MVar
ops per level), `stm-contended-bank` 87x, `atomic-primops-cas` 43x.

### B10. FFI residual

Wave 2 pre-resolves `DowncallPlan`s and errno is already captured through
`Linker.Option.captureCallState("errno")` (MallocOps.java:470). The residual
per call is `NativeOpLease` acquire/release, `invokeForeignPlan` argument
marshalling for non-1L/2L shapes, `Addr` boxing for pointer arguments, and
the dispatcher bounce around the `foreign` op. Cells: `unsafe-downcall` 89x,
`foreignptr-finalize` 82x, `safe-downcall` 19x, `callback` 19x.

### B11. JIT compilability of generated block methods

HotSpot refuses to C2-compile any method above 8000 bytecodes
(`DontCompileHugeMethods`, default on). `ClassLimits.RUN_SHARD_BLOCKS = 250`
keeps the `runRange$k` dispatchers under that limit (OPT-01), but block
methods themselves are only bounded by the 64 KiB class-file limit:
`LET_SPILL_THRESHOLD = 150` explicitly accepts "~25 KiB per block method"
(Codegen.java:2130). Any `b<label>` over 8000 bytes runs interpreted
forever. `scripts/ghc_testsuite_hc_wrapper.py:620` already passes
`-XX:-DontCompileHugeMethods` for the testsuite; the benchmark launcher and
`Reexec` allowlist do not.

### B12. Cold path

Cold-e2e cells run 2–12 s on the JVM against 0.03–0.7 s native; the fixed
startup (JVM boot, ~6500 jar entries, link JSON parse, `Info` table
construction for every block, reachability linking) is 1–2 s and the rest is
interpreter/C1 time before C2 kicks in. Temurin 25 ships the JDK 24/25 AOT
cache (JEP 483 class loading and linking, JEP 515 method profiles) which is
not used. `StartupTimings` phases already exist for the split.

## 3. Wave 3: codegen and RTS slices inside the current ABI and ADRs

Ranked by expected geomean gain per unit of work. No item changes a
semantic contract; each cites the invariants it must preserve and the
focused check that discriminates it. Every codegen item needs its
`native-hs/plan-model` mirror to keep the WT-6 parity gate green; that
roughly doubles the codegen items' cost and is budgeted below.

### W3-0. Instrument, bisect, re-baseline (gate for everything else)

- Re-run the 33 paired cells once with natives and JVM interleaved in the
  same session, GraalVM alongside Temurin (AGENTS.md: both flavours).
- Bisect the four absolute regressions (`bignum:arith`, `integer-divmod`,
  `collatz`, `word-bitops:direct`) over the Wave 1/2 merge commits
  (`841238807`, `19483eb37`, `aa32173b1`, `c91dd1e1a`, `000ccf3c7`). Prime
  suspects: the restored `synchronized (pin)` (B7) for the two Integer cells;
  the intra-method `LetRec` loop shuffle or `continueOrYield` placement for
  `collatz`/`word-bitops`.
- JFR execution plus allocation profile on six representative cells
  (`tak`, `rb-tree-map`, `thunk-sieve`, `higher-order-pap:fusion`,
  `bytearray-compare-copy:eq`, `exception-catch-unwind:sync`) and two nofib
  programs (`k-nucleotide` 35x, `cryptarithm1` 32x). Record the leaf split
  for `Dispatcher.runInner`, `Fiber.push*/pop*`, `Thunk.enter/publish`,
  `Apply.*`, `ByteArray.*`, and the generated `b<label>` methods.
- Count generated block methods above 8000 bytes in every benchmark jar
  (classfile API script) and run each cell once with
  `-XX:-DontCompileHugeMethods` to size B11.
- Add per-fiber default-off counters: transfers, non-tail calls, ENTER of
  already-evaluated values, join transfers, thunk claims, PAP applications
  by arity, MVar lock acquisitions. Print at exit behind a system property.

Deliverable: a measured split per family that the items below are scored
against. Expected: no speedup; it may retract items W3-2 or W3-4.

### W3-1. Evaluated-scrutinee fast path (B2)

Mechanism, codegen only: in `bindAndDispatch`, before `enterThenCase`, emit
`aload scrut; instanceof Con; ifne tagDispatch` (and for `poly` cases
`instanceof Thunk; ifeq inlineDefault`). On the fast edge fall straight into
the existing tag dispatch in the same method with every local intact. The
slow edge is the unchanged `enterThenCase` (frame push, `ENTER`). For a
scrutinee that is a `Pap` or other WHNF non-`Con` in an `alg` case with only
a DEFAULT alternative, the existing DEFAULT-only rule applies unchanged.

Invariants: no safe point is crossed on the fast edge, so INV-STACK-003 holds
trivially; the slow edge is byte-identical to today, so INV-STACK-001/002/004
are untouched. Fewer dispatcher iterations means fewer async poll sites, but
GHC also never polls when it does not enter, and every loop still ticks fuel
(INV-RTS-001/002 unchanged). Reachability is unaffected (INV-HEAP-002).

Check: a focused `CodegenCaseCheck` counting `ENTER` returns on an
already-evaluated strict tree (expect zero), plus the existing
`CaseAlternativeAdmissionCheck` goldens re-pinned for the new prologue bytes.

Expected (hypothesis): `rb-tree-map` 1.4–1.8x, `nqueens` 1.3–1.6x, `json`
1.3–1.5x, `thunk-sieve` 1.1–1.3x, nofib spectral/real 1.2–1.5x, `tak`/`fib`
~1.0x (unboxed workers).

### W3-2. Intra-method join points and case continuations (B3)

Mechanism, codegen only, exercising the `goto` permission ADR 0012 §3 already
grants: when a `let-no-escape` group or a `materialize`d continuation is
reached only from the current block method and the method stays under the
B11 budget, emit the join body inline at a label and lower every jump to a
parallel-assignment shuffle plus `goto` (the `selfTailCall` shuffle reused).
Recursive join points become fuel-polled loops exactly like `selfTailCall`:
at zero fuel write the join's live set to registers, set `f.next` to the
join block, return `YIELD`. The join block method is still emitted as the
yield/bounce target and for callers in other methods, so the ABI is
unchanged.

Invariants: a `goto` crosses no safe point; the fuel poll at every backedge
keeps INV-STACK-004/005 and the scheduling contract (ADR 0012 §5). The yield
path writes the full live set to registers before returning (INV-STACK-003).

Check: `DirectCallAndLoopPerfCheck` gains a join-loop case counting
dispatcher iterations (expect the loop body to run with zero transfers per
iteration), plus a fuel-exhaustion yield resume test for a recursive join.

Expected: broad 1.1–1.4x; `nqueens`, `json`, nofib `spectral` 1.2–1.4x.

### W3-3. Multi-arity unknown application (B6)

Mechanism, RTS plus codegen: add `Apply.applyRR/RW/WR/WW/RRR/...` (the
`stg_ap_pp`, `stg_ap_ppp`, `stg_ap_pv` family) for 2–3 lane arguments. Fast
path: `target instanceof Pap p && p.arityLeft == n` installs captured plus
new arguments and continues; `arityLeft > n` builds the larger PAP in one
allocation (no `Saturated`, no intermediate PAP); `arityLeft < n` or a
`Thunk` target falls back to today's frame protocol. `genericApply` selects
the entry point by lane signature when all arguments fit, else keeps the
frame path. Also add `Pap.ofUndersat(fun, arityLeft, words, refs, reps)` so
`undersatPap` never clones.

Invariants: the fast path is a straight-line replacement for "push frames,
then pop them"; it crosses no safe point. Oversaturation still pushes
`ApplyFrame`s for the surplus (INV-STACK-002). Thunk targets still `ENTER`
behind an apply frame (INV-STACK-004).

Check: `PapCheck` arity matrix (0..3 captured × 1..3 applied × lanes) against
today's results byte-for-byte; allocation count zero on exact saturation.

Expected: `higher-order-pap:fusion` 1.5–2.5x, `:opaque-pap` 1.5–2x,
dictionary-heavy nofib (`anna`, `infer`, `prolog`) 1.05–1.2x.

### W3-4. Flat small-shape thunks (B4, B5)

Mechanism, RTS plus codegen: `Thunk.R1`, `Thunk.R2`, `Thunk.W1`, `Thunk.W1R1`
subclasses with final-free fields instead of payload arrays, chosen by
`Con.shape`-style rule at the allocation site; `beginEvaluation` installs
registers through a virtual `installEnv(Fiber)`. `publish` clears the fields
(INV-HEAP-002 release of the captured environment is preserved). Snapshot
and GC-trace accessors (`refs()`, `words()`) materialise arrays on demand
only in observation paths. Rec groups (`setEnv` after construction) keep the
array shape.

Invariants: no ordering change to the state/payload VarHandle protocol
(INV-RTS-004); the environment fields are written before the thunk escapes,
and on claim they are read by the owner only.

Check: `RtsTier1PerfCheck` allocation count per thunk shape; existing
black-hole, revert, and ApStack tests unchanged; `WeakTrace` snapshot
geometry tests extended to the flat shapes.

Expected: `thunk-sieve` 1.1–1.3x, lazy nofib 1.05–1.2x, allocated bytes
−15–25% on lazy code.

### W3-5. JIT and GC environment (B11, plus heap configuration)

Mechanism: (a) refuse or spill any generated block method above a 7900-byte
bytecode budget (`ClassLimits.requireMethodCode` exists; recalibrate
`LET_SPILL_THRESHOLD` and the case-chain emitters against it), and add
`-XX:-DontCompileHugeMethods` to the `Reexec` allowlist as belt and braces;
(b) measure `-XX:+UseParallelGC` and a larger young generation
(`-Xmn`, the GHC `-A` analogue) against G1 on the allocation-heavy cells,
and `-XX:TieredStopAtLevel`/`-XX:+AlwaysPreTouch` on cold cells; adopt the
winner in `Reexec` defaults. INV-HEAP-001: still the host JVM's collector.

Expected: 1.1–1.5x on programs with huge functions (`json-parse-render`,
nofib `real`) if the W3-0 count is non-zero, otherwise ~1.0x; GC choice
1.05–1.3x on allocation-heavy cells.

### W3-6. Exception, MVar and throwTo latency without touching the lock protocol (B9)

Mechanism: (a) drain the owner inbox on every `BLOCK` and `YIELD` already
happens; additionally let `postToOwner` set a per-capability `inboxPending`
flag that the dispatcher fast loop checks instead of the `tick & 1023`
throttle, so a `throwTo`/wake to a running target is applied at the next
block boundary; (b) `catch#` and `raise#` path: `Dispatcher` RAISE arm
unwinds default frames without the virtual `Code.unwind` call when
`topInfo().code` is a known runtime frame; avoid the `HsException`
re-allocation per re-raise; (c) `fork`: allocate the register banks lazily
at the module-declared maximum (link-time `max(wordArgs, refArgs)`) instead
of 256 each, and pre-size `Fiber` for `forkIO` children (64 banks already).

Invariants: delivery still happens only at a dispatcher safe point with the
mask consulted (INV-RTS-001/002); the lock discipline of `MVar`,
`postToOwner` and `applyWake` is unchanged.

Expected: `exception:sync` 1.3–2x, `:async` and `:cancel-O0` 2–5x if the
inbox-latency hypothesis is confirmed by W3-0, `thread-enumerate` 1.5–3x
from fiber slimming (its 530x needs its own profile; a census lock storm is
the other suspect).

### W3-7. FFI residual (B10)

Mechanism: for `unsafe` static calls with word/pointer arguments and a word
result, bypass `NativeOpLease` when the plan is marked lease-free at
resolution (no callbacks possible, no safe-point interaction), and extend
the unboxed `1L/2L` overloads to pointer arguments carried as raw addresses
(`Addr` unboxing at the call site when the argument is a known `Addr#`
literal or `plusAddr#` result). `safe` calls keep the lease.

Invariants: INV-FFI-001/002 unchanged (standard FFM, roots and lifetimes
registered as today); INV-FFI-003 untouched.

Expected: `unsafe-downcall` 1.5–2.5x, `foreignptr-finalize` 1.3–2x,
`safe-downcall` ~1.1x.

### Wave 3 expected outcome

If every item lands at the middle of its range: warm geomean 56.8x → 38–45x
(1.25–1.5x), cold geomean 26.8x → 22–25x (cold tracks warm minus startup).
nofib geomean 12.7x → 9–10x. The two cells above 500x and the Integer family
are not addressed by Wave 3.

## 4. Wave 4: structural items that need an ADR or amendment

Ranked by expected gain; each is a separate accepted-ADR slice.

### W4-1. Direct-call accelerator with materialised continuations (B1)

Target: ADR 0012 §3 "No direct JVM call from one block to another" lifted
for one shape, meeting the §6.2 obligations (plan §6.2: bounded host depth;
no unique liveness only in Java frames at a bounce; update/catch/mask frames
already explicit; no stack inspection inside an unmaterialised region;
deterministic bounce at poll, suspension, FFI, trace and exceptional
boundaries).

Mechanism: for a known, saturated, non-tail call to a same-module `FUNCTION`
block, the caller still pushes its return frame exactly as today (so the
explicit stack is always complete and §6.2 item 7 holds by construction),
then, when `f.directDepth < CAP` (256, the protected input), decrements the
depth, writes arguments, and `invokevirtual b<callee>` directly. On return,
if the status is `RETURN` and `f.topInfo()` is the caller's own return frame
`Info`, the caller pops the frame in-line and continues into the return
block body (emitted as a method-local label as well as a block); any other
status (`CONTINUE` to a foreign block, `ENTER` of a thunk, `YIELD`, `BLOCK`,
`RAISE`, `FAULT`) is returned upward unchanged, and the dispatcher resumes
from the explicit stack. `f.directDepth` resets at every dispatcher
iteration. Fuel 64 per direct region bounds the chain (ADR 0012 protected
input). `StackOverflowError` is unreachable by the depth cap (INV-STACK-005);
no Java frame ever holds unique Haskell state because the frame was pushed
before the call (INV-STACK-003); stack inspection (`cloneStack#`, profiling,
`StackDecode*`) only ever sees the explicit stack, which is complete
(INV-STACK-002); async delivery still happens only in the dispatcher, which
every bounce reaches (INV-RTS-001/002).

Cost model: saves two dispatcher iterations, two `run` dispatches and two
switches per call; still pays frame push/pop and register traffic. A later
refinement passes arguments as JVM method parameters for the direct edge
only (registers still written on the bounce path), which also removes the
`takeR` virtual calls.

Checks: deep recursion under `-Xss256k` (depth 10^6) passes; a `YIELD`
inside a direct region resumes correctly; `cloneStack#` inside a direct
region shows every frame; the ADR 0012 Goal 0022 obligation tests extended.

Expected: `tak` 2–3x, `fib` 1.5–2.5x, `nqueens` 1.3–1.8x, `tail-sum`/`carry-
overflow` 1.3–1.6x, nofib 1.2–1.5x.

### W4-2. ghc-bignum through a JVM-native BigNat backend (B8)

Target: boot-library build profile change plus RTS ops; INV-COMP-003 names
the new bignum profile. Two options: (a) build `ghc-bignum` with its `ffi`
backend and provide the `ghc_bignum_*`/`integer_*` C-ABI functions as RTS
Java ops over `java.math.BigInteger` or a `long[]` limb implementation with
`Math.multiplyHigh`/`unsignedMultiplyHigh` intrinsics; `BigNat#` stays a
`ByteArray#` so no representation change leaks (`foreign import ccall
unsafe` rows, not INV-FFI-003 material). (b) Worker substitution via the
existing `WorkerBridge`/plan mechanism for the hottest `GHC.Num.BigNat`
workers only. Option (a) is the complete fix; (b) is a Wave-3-sized probe
that validates the gain on `bignum:arith` first.

Checks: ghc-bignum's own testsuite (`numeric/should_run` already in the
stock campaign), `T22671` sentinel, differential against native on the four
Integer cells and the eight Integer-heavy nofib programs.

Expected: `bignum:arith` 1201x → 10–30x, `:show` 183x → 10–20x,
`integer-divmod` 151x → 10–20x, `tail-sum:integer-tail` 42x → 10–15x; nofib
`rsa`, `pidigits`, `bernouilli`, `digits-of-e*`, `integer`, `primetest`,
`exact-reals`, `cryptarithm1` 2–5x.

### W4-3. ByteArray monitor elision under ADR 0022 (B7)

Target: ADR 0022 amendment. The restored monitor closes three races: disjoint
sub-word RMW tears, in-flight write loss across `pin()`, shrink-vs-write.
Mechanism: (a) sub-word lanes read and write through `VarHandle` plain
accesses on the `long[]`/`MemorySegment` at byte granularity (no
read-modify-write of a wider word), which removes the tear without a lock;
(b) make the heap-to-native transition (`pin()`, `byteArrayContents#` on an
unpinned array) monotone with an epoch: readers do one plain read of a
`mode` field and only take the monitor when `mode != HEAP`; the transition
publishes under the monitor after a `VarHandle.fullFence`, and a writer that
observed `HEAP` before the fence is ordered by the JMM happens-before of the
monitor the transitioner holds while copying; (c) `shrink` becomes a
monitor-only slow path that bumps the epoch. Litmus tests for all three
races are the acceptance.

Expected: `bytearray-compare-copy` 1.5–3x, `bytestring-builder-binary`
1.3–2x, `addr-scan-copy` 1.2–1.5x, `json` 1.1–1.3x, `bignum:show`
(decimal rendering) 1.3–2x on top of W4-2.

### W4-4. Single-capability relaxed thunk protocol (B4)

Target: ADR 0013 amendment under INV-RTS-004 with litmus tests. When
`Scheduler.caps.size() == 1` and no foreign carrier can enter thunks (GC
trace and `WeakTrace` run only at stopped-world safe points), `Thunk.enter`
claims with a plain store and `publish` uses a plain payload store followed
by one release store of the state (still needed for the GC/observation
paths that acquire). Multi-capability keeps the CAS. The owner field is kept
so `<<loop>>` detection is unchanged.

Expected: `thunk-sieve` and lazy nofib 1.1–1.3x.

### W4-5. Cold start: AOT cache, lazy link tables, uncompressed jar (B12)

Mechanism: generate a JDK 25 AOT cache at package time (`-XX:AOTCacheOutput`
training run on the program's own smoke input, shipped next to the jar;
`Reexec` adds `-XX:AOTCache=` when present; JEP 483 covers class loading and
linking, JEP 515 method profiles); store generated classes uncompressed
(`jar -0`); build `Info` tables per shard on first use instead of in the
module constructor; trim the dependency closure (Bouncy Castle is in every
jar for MD5 fingerprints; `java.security.MessageDigest` suffices). Measured
through `StartupTimings` phases. INV-COMP-006 is untouched; the cache is a
JVM artefact, not Python.

Expected: cold geomean 26.8x → 12–16x together with Wave 3/4 warm gains;
startup fixed cost 1–2 s → 0.4–0.7 s.

### W4-6. Concurrency primitives off the global lock (B9)

Target: ADR 0013-style ordering ADR for `MVar`/`TVar`. Mechanism: per-object
monitors for `MVar` fast paths (uncontended take/put with no waiters), the
scheduler's run queue and registry under a per-capability lock, `ThreadId`
and id allocation lock-free (`AtomicInteger`), and a `thread-enumerate`
census that snapshots under one lock acquisition. `postToOwner` keeps the
inbox lock.

Expected: `thread-enumerate` 530x → 50–150x, `stm-contended-bank` 87x →
30–50x, `atomic-primops-cas` 43x → 20–30x, `exception:async/cancel` a
further 1.5–2x after W3-6.

### Wave 3 plus Wave 4 expected outcome

Warm geomean 56.8x → 20–28x (log10 1.75 → 1.30–1.45); cold 26.8x → 12–16x;
nofib 12.7x → 6–8x. The two largest single contributors are W4-2 (removes
the >100x tail) and W4-1 (lifts every call-heavy cell).

## 5. Ranked backlog (both waves)

| Rank | Item | Wave | Gate | Families moved | Expected gain (hypothesis) |
| --- | --- | --- | --- | --- | --- |
| 0 | W3-0 instrument, bisect, re-baseline | 3 | none | all | measurement only |
| 1 | W4-2 bignum backend | 4 | ADR/profile | Integer (4 cells, 8 nofib) | 10–100x on those cells |
| 2 | W3-1 evaluated-scrutinee fast path | 3 | none | strict data, nofib | 1.2–1.8x |
| 3 | W4-1 direct-call accelerator | 4 | ADR 0012 §3 | calls, nofib | 1.3–3x |
| 4 | W3-2 intra-method joins | 3 | none | broad | 1.1–1.4x |
| 5 | W4-3 ByteArray monitor elision | 4 | ADR 0022 | memory, bignum show, json | 1.3–3x |
| 6 | W3-3 multi-arity apply | 3 | none | higher-order, dictionaries | 1.5–2.5x / 1.1x |
| 7 | W3-6 inbox latency, unwind, fiber slimming | 3 | none | exceptions, threads | 1.3–5x |
| 8 | W4-6 concurrency off global lock | 4 | ADR | threads, STM, CAS | 2–5x |
| 9 | W4-5 cold start | 4 | none | cold column | 1.5–2x cold |
| 10 | W3-5 JIT and GC environment | 3 | none | large functions, allocation | 1.0–1.5x |
| 11 | W3-4 flat thunk shapes | 3 | none | lazy code | 1.1–1.3x |
| 12 | W3-7 FFI residual | 3 | none | FFI | 1.3–2.5x |
| 13 | W4-4 single-cap thunk protocol | 4 | ADR 0013 | lazy code | 1.1–1.3x |

Sequencing: W3-0 first and alone. W3-1 and W3-2 share the `bindAndDispatch`
and `materialize` emitters and must be one author. W3-3 and W3-4 are RTS
plus codegen and can run in parallel worktrees with disjoint paths
(`Apply`/`Pap` versus `Thunk`). W3-5/6/7 are RTS-only and parallelisable.
W4-2 option (b) probe can start during Wave 3. W4-1 should start only after
W3-1/W3-2 land, since both change the shape of return blocks the accelerator
re-enters.

## 6. Measurement protocol and acceptance

- One campaign per integrated batch: `scripts/run_native_vs_jvm_bench.py`
  with natives and JVM interleaved, Temurin and GraalVM, `--forks 3 --warmup
  2 --iterations 5`, then `scripts/run_nofib.py --speed fast --forks 2`.
  Snapshot into `perf-history.json`; the dashboard renders the trend.
- Each item ships with its discriminating counter from W3-0 (for example,
  "ENTER of evaluated value" must drop to zero for W3-1) and a before/after
  JFR split; an item whose hypothesis fails the second measurement is
  retracted in this file, not silently dropped.
- Protected oracles, goldens, timeouts and thresholds are never edited by
  the slice they evaluate (INV-TEST-001/003). Deterministic emission is
  re-pinned where bytes change; byte identity with the previous emitter is
  not a requirement.
- Every codegen change lands with its `native-hs/plan-model` mirror and the
  WT-6 parity gate green, or records the exact divergence in `CURRENT.md`.

## 7. Risks and open questions

- The four absolute regressions may reflect host load rather than code; the
  interleaved re-run decides. If they are real and trace to the restored
  ByteArray monitor, W4-3 moves up to rank 2.
- W4-1 is the only item that touches ADR 0012's stack contract; its proof
  obligations are known and testable but the slice is the largest.
- W4-2 option (a) changes the boot profile for every program; option (b)
  (worker substitution) validates the gain cheaply but covers only the
  workers it names.
- GraalVM may invert the JIT-sensitive items (W3-5, B11); both flavours are
  reported per AGENTS.md.
- `thread-enumerate` at 530x has no profile yet; the plan assigns it to
  W3-6/W4-6 on the lock and fiber-size hypotheses only.
