<!-- SPDX-License-Identifier: Apache-2.0 -->
# ADR 0013 — Document INV-RTS-004 confinement and Goal 0006 thunk/CAF ordering

- **Status:** accepted (2026-09-18, by the operator)
- **Date:** 2026-09-18
- **Goal:** 0006
- **Refines:** INV-RTS-004 (`AGENTS.md`); `docs/architecture/RTS-SEMANTICS.md`
  §§5–8; ADR 0012 §7 (deferred thunks/PAPs/BH/indirections/CAFs);
  INV-STACK-002/003

Research basis (evidence, not authority):
`docs/research/GOAL-0006-GROUNDWORK-MEMORY-ORDERING-PLAN.md`. Two read-only
review rounds over the draft closed all CRITICAL/HIGH findings before this
file landed as proposed (`oracle/0006/evidence/2026-09-18-preactivation-review/`).
Operator accepted D1 on 2026-09-18; this commit records Status and freezes
litmus seeds/N.

## Context

Today every mutable RTS field is implicitly confined to the launcher thread
running `Dispatcher.run` (`Main.java`). No VarHandle/volatile/atomic appears
under `jvm/`. Goal 0006 introduces the first mutable closure state. INV-RTS-004
and RTS-SEMANTICS §8 require a documented ordering table and litmus tests.
INV-STACK-002/003 and RTS-SEMANTICS §5 require update/apply state on the
explicit Haskell stack, including an explicit UPDATE frame before interruptible
work.

## Decision

### 1. Confinement contract (baseline; no strengthening)

All mutable state of `Fiber`, `Linker`, `Loader` instances, and `Dispatcher` is
confined to the single thread executing `Dispatcher.run`. Access is plain.
Cross-thread use (Goals 0008/0009) requires re-derivation under INV-RTS-004 and
an ADR if an observable promise changes. `Info` and `Con` remain immutable and
safe-published by final-field freeze. The `Code` this-escape remains valid only
while publication precedes any other consumer thread and generated classes keep
no mutable state outside constructors (ADR 0012).

### 2. States

Thunk/BH machine uses only: `UNEVALUATED`, `BLACKHOLE(owner)`,
`INDIRECTION(value)` (architecture plan §7.2). There is no separate COMPLETED
state; successful evaluation publishes `INDIRECTION(value)`.

### 3. Memory-order table (RTS-SEMANTICS §8 columns)

| Location | Writers → readers | Allowed races | VarHandle mode | Happens-before | Litmus |
|---|---|---|---|---|---|
| Thunk claim UNEVALUATED→BLACKHOLE(owner) | entering fibers | concurrent claims | CAS (or getAndSet+verify) | winner is sole owner | L2 |
| Owner payload then state | owner → observers | observers may spin/wait | payload plain; state `setRelease` → INDIRECTION | acquire observe ⇒ full payload | L1 |
| Observer entry | any enter → — | — | `getAcquire(state)` | pairs with release | L1 |
| Indirection forward | owner / external update → enter paths | concurrent forwards | single-word getAndSet/CAS | monotone convergence | L6 optional |
| Selector-thunk shortening | first entrant → later selectors | concurrent first-enter | same as indirection forward | selected field visible after acquire | (share L6 / L1) |
| Waiter registration | contenders → owner drain | register vs complete | `setRelease` + acquire recheck (or WAITING CAS) | no lost wakeup | L3 |
| Owner drain / wake | owner → waiters | — | release-publish `INDIRECTION`; wake once | no double wake; no wake after cancel | L3 |
| Owner-death revert | harness/scheduler → next entrant | — | token-checked CAS → UNEVALUATED | no permanent BH | L4 |
| CAF cell | same as thunk; RTS registry | concurrent first-enter | same claim/publish | INV-RTS-003; one evaluation | L5 |
| CAF registry map / transition diagnostics buffer | RTS → tests/harness | bounded test readers | plain under confinement until 0008 | registry mutations confined | L5 plant (b) for `<clinit>` |
| PAP payload | constructor → enter/apply | none after publish | final fields | safe publication | (structural) |
| UPDATE frame on Fiber | enter/update codegen → unwinder / 0008 | — | plain frame slots under confinement | frame published before interruptible work | stack/extent tests |
| APPLY frame on Fiber | apply codegen → enter | — | plain under confinement | oversat args on explicit stack | apply unit tests |
| Fiber fields (w,r,stacks,next,fuel,…) | carrier → same fiber | none cross-thread at 0006 | plain; §1 | single-carrier | — |

The `Weak-LIVE` memory-order row lives in ADR 0019 §5, which is its authority (F-B pointer).

### 4. Explicit stack obligation (non-optional)

- UPDATE and APPLY are frame kinds on `Fiber`'s explicit stack (ADR 0012 Why;
  RTS-SEMANTICS §3/§5; goal escalation on Java-frame hiding).
- Claiming/evaluating a thunk that may suspend or wait installs an UPDATE frame
  before interruptible work.
- Goal 0006 may use a deterministic wait abstraction instead of a full
  scheduler; that abstraction still must not store unique update ownership only
  in Java locals.

### 5. Litmus harness

Hand-rolled deterministic harness in-repo (Java + unittest driver). No jcstress
without a separate ADR. Each litmus ships with a failing plant.

| ID | Scenario | Forbidden |
|---|---|---|
| L1 | release-publish update | completed/indirect observed with stale payload |
| L2 | single-owner CAS | evaluation count ≠ 1 |
| L3 | waiter vs owner completion | lost wakeup / permanent block |
| L4 | owner-death revert | permanent BH |
| L5 | CAF single eval + no `<clinit>` | double eval; `<clinit>`-backed CAF passes audit |
| L6 | indirection / selector convergence (optional at first land) | torn intermediate |

**Frozen at acceptance (this commit).** Master seed `0x00060013`. Each litmus
uses `seed = master XOR (id << 16)` and runs **N = 1 000** deterministic
harness iterations (or interleavings). Forbidden outcomes must be observed
**zero** times in those N runs. L6 remains optional at first land; when added
it uses the same master seed rule with id 6. Plants for L1–L5 ship with the
harness and must be seen failing under freeze §4 controls.

### 6. Explicit non-decisions

- Java monitor wait/notify is not Haskell BH semantics.
- Java interruption is not owner-death or async delivery (INV-RTS-001).
- Strengthening Fiber fields to volatile at 0006 is rejected.
- jcstress adoption deferred.

## Consequences

- Mutable thunk/CAF types may land under Goal 0006 subject to the freeze and
  this table; casual mode changes still need a new ADR under INV-RTS-004.
- ADR 0012 §7 remains true until implementation; a follow-up may refine §7 when
  UPDATE/APPLY frames ship.
- `docs/testing/GOAL-0006-FREEZE.md` pins this ADR as memory-order authority.

## Rejected alternatives

- Import the research document wholesale.
- Adopt jcstress now.
- Leave ordering undocumented until Goal 0009.
- A COMPLETED state distinct from INDIRECTION.
- Activation with this ADR still proposed while landing mutable closure state.

## Amendment (2026-11-13): sealed 32–40B flat-capture Thunk, multiplexed stateOrPayload, and SP_SINGLE_CAPABILITY fast blackholing (W14-1)

### A1. Motivation and result

Wave 11 JFR allocation profiling (`aarch64-darwin-3`,
`word-bitops-wrapper`) showed `ghcjvm/rts/Thunk` alone allocating
**4.90 GB (53.6% of total heap)** because every `Thunk` carried 14
instance fields (**64 bytes/object**) even when capturing 0 or 1
variable. W14-1 removes the synchronization and waiter bookkeeping from
the object (single-word multiplexed slot plus a lazily allocated
`ContendedBlackhole`) and splits the captured environment into sealed
flat-capture subclasses. Asserted budgets
(`Wave14SlimThunkCheck`, upper bounds holding under both compact and
default headers): base/`of0`/`R1`/`N`-object/CAF ≤ 40 B (measured 32 B),
`R2`/`W1` ≤ 48 B (measured 40 B), `W1R1` ≤ 56 B (measured 40–48 B),
general shape ≤ 160 B total. The JFR-hot 0/1-capture shapes halve from
64 B to 32 B.

### A2. Hierarchy and the two kept compatibilities

`public sealed class Thunk implements Blocker permits
Thunk.R1, Thunk.R2, Thunk.W1, Thunk.W1R1, Thunk.N`. The base class is
the 0-capture shape (dynamic thunk or CAF cell); the subclasses hold
exactly their shape's environment inline (`R1{r0}`, `R2{r0,r1}`,
`W1{w0}`, `W1R1{w0,r0}`, `N` = general lanes marker). The `of*`
factories return subclass instances with zero array allocation; `of`
with a non-flat environment returns `N`.

Two compatibilities deliberately kept, at measurable cost:

1. **`public final boolean caf` stays a field** (no `Caf` subclass).
   Four readers outside this wave's paths read `t.caf` directly
   (`StackDecodeItbl` static-gate, `HeapClosureThunkSizeCheck`,
   `RtsTier2AndDefectsCheck`, `NativeLazyListTakeExecutionCheck`), and
   the frozen litmus files never touch it, so neither a field removal
   (red build) nor a reader migration (outside owned paths) was
   available. Cost math (compact headers, 8 B): base
   8+4+4+1 = 17 → 24 B without env, i.e. the `caf` bit fits the 32 B
   base and the 32 B `R1` for free; `R2`/`W1` spill 24 B → 40 B.
   A `Caf extends Thunk` + `isCaf()` migration (16 B base, 24 B
   `R2`/`W1`) is flagged as follow-up for the owning waves; `isCaf()`
   already exists as a forward-compatible accessor.
2. **`new Thunk(info, words, refs)` and `setEnv*` keep working on the
   base array lanes.** The frozen compiler backend still emits
   `new Thunk(info)` plus `setEnv*` for recursive lets (non-recursive
   small lets already use the `of*` factories), and constructors cannot
   return subclass instances — so the base cannot shed its lanes until
   W14-2 rewires Codegen to factories or direct subclass
   instantiation. Cost: recursive/general shapes re-allocate small
   arrays instead of the old inline lanes (fewer total bytes than the
   64 B baseline, one more object on that cold path), and the
   subclasses inherit 8 B of dead lanes (`R2`/`W1`/`W1R1` at 40 B
   instead of 24–32 B). Factory-made flat thunks reject shape-changing
   `setEnv*` with `ISE` (same-shape overwrite still works; the
   post-claim refusal is unchanged).

### A3. Multiplexed single-word machine and ordering table

The `int state` + `Object payload` + `Fiber owner` + `waiters` +
`hasWaiters` + `linking` fields are replaced by one
`VarHandle`-managed `Object stateOrPayload`. Disjoint runtime types:

| Slot content | Decoded state | `payload()` | `blackholeOwner()` |
|---|---|---|---|
| `UNEVAL_SENTINEL` (private) | `UNEVALUATED` | `null` | `null` |
| `Fiber f` | `BLACKHOLE`, owner `f`, no waiters | `null` | `f` |
| `ContendedBlackhole` | `BLACKHOLE` (contended / test marker / displaced suspension) | `null` | `owner` (nullable) |
| any other non-null reference | `INDIRECTION` | the reference (`BoxedPayload` unwrapped) | `null` |
| `null` (torn plant only; never stored by production) | `INDIRECTION` | `null` | `null` |

Ordering (replaces §3 rows for Thunk claim/publish/observer):

| Operation | Mode | Happens-before | Litmus |
|---|---|---|---|
| Claim `UNEVALUATED → BLACKHOLE(f)` | fast path: plain read + `setRelease` (gated, §A4); else `compareAndSet` | winner is sole owner | L2 |
| Owner publish (value, raise, suspension) | single `setRelease` under `RtsLock` (drain, store, clear, wake) | one acquire observes state and payload atomically — strictly stronger than the old two-word pair (no tear possible) | L1, Rc4, ThunkPayload |
| Observer entry | single `getAcquire` | synchronizes with the publishing release | L1 |
| Waiter link/park/publish/revert | all under `RtsLock`; tolerant link + recheck | no lost wakeup (waiter list survives until the publisher drains it) | L3 |
| Owner-death revert | witness `compareAndSet` under `RtsLock` | no permanent BH; R3-6 structural (no separate owner write to mis-order) | L4 |
| Suspension re-claim `INDIRECTION(ap) → BLACKHOLE` | `compareAndSet` (always, even on carrier) + ABA recheck | loser retries into park-or-share, never a torn object | R3-4, D-180 |

Collision values (a raw `Fiber` or `null` published as a Haskell value
in synthetic unit tests) are wrapped in a private `BoxedPayload` and
round-trip through `payload()`/`enter`; real closures never collide and
are stored raw. Environment visibility (`words()`/`refs()`/counts on
flat shapes) is gated on the slot: `INDIRECTION` reports empty lanes,
matching the cleared base lanes — no flag byte needed.

Deviations from the W14-1 sketch, with reasons:

- **Uniform clearing on every publish, including `ApStack`.** The
  sketch retained the environment across suspensions, but no path ever
  reads it afterwards (a suspension resumes from its own frames; an
  owner-death revert over a suspension restores `INDIRECTION`, never
  re-runs the body), while the retained lanes would report stale live
  environments and hold memory longer. Uniform clearing matches the
  long-proven behavior and keeps `INDIRECTION ⟺ cleared` exact.
- **Publish/revert/link-section all take `RtsLock`.** An optimistic
  lock-free publish can orphan a concurrently linked waiter (the store
  discards the carrier the linker just attached to). Holding the lock
  across drain-store-clear-wake closes the race structurally; the one
  uncontended lock per thunk lifetime is noise next to the allocation
  win, and the 2 M-trial payload litmus still runs in ~0.25 s.

### A4. SP_SINGLE_CAPABILITY fast blackholing and the carrier guard

The fast path (`plain read == UNEVAL_SENTINEL` → `setRelease(f)`) is
taken only when `f.scheduler != null &&
RtsSwitchPoints.isSingleCarrierFast()`. Mapping to the sketch's
formula (`f.capability != null && isSingleCapability()`): `Fiber` has
no `capability` field, so the mounted-capability signal is
`f.scheduler != null` (owning scheduler, null for every standalone
litmus/raw-test fiber). The thread-identity half of
`isSingleCarrierFast` deliberately strengthens the sketch: a mounted
but off-carrier entry also falls back to CAS, closing the
fast-store-vs-raw-CAS race the plain capability check leaves open.
`Scheduler` (constructor, `bindCarrier`), `BoundThread`, and
`MallocOps` already invalidate the speculation before a second
capability or foreign entry (verified, no edits needed); standalone
litmus/raw-test fibers always take the CAS path, keeping L2 multi-
thread claim CAS 100% atomic exactly where raw threads contend.

### A5. Litmus plant migration (L1/Rc4)

With state and payload atomically one word, the old two-word tear
(state release, then payload plain store) is structurally inexpressible
for the real publish. The plants simulate it with the only remaining
two-step shape: plain-store `null` (decodes as
`INDIRECTION`-with-null-payload), spin ~0.25 µs, plain-store the value.
The spin restores the old release-store tear scale — back-to-back plain
stores retire ~1 ns apart, far narrower than the matched observer's
read pair, and an un-spun plant tore ~never. Plant contract preserved
(two weak steps, matched observer, single plant write in Rc4); harness
sensitivity preserved (L1 plant 1000/1000, Rc4 plant 16/400 with the
correct arm at 0/400 and FN-bound 8.1e-08). The global-lock control
still masks to ~0 (mutual exclusion, not an ordering proof).

### A6. Deferred (explicitly not in W14-1)

- Rewire Codegen `new Thunk` + `setEnv*` (recursive lets) to factories
  or direct `new Thunk$R1/...` (W14-2): then the base sheds its array
  lanes toward 24 B (with `caf`).
- Migrate the four `.caf` readers to `isCaf()` plus a `Caf` subclass:
  then `R2`/`W1` reach 24 B and the base 16 B.
- `Loader` needs `|| name.startsWith("ghcjvm/rts/Thunk$")` if and only
  if generated code starts naming subclass constructors directly; no
  change now (guest constant pools still name only `ghcjvm/rts/Thunk`).
- `Fiber.java`, `Capability.java`, `Dispatcher.java`, the compiler
  `Codegen.java`, and the frozen litmus files are untouched.

### A7. Verification (this amendment)

`LitmusCheck` L1–L5 (0 forbidden, all plants red as required),
`ThunkPayloadLitmusCheck` (0 torn / 2 M), `Rc4RealThreadLitmus all
400` (plant red, correct 0, controls as specified), `RtsIfaceCheck`,
`SchedCheck`, `AsyncCheck`, `rts-weak-check` legs (`WeakCheck`,
`WeakAccessorsCheck`, `WeakSnapshotTakerCheck`), `r3-checks` legs,
async/STM legs, thunk unit legs (`FlatThunkPerfCheck`,
`RtsTier2AndDefectsCheck`, `HeapClosureThunkSizeCheck`,
`UnpackThunkPapCheck`, `HeapClosureCaptureCheck`), plus the new
`Wave14SlimThunkCheck` (budgets, waiter wakeup, L4 revert, ApStack
re-claim + D-180 restore, uniform clearing, collision round-trips).

## Amendment (2026-11-13): W14-4 single-slot 24 B Thunk (`slot0` + `Env`)

W14-1 §A6 deferred shedding the base array lanes until Codegen is
rewired to factories. W14-4 does it without the rewire: the two base
fields (`long[] words; Object[] refs`, 8 B) are replaced by one
inherited `protected Object slot0` with three disjoint contents —
`null` (zero-capture), a thin reference (the `R1` shape and
`setEnvRef1` knot payloads), or a private `Env(long[], Object[])` (the
general shape). `R1` adds no fields, `R2`/`W1R1` reuse `slot0` for
their first ref, `W1` keeps only its word, `N` adds nothing.

### B1. Byte math (`-XX:+UseCompactObjectHeaders`: 8 B header, 8 B rows)

Base: 8 (hdr) + 4 (`info`) + 4 (`stateOrPayload`) + 4 (`slot0`) + 1
(`caf`) = 21 B → **24 B**. The old second array lane pushed the same
sum to 25 B → 32 B. Asserted by `Wave14SlimThunkCheck` (now run with
`-XX:+UseCompactObjectHeaders`): base/CAF/`R1`/`N` ≤ 24 B, `R2`/`W1`/
`W1R1` ≤ 32 B, general shape (object + `Env` + arrays) ≤ 112 B total —
a 50%–62.5% reduction from the 64 B baseline. `public final boolean
caf` stays (the §A2 readers are still outside owned paths), and the
`Caf`-subclass follow-up from §A6 stays open.

### B2. Why the knot environment survives L4 revert

The pre-evaluation knot environment (`new Thunk(info)` + `setEnv*`,
the shape the backend still emits for recursive lets) lives in
`slot0`, outside the multiplexed `stateOrPayload` slot. The claim
installs the owner in `stateOrPayload` while `loadEnv` copies the slot
into the fiber registers at claim time; an owner-death revert restores
`UNEVALUATED` without touching `slot0`, so the next claimant
re-evaluates with the knot intact. Only a final non-revert `publish`
clears the slot (`clearEnv`), preserving the §A3 uniform-clearing
rule. The `knotTyingLeg` pins thin/general loads plus revert
preservation; the §A7 legs (waiter wakeup, revert, ApStack re-claim +
D-180, clearing, collisions) are unchanged.

## Amendment (2026-11-13): P1 — unconditional CAS claim, no SP-gated fast blackholing

§A4's `SP_SINGLE_CAPABILITY` fast blackholing is removed.
`claimUnevaluated` now unconditionally CASes the multiplexed
`stateOrPayload` slot from `UNEVAL_SENTINEL` to the claimant; the
`f.scheduler != null && RtsSwitchPoints.isSingleCarrierFast()` plain-read
plus `setRelease` branch is gone.

### C1. Why the SwitchPoint guard cannot protect a non-atomic claim

A `SwitchPoint` invalidation brings every JVM thread to a global
safepoint *before* a second capability or foreign entry can run — but it
cannot retract a fast branch the carrier already took. Once the carrier
passes the `isSingleCarrierFast()` gate, its plain read plus
release-store is in flight and non-atomic: a concurrent contender's CAS
can win between the carrier's read and store, and the carrier's store
then lands second, claiming the same thunk twice. Consequences are
exactly the L2/L5 forbiddens — double evaluation, waiters linked to a
displaced owner (lost wakeups), and two publishers (overwritten
results). The ordering table's claim row (§3, §A3) reverts to
unconditional `compareAndSet`; the single-word CAS on `stateOrPayload`
is retained for L2/L5 precisely because atomicity must hold *across*
the invalidation, and one CAS per thunk lifetime is its cheapest
sufficient form. No production path loses measurable throughput: the
claim runs once per thunk, while publish/observer/entry keep their
single-release/acquire shapes.

### C2. Stress cover

`Wave14SlimThunkCheck.carrierInvalidationRaceLeg` races, per round, one
scheduled single-capability carrier fiber (`scheduler != null`, carrier
thread registered via `registerSingleCarrier`) against standalone
contender fibers on a shared fresh `Thunk`, with
`invalidateSingleCapability()` fired mid-flight on the same starting
gate. Every round asserts exact single-evaluation (one `CONTINUE`
winner), zero lost wakeups (every parked waiter woken: synchronous
`blockedOn == null` for standalone waiters, queued `MessageBlackHoleWake`
drained from cap-0's inbox for a parked carrier), and zero overwritten
results (final `INDIRECTION` payload identical to the winner's value).
