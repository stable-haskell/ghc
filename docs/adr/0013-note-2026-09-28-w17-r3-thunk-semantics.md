<!-- SPDX-License-Identifier: Apache-2.0 -->
# ADR 0013 note (2026-09-28) — W1.7-R3 thunk semantics: W7-2/W7-3/LOW-1/LOW-2

- **Kind:** dated decision note supplementing accepted ADR 0013. Not a new
  ADR; it records the W1.7-R3 follow-up semantics decisions against ADR
  0013 §3 (memory-order table) and the Goal 0006 freeze.
- **Scope:** `jvm/rts/src/ghcjvm/rts/Thunk.java` (sole-owned) plus two
  disclosed minimal touches outside ownership (`ThunkUpdate.java` 1 site,
  `SelfCheck.java` 1 expectation), each severable; see §6.
- **Checks:** `BlackholeRaiseShareCheck` (W7-3),
  `BlackholeApStackReentryCheck` (W7-2), `BlackholeLoopCheck` (LOW-1),
  `ThunkCancelCheck` (LOW-2), `ThunkPublishOrderCheck` (m7),
  `RevertSpillCheck` (m9). All failing-first; see the W1.7-R3 READY draft
  for transcripts.

## 1. W7-3 — synchronous failure updates with a re-raise closure

**Decision.** Unwinding an UPDATE frame for a synchronous exception
publishes a re-raise closure (GHC `raiseExceptionHelper` installs
`stg_raise` on each updatee) instead of reverting the thunk to
`UNEVALUATED`. The body never re-runs; the owner and every woken waiter
re-raise the same `HsException`.

**Mechanism.** `Thunk.publishRaise` publishes `INDIRECTION` over a
`RaiseClosure` holding the exception; `enterIndirectee` raises it via
`Fiber.raise`. `ThunkUpdate.unwind` calls `publishRaise(f.raised)`.

**Non-changes.** Owner *death* (fault / uncaught Java exception) still
reverts via `Fiber.revertOwnedBlackholes` — there is no GHC analogue for
an RTS fault, and the MF-7 revert-and-wake choice stands. The two paths
are distinguished by the caller (sync unwind vs dead-fiber sweep), not by
`revertBlackhole` itself. A null raise keeps the old revert (degenerate;
no caller produces it today).

**Write policy.** Like `publish`, `publishRaise` is a blind store: among
concurrent updaters (duplicate evaluation, a resumed async suspension
that raises) the last writer wins. This matches the existing update race
policy; GHC's racy updates have no stronger promise either.

## 2. W7-2 — entering a suspended stack pushes an update frame

**Decision.** Entering a thunk whose payload is an `ApStack` pushes an
UPDATE frame for the owning thunk before entering the suspended stack
(GHC `stg_AP_STACK` entry pushes an update frame). Completing the resumed
computation therefore updates the thunk with the value: a second force —
same fiber included — and forcing the inner thunk after the outer share
the value. Both updatees end up indirecting to their values.

**Residual (follow-up, needs `ApStack.java` ownership).** Concurrent
double entry (two fibers forcing one packaged thunk before either
completes) still faults `ApStack entered twice` on the `entered` flag,
and a resumed computation that re-enters its own suspended thunk faults
the same way (unchanged from base — no regression). GHC duplicates the
work instead. Lifting the flag needs the `ApStack` owner to allow
re-entry; out of R3 scope.

## 3. LOW-1 — self black-hole entry raises `<<loop>>`

**Decision.** A fiber entering a black hole it owns raises
NonTermination (`HsException(USER, RtsExceptions.nonTermination())`)
instead of parking forever. Caught, the handler runs (compiled
`LoopSelf` prints 7 like native); uncaught, the fiber faults with the
raise pending and `TopHandler` reports exit 1.

**Mechanism.** `Thunk` records the claiming fiber (`owner`, set after a
won claim CAS, cleared before each publishing release store and after a
won revert CAS). `parkWaiter` raises when `owner == f` after the
under-lock state recheck confirms `BLACKHOLE`.

**Visibility.** A stale null owner only parks another fiber (the safe
default); the owner always observes its own claim on its carrier, and
every carrier switch goes through `RtsLock`, which hands off the
publish/revert clears. A stale non-null owner equal to the entering
fiber would need a missed own-publish, impossible under that handoff.
`tryClaimForTest` records no owner (test-only claim); self-detection
needs a real `enter`.

## 4. LOW-2 — cancel reports LOST while a wake is in flight

**Decision.** `Thunk.cancel` returns `LOST` when the fiber's wake is
posted but not yet applied (freeze §3.3: `REMOVED` means "unlinked; wait
did not complete"). Hand-planted harness pins (`blockedOn` without a
link, DO-6/TD-6) still report `REMOVED`; linked-waiter `REMOVED` is
unchanged.

**Mechanism.** `postWake` records scheduler-path wakes in a lazily
allocated `IdentityHashMap<Fiber, WaitEdge>` under `RtsLock`; `cancel`
returns `LOST` on an entry match (a null token matches any in-flight
wake for the fiber); `link` drops the fiber's record on re-park (a fiber
parks only from `RUNNING`, so any earlier wake was consumed). The
scheduler-direct path completes synchronously and needs no record.
Records die with their thunk and are cleared on re-park; no new root
kind (still `BLACK_HOLE` edges only).

## 5. Ordering-table deltas (ADR 0013 §3)

| Location | Rule |
|---|---|
| `Thunk.owner` | Plain; set after won claim CAS, cleared before publishing release / after won revert CAS. Safe default on staleness (§3). |
| `Thunk.wakesInFlight` | Guarded by `RtsLock`; record in `postWake`, read in `cancel`, clear in `link` (§4). |
| `RaiseClosure` payload | Plain write under the publishing release store, same as a value payload; entered via acquire. |
| `PublishGateForTest` | Test-only. One volatile read per `publish` when disarmed; armed only by `ThunkPublishOrderCheck`. M7 litmus plant in the ADR 0013 §5 style (the lost-wakeup window is too narrow for stress). |

No other row changes. `Fiber`/`Scheduler`/`AsyncUnwind` untouched.

## 6. Disclosed touches outside sole ownership

R3 solely owns `Thunk.java`. Two minimal touches were unavoidable and
are severable as a pair (dropping both restores revert-on-unwind with no
other change):

1. `ThunkUpdate.unwind`: call `publishRaise(f.raised)` instead of
   `revertBlackhole()` (null raise keeps revert). The sync-unwind call
   site lives in this file; no `Thunk.java`-local change can reach it,
   and changing `revertBlackhole` itself would corrupt the BH-1
   owner-death path and its pinned checks.
2. `SelfCheck.java`: the `update: unwind reverts the black hole` case
   encoded the pre-W7-3 behavior; it now expects the re-raise closure
   (still `FAULT` uncaught). Same check count (e2e 194 holds).

(R2 precedent: minimal touches to files on neither the owned nor the
read-only list, disclosed; W7-9.)
