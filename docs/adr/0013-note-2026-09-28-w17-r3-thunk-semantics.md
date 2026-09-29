<!-- SPDX-License-Identifier: Apache-2.0 -->
# ADR 0013 note (2026-09-28) — W1.7-R3 thunk semantics: W7-2/W7-3/LOW-1/LOW-2

- **Kind:** dated decision note supplementing accepted ADR 0013. Not a new
  ADR; it records the W1.7-R3 follow-up semantics decisions against ADR
  0013 §3 (memory-order table) and the Goal 0006 freeze.
- **Fix tip (2026-09-29):** the W1.7-R3-FIX verdict items
  R3-1/R3-2/R3-3/R3-4/R3-5/R3-6 are recorded inline below; R3-7 is a
  known litmus gap (§5). R3-8 Makefile wiring is the governor's batch
  commit.
- **Scope:** `jvm/rts/src/ghcjvm/rts/Thunk.java` (sole-owned) plus two
  disclosed minimal touches outside ownership (`ThunkUpdate.java` 1 site,
  extended once by R3-2 for `STACK_OVERFLOW`; `SelfCheck.java` 1
  expectation), each severable; see §6.
- **Checks:** `BlackholeRaiseShareCheck` (W7-3),
  `BlackholeApStackReentryCheck` (W7-2), `BlackholeLoopCheck` (LOW-1),
  `ThunkCancelCheck` (LOW-2, 12 cases incl. the R3-1 retention pair),
  `ThunkPublishOrderCheck` (m7, real race test since R3-3),
  `RevertSpillCheck` (m9), `BlackholeStackOverflowCheck` (R3-2, 8 cases),
  `BlackholeApStackRaceCheck` (R3-4, 11 cases).
  All failing-first; see the W1.7-R3 and W1.7-R3-FIX READY drafts for
  transcripts.

## 1. W7-3 — synchronous failure updates with a re-raise closure

**Decision.** Unwinding an UPDATE frame for a synchronous exception
publishes a re-raise closure (GHC `raiseExceptionHelper` installs
`stg_raise` on each updatee) instead of reverting the thunk to
`UNEVALUATED`. The body never re-runs; the owner and every woken waiter
re-raise the same `HsException`.

**Mechanism.** `Thunk.publishRaise` publishes `INDIRECTION` over a
`RaiseClosure` holding the exception; `enterIndirectee` raises it via
`Fiber.raise`. `ThunkUpdate.unwind` calls `publishRaise(f.raised)`.

**R3-2 exception: `STACK_OVERFLOW` reverts.** `Fiber.reserve` raises
`STACK_OVERFLOW` synchronously here, but GHC delivers stack overflow
asynchronously (`throwToSelf`, pinned `rts/Threads.c:579`) and freezes
each updatee as an AP_STACK; only true synchronous raises get
`stg_raise` (`rts/Schedule.c:3063-3081`). Routing our synchronous
overflow through `publishRaise` permanently poisoned every thunk under
evaluation (reviewer P2: re-force re-raised instead of yielding the
value). The fix tip reverts on `STACK_OVERFLOW` (base behavior: overflow
is caught, re-forcing with more stack re-runs the body).
**Target-defined** (R3F-6): revert/re-run vs GHC's freeze — the body
re-runs (count 2 vs GHC's single run), so `unsafePerformIO`/
`noDuplicate#` effects inside repeat, and a resumed ApStack is
discarded. Follow-up stays with the Dispatcher/Fiber owners (route
stack overflow through the async unwind). A
`ThunkUpdate`-local async freeze is unsound — frames above the
`<update>` are already sync-popped when `unwind` runs, so the frozen
chunk would resume without its continuation — and sound freezing needs
origin routing outside R3 ownership. `<<loop>>` is likewise synchronous
here but asynchronous in GHC (`resurrectThreads`,
`rts/Schedule.c:3341-3343`); there the observable result is the same
(LoopTwice `77` on both sides), so no behavior change. See §3.

**Non-changes.** Owner *death* (fault / uncaught Java exception) still
reverts via `Fiber.revertOwnedBlackholes` — there is no GHC analogue for
an RTS fault, and the MF-7 revert-and-wake choice stands. The two paths
are distinguished by the caller (sync unwind vs dead-fiber sweep), not by
`revertBlackhole` itself. A null raise keeps the old revert (degenerate;
no caller produces it today).

**Write policy.** Like `publish`, `publishRaise` is a blind store: among
concurrent updaters (a resumed async suspension that raises) the last
writer wins (Decision: blind-store policy retained). Duplicate
evaluation no longer sources concurrent ApStack updaters — R3-4 claims
on entry (Fact). GHC's racy updates have no stronger promise either.

## 2. W7-2 — entering a suspended stack pushes an update frame

**Decision.** Entering a thunk whose payload is an `ApStack` pushes an
UPDATE frame for the owning thunk before entering the suspended stack
(GHC `stg_AP_STACK` entry pushes an update frame). Completing the resumed
computation therefore updates the thunk with the value: a second force —
same fiber included — and forcing the inner thunk after the outer share
the value. Both updatees end up indirecting to their values.

**GHC blackholes AP_STACK on entry (R3-5 correction).** The R3 draft
claimed GHC "duplicates the work instead" — false. GHC eagerly
blackholes: `stg_AP_STACK` CASes the closure to WHITEHOLE (losers enter
the white hole and block), then release-publishes an EAGER_BLACKHOLE
owned by the entering TSO, and only then pushes the update frame
(pinned `rts/Apply.cmm:686-698`; *"It is imperative that we blackhole
lest we may duplicate computation which must not be duplicated"*; Note
`[AP_STACKs must be eagerly blackholed]`). Before R3-4, our entry did
the update push without the blackholing CAS (Fact; the claim CAS in
the next paragraph is the R3-4 change).

**R3-4 decision: claim on ApStack entry (rode the fix tip).** Entry now
CASes `INDIRECTION` to `BLACKHOLE` with owner before pushing the UPDATE
frame (GHC `Apply.cmm:686-698`-faithful, minus the WHITEHOLE
intermediate): losers park on the black hole instead of running the
frames, a resumed computation that re-enters its own thunk raises
`<<loop>>` (owner check) instead of faulting `ApStack entered twice`,
and the final `publish` regains a proper release edge
(`BLACKHOLE→INDIRECTION`), closing the re-publication gap (§5). Two
edge paths: a won CAS past a stale snapshot (ABA — a publish landed
between the state read and the CAS) restores the current payload and
retries; a failed UPDATE-frame reserve un-claims via `publish(ap)`,
leaving the intact suspension (the overflow still raises). A
`STACK_OVERFLOW` *during* the resumed run still reverts to
`UNEVALUATED` (R3-2), discarding the suspension — the body re-runs on
the next force (Target-defined, see §1). No `ApStack.java` touch was needed; the `entered` flag
stays as an unreachable backstop. Pinned by
`BlackholeApStackRaceCheck` (deterministic double entry, bounded
two-thread race, and the two claim edge paths, 11 cases).

## 3. LOW-1 — self black-hole entry raises `<<loop>>`

**Decision.** A fiber entering a black hole it owns raises
NonTermination (`HsException(USER, RtsExceptions.nonTermination())`)
instead of parking forever. Caught, the handler runs (compiled
`LoopSelf` prints 7 like native); uncaught, the fiber faults with the
raise pending and `TopHandler` reports exit 1. `<<loop>>` is raised
synchronously here; GHC resurrects the threads asynchronously
(`rts/Schedule.c:3341-3343`). The observable result matches (LoopTwice
`77` both sides), so the sync/async difference is recorded, not fixed.

**Mechanism.** `Thunk` records the claiming fiber (`owner`, set after a
won claim CAS, cleared before each publishing release store and before a
revert CAS — R3-6). `parkWaiter` raises when `owner == f` after the
under-lock state recheck confirms `BLACKHOLE`.

**Visibility.** A stale null owner only parks another fiber (the safe
default); a stale non-null owner can never equal the entering fiber
(`owner = f` is written only by `f` itself after its own won claim CAS,
so any other value differs from the reader). The owner always observes
its own claim on its carrier, and a fiber migrates carriers only via the
block → inbox → wake-apply → run-queue chain, every step of which holds
`RtsLock` (`Scheduler.block`, `Scheduler.postToOwner`,
`Scheduler.applyWake`, `Scheduler.ready`; `Scheduler.java:217-223`,
`263-279`, `318-343`, `133-157`; the class doc states the lock guards
inbox append, run-queue and wait-queue mutation). That chain hands off
the claim write and the publish/revert clears. Boundary: a future
lock-free carrier hand-off must re-establish this handoff (INV-RTS-004).
`tryClaimForTest` records no owner (test-only claim); self-detection
needs a real `enter`.

## 4. LOW-2 — cancel reports LOST while a wake is in flight

**Decision.** `Thunk.cancel` returns `LOST` when the fiber's wake is
posted but not yet applied (freeze §3.3: `REMOVED` means "unlinked; wait
did not complete"). Hand-planted harness pins (`blockedOn` without a
link, DO-6/TD-6) still report `REMOVED`; linked-waiter `REMOVED` is
unchanged.

**Mechanism (R3-1 stateless; the map is gone).** `cancel` detects a
posted-but-unapplied scheduler wake from fiber state itself: after a
failed unlink, `LOST` when `fiber.blockedOn == this &&
fiber.waitToken != null && (token == null || fiber.waitToken ==
token)`. A real park always sets `waitToken` and is only unlinked by a
wake or a won cancel; hand pins set no token, so they still reach the
`REMOVED` arm. The R3 `IdentityHashMap<Fiber, WaitEdge>` in `postWake`
is deleted: entries were dropped only on re-park, but a publish is
terminal, so no waiter ever re-parked — a long-lived shared thunk kept
every waiter fiber (and its stack's references) forever (reviewer P1:
50/50 retained; a later cancel of a finished fiber reported stale
LOST). No per-fiber record is retained now; no new root kind (still
`BLACK_HOLE` edges only). The scheduler-direct path completes
synchronously and needs no record, as before.

## 5. Ordering-table deltas (ADR 0013 §3)

| Location | Rule |
|---|---|
| `Thunk.owner` | Plain; set after won claim CAS, cleared before publishing release / before revert CAS (R3-6 — a late null after the CAS could erase a new claimer's owner). Safe default on staleness (§3). |
| `Thunk.cancel` LOST check | Stateless: plain reads of `fiber.blockedOn`/`waitToken` under `RtsLock`; no retained per-fiber record (R3-1; the `wakesInFlight` map is deleted) (§4). |
| `RaiseClosure` payload | Plain write under the publishing release store, same as a value payload; entered via acquire. |
| `publish` hot path | No test hook (R3-3: the `PublishGateForTest` volatile read is removed from production; m7 is killed by a real bounded race test, `ThunkPublishOrderCheck`). The remaining plants (`tryClaimForTest`, `plantPublishStateBeforePayload`) are separate methods, never on a production path. |
| ApStack re-publication | Writer side closed (Fact): R3-4 claims on entry, so the final `publish` is `BLACKHOLE→INDIRECTION` under the release store; the `INDIRECTION`-over-`INDIRECTION` plain store no longer occurs. Remaining reader-side gap (Fact): `enter`/`parkWaiter` read `payload` plainly after acquiring an INDIRECTION that a later claim + `publish(v)` overwrote — no HB edge to that writer; safe only for all-final payloads (review §R3F-4 scenario). Owner (Decision): the Thunk.java entry paths, follow-up to this note (pair the read release/acquire). Pre-R3-4 window, kept for the record: a plain payload store over `INDIRECTION` pairs with no acquire, safe only for final-field payloads. |
| `publishRaise` release store | Known litmus gap (R3-7): see below. |

No other row changes. `Fiber`/`Scheduler`/`AsyncUnwind` untouched.

**R3-7: `publishRaise` release order is pinned by construction, not by
test.** The `plainpub` mutant (`STATE.setRelease` → `STATE.set` in
`publishRaise`) survives `BlackholeRaiseShareCheck` and `LitmusCheck`.
No L1-style deterministic test can kill it: L1's correct path
(`LitmusCheck.java:59-86`) runs publish and observe on one thread, where
a plain and a release store have identical program order — they differ
only in cross-thread synchronization. A real-thread observation would
need hardware store-store reordering to different addresses, which
x86-TSO never exhibits. Window: between the plain `payload = new
RaiseClosure(ex)` store and the state store, a concurrent
acquire-reader could on paper observe `INDIRECTION` with a stale
payload; in practice the `RaiseClosure` is a final-field object and the
release store publishes it safely. Same standing as `publish`'s own
release (L1 pins its program order and demonstrates the window via
plant; the analogous mutant would equally survive). If a platform ever
exhibits store-store reordering observably, revisit with a real-thread
litmus.

## 6. Disclosed touches outside sole ownership

R3 solely owns `Thunk.java`. Two minimal touches were unavoidable and
are severable as a pair (dropping both restores revert-on-unwind with no
other change):

1. `ThunkUpdate.unwind`: call `publishRaise(f.raised)` instead of
   `revertBlackhole()` (null raise keeps revert). The sync-unwind call
   site lives in this file; no `Thunk.java`-local change can reach it,
   and changing `revertBlackhole` itself would corrupt the BH-1
   owner-death path and its pinned checks. R3-2 extends this same site:
   `STACK_OVERFLOW` keeps the old revert (GHC-faithful async shape is
   out of ownership; see §1). No new file touched.
2. `SelfCheck.java`: the `update: unwind reverts the black hole` case
   encoded the pre-W7-3 behavior; it now expects the re-raise closure
   (still `FAULT` uncaught). Same check count (e2e 194 holds). Untouched
   by the fix tip.

(R2 precedent: minimal touches to files on neither the owned nor the
read-only list, disclosed; W7-9.)
