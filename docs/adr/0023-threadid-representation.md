# ADR 0023: ThreadId# representation and fork-family contract

Status: accepted (coordinator decision, Goal 0024).
Date: 2026-10-14.
Evidence: `/tmp/ka9-threadid/evidence.md` (pinned `stable-haskell/ghc @
2c2ebfa8`, 9 files `cmp`-verified; sparse clone at `/tmp/ka9-threadid/ghc`).

## Context

Nine concurrency names are blocked Tier-1 on the missing `ThreadId#`
runtime representation (`fork#`, `forkOn#`, `myThreadId#`, `labelThread#`,
`threadStatus#`, `threadLabel#`, `listThreads#`, `isCurrentThreadBound#`,
`killThread#`). Pinned source: `ThreadId#` IS the TSO pointer;
`myThreadId#` is inline codegen (`StgToCmm/Prim.hs:283-284`); Eq is pointer
equality, Ord is pointer-eq then numeric id (`rts/Threads.c:153-177`).

## Decision

1. **Holder O1 (direct):** `public final ThreadId { final Fiber fiber; final
   long id; }`, travelling as a ref-lane `Object` (carrier precedents:
   `Addr`, `StableTable.StablePtr`). Eq is holder/fiber identity; Ord is
   numeric id. Lifecycle owner is the holder (strong fiber ref; host GC
   keeps the fiber alive — matches native, where `ThreadId#` is a heap TSO
   reference). O2 (id+table) needs a retention/removal policy with no native
   analogue; O3 (bare `Fiber`) leaks a runtime-private object into generated
   code (INV-HEAP-005 direction). Rejected.
2. **Id width:** `long` field, values from `Scheduler.nextId` (int domain
   from 1, no wrap). Pinned `StgThreadID` is 64-bit; the widened int domain
   is documented here, not silently assumed.
3. **Memo:** one nullable `ThreadId` field on `Fiber`, allocated on first
   `myThreadId#`/fork return; the fast path stays a field load (no RTS call
   after memo), matching pinned inline codegen.
4. **Label L1 (alias):** one nullable field on `Fiber` holding the caller's
   `ByteArray#` carrier by reference (no copy — pinned aliases); unset is
   null; get returns `(0,0)`/`(1,label)`; set is a release-store. Observable
   post-label mutation of the array is native-faithful, not a defect.
5. **Affinity vs binding (CORRECTED 2026-10-14, pinned review):** two
   distinct booleans on `Fiber`. `capabilityLocked` (default false;
   `forkOn#` sets true) mirrors pinned `TSO_LOCKED` (Schedule.c:2663-2681)
   and feeds the `threadStatus#` locked column (PrimOps.cmm:1143-1150).
   `osBound` (default false; NO local API sets it yet) mirrors pinned
   `tso->bound != NULL` (`isThreadBound`, Threads.c:527-533;
   `createThread` initializes NULL, forkOn never sets it) and feeds
   `isCurrentThreadBound#`. A `forkOn#` child reports locked-affine but
   NOT OS-bound. `cpu` is `cpu % enabled_capabilities` snapshotted at
   `forkOn#`.
6. **Status mapping (pinned numbers fixed):** `DONE ? (fault ? 17 : 16) :
   map(blockedOn/state)`; cap = `capId`; locked = capabilityLocked flag (never osBound). Local wait-kind
   mapping is fixed per kind (NioRead→3, NioWrite→4, Timer→5 Delay,
   ThrowToBlocker→12, MVar take→1, MVar read→14, BlackHole→2, STM→6, FFI
   block→10/11 by interruptibility; no local kind maps to 7/13 — DoProc and
   Migrating have no JVM analogue and are never produced). Reads are relaxed
   (pinned status is explicitly racy).
7. **`listThreads#`:** live-filtered snapshot of `Scheduler.registry` under
   `RtsLock`, excluding DONE/faulted fibers, into `HsArray`. Satisfies the
   primop doc's "may or may not be present" deterministically.
8. **fork# child-init (pinned `createThread` + `stg_forkzh` checklist):**
   fresh stack + `Stop.frame(0,0)`; RUNNING; empty async queue;
   `blockedOn`/`waitToken` null; **mask inherits parent's
   `BLOCKEX|INTERRUPTIBLE` bits** (never fresh); errno 0; capabilityLocked false + osBound false (plain
   `fork#`); cap from parent cap; label null; id `nextId++` + registry add
   under `RtsLock`; entry via `next` (apply sequence); enqueue at run-queue
   end; deferred switch (`yieldToScheduler`, no forced dispatch). `forkOn#`
   adds: capabilityLocked set (osBound stays false) + `cpu % nCaps` + enqueue local (single-cap:
   always local, documented). No async-queue inheritance.
9. **Scope:** `killThread#` is EXCLUDED from the fork-family writer slice —
   it needs the coordinator-owned AsyncUnwind seam (`stg_killThreadzh`).

## Consequences

- Writer slice `fork-family` (8 names, excluding `killThread#`) is unblocked:
  new RTS carrier + ops files only, against the four `Fiber` fields added
  here. `Scheduler.java` needs no changes (entry/mask via post-construction
  field sets from the same package). (SUPERSEDED by Corrections 2026-10-14
  H2: the frozen `forkConfigured` allocator configures before publish.)
- Fiber gains four fields (`threadId`, `label`, `capabilityLocked`, `osBound`); no behavior change
  until the fork slice lands.
- Test collateral: the fork slice's family Check (per-op units + child-init
  checklist probes + status/label/list determinism) plus a coordinator entry
  differential; the fields have no standalone behavior to test before then.

## Alternatives considered

O2/O3 holders (rejected above); copying label arrays (rejected: contradicts
pinned aliasing); enumerating DONE fibers in `listThreads#` (rejected:
nondeterministic, untestable — SUPERSEDED, see Corrections 2026-10-14 M1).

## Corrections 2026-10-14 (Root ThreadId contract review `229ec7e4`)

Binding review: `/tmp/ROOT-THREADID-CONTRACT-REVIEW.md` (9813B, sha256
`229ec7e4…f0348e3c`), preserved verbatim at `oracle/0024/`
(discriminators UNRUN). H1 affinity split accepted as corrected; the
seam below lands H2/H3/H4. Conventions: `D-STARTUP-BIND` is recorded
target-defined behavior (startup binding gap).

- **H1-startup (open part):** the "correctly false everywhere" claim for
  `osBound` is WITHDRAWN. Fork children (plain and forkOn#) are always
  unbound; the startup root's binding is explicit per construction path
  (`Scheduler.newRoot` takes `osBound`). No bound-task machinery exists
  yet, so current startup passes false — a RECORDED deviation from a
  native threaded main, which IS bound (RtsMain:74-77, RtsAPI:563-564,
  Schedule:2696-2705), not a universal claim.
- **H2 (landed):** "Scheduler.java needs no changes" is SUPERSEDED. The
  frozen `Scheduler.forkConfigured(parent, entry, action, cap,
  capabilityLocked)` validates (owner, mask 0/1/2, entry non-null with
  refArgs exactly 1, action non-null, cap in range) and configures
  (entry, `r[0]` apply state, inherited mask, affinity, owner, canonical
  handle) BEFORE publication, then publishes (guarded id, memo,
  registry, run-queue end, `spawn` trace) in one `RtsLock` release. All
  three alloc sites share `allocIdLocked`, which refuses with
  `IllegalStateException` at `Integer.MAX_VALUE` instead of wrapping.
- **H3 (landed):** U-THREADID is RESOLVED. The pass carries a typed
  reached-holder to captured-fiber edge (id-to-index resolve; live
  fibers marked with their label; retained DONE fibers contribute ONLY
  the label per Scav.c:137-138 — no stack/resume/exceptions, no
  `fiberLive`; uncaptured ids abort fail-closed). `threadIdKeeps`
  production passes supply empty; the memo is never captured (non-root);
  the label is captured by reference and never payload-copied.
- **H4 (landed):** `ThreadId.forFiber` is the SOLE creation site
  (private constructor; no forged second holder). Memo rule: `volatile`
  field (fast path stays a field load, acquire) + `RtsLock`
  double-checked miss path; foreign memos fail closed. Owner rule:
  non-null scheduler, id >= 1. Ord is numeric and scoped to one
  scheduler (cross-scheduler results are meaningless target-defined).
  Label row: `volatile` (release-or-stronger set, acquire get,
  volatile capture read). Status row: `threadStatus#` performs plain
  relaxed reads of state/blockedOn/capId/capabilityLocked/fault; torn
  snapshots are native-faithful; reads never mutate and invent no
  composite kinds (7/13 never produced); MVar put maps to status 1.
  KNOWN GAP (fork integration): MVar *read* vs take has no outside
  signal, so pinned 14 needs a coordinator-owned additive MVar signal;
  until then read reports 1 (recorded, not silent).
- **M1 (OPEN, fork-integration decision):** excluding every DONE fiber
  from `listThreads#` is a challenged target divergence (pinned
  Threads.c:884-915 enumerates heap-retained TSOs; MarkWeak keeps
  finished/killed until garbage). Decide at fork integration: enumerate
  at least semantically retained completed TSOs (the H3 DONE-label edge
  is the prerequisite) OR record an explicit target-defined deviation
  with native observations kept distinct. The six Haskell discriminators
  stay UNRUN until then.
- **Fork-slice consequence:** the fork writer built pre-freeze (base
  `51b515e7`); integration adapts its output onto this seam (H1
  `bound`-to-split rewrite, `newFiber`+post-publish-sets to
  `forkConfigured`, factory adoption, M1, negative-cpu native
  differential, MVar-read-14 signal) rather than adopting its pre-freeze
  patterns.

## Corrections 2026-10-14, round 2 (correction-delta review)

Binding review: `/tmp/ROOT-THREADID-CORRECTION-DELTA-REVIEW.md`
(preserved verbatim at `oracle/0024/`). H1/H2/memo/label source
conclusions carried; D1/D2/D3 below supersede the round-1 H3
resolution/expansion/key rules.

- **D1 (landed):** numeric id-to-index resolution is SUPERSEDED. The
  snapshot freezes an administrative exact-Fiber-owner list (parallel to
  the fiber bundle, explicitly non-semantic per INV-HEAP-002, never
  traced as roots); holder/key edges resolve the handle's fiber BY
  IDENTITY and validate the frozen numeric id against the captured
  fiber's id. Uncaptured or mismatched handles abort fail-closed.
  Duplicate ids across schedulers resolve exactly per holder.
- **D2 (landed):** per-fiber recursive holder expansion is SUPERSEDED.
  Reached-holder expansion enqueues the fiber's frozen references onto
  the pass's CURRENT work deque under the existing ledger guards; the
  fiber is marked once. Holder chains/cycles of any length stay flat;
  the Java stack is never load-bearing (INV-STACK-001).
- **D3 (landed):** holder-markedness key liveness is SUPERSEDED for
  `ThreadId` keys. A `ThreadId#` weak key IS the TSO pointer (native
  `mkWeakThreadId` parity, Conc/Sync.hs:662-665): `Weak` accepts
  `ThreadId` holders as keys/values, and key liveness resolves
  exact captured-fiber identity + semantic TSO retention.
  Execution-live implies retained; a reached DONE holder retains
  without reviving execution (`fiberLive` untouched). Retention flips
  during rounds extend the fixed point; root-phase flips are visible
  to the mandatory first round (round counts stable for
  retention-free scenarios). Uncaptured keys die (no retention ever
  established); mismatched keys abort.
