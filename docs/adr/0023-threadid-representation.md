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
  field sets from the same package).
- Fiber gains four fields (`threadId`, `label`, `capabilityLocked`, `osBound`); no behavior change
  until the fork slice lands.
- Test collateral: the fork slice's family Check (per-op units + child-init
  checklist probes + status/label/list determinism) plus a coordinator entry
  differential; the fields have no standalone behavior to test before then.

## Alternatives considered

O2/O3 holders (rejected above); copying label arrays (rejected: contradicts
pinned aliasing); enumerating DONE fibers in `listThreads#` (rejected:
nondeterministic, untestable).
