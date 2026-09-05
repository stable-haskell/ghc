<!-- SPDX-License-Identifier: Apache-2.0 -->
# Selected semantics

Governor-owned. This document exists because nine rows of
`docs/testing/GOAL-0001-FALSIFICATION-MATRIX.md` defer to "the selected
semantics" or to a platform profile, and until 2026-09-05 **no document in this
repository selected one**. Four of Goal 0001's six joints were UNRESOLVED for
that single reason, and a continuation manifest could therefore authorize
nothing.

`docs/architecture/REACHABILITY-AND-GC.md` states the rule that governs how these
selections were made:

> The actual GHC weak-pointer algorithm and public behavior are the oracle. The
> pseudocode is a hypothesis, not proof.

So every selection below that could be measured **was measured**, against the
Goal 0020 oracle compiler
(`bin/ghc` sha256 `4239868a66604cbcc4ee3d7e080fbd3a26d6a2afa0a864873ee7911d4e6cb483`,
`ghc_rev 2c2ebfa8`), rather than asserted from recollection. Each carries its N
and its bound. **N draws bound a rate at ~3/N and never establish zero.**

---

## S-1. Finalizers do not resurrect. Clearing is terminal.

**Selected.** When a weak record's key becomes semantically inactive:
1. the record is cleared FIRST, then its finalizer is scheduled;
2. the finalizer is scheduled EXACTLY ONCE;
3. running the finalizer does NOT re-activate the record — `deRefWeak` continues
   to return nothing;
4. a finalizer that closes over the value keeps that value alive by ORDINARY
   reachability from the finalizer closure. That is not resurrection: the value
   is a strong target of a live object, and the weak record stays cleared.

**Measured, not assumed.** The frozen oracle corpus uses `mkWeak k v Nothing`
and exercises no finalizer at all, so this could not be derived from it. A probe
compiled with the oracle compiler observed the finalizer reading its own weak
record and attempting resurrection:

```
("FINPROFILE", 1, Just True, Nothing, 555)
   1          finalizer ran exactly once
   Just True  the weak was ALREADY CLEARED when the finalizer ran
   Nothing    resurrection attempt observed nothing to resurrect
   555        a finalizer closing over the value could still read it
```

**N = 20, 20/20 identical, bound ~15%.**

**Resolves:** A-01, A-02, A-08, and A-06 (terminality). **Unblocks HRP-006.**

This confirms the independent reference model's conservative choices: it selected
"clearing is terminal" and refused to guess resurrection. It was right to refuse,
and right about the answer.

## S-2. A mutual blocked cycle classifies EVERY participant.

**CORRECTED 2026-09-05. The original S-2 said "ONE fiber, not both". That was
FALSE, and it was measured from a broken probe.**

**Selected.** In a closed cycle of fibers blocked on each other's resources with
no external writer, the runtime classifies and delivers to EVERY participant.

**Measured, with a corrected probe.** Rings of size 2 observed 10/10 as
`classifiedCount=2`, both fibers receiving `BlockedIndefinitelyOnMVar`. An
independent reviewer measured rings of 2/3/4/8 giving 2/3/4/8 classified with
`completed=0`, N=20, stable across four GHC versions.

### Why the original was wrong, recorded so the mistake is not repeated

The original probe (`BlockedProfile.hs`, `dead002`) called a helper that forked a
fiber AND THEN WAITED for its result:

```haskell
a <- inFiber (takeMVar mvB >>= putMVar mvA)   -- forks A, then waits up to 3s
b <- inFiber (takeMVar mvA >>= putMVar mvB)   -- only THEN forks B
```

A blocked on `mvB` while B **did not yet exist**. There was no cycle to detect,
so A could not be classified and timed out; the cycle only formed once B was
forked. "One participant" was an artifact of sequential construction, not GHC
behaviour. The corrected probe (`S2Fixed.hs`) forks both fibers BEFORE observing
either.

**And the frozen falsification matrix already said so.**
`docs/testing/GOAL-0001-FALSIFICATION-MATRIX.md:25` states DEAD-002's required
observation as "**both classified** through selected GHC behavior". S-2
contradicted a protected document that had already been read. A measurement that
contradicts a frozen document is a reason to re-examine the measurement first.

### What this corrupted

DEAD-002 was regraded FAIL-IMPLEMENTATION against the false S-2, when the
prototype's `classifiedCount=2` was CORRECT. The contract's one justified repeat
was then spent modifying a working classifier to match a false target, and its
negative control now asserts that correct GHC behaviour must fail. See the
errata; the deadlock verdict is void and the repair must be reverted.

## S-3. WITHDRAWN — unsupported by its own probe.

**WITHDRAWN 2026-09-05. The original S-3 claimed "a live thread handle PREVENTS
blocked-indefinitely classification". That claim is NOT established, and the
probe that produced it could not have established it.**

The original probe created the MVar in `main` and passed it to the fiber:

```haskell
mv  <- newEmptyMVar
tid <- forkIO (classify (takeMVar mv) >>= putMVar box)
```

`main` retained `mv` throughout, so the runtime could never declare the fiber
blocked-indefinitely — `main` might still fill it. The observed `TIMEOUT` was
caused by main's reference, NOT by the live `ThreadId`. The probe had no control
distinguishing the two.

A corrected probe places the MVar inside the fiber so nothing else can reach it,
and compares holding the `ThreadId` against dropping it:

```
withLiveThreadId=TIMEOUT   withoutIt=TIMEOUT      (8/8 identical)
```

**Both outcomes are the same.** The thread handle makes no observable difference
in this construction, so the probe cannot support the claim in either direction.

**Status: UNRESOLVED.** No thread-handle-root profile is selected. Under
DECISION 2, DEAD-004's required observation is therefore unstateable from frozen
text; the row discharges its falsification duty on its falsifier alone and is
recorded NOT-FALSIFIED, contributing no positive confirmation.

Establishing this properly needs a probe that (a) makes the blocked fiber's
resource unreachable, (b) makes the fiber itself unreachable except through the
handle, and (c) shows a DIFFERENT outcome with and without the handle. Until such
a probe exists, nothing is selected here.

**SUPERSEDED BY S-6, 2026-09-05.** This section still read "no thread-handle-root
profile is selected", which contradicted S-6 once that was measured and
selected. The WITHDRAWAL of the original S-3 stands -- its probe did not support
its claim -- but the gap it left is now filled by S-6, not open. Any reader
reaching S-3 must continue to S-6.

## S-4. STM retry with no possible writer IS classified.

**Selected.** A transaction that retries on a `TVar` set no other fiber can ever
write is classified blocked-indefinitely and receives the STM-specific
condition.

**Measured.** `BlockedIndefinitelyOnSTM`. **N = 20, 20/20 identical, bound ~15%.**

**Resolves DEAD-005.**

## S-5. Platform profile `pure+ffm-darwin-aarch64`: safe / unsafe / interruptible

`profiles/initial-profile.json` names this platform profile;
`COMPATIBILITY-CONTRACT.md` §4 says the profile lists safe/unsafe/interruptible
behaviour; no document did. Selected here:

- **unsafe** — RETAINS the capability for the duration of the call. Other fibers
  on that capability do not progress.
- **safe** — RELEASES the capability. Other fibers progress during the call.
- **interruptible** — cancellation is DEFERRED TO CALL RETURN. An in-flight call
  into arbitrary native code is not cancelled.

The first two match GHC's defined FFI behaviour and are selected to match it,
since divergence would be a compatibility break rather than a platform choice.

The third is a genuine PLATFORM limitation and is selected from this project's
own measured evidence rather than from GHC: the FFM spike established that an
interruptible call is cancellable only through a channel the caller owns, that
for arbitrary native code the only available result is deferral to call return,
and that force-killing native code — the alternative — is FFI-007's own
falsifier. A call that never returns wedges its fiber; that is declared, not
hidden.

**Consequence carried forward, measured:** on this platform an unsafe-style call
modelled with `Linker.Option.critical` also stalls the whole JVM, because no
safepoint can be reached: `gc_ms_worst_during_critical_call` is two orders of
magnitude above `gc_baseline_ms`. THE VALUES ARE NOT QUOTED HERE. Read them
from `spikes/ffi/results/ffi-measurements.txt`, which is regenerated by the
gate.

CORRECTED 2026-09-05: this cited `gc_baseline_ms=4` and `576`, which appear in
no artifact — the ffi results were regenerated and the prose was not re-read
against them. The artifact reads 6 and 585 today and may read differently after
the next run, which is exactly why a normative document must not quote a
regenerated measurement. The ORDER-OF-MAGNITUDE claim is what the selection
rests on, and it survives.

So "unsafe retains the capability" is
necessary but not sufficient as a description: it retains the capability AND
blocks host GC process-wide. Goal 0015 inherits this.

**Resolves FFI-006 and FFI-007's profile question.**

---

## What this document does NOT select

- Anything about a packed guest heap. `GOAL-0001-EXPERIMENT-CONTRACT.md` still
  requires falsification of hybrid reachability plus an ADR recording measured
  alternatives before one may be adopted.
- Any performance target. E8 has no pass criterion by construction.
- Cross-host or cross-platform behaviour. Every measurement here is
  aarch64-darwin, one JDK, one GHC.

## Changing a selection

Each selection above is falsifiable and names how. The binding rule from
`FREEZE-CRITERIA` applies: a change must name the selection, state what was
learned that invalidates it, and land as its own commit. A result obtained under
a selection that is later changed is void, not re-graded.

The strongest invalidator for S-1 through S-4 is a further oracle capture that
disagrees. These are 20-run observations on one host; they bound variation at
~15% and establish nothing at zero.

## S-6. A reachable `ThreadId` prevents classification of its fiber.

**Selected 2026-09-05 on measurement, after S-3 was withdrawn for having none.**

A fiber blocked on an MVar that is reachable only from its own stack is **not**
sent `BlockedIndefinitelyOnMVar` while a `ThreadId` for it is reachable from a
root. Drop the handle, or make its last use precede the wait, and the fiber
**is** classified at the next major GC.

Equivalently, WITHIN THE SCOPE MEASURED ABOVE (a fiber blocked on an MVar
reachable only from its own stack): the fiber is not classified while a
`ThreadId` for it is reachable. The **resource** being unreachable is NECESSARY
BUT NOT SUFFICIENT.

CORRECTED 2026-09-05: this previously read "classified iff its TSO is
unreachable", dropping that scope. The NECESSITY half -- that TSO
unreachability suffices in general -- IS NOT PROBED BY ANY ARM. It is derived
from `rts/sm/Scav.c:491-498`, and a derivation from source is not a
measurement. "At the next major GC" is likewise untimed and is withdrawn as a
timing claim.

**Measured**, four top-level arms in one binary, oracle compiler above,
`-O0 -threaded`, N=20 per arm:

    P  positive control (S-2 cycle)                BLOCKED, classifiedCount=2  20/20
    A  handle live across the wait                 TIMEOUT                     20/20
    B  handle dropped (`_ <- forkIO`)              BLOCKED                     20/20
    C  handle last-used BEFORE the wait            BLOCKED                     20/20

Bound ~3/20 = 15% per arm. This bounds a sampling; it does not establish zero.

**Why this probe is not the third failed one.** S-2's probe forked and waited in
the same function, so no cycle existed. S-3's original probe kept the MVar
reachable from `main`. S-3's *corrected* probe bound `tid` before the wait and
used it after in BOTH arms, so `tid` was a free variable of the wait's
continuation either way and the arms were identical in the only window that
matters. Here the arms are separate top-level functions and the difference is
confirmed in the STG dump of the real compile: the wait continuation closes over
`tid` in A (`armA_held_sat_s273` free vars `{tid_s26J}`) and does not in B
(`{}`) or C (`{box}`). Arm C is the discriminator: it mentions the handle in the
same function as A but not across the wait, and it classifies.

**Mechanism, source-backed.** `ThreadId#` is a pointer to the TSO — "the thread
itself can't be garbage collected until you drop the `ThreadId`"
(`libraries/ghc-internal/src/GHC/Internal/Conc/Sync.hs:143-146`). MVar
`head`/`tail` queues are strong edges to blocked TSOs (`rts/sm/Scav.c:491-498`),
which is why a reachable *resource* also prevents classification.

**This selection MAY NOT be read as:**

  * *that idle deadlock detection is the classifier.* CORRECTED 2026-09-05:
    this bullet previously gave timings -- "0.02-0.03 s" for B and C and
    "0.46 s" for P -- under a heading reading "Measured". NO TIMING EXISTS
    ANYWHERE IN THE EVIDENCE. All 20 run files are byte-identical and none was
    produced with `+RTS -s` or `+RTS -S`. Those numbers came from prose in a
    review that was describing a trace of ARM A -- the arm that does NOT
    classify -- and the supervisor transcribed them into a normative document
    as measurements of B and C. They are withdrawn.
    What remains, and is all that is supported: arms B and C have TWO candidate
    classifiers, the explicit `performGC` and a later idle GC, and NOTHING
    MEASURED HERE DISTINGUISHES THEM. So this selection must not be read as a
    claim about idle deadlock detection in either direction.
  * anything about `-N>1`, the nonmoving GC, or the non-threaded RTS. Under the
    non-threaded RTS `select` gates detection on sleeping threads
    (`rts/IOManager.c:602-607`), so a pending `timeout` would confound the
    measurement.
  * anything about `mkWeakThreadId`, `StablePtr`, `threadStatus`, or handles
    held only by other *unreachable* fibers. None were measured.
  * a language-level guarantee. GHC's own documentation calls this a
    misfeature. This is SELECTED GHC RTS BEHAVIOUR for the pinned configuration,
    which is what `oracle/0001/contract.json:82` asks for.

**Configuration this holds for:** pinned 9.14 oracle compiler, `-threaded`,
`-N1`, MIO manager, default `-I`, copying GC, `-O0`, handle reachable from a
bound thread's stack.

CORRECTED 2026-09-05: `-N1`, the MIO manager and the copying GC are ASSERTED,
not recorded -- no `+RTS --info` output exists in the evidence. `-threaded` IS
confirmed (the RTS way was checked). The rest is the configuration the probe
was INTENDED to run under, and a reader must treat it as such.

**Consequence for DEAD-004.** Its required observation is
`tidLive=true AND mvarUnreachable=true -> blockedDelivered=false`.
`spikes/deadlock/src/.../DeadlockPass.java:114` computed
`deliver = !marked.contains(w.resource())` — the resource-only predicate, which
ignores TSO reachability. That was the wrong rule, so DEAD-004 was
**FAIL-IMPLEMENTATION**, not UNRESOLVED: GHC's behaviour here is no longer
unknown. (As of `705d7a04` the predicate is repaired; this paragraph describes
the state at the time of selection.)

**Evidence.** `oracle/0001/evidence/2026-09-05T160000Z-0001-dead004-selection-and-repeat-ruling/probe/`
(CORRECTED 2026-09-05: this previously named
`oracle/0001/evidence/2026-09-05T002000Z-dead004-thread-handle-probe/`, a path
that does not exist in this repository -- it was the delegate's worktree path.)
(probe source, STG/Core dumps, per-run output, toolchain hashes), and the
independent review that re-derived the STG free-variable sets, re-ran each arm
as an isolated process, and traced arm A with `+RTS -S` to show two major
collections ran with the fiber blocked and neither resurrected it.
