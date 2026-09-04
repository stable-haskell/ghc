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
safepoint can be reached — `gc_baseline_ms=4` versus
`gc_ms_worst_during_critical_call=576`. So "unsafe retains the capability" is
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
