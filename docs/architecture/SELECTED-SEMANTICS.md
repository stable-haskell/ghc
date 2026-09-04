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

## S-2. A mutual blocked cycle classifies ONE fiber, not both.

**Selected.** In a closed cycle of fibers blocked on each other's resources with
no external writer, the runtime classifies and delivers to ONE participant. The
others become runnable as a consequence and are not independently classified in
the same pass.

**Measured.** Two fibers, A waiting on B's MVar and B on A's:

```
A=TIMEOUT-no-classification, B=BlockedIndefinitelyOnMVar
```

**N = 20, 20/20 identical, bound ~15%.**

This is NOT what a reasonable engineer would assume. The intuitive reading —
"both participants in a deadlock cycle are told" — is wrong, and a spike that
asserted it would have been graded against a false profile. It is exactly the
kind of thing the measure-don't-assert rule exists for.

**Resolves DEAD-002.** A hybrid that classifies both fibers, or neither, differs
from the oracle.

## S-3. A live thread handle prevents blocked-indefinitely classification.

**Selected.** While a user-reachable thread handle (`ThreadId`) to a fiber
exists, that fiber is NOT classified blocked-indefinitely, even when its resource
is otherwise unreachable. A thread handle is a semantic root for classification
purposes.

**Measured.** A fiber blocked on an MVar nobody can fill, with `main` holding a
demonstrably live `ThreadId` across the observation:

```
tidLive=True, blocked=TIMEOUT      (no exception delivered)
```

Compare S-2's fiber B, which had no live handle and WAS classified.

**N = 20, 20/20 identical, bound ~15%.**

**Resolves DEAD-004.** A hybrid must treat thread handles as roots for this
classification, and `DEAD-003`'s "no false blocked" property depends on it.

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
