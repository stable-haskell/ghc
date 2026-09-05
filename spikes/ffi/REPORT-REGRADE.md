<!-- SPDX-License-Identifier: Apache-2.0 -->
# FFI regrade against S-5, and the FFI-006 retention race

**Joint:** `ffi` = **PASS-WITH-BOUND**
**Worktree:** `/Users/angerman/Projects/zw3rk/jvm-ghc/.worktrees/0001-ffi-regrade`
**Branch:** `agent/grok/0001-ffi-regrade`
**HEAD (unchanged):** `ffe9a4a134240e73e6d55360b60a5b3b37ddb061`
**Commit:** none. Push: none.

S-5 was not edited. The spike was not retuned after a disagreement: both
rows **agree** with the declaration.

---

## FFI-006 — S-5 unsafe RETAINS — **PASS** (agrees)

**Deciding assertions.** After A is in the unsafe foreign frame:

- `r=-1` (full budget; B could not set the flag)
- `progressAtReturn=0`
- `holderAlwaysA=true`
- `samples=nonzero`

`agrees_with_S-5_unsafe_retains=ok`. Release remains a runtime choice
(`unsafeCallReleasesCapability` still fires).

---

## FFI-007 — S-5 interruptible DEFERS to call return — **PASS-WITH-BOUND** (agrees)

**Deciding assertion.** `agrees_with_S-5_defer_to_call_return=ok`:

- non-cooperative: `throwTo=deferred-no-cancellation-channel`,
  `stillPendingWhenCallReturned=true`, delivered at the safe point after return
- Java interrupt does not abort the native call

**Bound (Goal 0015 inherits the related GC stall):** a never-returning native
call wedges its fiber; cooperative cancel exists only through a caller-owned
channel. Not graded as “explicitness because no profile”.

---

## Intermittency — established cause, not a cold JVM

**Hypothesis rejected.** FFI-006 uses **platform** `Thread`s. The Makefile
`-Djdk.virtualThreadScheduler.parallelism=1` pin (FFI-010) does not order
those threads.

**Cause.** Three threads were `start()`ed with no ordering. If B acquires the
capability and sets the native flag **before** A enters the unsafe call,
`block_until` returns `r=1` and `progressAtReturn=1` — three retention
assertions fail. That is a **start-order race**.

**Established by R7**, not assumed: `bCompletesBeforeAEntersCall` runs B to
completion then A. Observed
`r=1,progressAtReturn=1,samples=zero,holderAlwaysA=unobserved` and
`control[bCompletesBeforeAEntersCall]=fired`.

`holderAlwaysA` reads `unobserved`, not `true`, when no sample was taken.
It used to print `true` there, which is the field's INITIAL value reported as
though it were a measurement — a verdict over zero observations. The observer
is now ordered to look before the window can close (and, on this defect path,
before A enters at all, so `samples=zero` is forced rather than raced), and
`no_holder_verdict_over_zero_samples` grades the property so a regression
fails at the gate instead of flaking the tracked artifact.

**Fix.** FFI-010-shaped rendezvous: A acquires, `pushForeign`, counts down a
`CountDownLatch`; only then may B and the observer run.

**N and bound.** Rendezvous path: **N=30, flips=0, ~3/30 = 0.1**. Matching
runs do **not** establish a zero flip rate. Unordered (no latch) N=20 this
session also showed 0 flips; that does not refute 1-in-18 historically. The
structural pin is the claim; N is corroboration.

---

## R7

`controls_vacuous = 0` (18/18 fired), including:

- `unsafeCallReleasesCapability` (wrong policy)
- `bCompletesBeforeAEntersCall` (start-order race)

---

## Porcelain

`git status --porcelain=v1 -uno`:

```
 M spikes/ffi/Makefile
 M spikes/ffi/results/ffi-cases.txt
 M spikes/ffi/results/ffi-measurements.txt
 M spikes/ffi/src/jvmghc/spike/ffi/Cases2.java
 M spikes/ffi/src/jvmghc/spike/ffi/Defects.java
 M spikes/ffi/src/jvmghc/spike/ffi/Main.java
```

No writes outside `spikes/ffi/`.
