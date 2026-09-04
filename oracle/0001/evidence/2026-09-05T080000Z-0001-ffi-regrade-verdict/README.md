<!-- SPDX-License-Identifier: Apache-2.0 -->
# E6 ffi regrade — PASS-WITH-BOUND, and a supervisor hypothesis refuted

`ac6: false`. Regrade against `SELECTED-SEMANTICS.md` §S-5, plus a fix for the
intermittency the supervisor found and the original report missed.

## Verdict

**`ffi` = PASS-WITH-BOUND.** `failed_assertions_by_case = {}`. Verified in the
MAIN checkout: `make -C spikes/ffi check` exit 0.

| case | verdict | basis |
|---|---|---|
| FFI-006 | **PASS** | S-5 unsafe RETAINS: `r=-1, progressAtReturn=0, holderAlwaysA=true` |
| FFI-007 | **PASS-WITH-BOUND** | S-5 interruptible DEFERS to call return; Java interrupt does not abort native code |

FFI-006 was previously ungradeable — its required observation said an unsafe call
"retains the DECLARED capability" and nothing declared anything. S-5 supplied the
referent, and the spike agrees with it.

## THE SUPERVISOR'S HYPOTHESIS WAS WRONG, and the writer established the real cause

The supervisor observed one flip in 18 runs and hypothesised **cold-JVM timing
sensitivity**, since the flip came on the first run after fresh file placement.
The writer was explicitly instructed to establish the cause rather than assume
that one.

It did, and the hypothesis was wrong:

> Intermittency (not a cold JVM). FFI-006 uses PLATFORM threads; the FFI-010
> virtual-thread JFLAGS do not order them. If B finishes before A enters the
> call, retention fails (`r=1, progressAtReturn=1`).

The cause is an ordering race between fiber B completing and fiber A entering the
foreign frame — nothing to do with JIT warmup or page cache. The control
`bCompletesBeforeAEntersCall` reproduces the exact failing observation, which is
what turns the diagnosis into evidence rather than a story.

**Recorded because it matters procedurally**: the supervisor's plausible-sounding
mechanism would have produced a "fix" (JVM warmup) that addressed nothing, and
the case would have kept flipping. Telling a delegate to verify the supervisor's
hypothesis rather than adopt it is what caught this.

## The fix, and its bound

A latch ensures A is inside the foreign frame before B or the observer may run —
a pinned rendezvous rather than a timing race, the same shape FFI-010 already
used.

- Writer: **N = 30, flips = 0**, stated as "bound ~3/30 = 0.1. That is not a
  zero-rate claim." `controls_vacuous=0`.
- Supervisor, independently in the main checkout: **10/10 retention**.
- Combined **N = 40, 0 flips, bound ~3/40 ≈ 7.5%** under R2. Still not zero.

Before the fix the observed rate was ~5.6% (1 in 18), which sits inside the bound
the post-fix sample can support. The fix is justified by the identified
MECHANISM — the race is closed by construction — not by the clean runs alone.

## The bound carried forward

FFI-007's PASS-WITH-BOUND: an interruptible call is cancellable only through a
channel the caller owns, so a call that never returns wedges its fiber. This is
S-5's declared platform behaviour rather than a defect, and force-killing native
code is FFI-007's own falsifier. **Goal 0015 inherits it.**

## Status of the six joints

With this, every joint has a final verdict:

| joint | verdict |
|---|---|
| reachability | PASS |
| deadlock | PASS |
| classfile | PASS |
| stack | PASS-WITH-BOUND |
| ffi | PASS-WITH-BOUND |
| storage | UNRESOLVED (no pass criterion by construction) |

No joint is FAIL-ARCHITECTURE. Nothing found in Goal 0001 shows the hybrid
architecture cannot work.
