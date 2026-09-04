<!-- SPDX-License-Identifier: Apache-2.0 -->
# ffi: the FFI-005 start-order race, found by the gate the previous repair enabled

`ac6: false`.

## How this defect was found

`1a0a8bb` gave `spikes/ffi` a real exit-code path. **The first thing that gate
did was fail** — on a defect nobody had introduced and nobody could previously
see, because until then `make check` returned 0 unconditionally.

An adversarial reviewer measured it over 85 sequential runs at that commit:

```
81 x exit 0
 4 x exit 2   (4.7%)   joint_ffi = FAIL-IMPLEMENTATION
```

and — importantly — corrected its own first characterisation: 3 of the 4 were a
**graded hard assertion** failing (`Cases.java:523`
`other_fiber_ran_while_caller_in_foreign_frame`), not merely a negative control.
That is the stricter category, and precisely what this joint had been
invalidated for one commit earlier at a lower rate.

## The defect

`Cases.java:509-510` started both fibers with nothing ordering them:

```java
ta.start(); tb.start();
```

When B won the start race it took the capability first, wrote its flag and
released; A's `block_until` then returned `1` immediately. Two things broke: the
graded assertion read `bRanWhileAInForeign=false`, and the control
`safeCallKeepsCapability` reported `VACUOUS-assertion-still-held`.

**This is the same start-order race already fixed for FFI-006 with a rendezvous
latch, left unfixed in its sibling.** The note at `Cases.java:526` claiming "B's
progress is a causal precondition of the observation, not a race" was false.

## The repair, and how it was verified

A `CountDownLatch` rendezvous, matching what `unsafeLongCall` already used.

**The verification form is the point.** The previous evidence claimed `make check
-> exit 0` from a single run — one draw from a ~95% coin. This time the failure
COUNT was measured:

| who | N | failures | bound |
|---|---:|---:|---|
| writer | 100 | 0 | ~3/100 = 0.03 |
| supervisor, independently | 40 | 0 | ~3/40 = 0.075 |
| **combined** | **140** | **0** | **~3/140 ≈ 0.021** |

Pre-fix rate was 4/85 ≈ 4.7%; 140 clean runs sit well outside what that rate
would produce. **This still does not establish zero**, and the claim rests on the
mechanism — the rendezvous removes the interleaving by construction — with the
sample bounding what remains.

The gate was re-confirmed able to fail after the repair: `make gate-fail` exits
2. A run count from a detector that cannot report failure would be worthless.

## Verdict

**Proposed: `ffi` = PASS-WITH-BOUND.** The bound is FFI-007's, inherited by Goal
0015: an interruptible call is cancellable only through a caller-owned channel,
so a call that never returns wedges its fiber.

Proposed, not final — it postdates the last adversarial review.

## Still open on this spike

The reviewer's finding that three FFI-007 probes (`Cases2.java:284`, `:319`,
`:351`) spin on `foreignFrames` with NO happens-before edge, because
`Rt.enter(a)` is called without `cap.acquire` so `pushForeign` takes no lock. Not
observed flaking in 125 runs, but it is the identical defect class and is
unrepaired. Recorded rather than closed.

And the tracked-artifact question, now visible across THREE spikes: `ffi`,
`stack` and `storage` all write tracked result files that a gate run
regenerates, two of them containing PIDs and SIGSEGV addresses that can never
match `SHA256SUMS`. Governor decision.
