<!-- SPDX-License-Identifier: Apache-2.0 -->
# E3/E4/E5 stack joint — verdict: PASS-WITH-BOUND

> **ERRATA — three claims in this frozen package are NOT CITABLE.**
>
> This package is kept as the record of what was believed on 2026-09-04. Three
> of its statements were later shown false and appear on the `not_citable` list
> in `oracle/0001/evidence/2026-09-05T220000Z-0001-continuation-manifest/`:
>
> 1. STACK-005 "exhaustive over all 14 state transitions" — the swept program
>    has 17 steps; the count was measured on a smaller probe program. Indices
>    14-16 do deliver and were never targeted. The CONCLUSION survives; the
>    exhaustiveness claim does not.
> 2. STACK-006 "N = 470 schedules" — those encodings collapse to 105 DISTINCT
>    fiber-execution traces, because preempting a non-RUNNABLE fiber is a no-op.
>    105 is the coverage; 470 is only how it was enumerated.
> 3. "18 negative controls" — the artifact contains 17.
>
> Additionally, any "verified, `make -C spikes/stack check` exit 0" in this
> package is EMPTY: that spike had no `System.exit` reaching its verdict until
> 2026-09-05, so exit 0 was the only value it could produce for any outcome.
>
> The joint's current verdict, bounds and declared environment are in the
> continuation manifest and `spikes/stack/results/stack-cases.txt`.

`ac6: false`. STACK-001..012, plus two derived cases.

## Verdict

**`stack` = PASS-WITH-BOUND.** Per-case: `{PASS=10, PASS-WITH-BOUND=3}`. No
falsification found.

Verified in the MAIN checkout, not only the authoring worktree:
`make -C spikes/stack check` exit 0.

## Both native-GHC comparisons AGREE

| case | frozen corpus | spike |
|---|---|---|
| STACK-001 | `("STACK-001",200)` | `("STACK-001",200)` |
| STACK-006 | `("STACK-006",1,True,True)` | `("STACK-006",1,True,True)` |

Exact string equality against `oracle/expected/0001/programs.json`, and the
agreement is mechanistic rather than incidental: the spike models GHC's
`raiseExceptionHelper`/`updateThunk` behaviour, where a synchronous raise
updates each UPDATE frame's updatee with a shared raise closure, so a retry
re-raises instead of re-running the body. That is why the effect count is 1 and
both tries are `Left`.

## Thresholds were obeyed, not calibrated

`Thresholds.java` READS the pinned values out of the governor-owned
`oracle/0001/contract.json` and aborts if they disagree with fuel 64, accelerator
frames 256, logical stack 10000. `cfg.fuel` and `cfg.accelFrameCap` are never
assigned anywhere in the source — verified independently.

`make forbidden` scans the compiled BYTECODE (not the source text): no
`sun.misc.Unsafe`, no JNI, no private JVM APIs, no `Thread.stop/suspend/resume`,
no `StackWalker`, no `getStackTrace`. `Thread.interrupt` appears only in the
STACK-012 carrier setup and in the deliberately labelled `javaInterruptDelivers`
defect path.

## The two cases that had to fail before they could pass

**STACK-004** (hidden Java local at a safe point). The static verifier, run on
ordinary javac output via the pinned JDK 25 Class-File API, REJECTS a closure
live in a local across a safe point, one live across a loop back-edge, one live
on the OPERAND STACK, and one live on only one branch and merged before the safe
point. It ACCEPTS compliant code and a dead-but-present local — so it is not a
liveness-blind rule that rejects everything. A method with exception handlers is
reported UNRESOLVED, fail-closed, rather than accepted.
Observed failing: with the local-liveness rule off, the hidden-local probe is
ACCEPTED with 0 findings; with the operand-stack rule off, the operand-stack
probe is ACCEPTED. Restored.

**STACK-009** (logical stack limit). A logical overflow surfaces as a catchable
Haskell `StackOverflow`; the handler runs, the fiber completes, the explicit
stack stopped at exactly 10000, the accelerator stayed at 65 Java frames, and
the runtime is reusable afterwards. No `java.lang.StackOverflowError`.
Observed failing: removing the limit check lets `deep 20000` complete silently
at depth 20001; removing the bounce and the limit produces a real
`java.lang.StackOverflowError`. The falsifier is reachable, so the assertion is
a real test.

## Bounds, and the governor call on where they belong

The writer explicitly left this call to the governor rather than taking it:
whether the three bounds belong to Goal 0001 (making the joint UNRESOLVED) or to
the goals that own the mechanisms.

**Decided: they belong downstream, so PASS-WITH-BOUND stands.** Goal 0001's
non-goals explicitly exclude building a *scheduler*. Goal 0006 owns Black Holes;
Goal 0009 owns Capabilities. Declaring these UNRESOLVED would require Goal 0001
to prove something it is forbidden to build.

These are therefore INHERITED OBLIGATIONS, recorded so the owning goals cannot
lose them:

1. **-> Goal 0006.** STACK-006/concurrent shows duplication freedom for the
   modelled atomic `THUNK -> BLACKHOLE` step. Whether a real JVM can make that
   step indivisible at acceptable cost is NOT established here.
2. **-> Goal 0009.** STACK-011 is a single-carrier-thread model. Cross-capability
   arrival ordering on real hardware under the JMM is NOT established here.
3. **-> Goal 0001 itself, remaining.** STACK-004's runtime audit only sees
   declared handles, and the static verifier does not model exception-handler
   edges (fails closed). The static verifier is the load-bearing detector.

## N and bounds, stated honestly

- STACK-006/concurrent: N = 470, an EXHAUSTIVE search over all schedules with
  <=3 preemptions among the 14 scheduling points, with the accelerator bouncing
  after every step. Complete over that space, so no 3/N bound applies — and it
  says nothing about >=4 preemptions, more than 2 fibers, or the real JVM memory
  model.
- STACK-011: N = 7626, EXHAUSTIVE over all ordered arrival pairs (i,j),
  0 <= i <= j <= 122. Complete enumeration, not a sample.
- STACK-005 / STACK-007: exhaustive over all 14 / 19 state transitions.
- STACK-006 sequential: one deterministic run, stated as establishing the
  sequential case only.

## Four red results diagnosed rather than tuned

Recorded because a reviewer must be able to check that the writer diagnosed
instead of adjusting until things passed. No frozen threshold was changed and no
required observation was weakened.

1. Under fuel=64 a 14-step program has NO interior safe point — only 1 of 14
   injection points fires. The spike bounces after every step to reach them all,
   which is a strict REFINEMENT of "bounce at or before 64", never a relaxation.
   The measurement is printed in the evidence rather than hidden.
2. STACK-007 first read FAIL-ARCHITECTURE because the expected string demanded
   `thunk=IND` while late interruption points leave a completed value. Test
   defect, semantics fine.
3. STACK-011 first read FAIL-ARCHITECTURE on "lost delivery" because "lost" was
   defined as "my handler did not see it". In 366 of 7626 pairs the request
   arrived before any CATCH frame existed and correctly killed the fiber —
   delivered, not lost. Redefined as ledger accounting over EVERY created
   request, which is STRICTER than the original, with the 366 reported as a
   separate outcome category rather than folded into the pass. Reviewed and
   accepted: an async exception to a fiber with no CATCH frame killing it is
   correct semantics, and the new invariant is stronger, not weaker.
4. STACK-003's original negative control was VACUOUS — `deferFrames` cannot
   affect a tail-transfer chain that never calls `directCall`. The harness
   refused to call it PASS and marked it UNRESOLVED; a direct-call chain was
   added so the control actually targets the claim, and it then fired. A harness
   that catches its own vacuous control is worth recording.

Also found: `deferFrames` is not merely lossy at capture time — on a mid-call
bounce the unwinding Java frames clobber each other's continuations. Keeping
continuations in Java locals cannot be rescued by bouncing.

## Negative controls

18 guards, every one OBSERVED FAILING with its defect reintroduced, then
restored. Including: unbounded accelerator (201/401/801 vs flat 65); host
StackOverflowError when bounce and limit are removed; effect count reaching 2
with lazy black-hole and noDuplicate off; `CONTENDER-WEDGED` when waiters are
not woken; capture taken at accelDepth 41 when the bounce requirement is
removed; and a fiber dying with `ThreadKilled-from-java-interrupt` when Java
interruption is allowed to deliver.
