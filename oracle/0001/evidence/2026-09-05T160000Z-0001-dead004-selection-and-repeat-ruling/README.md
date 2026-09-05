# S-6 selected: a reachable ThreadId prevents classification of its fiber.
# DEAD-004 becomes FAIL-IMPLEMENTATION. The deadlock repeat is ruled unspent.

2026-09-05. DEAD-004 was the single row keeping the `deadlock` joint UNRESOLVED,
and it was UNRESOLVED for a real reason: S-3 had been WITHDRAWN as unsupported
by its own probe, so no thread-handle-root profile was selected and the
specification was silent.

It is now measured. `probe/` is the evidence, produced against the pinned oracle
compiler.

## The result

Four top-level arms in ONE binary, `-O0 -threaded`, N=20 per arm:

    P  positive control (S-2 cycle)     BLOCKED, classifiedCount=2   20/20
    A  handle live across the wait      TIMEOUT                      20/20
    B  handle dropped                   BLOCKED                      20/20
    C  handle last-used BEFORE the wait BLOCKED                      20/20

Selected as S-6: classified iff the TSO is unreachable. The RESOURCE being
unreachable is necessary but NOT sufficient.

## Why this is not the fourth failed probe

Three previous probes produced clean numbers while measuring the wrong thing:
S-2's forked and waited in one function so no cycle existed; S-3's original kept
the MVar reachable from main; S-3's CORRECTED probe bound `tid` before the wait
and used it after in BOTH arms, so `tid` was a free variable of the wait's
continuation either way.

Here the arms are separate top-level functions, and the difference is confirmed
in the STG dump of the real compile rather than argued in prose:

    A  armA_held_sat_s273              free vars {tid_s26J}
    B  armB_dropped_sat_s27l           free vars {}
    C  armC_heldThenDropped_sat_s27B   free vars {box_s27p}

Arm C is the discriminator. It mentions the handle in the same function as A but
not across the wait, and it CLASSIFIES. If textual mention were sufficient, C
would have timed out with A.

## Independent review

Confirmed, and it did work this directory did not originally contain:

  * re-derived the STG free-variable sets from the dump rather than trusting
    `liveness.txt`;
  * re-ran every arm as an ISOLATED PROCESS, ruling out cross-contamination
    between arms sharing one binary (A=TIMEOUT x2, B=BLOCKED, C=BLOCKED x2,
    P=BLOCKED);
  * traced arm A with `+RTS -S`: three Gen-1 collections, at 0.026 s
    (`performGC`), 0.451 s (idle) and 4.03 s (exit). TWO major scans ran with
    the fiber blocked and neither resurrected it, so A's TIMEOUT is the RTS
    declining to classify, not the harness timing out early;
  * confirmed the compiler pin and `("RTS way","rts_thr")`.

It also corrected a wording trap. B and C are classified by the explicit
`performGC` at 0.02-0.03 s, NOT by idle deadlock detection; only P witnesses the
idle path. Same reachability rule, same scan, different trigger. S-6 is worded
accordingly.

## Consequence

`spikes/deadlock/src/.../DeadlockPass.java:114` computes
`deliver = !marked.contains(w.resource())` -- the resource-only predicate. That
is the wrong rule, so DEAD-004 is FAIL-IMPLEMENTATION. UNRESOLVED is no longer
honest: GHC's behaviour here is measured.

All eight DEAD rows were graded against that predicate, so all eight are being
re-audited. A row unaffected FOR A STATED REASON is a result; a row not checked
is not.

## The repeat budget

`GOVERNOR-RULING-repeat-budget.md` rules the joint's one justified repeat
UNSPENT rather than restored: the recorded spend was against S-2 as then stated,
S-2 was false, and the resulting change was fully reverted, so the prototype has
never received its one repair. The ruling names its own conflict of interest --
it is made by the supervisor whose error caused the void spend -- and is
recorded for operator reversal rather than applied silently.

## Continuation manifest

`continuation-manifest.draft.json` is the current draft. It does NOT authorize:
`authorizes` is null and Goals 0002/0003/0004 stay blocked. It carries a
`why_this_cannot_authorize_yet` list and a `not_citable` list naming the specific
claims that are false or unqualified as previously recorded.
