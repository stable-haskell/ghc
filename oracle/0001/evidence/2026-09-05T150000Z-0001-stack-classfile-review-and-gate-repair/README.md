# ERRATA + repair: the stack gate could not fail, and the corpus cross-check
# compared one of eight keys

2026-09-05. Two joints -- `stack` and `classfile` -- had never been attacked by
anyone but their author. They were reviewed this slice. Five of five Goal 0001
reviews have now found material defects.

This package records what was MEASURED, what was fixed, and what remains open.

## Provenance of each claim

Independently confirmed by the supervisor, first-hand:

  * `grep -rn 'System.exit' spikes/stack/src | wc -l` = **0**.
  * The cross-check numbers below, all from the logs in this directory.

Reported by the reviewer and NOT independently re-derived by the supervisor
(they are recorded as findings to act on, not as established facts):
S2, S3, S4, S6, C1, C2, C3 below. Each names a file and line so it can be
checked. Where the reviewer states an experiment, the experiment is theirs.

## FIXED THIS SLICE

### S1. The `stack` gate could not fail. (severity: highest)

`spikes/stack/src/` contained NO `System.exit`. The joint verdict was computed,
printed and written to `results/stack-cases.txt`, and the process exited 0 for
every semantic outcome -- including `JOINT stack: FAIL-ARCHITECTURE`. `Main.run`
additionally catches `Throwable` per case and converts it to UNRESOLVED, so not
even a crash escaped.

Consequence: every recorded "verified, `make -C spikes/stack check` exit 0"
claim about this spike was empty. Exit 0 was the only value that target could
produce.

This was one commit from becoming load-bearing. Root `Makefile` `spikes-build-check`
selects `check` for `spikes/stack`, and that target was to be wired into root
`check` once FFI-005 was repaired -- which happened at `fab78bd`, the commit
before this work began. Wiring it would have produced a green root gate
structurally incapable of observing a stack falsification.

REPAIR. The verdict now reaches the exit code, after the artifact is written so
a red run still leaves its evidence. PASS and PASS-WITH-BOUND exit 0; the other
three exit 1. UNRESOLVED is deliberately among the non-zero: a null is a result,
and a result that cannot be stated must not be reported to a gate as success.

CONTROL, and it fires. `make -C spikes/stack negative` injects a deliberate
FAIL-ARCHITECTURE case AS DATA (`--r7-force-red`, writing a separate artifact so
it cannot overwrite the real one) and REQUIRES the non-zero exit, and requires
it to be for that reason. Observed:

    negative control fired: FAIL-ARCHITECTURE joint exits non-zero
    STACK_CHECK_EXIT=0   per-case verdicts: {PASS=10, PASS-WITH-BOUND=3}
    JOINT stack: PASS-WITH-BOUND

The green path is unchanged; only the reporting of a red one is.

### The corpus cross-check compared 1 of 8 SEMANTIC_DECISION_KEYS

`CorpusCross.java` disclosed this itself ("one of eight SEMANTIC_DECISION_KEYS").
The 32/32 agreement it reported was real but nearly powerless: `activated` is the
least fixed point of a monotone operator, so the model's own `Mode` docstring
argues it is identical under every enumeration order, and a tracer can get the
weak bookkeeping -- clearing, exactly-once, finalizer scheduling, round count --
entirely wrong while still agreeing on it.

WIDENED to seven keys. Doing so immediately exposed a defect IN THE COMPARISON:

  * `reference/model.py:280` -- the pass iterates `sorted(graph.weaks)`;
  * `reference/model.py:690` -- `graph_to_obj` serialises `graph.weaks` in
    DECLARATION order.

So the corpus JSON never carried the enumeration order the model actually uses.
Under chaotic iteration the round count depends on that order, so the comparison
was pairing two different configurations. Measured, before the fix
(`crosscheck-before-widening.log`), exit 2:

    rounds agree=27 disagree=5    (both directions: tracer 4 vs model 3,
                                   and tracer 2 vs model 3)

Fixed in the THIRD-PARTY HARNESS, not in either implementation, so the reference
model stays independent -- the property it exists for. The emitter now publishes
every mode the model's own author already implemented; the harness selects
`chaotic_forward`, which is what the tracer runs (`SemanticPass.java`, the
`traceStrong` calls inside the weak loop).

After (`crosscheck-after-widening.log`), exit 0:

    activated 32/32   rounds 32/32   weak_live 32/32   weak_cleared_now 32/32
    finalizers_scheduled_now 32/32   finalizers_scheduled_total 32/32
    weak_cleared_total 32/32
    productive_rounds DERIVED-from-rounds identity holds=32 broken=0
    model mode-invariance of activated: agree=64 disagree=0

`productive_rounds` is the eighth key and is deliberately NOT compared: the model
documents `rounds == productive_rounds + 1` for a converged pass and the tracer
exits only on an unproductive scan, so comparing it would re-spend the `rounds`
draw. The harness checks that identity holds rather than assuming it.

TWO CONTROLS, BOTH OBSERVED FIRING.

  1. Order sensitivity. Reversing the weak list changes the round count on
     **7 of 32** graphs while the activation set is unchanged on all 32. So the
     order alignment is load-bearing, not lucky; and activation order-invariance
     is now an observation on the tracer side, not only a structural argument.
     A zero here is reported as a FAILED control, not a clean result.
  2. `crosscheck-control` (`make -C spikes/reachability verify`). Under
     `Defect.NEVER_CLEAR` the widened check FAILS -- 24 of 32 graphs disagree on
     the weak bookkeeping -- **while `activated` still agrees 32/32**
     (`crosscheck-never-clear-control.log`, exit 2). That is direct proof the
     widening bought power: the previous activation-only comparison was
     structurally blind to this defect. The target requires both halves; if
     activation moved, the old comparison would have caught it too and the
     control would prove nothing.

## STILL OPEN -- reviewer findings, not yet repaired

S2. `spikes/stack/Makefile:30` `make forbidden` is evadable. The
    `grep -v '// String'` that suppresses the spike's own log strings strips
    exactly the lines carrying a reflective target. Reviewer reports
    `Class.forName("sun.misc.Unsafe")` -> `getDeclaredField("theUnsafe")` ->
    `setAccessible(true)` passing clean, with the positive control still working.
    The needle list has no `Class.forName`, `setAccessible`, `java.lang.invoke`.
    The scan IS over bytecode, which is genuinely stronger than a source scan;
    the conclusion drawn from it is what is not established.

S3. STACK-005 "exhaustive over EVERY one of 14 state transitions" is FALSE.
    `Cases.java:462-469` measures `total` on the PROBE program (13 steps);
    `Cases.java:404-443` sweeps a larger program (17 steps). Indices 14-16 do
    deliver and are never targeted. The reviewer ran them: all give
    `value=42 effects=[E]`, so the CONCLUSION survives -- the exhaustiveness
    claim does not, and it would silently under-cover if the program grew.

S4. STACK-006 `N=470` overstates coverage ~4.5x: 470 encodings collapse to 105
    distinct traces, because preempting a non-RUNNABLE fiber is a no-op. The
    space does reach the interesting case; the number is what is wrong.

S6. The artifact carries **17** OBSERVED-FAILING controls; the evidence says 18.
    Separately, STACK-002's control record is environment-sensitive: this slice's
    run produced `a host java.lang.StackOverflowError at n=2000` where the frozen
    artifact records `depth 2001`. Both count as fired, so no verdict moves, but
    `results/stack-cases.txt` is not reproducible across hosts. That is the
    tracked-artifact defect in concrete form and remains an open operator
    question.

C3. `classfile` JVM-005 does not test path variation. `opt.destAbsolute` has
    exactly one read site (`Splitter.java:138`), guarded by `embedPath`, which is
    false in the PASS configuration. `pathsDiffer=true` compares two strings that
    are then discarded. What the 30-iteration loop DOES corroborate, and which is
    worth keeping, is emission purity across in-process repeats -- the only
    evidence covering the JDK `ClassFile` builder, which the structural source
    scan cannot see.

### C1 + C2 REPAIRED in this commit

C1 (`r7_unseen=0` vacuous for 4 of 6 rows) and C2 (JVM-006's control firing on a
file that was never written) are both fixed here.

  * C1. Every `!flag &&` conjunct and `if (flag) pass = false;` is gone from
    jvm001/002/003/005/006. Each row now names the first wrong observation --
    its FALSIFIER -- and derives `status` from it. `expectFail` takes the
    falsifier the defect must produce and rejects BOTH `NOT-FIRED` (a green
    control) and `WRONG-FALSIFIER` (red for the wrong reason).
  * C2. `writeClass` is unconditional and first (`Verifiers.java:84`, before the
    verify at `:85`), so the bytes always reach disk. `LoadCheck` encodes its
    verdict in the exit code (0 loaded / 3 not-found / 4 ClassFormatError /
    5 VerifyError / 6 linkage / 7 other) and `Xv.rejected()` is true only for 4
    and 5, so a missing file can no longer read as a rejection. A `cf.parse`
    failure increments a separate `parseErrors` instead of mislabelling itself
    `overPool`, which had reported the wrong falsifier for JVM-003.

VERIFIED INDEPENDENTLY IN THE MAIN CHECKOUT, not from the delegate's report.
Neutering `opt.noSplit` to a no-op gives, with the repair in place:

    r7_unseen=1
    R7 NOT-FIRED: JVM-001-split did not fail with the defect reintroduced;
      the control measures nothing
    make -C spikes/classfile negative -> exit 2

Before the repair the same experiment left `r7_unseen=0` with the control still
reporting "R7 observed FAIL". `Splitter.java` was restored and the tree is clean.
`make -C spikes/classfile test` exit 0, `negative` exit 0, `joint=PASS`.

JVM-006 now records what actually happened rather than a claim:
`jvmRefused=true refusalStage=class-parser`, with the note that the truncated
bytes are refused by the class PARSER (`ClassFormatError`) and that this row
does not exercise the bytecode verifier.

TWO BOUNDS FOUND WHILE REPAIRING, which is why the joint stays PASS-WITH-BOUND
even though the artifact now derives `joint=PASS`:

  1. `Splitter.maxFieldsPerClass()` is conservative enough that JVM-003's
     unsharded class reaches only `maxPool=16381` against `POOL_MAX=65535`, so
     `overPool` is UNREACHABLE on that row in both configurations. What JVM-003
     can falsify is "the splitter shards past its own cap", not "an over-
     POOL_MAX class is rejected". Correcting it means retuning the cap or the
     generator, both frozen; it is recorded instead.
  2. No row exercises `-Xverify:all`'s BYTECODE VERIFIER on a well-formed class.
     JVM-006 is a class-parser refusal; JVM-004 is caught by the emitter before
     bytes exist. These are design bounds, not control defects.

## VERDICT CHANGES

  * `classfile`: **PASS -> PASS-WITH-BOUND**. C1 and C2 are repaired here, so the
    R7 meta-check and the fail-closed direction now hold. The bound that remains
    is the pair above: JVM-003's `overPool` is unreachable, and no row exercises
    the bytecode verifier on a well-formed class. The artifact derives
    `joint=PASS`; the joint is recorded PASS-WITH-BOUND because those two bounds
    are real and are not visible to the artifact.
  * `stack`: holds at **PASS-WITH-BOUND** now that S1 is repaired. Before the
    repair the honest reading was UNRESOLVED, because no run of that spike had
    ever been checked by anything but a human reading the text.

## NOT CITABLE in a continuation manifest

  * anything resting on "`make -C spikes/stack check` exit 0" recorded before
    this slice;
  * STACK-005 "exhaustive over all 14 transitions"; STACK-006 "N=470" without
    the 105-distinct-trace qualifier; "18 negative controls";
  * `classfile` `r7_unseen=0` AS RECORDED BEFORE THIS COMMIT (it was 0 with the
    defects neutered); "both verifiers agree" unqualified -- it holds on the
    ACCEPT side, and no row exercises the bytecode verifier on a well-formed
    class; JVM-005 as evidence of path-independence.

## Gate

`make -C spikes/reachability verify` exit 0; `make -C spikes/stack check` exit 0
with its new negative control firing. Both logs are in this directory. The root
gate result for the commit carrying these changes is recorded in the commit
itself.


## CORRECTION 2026-09-05: the cross-check widened to THREE effective keys, not seven

This package reports seven SEMANTIC_DECISION_KEYS agreeing 32/32 and presents
that as the coverage. An adversarial review showed four of the seven cannot
carry independent signal, and it is the same "re-spending a draw" error this
package correctly avoided for the eighth key.

  * `finalizers_scheduled_total` and `weak_cleared_total` are filled by the
    harness from the SAME per-pass lists as their `_now` twins
    (`CorpusCross.java:157-162`), and on the MODEL side the corpus runs one pass
    from a fresh `WeakState()`, so `total == now` there too on 32/32 graphs.
    Both sides are identical BY CONSTRUCTION; those keys can never disagree
    while their `_now` twin agrees.
  * `weak_live` and `finalizers_scheduled_now` are deterministic functions of
    `weak_cleared_now` plus static graph data, on BOTH sides.

The decisive test, run by the reviewer over all 16 `Defect` values: of 165 rows
carrying a disagreement, the number where a derived key was the ONLY signal was
ZERO.

So the effective comparison is `activated`, `rounds`, `weak_cleared_now` --
ONE key widened to THREE, not to seven.

THE WIDENING IS STILL A LARGE, REAL IMPROVEMENT: 10 of 16 defects are now
caught where only a structural argument covered them before, and the two
controls fire for the right reasons (order sensitivity moves 7 of 32 round
counts with activation unchanged; NEVER_CLEAR fails while `activated` and
`rounds` both still agree 32/32). What was wrong is the NUMBER, and the number
was the supervisor's.

Also CONFIRMED by that review, against suspicion: the sort-by-wid alignment does
not make agreement easier (the tracer has no canonical order, so insertion order
is an input and the shipped configuration is intact), and the
`productive_rounds` derivation is sound for the TRACER as well as the model --
`SemanticPass.run` exits only on `!changed` or throws at the cap, so
`productive == rounds - 1` holds by construction (`holds=32 broken=0`).
