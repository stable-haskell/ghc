# The adversarial review behind 614181b5, and the five defects it found

This record exists because the final review observed that
`grep -rn VMOptionsFile oracle/0001/evidence` returned NOTHING: the review that
drove `614181b5` -- the largest instrument repair of this goal -- had no
evidence package. The commit message described the findings; the tree did not
record them.

## Scope

A read-only adversarial review of every repair made on 2026-09-05, with the
supervisor's own cross-check widening placed FIRST on its suspicion list. It
found five defects. Three were SEV-1, and TWO OF THOSE were fresh instances of
the exact defect class that morning's headline commit (`c85a4aa`) was written to
eliminate.

## SEV-1 (a): `HostEnv` read a declaration and called it a measurement

`HostEnv.measure()` parsed `-Xss` and `-XX:ThreadStackSize=` out of
`RuntimeMXBean.getInputArguments()`. The evidence addendum claimed it "measures
the effective stack size and JIT mode at runtime". It did not.

`-XX:VMOptionsFile` is a plain product flag whose contents reach that list but
are applied AFTER the launcher creates the main thread, so the reported value
and the real stack diverge. Defeated in BOTH directions, real main-thread depths
measured by recursion probe:

    -Xss256k                              reports 256k, outside   depth 1479   correct
    -Xss256k -XX:VMOptionsFile(-Xss1m)    reports 1m,   INSIDE    depth 1479   GRADES ANYWAY
    -Xss1m                                reports 1m,   inside    depth 19743  correct
    -Xss1m  -XX:VMOptionsFile(-Xss512k)   reports 512k, OUTSIDE   depth 20662  SPURIOUS UNRESOLVED

The first is the failure the guard exists to prevent: with `support=inside`
printed, STACK-001 and STACK-002 both threw `StackOverflowError` and `Main.run`
swallowed them into `UNRESOLVED case threw ...`.

REPAIRED by removing the dependency rather than detecting the attack. Grading
runs on a thread the spike CREATES at the declared size, and `HostEnv` measures
THAT thread by running the suite's deepest uncaught recursion and requiring it
to sustain. Both VMOptionsFile directions now measure identically. Guard proven
non-vacuous: `--r7-grading-stack-bytes=262144` gives `sustained=no`,
`nested-java-frames=overflowed`, `support=outside`, exit 1.

## SEV-1 (b): `make forbidden` -- two more holes and two false claims

  * `Runtime.getRuntime().load(...)` is the same mechanism as `System.load` and
    matched NO needle. Verified: exit 0 with `java/lang/Runtime.load` in the
    bytecode.
  * The allowlist was a SUBSTRING filter (`grep -vF -f`), not the "byte for
    byte" match the commit message claimed. Prefixing an allowlisted sentence to
    a hostile constant hid three forbidden names on that line at exit 0.
  * "Editing a log string turns the gate red" held only for INTERIOR edits;
    APPENDING kept it green.

REPAIRED: whole-line regexes with `grep -vE -f`, end-of-line anchored, plus a
STALE ALLOWLIST ENTRY check. Five mutations go 0 to 2; clean tree stays 0. The
same JNI needle was closed in `spikes/ffi`.

## SEV-1 (c): DEAD-004's control was gated on its own injected flag

    boolean pass = tidLive && r.marked(fiber) && !blocked && !resourceOnly;

`&& !resourceOnly` made the status a function of the SWITCH, not the
measurement. Neutralising the defect while leaving the flag set still printed
`blockedDelivered=true` over a run that OBSERVED `false`, still gave
`r7_unseen=0`, still exited 0. This is the identical shape `c85a4aa` had swept
out of `spikes/classfile` the same morning.

REPAIRED, and the same shape was found and removed in DEAD-005 through DEAD-008.
With it gone the control reports NOT-FIRED, `r7_unseen=1`, exit 2.

## SEV-2 (d): `Chk.control` never checked WHY an assertion lapsed

It recorded `fired` whenever the guarded assertion merely stopped holding --
the `WRONG-FALSIFIER` hole `c85a4aa` closed in classfile, left open across all
TWENTY control sites in `spikes/ffi`. Replacing the FFI-007 defect branch with
"never start B at all" -- no throwTo, no race, nothing induced -- still yielded
`fired`, `controls_vacuous=0`, PASS-WITH-BOUND, exit 0.

REPAIRED with an expected-falsifier parameter and a WRONG-FALSIFIER verdict.
That mutation is now rejected, and a second defeat found the same way is closed.

## SEV-2 (e): three spikes' R7 controls were run by NO gate

The root selector picked `test` for `classfile` and `deadlock`, which omits
`negative`; `storage`'s `check` omitted `fault`. So the controls repaired
earlier that same day were in no gate at all. All three now have a `check` that
includes them.

## What the reviewer did that the supervisor had not

  * took every "before" number by building PRISTINE HEAD via `git archive`,
    rather than reading the old code;
  * ran a 30-run probe on its OWN new control and caught its own falsifier
    failing 3/30, then replaced it with a causally forced one (30/30);
  * reported blocker 1 as UNRESOLVED FOR INSUFFICIENT N -- 0/30 bounds at ~0.10,
    wider than a previously reported 4.7%, so it neither reproduces nor refutes.

## DEAD-003, restated by measurement

The justification recorded in `705d7a04` was WRONG. Seven DEAD rows are
unchanged, but not "because they have no ThreadId root": over 140 traced wait
evaluations, FOUR mark the fiber with no ThreadId anywhere in the heap, DEAD-003
among them, via the wait-edge fixpoint from a semantically-rooted MVar. The rows
are unchanged because of their RESOURCE -- 133 have resource and fiber both
unmarked, 5 have the resource marked, and exactly 2 of 140 differ between the
old and new predicates, both DEAD-004.

Consequence stated plainly rather than implied: on all 138 paths reaching the
shipped predicate, `marked(resource)` implies `marked(fiber)`, so the resource
conjunct is DEAD CODE in this corpus. It is kept because it is the correct S-6
rule, not because this corpus exercises it.
