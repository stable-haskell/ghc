# ADDENDUM: the `stack` joint's VERDICT is a function of the host JVM invocation

2026-09-05, measured while repairing S2/S3/S4. This is worse than the S6
finding it grew out of, and it is recorded rather than repaired.

The review found that STACK-002's negative control RECORDS a different
observation depending on host stack size (`depth 2001` vs a host
`java.lang.StackOverflowError`), both of which count as fired. Measuring the
matrix showed the dependence reaches the JOINT VERDICT, not just one control's
text. Three runs per invocation, stable within each:

    -Xss512k              host StackOverflowError   exit 1   JOINT UNRESOLVED
    -Xss1m  (the Makefile's own flag)               exit 0   JOINT PASS-WITH-BOUND
    -Xss2m / 4m / 8m      "2001 at n=2000"          exit 0   JOINT PASS-WITH-BOUND
    -Xss1m -Xint          host StackOverflowError   exit 1   JOINT UNRESOLVED
    -Xss2m -Xint          host StackOverflowError   exit 1   JOINT UNRESOLVED

Mechanism. The control sets `unboundedAccel=true`, so whether the `ping`/`pong`
recursion at n=2000 fits depends on the stack size AND the frame size, and the
frame size depends on whether the method is interpreted or JIT-compiled. Under
`-Xss512k` and under any `-Xint`, STACK-001's control overflows out of the case
body; `Main.run` records `UNRESOLVED case threw java.lang.StackOverflowError`
and the joint goes UNRESOLVED.

The exit wiring added this slice behaves CORRECTLY here -- it reports the
UNRESOLVED rather than hiding it. That is the wiring doing its job. What is
wrong is the CLAIM: `JOINT stack: PASS-WITH-BOUND` is true under a particular
host invocation and is not a property of the spike alone.

Consequences, none of them repaired here:

  1. `-Xss1m` and a JIT-enabled JVM are part of this joint's declared
     environment. Any citation of the stack joint must carry them.
  2. The artifact frozen before this slice recorded the >=2m outcome, so it was
     NOT reproducible from `make run` under the Makefile's own `-Xss1m` on this
     host, before any change made here. Commit c85a4aa incidentally corrected
     it to the `-Xss1m` outcome.
  3. `results/stack-cases.txt` embeds an ABSOLUTE path to
     `oracle/0001/contract.json` on line 1, so merely running the spike from a
     different checkout rewrites the tracked file. Together with (2) this is
     the tracked-artifact question in its sharpest form: this file cannot be a
     stable tracked artifact as currently produced.

OPERATOR DECISION REQUIRED. Either `-Xss` and the JIT mode become a declared,
asserted part of the spike's environment (the spike checks them and reports
UNRESOLVED with a named reason when they do not hold), or these result files
stop being tracked and become regenerated evidence referenced by hash from an
evidence package. Both are defensible; the current state -- a tracked file whose
content depends on the host and whose joint verdict can flip to UNRESOLVED -- is
not.

NOT CITABLE: `JOINT stack: PASS-WITH-BOUND` without naming the invocation it
was measured under.
