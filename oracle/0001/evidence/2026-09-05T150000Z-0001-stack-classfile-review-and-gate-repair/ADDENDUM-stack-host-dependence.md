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


## CORRECTION 2026-09-05: this addendum overstated the pre-fix stability

The table above reports `-Xss1m -Xint` and `-Xss2m -Xint` as host
StackOverflowError / exit 1 / JOINT UNRESOLVED, and describes the matrix as
"three runs per invocation, stable within each".

That is not reliable. A later measurement found `-Xss1m -Xint` producing
JOINT PASS-WITH-BOUND at exit 0 on this same host: whether the ping/pong
recursion at n=2000 overflows under the interpreter is NOT guaranteed, and the
three runs recorded above happened to fall on one side of it.

The correction makes the environment defect WORSE, not better. Before the
declared-environment check, the joint verdict under `-Xint` was
NONDETERMINISTIC -- sometimes PASS-WITH-BOUND, sometimes UNRESOLVED via an
escaped StackOverflowError. A verdict that varies run to run on identical flags
is a stronger reason to assert the environment than a verdict that is merely
wrong on some hosts.

RESOLVED. `HostEnv` now measures the effective stack size and JIT mode at
runtime, and the spike refuses to grade outside declared support. Measured in
the main checkout after the repair:

    -Xss1m JIT      support=inside    JOINT PASS-WITH-BOUND   exit 0
    -Xss1m -Xint    support=outside   JOINT UNRESOLVED        exit 1
    -Xss512k        support=outside   JOINT UNRESOLVED        exit 1

with the reason NAMED in the artifact -- "environment outside declared support:
measured ... vs required ..." -- and ZERO escaped StackOverflowErrors in either
out-of-support arm. The failure mode is now a deliberate null rather than a
crash that happens to produce one.

Declaring JIT-on as required NARROWS the claim; it does not widen it. The
`-Xint` run that happened to pass is not treated as the joint's environment.
