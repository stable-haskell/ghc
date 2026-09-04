<!-- SPDX-License-Identifier: Apache-2.0 -->
# Reachability spike (Writer A)

Ordinary Java objects plus an explicit semantic-reachability pass.
Administrative roots (the heap registry and weak-record fields) keep
objects physically alive; they are not true semantic roots.

Not `java.lang.ref.WeakReference` (INADMISSIBLE as ephemeron proof).
Not `spikes/reachability/reference/` (independent model, other writer;
this tree must not create, read, or reconstruct that subtree).

```
make -C spikes/reachability verify     # test + negative + mutants
make -C spikes/reachability test       # HRP-001..010 + HRP-A09 vs matrix + oracle
make -C spikes/reachability negative   # R7 gate; asserts r7_unseen=0
make -C spikes/reachability mutants    # mutate the shipped source; report survivors
```

`negative` is the FREEZE-CRITERIA R7 gate. Every `Defect` constant is injected
into the row whose assertion guards it; that row must FAIL with the defect on and
PASS with it off. A declared defect with no control is itself a failure.

Two limits, recorded here because they are easy to misread as results.

**HRP-007 and HRP-008 are VACUOUS with respect to host GC.**
`registry().size()` on a strongly held `ArrayList` cannot change and
`System.gc()` cannot perturb a strongly held graph, so `recordsAvailable` and
`stable=true` are true by construction, and HRP-008's `rule-of-three-bound`
bounds nothing -- the 32 draws are not draws. The `drop-admin-retention`
controls model the ABSENCE of administrative retention: they are evidence about
the detector, never about the host collector. Under the `WeakReference`
prohibition this tracer has no admissible way to exhibit a real host-GC loss.
The assertions are left in place, labelled `VACUITY=` in the outcomes artifact;
replacing the rows is a governor decision.

**Mutants R05 and R12 are EQUIVALENT, not survivors.** Exactly-once clearing is
protected by two redundant guards, so no single-point mutation of it changes any
behaviour and none is killable by any test. R15 removes both at once and is
killed by HRP-005. `mutants.json` records the argument.

HRP-001..003 observations are compared to `oracle/expected/0001/programs.json`
(read-only). A mismatch is a FINDING; the file is not edited.
