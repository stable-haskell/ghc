<!-- SPDX-License-Identifier: Apache-2.0 -->
# ERRATA — the reachability repair broke the deadlock build, and no gate could see it

`ac6: false`. Supervisor error number four, and the one an adversarial reviewer
was explicitly asked to predict.

## What broke

`1e7ccbb` added `spikes/reachability/src/ghcjvm/reachability/Defect.java` and
made `SemanticPass.java` reference it. `spikes/deadlock/Makefile` pins an
EXPLICIT list of borrowed reachability sources and did not include it:

```
../reachability/src/ghcjvm/reachability/SemanticPass.java:65: error: cannot find symbol
26 errors
```

**`spikes/deadlock` did not compile at HEAD.** The joint could not be graded,
re-verified, or falsified — including the ERRATA's own claim that DEAD-002 now
passes.

## Why nothing caught it

`make ready` returned 0 twice over the broken state, because the root gate ran
**no spike at all**. `check` had fifteen prerequisites and not one of them
compiled or executed `spikes/*`.

Every spike verdict in Goal 0001 was therefore produced by running a spike's own
Makefile by hand. Nothing in the repository's gate ever built them. That is the
same "instruments are not under the gate" pattern as the ffi spike having no
`System.exit`, and it is the more serious instance: that gate could not report a
failure, this one was never invoked.

## Fixes

**1. One line.** `Defect.java` added to `spikes/deadlock/Makefile`'s
`REACH_TYPES`. The spike compiles and runs again.

**2. A root gate that runs every spike.** New `spikes-build-check`, iterating
`spikes/*/` and running each through ITS OWN gate target.

**It is NOT yet a prerequisite of `check`, deliberately.** The first version was
wired in, and an adversarial reviewer caught three defects in it before it
landed:

- `make test || make run` ran the WRONG target for half the spikes. `ffi`,
  `stack` and `storage` have no `test`, so they fell through to `run` — which
  for `ffi` skips `forbidden`, the bytecode gate enforcing no Unsafe/JNI/
  StackWalker. `reachability` has `test` and `verify`, and got `test` — skipping
  the 18 R7 controls and the mutation harness that `1e7ccbb` had just added. The
  gate would have run neither of the things this errata exists to protect.
- `test || run` swallows a red `test` for any spike having both, and
  `>/dev/null 2>&1` discarded every diagnostic.
- **Wiring it into `check` before FFI-005 is repaired converts a spike-local
  flake into a repo-wide one.** The reviewer measured `spikes/ffi` failing a
  GRADED assertion in 4 of 85 runs (~4.7%) on a start-order race, so root
  `make check` / `make ready` would have gone red roughly 1 run in 21. It also
  dirties the tree on every invocation, because some spikes write tracked result
  files containing PIDs and SIGSEGV addresses.

Now each spike runs its own gate (`check`, else `verify`, else `test`), failures
propagate with the spike and target named, and the target waits outside `check`
until FFI-005 is repaired and the tracked-artifact question is settled.

**This is the fix for a missing gate very nearly shipping as a flaky gate** —
which would have been worse than the gap it closed, because a gate that fails
randomly teaches people to ignore it.

Negative-controlled, and the first attempt at that control was itself vacuous —
a `sed -i ''` invocation errored, nothing was broken, and the gate passed
trivially. Redone properly:

```
break spikes/deadlock/Makefile  -> make spikes-build-check exits 2
                                   "SPIKE FAILED TO BUILD/RUN: spikes/deadlock/"
restore                         -> exits 0, "spikes: all build and run"
```

A gate never observed failing is not a gate. This one has been, in both
directions.

## DEAD-004 regraded, and a fiat pass caught in the act

With the build restored, DEAD-004 was still graded against S-3 — which is
WITHDRAWN. The first correction attempt wrote:

```java
boolean specSilent = true;
boolean pass = specSilent || (tidLive && !blocked);
```

That made the row **PASS** and turned the joint green. It is precisely the
weakening this goal forbids, and it was one commit from shipping.

Corrected to the mechanism the spike already had — `"UNRESOLVED"` with a named
silent document, the same shape DEAD-002/004/005 used before any profile
existed:

```
DEAD-004 status=UNRESOLVED spec=silent
  silent_document=SELECTED-SEMANTICS.md S-3 WITHDRAWN (no thread-handle-root
  profile is selected); REACHABILITY-AND-GC.md section 3 defers to
  'the selected semantics'
determined_fail=0 unresolved=1 of 8   joint=UNRESOLVED
```

`deadlock = UNRESOLVED`, which is what the review said it should be — reached by
marking the row unresolved, not by making it pass.

## The pattern, stated plainly

Four supervisor errors now: a false N=32 bound; a cold-JVM hypothesis that was a
thread-ordering race; a commit on a red gate; and S-2/S-3 measured from probes
whose construction made the interesting outcome unobservable. This is the fifth,
and its shape is different: not a wrong measurement but a **cross-spike
regression that no gate could observe**.

The common thread is not carelessness in any single step. It is that the
verification instruments were themselves outside the verified set — the gate that
returned 0 unconditionally, the census that grepped a literal string, the probe
that never formed a cycle, the control that never ran. `spikes-build-check` moves
one class of instrument inside the gate. The others named in the review are still
outside it.
