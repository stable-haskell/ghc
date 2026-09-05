<!-- SPDX-License-Identifier: Apache-2.0 -->
# Blocked-indefinitely spike (Writer A, E2)

Wait-resource half of `REACHABILITY-AND-GC.md` §5 over the existing
reachability heap/tracer types (read-only). Continuations are retained
as administrative Java objects; they are not initial semantic roots.

Does not write `spikes/reachability/` or `spikes/reachability/reference/`.
Does not select a GHC blocked-indefinitely / ThreadId / STM profile.

```
make -C spikes/deadlock check      # the gate: test + negative (root spikes-build-check picks this)
make -C spikes/deadlock test       # DEAD-001..008; silent rows stay UNRESOLVED
make -C spikes/deadlock negative   # R7: each defect must FAIL its row ON ITS OWN FALSIFIER
```

`negative` is not satisfied by a row merely reaching `status=FAIL`: the run must
also have observed the falsifier the reintroduced defect is supposed to induce.
`NOT-FIRED` and `WRONG-FALSIFIER` both count towards `r7_unseen`.
