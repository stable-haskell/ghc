<!-- SPDX-License-Identifier: Apache-2.0 -->
# Blocked-indefinitely spike (Writer A, E2)

Wait-resource half of `REACHABILITY-AND-GC.md` §5 over the existing
reachability heap/tracer types (read-only). Continuations are retained
as administrative Java objects; they are not initial semantic roots.

Does not write `spikes/reachability/` or `spikes/reachability/reference/`.
Does not select a GHC blocked-indefinitely / ThreadId / STM profile.

```
make -C spikes/deadlock negative   # R7: defects must FAIL the named assertions
make -C spikes/deadlock test       # DEAD-001..008; silent rows stay UNRESOLVED
```
