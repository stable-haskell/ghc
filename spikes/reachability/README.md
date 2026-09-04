<!-- SPDX-License-Identifier: Apache-2.0 -->
# Reachability spike (Writer A)

Ordinary Java objects plus an explicit semantic-reachability pass.
Administrative roots (the heap registry and weak-record fields) keep
objects physically alive; they are not true semantic roots.

Not `java.lang.ref.WeakReference` (INADMISSIBLE as ephemeron proof).
Not `spikes/reachability/reference/` (independent model, other writer;
this tree must not create, read, or reconstruct that subtree).

```
make -C spikes/reachability negative   # R7: HRP-004 must fail if admin counted
make -C spikes/reachability test       # HRP-001..010 vs matrix + frozen oracle
```

HRP-001..003 observations are compared to `oracle/expected/0001/programs.json`
(read-only). A mismatch is a FINDING; the file is not edited.
