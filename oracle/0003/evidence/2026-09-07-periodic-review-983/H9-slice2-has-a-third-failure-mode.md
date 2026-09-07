<!-- SPDX-License-Identifier: Apache-2.0 -->
# H9 — slice2 has a third intermittent failure, and "one defect" was premature

`make ready` at `23f78086` returned rc=2 on `d9c-attribution-probe-check`:

```
ERROR: test_darwin_leader_exit_with_live_descendant_via_stable_path
  test_d9c_p0_slice2_stable_supervisor.py:858
    grandchild_pid = int(Path(gc_pid_path).read_text(...).strip())
ValueError: invalid literal for int() with base 10: ''
```

The pid file was **empty** when read.

## Correcting my own conclusion

Commit `11b06c45` said, of this module:

> So there is one defect -- a reaper slot that intermittently fails to drain --
> and line 4555 is only where it surfaced six times.

That was premature. Three distinct intermittent modes are now observed in
`test_d9c_p0_slice2_stable_supervisor`:

| | mode | mechanism |
|---|---|---|
| 1 | line 4555, `retain_incomplete(proc)` returns False, ×6 | leaked reaper slot |
| 2 | `OwnedClientCleanupIncomplete` + `tearDownModule` | leaked reaper slot |
| 3 | **empty pid file, `int('')`** | **read-before-write on a child's pid file** |

Modes 1 and 2 share a mechanism and the module's own teardown guard evidences
it. Mode 3 does not fit it: an empty pid file is a write/read race on a
grandchild's startup, not slot state.

**What is true:** the module has multiple races around child-process lifecycle,
and the leaked slot explains two of the three observed modes.

**What I claimed:** one defect, with line 4555 as its face. That over-unified
on two data points, which is the same error this investigation has now made
three times — adopting the tidiest explanation available before the evidence
was in. The correction rate here is the finding: every narrowing I have made
about this module has been too narrow.

## Consequence for the gate

`make check-report` was **17/17 rc=0** at `fbff29cb`, and `make ready` was
rc=2 at `23f78086` minutes later, on the same module, from a mode never seen
before. Any single green run of this gate is a **sample**, not a state. That is
already recorded in §12a; this is the third independent confirmation.

Filed under decision 16, whose scope widens: instrumenting the leaked slot
would not have caught mode 3.
