<!-- SPDX-License-Identifier: Apache-2.0 -->
# `make ready` rc=0 with all seven stranded HIGHs repaired

> **Re-run at the round-2 pin. The digest collision happened a THIRD time.**
> `scripts/agent_supervisor.py` is pinned by sha256 in five Goal 0020 records,
> and every repair to it makes them stale — `a1246e14` → `ab5beed5` → `3948d178`
> across the H1, M-A and round-2 fixes. Each time the gate went deterministically
> red and each time I found out late, because the only guard lived in
> `tests/provenance`, which `make ready` runs and `make foundation-tests` does
> not — and between edits I run the latter constantly and the former rarely.
> `tests/foundation/test_pinned_runner_digests_track_the_tree.py` now moves that
> signal into the suite that runs after every edit, calling the same
> `runner_supervisor_hashes()` rather than re-implementing it. Three occurrences
> is a process defect, not carelessness, and it needed a structural fix.

    make ready   rc=0   "ready: scaffold gates and spike gates passed"
    FAIL/ERROR lines in the whole log: 0

Run from the MAIN tree on a **clean** working tree, at the commit that records
the clearance remediation. Exit code captured into its own file, without a
pipeline.

## Why the earlier run was rc=2, and what fixed it

The first post-repair gate was rc=2 with four failures in
`test_d9c_one_shot_execution_clearance` — **not** the intermittent mode-1
failure. R01 changed `scripts/agent_supervisor.py`, one of four files pinned by
digest in Goal 0020's one-shot execution-clearance package. Recording that
divergence, by an explicit invalidating revision to this goal's scope, closed it.

## A trap worth recording

Two intermediate runs were rc=2 at `validate` with **zero** FAIL/ERROR lines,
and neither was a real failure: writing `ready.log` into the tracked tree
changes the manifest **while the gate that checks the manifest is running**. The
gate was failing on the evidence of itself.

The order that works: run with output to a path outside the repository, then
copy the log in, then `make hashes`, then commit. Same shape as *add, then hash,
then add the manifest* — the artefact must be in place before the hashes are
taken, and never while the check is in flight.

## Standing bound

`make ready` contains `d9c-attribution-probe-check`, which contains the open
mode-1 failure. Green is the **majority** outcome at its rate, so this is
evidence the tree can pass, not that it passes deterministically. Nothing in
this goal changed that rate, and the contract decision it waits on is untouched.
