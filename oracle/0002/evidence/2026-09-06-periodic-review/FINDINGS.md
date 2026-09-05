# Periodic whole-tree review (50-commit cadence)

Triggered by `make review-status` failing: 58 commits since `review-696`,
threshold 50. Performed in a cleared context by a reviewer with no history of
this work, per the standing rule. Scope: the 58 commits, plus the machinery the
nine AC10 seam reviews would not have looked at.

## The meta-finding, which is the most valuable part

> The repeated pattern -- a defect diagnosed precisely, then repaired at one of
> two or three identical sites -- now has four instances. That is a process
> gap, not a coding one: the reviews close findings against the INSTANCE rather
> than against a grep for the CLASS.

Confirmed and acted on. A class sweep after each fix below is now the habit,
and it immediately found the storage site.

## Fixed

**The review gate could pass having measured nothing.**
`scripts/review_status.py` set `n = -1` when `git rev-list` failed, and -1
satisfies neither threshold, so it printed `commits since review: -1` and fell
through to "review gate not yet due", **exiting 0**. `stderr` was discarded.
The gate that exists to stop feature work had the exact defect this project
keeps finding. Both branches now fail closed.

**`OUT :=` ignored the environment while `EMIT ?=` honoured it.**
`OUT=/tmp/x make refuse` therefore redirected EMIT but NOT OUT, and rewrote the
108 tracked files under `observed/`; only `make refuse OUT=/tmp/x` worked.
Nothing warned. Verified before: `--dumps observed --emit <committed path>`.
After: `--dumps /tmp/xx --emit /tmp/xx/emit`. An empty `OUT` or `BUILD` is now
a hard `$(error)`, because `refuse.write_emit` would `mkdir`/`write_text`/
`unlink` at `/emit`.

**`spikes/storage/Makefile` was the unrepaired third site.** It still used the
blanket `grep -v '// String'` that ffi and stack document as having dropped
"EVERY constant-pool string line -- precisely where a reflective target lives",
and it carried NO reflective needles at all (stack has 4/6/2, ffi 2/3/1,
storage 0/0/0). Replaced with the ffi/stack allowlist scheme: exactly one log
line legitimately names a mechanism, and it names it to deny it.

Controls verified to fire, all three previously invisible:
`Class.forName` CAUGHT, `java/lang/reflect` CAUGHT, and a
`// String sun/misc/Unsafe` line CAUGHT -- the last being precisely what the
blanket filter hid. The stale-allowlist guard fires on an entry matching
nothing.

**`scripts/agent_leases.py` used `lstrip("./")`,** which strips a CHARACTER
SET, not a prefix: `.gitignore` became `gitignore`, `/etc/passwd` became
`etc/passwd`. The corruption is already committed in `state/leases.json`, lease
`0001-spikes-in-root-gate`, which records `"gitignore/"`.

## Recorded, not yet fixed

  * Four `clean` targets delete 134 tracked files between them.
  * `spikes/stack` `determinism` copies the same file twice under the gate
    runner and always prints "deterministic across two runs". Not a `check`
    prerequisite today.
  * `spikes/storage` warmed-jvm1..5 all normalise to 875 bytes, so five samples
    collapsing to one is invisible to the comparer.
  * `handoff/goal-0001/PENDING-OPERATOR-DECISION.md` asserts goal-state is
    `active`; it is `complete`.

## Reassuring negatives the review established empirically

`make ready` runs the spikes into `.gate-run/` without touching tracked
artifacts (mtimes verified). `run_spike_gates.py` is not vacuous: named gate
targets, cleared scratch, and a `required - ran` assertion.
`compare_spike_artifacts.stable()` no longer normalises anything to nothing
(smallest surviving form 175 bytes). `goal-state.json`, the goal-file headers
and `INDEX.md` agree across all goals.
