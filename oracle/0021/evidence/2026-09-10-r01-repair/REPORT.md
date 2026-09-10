<!-- SPDX-License-Identifier: Apache-2.0 -->
# R01 closed — the function named a group and measured its leader

`process_group_alive(pid)` was `ps -p <pid>`, which queries **one process id**.
The name states a property about a process *group*; `ps -p` is a proxy for that
group's **leader**, and a leader can exit while its group keeps running.

So a child that forked a same-group sleeper and exited zero produced
`exit_code=0`, `stop_reason=None`, and a report that the group was absent —
while `ps` still listed the sleeper in that group. That is how a runaway
survives a *successful* agent completion, holding file handles, mutating a
worktree, and consuming resources outside accounting.

## The repair

`process_group_members(pgid)` takes a real census — `ps -eo pid=,pgid=`, rows
filtered by pgid — and `process_group_alive` is true while any member remains.

Callers create children with `start_new_session=True`, so the leader's pid **is**
the pgid, and it stays the pgid after the leader is reaped. That matters: the
question is asked precisely when the leader is gone, which is exactly when
`os.getpgid` can no longer answer it.

**A census that cannot be taken is not an empty census.** `process_group_members`
raises rather than returning `[]`, and `process_group_alive` answers **True** on
that failure. Failing toward "still running" costs a wait; failing toward "gone"
is the finding.

## Coverage

    before repair:  Ran 2 tests ... FAILED (failures=1)
    after repair:   Ran 13 tests ... OK

* `test_a_live_group_member_is_not_reported_absent` — negative control, red
  before and green after. Forks a leader that exits 0 leaving a sleeper.
* `test_an_empty_group_is_still_reported_absent` — **positive control**, green
  in both directions, so the repair cannot be "always return True".

The eleven pre-existing tests in the module were not modified and still pass,
including two that assert `assertFalse(process_group_alive(...))` after a
process-cap termination — those would fail if the new census over-reported.

## Bounding

The negative control forks a process that outlives its leader, so it is bounded
twice: the sleeper carries its own 5-second lifetime **and** the group is
`SIGKILL`ed in a `finally`. It also `skipTest`s rather than asserting if the
forked group did not outlive its leader on this host, so it cannot pass or fail
for a reason other than the one it names. Verified after the run: no matching
process survives.
