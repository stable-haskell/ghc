# The d9c subprocess suite is load-sensitive, and `make ready` is therefore not
# a trustworthy signal while other agents are running

2026-09-05. Recorded after the third occurrence, because it has now caused one
commit on a red gate and nearly caused a second.

## Observations

Three separate red `make ready` runs, each a DIFFERENT test in the d9c
subprocess / process-group suite, each 5/5 GREEN when re-run in isolation on the
same tree:

  1. (earlier, commit c6a7f2c) an unrelated d9c test; green on retry.
  2. `tests.provenance.test_d9c_p0_slice2_parent_red_characterization`
     `ParentLegacyD9cBehavioralRedTests.test_d9c_check_leader_exit_reaps_group_before_return`
     -- "grandchild pid marker never written". Load average at failure: ~53.
     Isolation: 5/5 pass.
  3. `tests.provenance.test_d9c_p0_slice1_subprocess_deadlines`
     `FourthReviewExecutorTests.test_continuous_stdout_stderr_writers_beyond_pipe_capacity`
     -- `assertTrue(result.reaped)` false. Isolation: 5/5 pass.

Common shape: all three concern process-group reaping or child-process timing.
The staged changes in cases 2 and 3 touched ZERO files under `tests/provenance/`
or anything d9c -- case 2 was markdown plus SHA256SUMS, case 3 was
`spikes/storage/`. A causal link is not merely unproven; the changed files
cannot reach that code.

## What this means for the gate

`make ready` under concurrent agent load is a NOISY INSTRUMENT for this suite.
A red result is not evidence of a regression until the failing test has been
re-run in isolation, and a green result under load is correspondingly weaker
than a green result on a quiet machine.

This does NOT license ignoring a red gate. It licenses exactly one thing:
re-running the specific failing test in isolation BEFORE concluding anything,
and recording both numbers.

## Process failure this caused, recorded rather than buried

In case 2 the supervisor committed on the red gate. The mechanism was a
supervisor error, not a tooling one:

  * the background gate wrapper is
    `make ready > log 2>&1; echo "READY_EXIT=$?" > exit; cat exit`,
    so the TASK's exit code is always the `cat`'s. The harness notification
    read "completed (exit code 0)" while `make ready` had exited 2;
  * the supervisor combined the exit check and the commit into one command and
    dropped the `if [ $R -eq 0 ]` guard that exists for precisely this.

Both rules are reinstated: read the `READY_EXIT=` line, never the task
notification's exit code; and commit only inside an explicit
`if [ $R -eq 0 ]`.

## Not fixed here

Whether the three tests should be hardened against load, marked as requiring a
quiet machine, or left alone is not decided. They are testing real timing
properties of process-group reaping, and a test that only passes on an idle
machine may be reporting something true about the system under load. That is an
operator question, and this finding is the evidence for it.
