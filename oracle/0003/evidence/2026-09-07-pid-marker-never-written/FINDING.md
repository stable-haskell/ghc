<!-- SPDX-License-Identifier: Apache-2.0 -->
# The pid-marker flake: the race is in the fixture, and it is visible in its own source

Two tests failed together in the `check-report` run at `25c4a5b5`, in **two
different modules**, with two different messages and one cause:

```
tests/provenance/test_d9c_p0_slice2_stable_supervisor.py:858
  ValueError: invalid literal for int() with base 10: ''

tests/provenance/test_d9c_p0_slice2_parent_red_characterization.py:148
  AssertionError: grandchild pid marker never written at …/tmp8ok19fch.pid
```

They differ only in **how they look**: the second polls for 2.0 s before
failing, the first reads immediately. Same condition, two spellings.

## The mechanism, from the fixture's own source

`_leader_exit_with_descendant_script` builds the supervised program:

```python
pid = os.fork()
if pid == 0:
    signal.signal(signal.SIGHUP, signal.SIG_IGN)
    signal.signal(signal.SIGTERM, signal.SIG_IGN)
    open(pid_path, 'w').write(str(os.getpid()))   # <- the grandchild's write
    time.sleep(60)
os._exit(0)                                        # <- the leader, IMMEDIATELY
```

The leader calls `os._exit(0)` **unconditionally and at once**. Nothing
sequences the grandchild's write before that exit.

The supervisor's contract is to reap the process group before returning. The
grandchild ignores `SIGTERM`, so reaping it requires `SIGKILL`. That gives a
straightforward race:

> **grandchild reaching its `open(...).write(...)`**
> **versus**
> **the supervisor's kill, which starts the moment the leader exits.**

Under load the forked child is slower to be scheduled, the kill lands first,
and the marker is never written. The 2.0 s poll in the second test is what
makes this conclusive: it is not a sub-second read-before-write race on a file
that *was* written — after two seconds there is still nothing, because nothing
ever wrote it.

## What this corrects

**H9 called this "a read-before-write race on a grandchild's startup."** That is
wrong in an important way: the file is not written late, it is **not written at
all**. The distinction matters because the first framing suggests fixing the
reader (poll longer), and the second says the writer never ran.

**It is a fixture race, not a product defect.** The supervisor is doing exactly
its job. The test's script does not guarantee its own precondition.

## Not fixed

The repair is to make the leader wait until the marker exists before exiting —
a change to the test fixture, which the standing rule reserves to the operator.
Filed under decision 16, whose scope this widens again: instrumenting the reaper
slot would not have found this, and neither would draining slots per test.

## Status of the wider population

This accounts for **two** of the five catalogued modes. It does not explain
mode 1 (`retain_incomplete` returning False at line 4555), which fired on the
very next run. Those remain separate until something links them, per the
caution §12a set and every round since has justified.
