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

---

# Isolated rate measured: 2 in 8, and §12a's framing was wrong

Eight consecutive isolated `make d9c-attribution-probe-check` runs at
`25c4a5b5`:

```
1 clean   2 clean   3 clean   4 clean
5 FAIL  test_identity_verification_failure_enriches_exact_proc   (mode 1)
6 clean   7 clean
8 FAIL  test_darwin_leader_exit_with_live_descendant_via_stable_path  (mode 3)
```

**2 of 8 = 25% in isolation**, and both modes appear.

## The correction

`§12a` records mode 1 at **0/32 isolated** and describes the population as
tests that *"never reproduce in isolation at any load"*. That framing is now
wrong: mode 1 reproduced in isolation on draw 5.

The two measurements are not in conflict — 0/32 bounds the rate at ~3/32 ≈ 9%,
and a later 1/8 is consistent with that. This is the rule of three doing its
job in the direction it is usually quoted for: the earlier zero **bounded** the
rate and never established it, and the prose that turned "0/32" into "never
reproduces in isolation" is what needed correcting, not the number.

## Consequence

The gate's ~25% failure rate is **not** a property of running the full
`check-report`. It is the same rate in isolation. Every hypothesis that
depended on cross-check interaction — including my own, twice — was explaining
a phenomenon that does not require the gate at all.

---

# Fixed, and measured — with the honest bound

The leader now waits for the marker it is the precondition for, in **both**
modules that build this script (`test_d9c_p0_slice2_parent_red_characterization`
and `test_d9c_p0_slice2_stable_supervisor`):

```python
# was: os._exit(0) immediately after the fork
_d = time.time() + 10.0
while time.time() < _d:
    try:
        if open(pid_path).read().strip():
            break
    except OSError:
        pass
    time.sleep(0.01)
os._exit(0)
```

## Result

```
before the fix   2 failures / 8 draws   (25%, both modes)
after the fix    0 failures / 12 draws
```

## What that does and does not establish

**Does not:** establish zero. The rule of three bounds the rate at ~3/12 = 25%,
which on its own says nothing at all.

**Does:** support improvement, by the sharper test. If the rate were still 25%,
the chance of twelve consecutive clean draws is `0.75^12 = 3.2%`. That is
evidence, not proof.

I am stating both because this investigation has twice recorded a clean run of
draws as an exclusion and been wrong — 0/8 read as "excluded" when it carried a
10% probability, and 0/32 read as "never reproduces in isolation" when a later
draw reproduced it. The bound and the likelihood answer different questions and
both belong here.

**The real test is the gate over time.** Mode 1 (`retain_incomplete` at line
4555) is untouched by this fix and remains open; it fired on draw 5 of the
before-set and is not explained by the fixture race.

---

# Cumulative after the fix: 0 in 18, and the gate came back 18/18

Six further isolated draws, all clean, taken after the full gate reported
`d9c-attribution-probe-check PASS` — because one green gate run is one draw,
not a rate, and this investigation has twice mistaken the two.

```
before the fix   2 failures /  8 draws   (25%)
after the fix    0 failures / 18 draws
```

Both statistics, because they answer different questions:

* **Rule of three** — 0/18 bounds the rate at ~3/18 ≈ **16%**. On its own that
  is uninformative: it does not even exclude the pre-fix 25%.
* **Likelihood** — if the rate were still 25%, eighteen consecutive clean draws
  has probability `0.75^18 = 0.6%`.

So: strong evidence the fixture race was the dominant mode, and **still not
zero**. Mode 1 (`retain_incomplete` refusing at branch 8 with
`sole_wait_claimed=True, wait_invoked=False`) is untouched by this fix and
remains open with an exact diagnosis.

The first full gate of this session to report **18/18** did so with this check
green. That is worth one line and not more: it is the nineteenth draw.
