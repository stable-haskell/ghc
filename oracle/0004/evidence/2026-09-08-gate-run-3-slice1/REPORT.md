<!-- SPDX-License-Identifier: Apache-2.0 -->
# Gate run 3 — a DIFFERENT provenance failure, and a lost exit status

**This is a separate run with different failures from
`2026-09-08-frozen-gate-run/`. It is not the same flake and is not filed as
one.**

```
frozen tracked-tree sha256   18f23cbf75e53e0fe4e52f6fbe3c5fc040d5fce4099f0d941a2452b07f2e815a
gate.rc                      ABSENT -- see "lost exit status" below
watchdog                     finished-before-deadline (correct: the group did empty)
final log line               make: *** [Makefile:38: d9c-attribution-probe-check] Error 1
```

## The three failures — module slice1, not slice2

`tests/provenance/test_d9c_p0_slice1_subprocess_deadlines`, 142 tests, 1
failure + 2 errors:

* `test_leader_exits_grandchild_inherits_pipes_both_pids_group_proof` —
  empty `gc_text` parsed as int (`grandchild_pid = int(gc_text)`, line 1389)
* `test_real_subprocess_executor_emits_zero_resource_warnings` —
  `TimeoutExpired` for a 100000-byte-stdout child (line 1454)
* `test_strict_deadline_elapsed` — `0.364885875 > 0.35` seconds

The earlier preserved failure was in **slice2**
(`test_identity_verification_failure_enriches_exact_proc`, an exact-proc
retention assertion). **Different module, different assertions.** Filing
these together would manufacture a single "d9c flake" out of two unrelated
observations, which is the reasoning I already had to retract once.

**No threshold is relaxed.** `test_strict_deadline_elapsed` missed by 15 ms.
That is exactly the kind of margin it is tempting to widen, and widening it
would destroy the instrument rather than fix anything.

**Cause: UNRESOLVED, and a rerun cannot settle it.** Two candidate
contributors are *not* established: concurrent load from my own supervision
(a watchdog polling `ps` every 10s during the run), and process-group signals
I sent while it ran.

I described a subsequent gate without polling as "the experiment that
discriminates" these failures. **That is retracted.** A single passing rerun
with polling removed does not establish that polling was the cause: many
scheduling conditions vary between runs, and polling was never measured as a
contributor. The converse fails too — a rerun that failed again would not
prove polling irrelevant. Repeated full gates are not a diagnosis; they are
resampling an intermittent event under uncontrolled conditions, at ~20
minutes each.

Settling this needs a narrow controlled diagnostic with event and timing
evidence — instrument the three assertions to record what they actually
observed (the empty `gc_text`, the child's stdout drain, the measured
elapsed time against its 0.35s budget), then vary one condition at a time.
That is Goal 0020's stream and is not attempted here.

**No threshold moves in the meantime.** `test_strict_deadline_elapsed`
missing by 15 ms is the strongest temptation to widen a budget and the
clearest case where widening would destroy the instrument.

I staged **no** file under `tests/provenance/`.

## The lost exit status — my error, and its mechanism

`gate.rc` is absent although the gate ran to completion. The sentinel exists
precisely so a nonzero result is recorded; here the recording subshell was
killed before it could write.

When replacing the flawed watchdog I ran `pgrep -f 'gate-timer.sh'`. That
matches **any** process whose command line contains the string — including
the shell running my own tool call, which contained it. `ps` showed the real
watchdog at 95364 and `make ready` at 94485; `pgrep` returned **94484**, and
I killed that. 94484 was the sibling subshell holding
`{ make ready …; echo $? > gate.rc; }`.

So the gate's exit status was destroyed by a kill aimed at a process
identified by command-line substring rather than by identity. **A watchdog
reporting "finished" is not a recorded gate exit status**, and this run has
none — the log's final line is the only evidence of the outcome.

That is the fourth supervision instrument in this session to fail by
matching the wrong set: `pgrep` missing direct `unittest` runs, a `tmux`
queue read from too small a capture, a watchdog counting itself, and now a
kill by substring. Same shape every time.

**Corrected rule.** Never kill by `pgrep -f` pattern. Capture the PID at
launch (`$!`), or resolve it from `ps` output and verify the command matches
exactly before signalling.
