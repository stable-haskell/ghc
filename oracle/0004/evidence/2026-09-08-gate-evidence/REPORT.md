<!-- SPDX-License-Identifier: Apache-2.0 -->
# Gate evidence, and a retraction about what "gate green" meant

## Retraction

I reported "serialized gate green — rc=0, 235 tests, zero failures". **The
`make ready` run behind that claim did not complete**, and the exit-0
notification I read as its result was the **launcher shell's** exit, not the
gate's. The gate was backgrounded and the surrounding shell returned
immediately; the harness reported that shell's status. A background exit code
is not the exit code of what it launched.

**Two corrections to my own retraction**, both from the external monitor.

First, I labelled `ready26.log` "TRUNCATED" while it was still being written
by a reparented `make` (PPID 1). A log that is still growing is not evidence
of a dead run, and my process sample missed reparented children by looking
only at my own descendants. The file is preserved here in full as
`ready26-full-terminal.log`.

Second, the reason it ended is **not** a semantic regression. It ended at
`test_handoff_validate_passes`, a foundation test, because `test_sandbox.py`
changed size and hash **while the gate was hashing it** — I was editing the
file the gate was validating. The later instrumented run's rc=2 has the same
root: `validate` reported `manifest missing file …/soak-skipped-invoke-mutation.log`
and `manifest file_count mismatch`, because I added evidence files after
running `make hashes`.

Both failures are **snapshot-coherence failures caused by editing gate inputs
during the gate**, not defects in the code under test. The project's own notes
say a stale manifest has bitten three times; this makes four and five, from
one root cause I kept re-triggering by re-running a gate while still editing.

A third gate was **deliberately cancelled** (`kill -TERM` on its process
group) rather than allowed to produce a sixth invalid result. It is recorded
as cancelled and is **not** counted as a pass.

What **was** complete and does stand: a separate `make backend-tests` in the
main checkout — `Ran 235 tests, OK`, run in the foreground to completion.
That is a narrow result covering the backend suite only, not the full gate.

The re-run writes its exit status to a file only after `make ready` returns,
so a missing `gate.rc` means "did not finish" and cannot be misread as
success.

## The narrow soak controls, with their commands

These are complete and independently re-runnable.

**Clean-arm execution witness** — `backend/adversarial/Soak.java` now runs the
corpus `+#` over non-zero inputs (7, 5) in both arms and prints `invoked` and
`witness`.

```
python3 -m unittest backend.tests.test_soak -v          rc=0
  0 remaining in N=20, bounding the leak rate at ~3/20. ... ok
  Control. A soak that cannot see a leak is not an instrument. ... ok
  Witness that the clean arm RUNS the class, not just defines it. ... ok
  Ran 3 tests in 2.986s  OK
```

**Skipped-invocation mutation** — the clean-arm invoke made conditional on
`leak`, in a scratch copy, edit asserted applied:

```
python3 -m unittest backend.tests.test_soak              rc=1
  AssertionError: '0' != '20'
  Ran 3 tests   FAILED (failures=1)
```

Exactly one failure — the `invoked` witness — with the leak control and the
reclamation test still passing. Full log: `soak-skipped-invoke-mutation.log`.

Three integration errors in the first draft of this fix were caught by an
external reviewer and corrected before this run: a wrong `_soak` signature,
`setLong(1)` against a fixture where `PlantLeak` declares `SLOTS=1` (which
threw before the invocation and destroyed the leak control), and
`@SuppressWarnings("unchecked")` detaching from `main` because constants were
inserted between the annotation and the method.

## The rule this cost

Two rules, both paid for here.

**A background job's exit status is the launcher's, not the work's.** Every
gate claim needs a completion marker in the log, or an exit code written by
the job itself after it returns. The sentinel used from the third run onward
does exactly that, and it is what caught rc=2 while the harness reported 0.

**Freeze the tree before gating it.** Finish every tracked edit and evidence
addition, regenerate the manifest, then run one gate and change nothing until
it returns. Live logs stay outside the manifest — copying a growing log into
`oracle/` makes the tree incoherent with the manifest that was just built
from it. Repeating a gate while editing its inputs produces invalid evidence
every time, and it did so twice before I stopped.

`ready26-full-terminal.log` is retained as the artifact of the claim that was
wrong.
