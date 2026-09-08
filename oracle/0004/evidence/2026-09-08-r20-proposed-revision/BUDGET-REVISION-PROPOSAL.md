<!-- SPDX-License-Identifier: Apache-2.0 -->
# Budget revision — the exact goal amendment, and the exact runs

## The amendment, stated as text to be committed BEFORE any run

This proposal does **not** itself raise the cap. `RESOURCE-BUDGETS.md`
requires a committed goal revision made beforehand. The exact amendment
asked for, to be added to `goals/0004-jvm-bytecode-backend-kernel.md` under
**Resource budget**:

> Invalidating revision 2 (2026-09-08). The one-infrastructure-retry
> allowance for this goal is raised by **one supervised verification job**,
> spendable only on the sequences named in
> `oracle/0004/evidence/2026-09-08-r20-proposed-revision/BUDGET-REVISION-PROPOSAL.md`.
> It may not be spent on `make ready`, `make check`, or a discovery sweep.
> The job is bounded at **3030 seconds of wall clock**, measured from the
> wrapper's start to its exit: 2700s external TERM plus a 60s KILL grace for
> the driver, then 240s plus a 30s KILL grace for the cleanup reaper. That
> number is the whole of what is asked for; the driver's internal 2400s
> aggregate and 180s cleanup budget sit inside it.
> No acceptance criterion, threshold or classification changes.

Until that text is committed, no run below is authorised.

## Correction to an earlier overstatement

An earlier draft said every prior R06 result was an ImportError. That
overstates what is known. **Three** errors are retained and diagnosed in
`narrow.log` — `test_corpus_lower`, `test_admit` and one in `test_lower`,
all `ImportError` from an export lacking `patches/ghc/{corpus,jstg,adapter}`.
The **broad** run reported `FAILED (errors=4)` and its four tracebacks were
**discarded by the pipe to `tail`**. Those four are unknown, not diagnosed.

## Supervision — one aggregate deadline, not per-run caps

**The job is one aggregate wall deadline, not "any number of separately
capped runs".** An earlier draft put `timeout 900` on each invocation and
called that a single bounded job; three invocations under independent 900s
caps is up to 2700s of work plus export and Nix startup, which is not what
"one job" means. The amendment asks for one deadline covering everything.

* **Aggregate deadline: 2400s**, measured from driver start and covering
  `git archive`, `nix develop` startup, every invocation in the sequence,
  and cleanup. Not per-run.
* **Invocation count**: Sequence A = 1, Sequence B = **3**, Sequence C = **4**
  test processes. The control is not one invocation: it is a named negative
  and a named positive, run separately so one outcome maps to one test. An
  earlier draft said 4 for C and I retracted it as "arithmetic I did not
  check" — the retraction was the error; 4 was right.
* **Enforcement**: an out-of-session watchdog sends `TERM` to the driver's
  process group at the deadline, waits **30s**, then `KILL`. The watchdog
  runs in its own session and excludes its own PID — both defects were hit
  earlier in this session.
* **Child exit** captured directly, never a pipeline's.
* **Full logs retained.** No `tail`, no truncation.
* **Offline**, with the declared sanitized child environment.

## The driver — rejected once, rewritten

**Withdrawal.** The first driver was presented as enforcing the stated
supervision and did not. Static review found six defects, every one a repeat
of something already hit in this session. It is retained at
`superseded/driver-REJECTED.md`:

1. it never put the work in its **own session/group**, so
   `killpg(getpgid(pid))` could have signalled the caller's shared group;
2. it polled the **leader PID only** — leader exit with live descendants
   reads as finished, which is catalogue **R01** exactly, and after `TERM`
   it re-derived the PGID from a possibly-dead leader, so `KILL` could be
   skipped and descendants orphaned;
3. `t0` was set **after** archive, preflight and patching, so the "aggregate"
   deadline excluded setup — and `time.time` is not monotonic;
4. `set -e` meant `wait "$DRIVER"; echo "$?"` **exited before recording** a
   nonzero status;
5. `seq_A.sh`/`seq_B.sh`/`seq_C.sh` did not exist, `C` had no `case` arm, and
   the sequence prose re-exported and re-applied patches the driver had
   already applied;
6. no `--offline`, no sanitized environment, the watchdog was never joined,
   and cleanup was prose only.

`run_bounded.py`, in this directory, is the rewrite. It is **unexecuted, NOT
READY, and under independent static review.** Compilation establishes syntax,
not supervision — the same conflation that got the first driver rejected.

**Blocking defects already found in it by that review, before it finished:**

* `git archive` runs with `shell=True` and **unquoted** interpolation of
  repo, commit and outdir, and sits **outside any enforced timeout**.
  `git apply` and `ps` are likewise unbounded, so the "aggregate deadline"
  does not cover them.
* **The control verdict accepts any nonzero exit as success.** A
  `mr-control` run that times out, or dies on an ImportError, is written as
  `control-reddened` — indistinguishable from the control actually catching
  the reintroduced defect. That is the identical error I made twice already:
  reading `tail`'s exit as the suite's, and reading ImportErrors as R06
  evidence. A control that fails for the wrong reason is not a control.
* `mr-control` returning **0** — the control staying green, which means the
  regression proves nothing — does **not** set `failed`, and leftover
  processes do not affect the return status. So a green control or an
  infrastructure failure can end as driver **rc=0** and **delete the export**
  needed to diagnose it.

The verdict must distinguish three outcomes, not two: the control reddened
**for the expected reason** (the named assertions failed), the control stayed
green (regression proves nothing), and the control failed for any other
reason (infrastructure — the run is void, keep the export). Only the first is
success.

**Four further defects from the completed review:**

* exception and `KeyboardInterrupt` paths close only the log, **leaving the
  new-session child group alive** — the driver would exit while its work ran on;
* the timer path never waits or reaps after `KILL`, so zombies survive;
* a **`ps` failure is read as an empty group**, so a transient failure of the
  liveness probe reports the job finished. That is the same shape as reading
  an empty `tmux` capture as a delivered message;
* **Sequence C combines both patches in one export** while the prose promises
  separate ones — so an R06 failure and a MEDIUM-R failure would be
  indistinguishable, which is the entire reason separate exports were
  specified.

## The mutation control was mis-specified — my error, not the driver's

I wrote that the work-wide mutation reddens **only** the trust-anchor
regression. That is wrong. Reverting the scratch grant to work-wide also
necessarily fails:

* the write-scope assertion `assertIn(_allow_write_work(scratch), profile)`
  in `test_writes_outside_work_are_denied_and_work_write_succeeds`, and
* the accepted-scratch case of `test_write_scratch_boundary_is_enforced`.

So a whole-module `test_sandbox` run under that mutation **cannot** be
specified as "one test red". A count of failures would tell us nothing about
whether the trust-anchor regression is sensitive.

**Corrected control:** run a **named selection**, not the module, and
validate **per test**:

    nix develop --offline -c python3 -m unittest \
      backend.tests.test_sandbox.SandboxTests.test_the_trust_anchors_are_not_writable_but_scratch_is \
      backend.tests.test_sandbox.SandboxTests.test_profile_does_not_allow_slash_or_all_tmpdir

* the trust-anchor test **must FAIL** — the negative;
* `test_profile_does_not_allow_slash_or_all_tmpdir` **must PASS** — the
  positive, unaffected because it builds a profile with no `write_scratch`;
* **zero errors.** An error is not a red; the run is void and the export is
  kept.

Sensitivity is never inferred from a nonzero exit. The verdict reads the two
named outcomes, or it is not a verdict.

No rewrite until these are all addressed together; racing the review produced
one draft already reviewed against a moving target.

**How each defect is addressed**

* The work is started with `start_new_session=True`, and its PGID is
  **captured once at launch and reused** — never re-derived from a leader
  that may be gone.
* Liveness is **group membership**, not the leader: the watchdog counts
  processes whose PGID matches, excluding itself. A leader that exits with
  live descendants keeps the job alive, and `KILL` targets the preserved
  PGID.
* `t0 = time.monotonic()` is taken **before** the export, so archive, Nix
  startup, every invocation and cleanup all fall inside the deadline.
* Status is recorded with the exception handling around it; a nonzero
  invocation is written to `<name>.exit` and the sequence stops.
* All three sequences are **inline** in the driver — no missing scripts, and
  the patch is applied once, in the export, before the first invocation.
* Every invocation runs `nix develop --offline -c` with the sanitized child
  environment, and the watchdog is joined before the driver returns.
* Cleanup **proves** the group is empty, copies results out, and removes the
  export only when every invocation succeeded.

## Cleanup — prove, then remove

Cleanup does not run on failure. In order: confirm no process remains in the
driver's group; copy every `.log`, `.exit` and `watchdog.status` out of
`$OUT`; **only then** remove the export, and **only if every invocation
succeeded**. A failed or cancelled run keeps its export intact — diagnosing
it needs the tree it ran against, and both prior R06 attempts were
undiagnosable partly because their inputs were gone.

## Sequence A — R06 approved only

    EXPORT=$(mktemp -d)
    git archive <commit> | tar -x -C "$EXPORT"
    cd "$EXPORT"
    for p in patches/ghc/corpus/observed/bundle.txt patches/ghc/jstg \
             patches/ghc/adapter; do
      test -e "$p" || { echo "MISSING $p"; exit 2; }
    done
    git apply oracle/0004/evidence/2026-09-08-r06-unmeasured/r06-swaptup.patch   # from the EXPORT
    nix develop -c python3 -m unittest \
      backend.tests.test_corpus_lower backend.tests.test_lower \
      backend.tests.test_admit backend.tests.test_emit \
      backend.tests.test_execute > r06.log 2>&1
    echo $? > r06.log.exit

The patch lives in the repository, not the export; `$REPO` is the checkout.
The environment is Nix-provisioned, matching how the gate runs.

**Reads as**: any test that passed with the identity fixture and fails with
the swap names what the wrong transcription was validating.

## Sequence B — MEDIUM-R approved only

    # same export and pre-flight
    git apply oracle/0004/evidence/2026-09-08-medium-r-withheld-fix/medium-r.patch   # from the EXPORT
    nix develop -c python3 -m unittest \
      backend.tests.test_sandbox > mr.log 2>&1
    echo $? > mr.log.exit

    # failing control, same export, applied AFTER the green run above:
    #   in backend/tests/test_sandbox.py, inside _sandbox_profile, replace
    #     lines.append(_allow_write_work(scratch))
    #   with
    #     lines.append(_allow_write_work(work))
    nix develop -c python3 -m unittest \
      backend.tests.test_sandbox > mr-control.log 2>&1
    echo $? > mr-control.log.exit

`test_sandbox` was **absent** from the earlier draft of this proposal, and no
mutation control was budgeted — so decision 1 pointed at a run that could not
have verified it. Both are named here.

**Reads as**: the first run must be green. The control must redden
**`test_the_trust_anchors_are_not_writable_but_scratch_is`** — and only that
test. `test_profile_does_not_allow_slash_or_all_tmpdir` builds a profile
with **no** `write_scratch`, and the mutation changes the grant only inside
`if write_scratch is not None`, so that test stays **GREEN**. An earlier
draft claimed it would redden; that was wrong.

The regression captures both anchor SHA256s **before** its first assertion,
so a red result reports the changed hash rather than stopping at the
write-status check — without that ordering, a failure would not establish
that the anchor changed.

## Sequence C — both approved

Sequence A, then Sequence B, in that order, in **separate** exports so
neither patch's failures are attributed to the other. **Four** test processes
(A's one suite, B's one suite, and the control's two separately named
invocations), one at a time, under the single 2400s aggregate deadline. Per
sequence: **A=1, B=3, C=4**. An earlier count of 2 and 3 predated the split
of the control into a named negative and a named positive. The cap counts the
authorisation, not the process count, and every run is bounded and logged.


## Driver draft 4 — still NOT READY

Draft 2 was rejected on eight findings (`driver-review-1b370da0.md`). Draft 3
repaired those and introduced five more, all caught in static review before
any run:

* it called `make backend-tests` for both patches — a full discovery sweep
  the budget does not authorise. Draft 4 uses the exact selections: the five
  R06 modules (proposal 187-190) and `backend.tests.test_sandbox` (203-204),
  plus the three pre-flight path checks (182-185);
* `TOTAL_BUDGET_S`/grace were 900/10/5 against the proposed 2400/30;
* **a daemon thread is not a hard deadline.** It reaps registered groups and
  returns; it cannot end a main thread stalled in `read_text` or `rmtree`,
  the default SIGTERM disposition kills the process without running any
  cleanup, and a daemon dies with its parent leaving new-session children.
  Draft 4 adds `HardDeadline`: SIGALRM via `setitimer` plus TERM and INT
  handlers that raise on the main thread, so a stall unwinds through the
  `finally` that reaps the groups. The thread remains only as a backstop and
  is now stopped and joined. **This is still not an external deadline** — a
  process in an uninterruptible wait is beyond it, and a KILL runs nothing.
  The operator invocation must still wrap the driver in an external timeout;
  the file says so where the class is defined;
* `census` accepted malformed `ps` output at rc 0 as an empty group;
* `run_named_test` interpreted a log even when supervision was unclean, and
  the caller discarded the returned `Step`. A correct-looking log could be
  accepted on top of leftover processes.

### What is verified, and what is not

`driver-selftest/` holds three offline harnesses — 26 cases, all passing —
covering the classifier, the supervision gate and the census. They spawn no
children and touch no repository test.

The expected red is now a specific assertion, not a failure carrying the
test's name: the SHA inequality with two differing digests and
`(write=ok bytes=1)`. A missing `Launch.class` fails the same test at its
`assertTrue` precondition, and the classifier rejects that as
`failed-wrong-assertion`. The runner's raw result is written to
`test-<name>.raw` before any interpretation, separate from the supervisor's
verdict.

`reap_group`, `HardDeadline` and the real-subprocess path of `run_bounded`
are **not** covered by those harnesses — they need real processes and
signals. Their correctness rests on review alone.

The driver is not ready and is not proposed as ready. It refuses to start
without an `AUTHORIZED` file, which no run in this session has.


## Draft 5 — five more, four from review and one found while testing

* **The `ok` branch never checked test identity.** `Ran 1 test` + `OK` says
  one test passed, not which. A selection resolving to another test read as
  the positive control passing. Independently reproduced
  (`classifier-wrong-positive.json`, `"classification": "ok"`); the same
  input now returns `ok-names-another-test`. Identity is required on success
  exactly as on failure.
* **The runner's exit code is now part of the contract**: the anchor must be
  outcome `failed:anchor-sha-inequality` **and** rc 1; the positive must be
  `ok` **and** rc 0; both with `state=completed`. A correct-looking log
  followed by a signal or nonstandard exit is void, not SENSITIVE.
* **`HardDeadline.__exit__` ran before the outer `finally`**, so reaping,
  `rmtree` and `cleanup.status` were outside the alarm and outside the TERM
  handler — the unbounded tail the class exists to prevent. The guard now
  spans the cleanup, which is re-armed with its own 180s budget.
* **Patch bytes are frozen.** The argv paths stayed mutable for the whole
  run. Each patch is copied to `patches/<tag>.patch` at startup, its digest
  recorded in the manifest, and re-verified immediately before it is applied.
* **Who cleans up if the controller cannot.** An external timeout kills the
  controller; it does not own the child sessions, which are separate process
  groups by construction. The controller now publishes their pgids to
  `registered-groups.json` as it registers them, and `reap_leftovers.sh`
  finishes the job — one TERM pass, a fixed wait, one KILL pass, then a
  census that reports what survived.

While testing that script I found its first version parsed the pgid list
with `sed`, which silently dropped every entry but the last because JSON
puts a comma after the others. It would have reaped one group and reported
success. It parses the JSON properly now.

## Operator invocation — the external timeout is not optional

The driver's in-process deadline is defence in depth. It cannot bound a
process in an uninterruptible wait, and a KILL runs none of its cleanup. The
authorised command is therefore:

    timeout --kill-after=60 2700 python3 run_bounded.py \
      --sequence C --repo "$REPO" --commit <oid> --out <attempt-dir> \
      --r06-patch <path> --mr-patch <path>
    sh reap_leftovers.sh <attempt-dir>      # always, whatever the rc above

2700 leaves the driver's own 2400s aggregate plus its 180s cleanup room to
finish first, so the external kill is the backstop and not the normal path.
The reaper runs unconditionally, because the case it exists for is the one
where the driver did not get to run its own.

`driver-selftest/` is now 17 + 4 + 8 = 29 cases, all passing.

Still NOT READY: draft 5 has not been reviewed, and `reap_group`,
`HardDeadline` and the real-subprocess path remain untested by anything.


## The cap arithmetic was wrong, and the reaper was not unconditional

Two corrections to the wrapper, both found in static review:

* it claimed a 2940s total. That dropped **both** KILL graces. The worst case
  is 2700 + 60 for the driver and 240 + 30 for the reaper: **3030s**. The
  amendment above now binds 3030s explicitly, because the request must not
  grow quietly behind the in-process 2400s number — those are different
  quantities and only the wall-clock one bounds the machine.
* "the reaper runs unconditionally" was **false**. There was no trap, so
  cancelling the wrapper left the `timeout`, the controller and the child
  sessions alive and never invoked the reaper — stranding precisely what the
  reaper exists for. The wrapper now traps INT, TERM and HUP, owns the
  cancellation (TERM the controller, bounded wait, KILL), runs the reaper on
  that path too, preserves both statuses, and reports a distinct CANCELLED
  verdict rather than folding cancellation into a pass or a failure.

And one in the reaper: `load_groups` and its JSON read happened **before**
the deadline was established, so the one read that can hang was the one read
outside every bound. It now runs inside the guard. A non-object JSON root
(`[1,2]`, `"x"`, `7`, `null`) reached `raw.get` and raised `AttributeError`,
exiting 1 — which the wrapper reads as **LEFTOVER**. A wrong verdict, not a
crash. Every malformed root shape is now UNRESOLVED; all six shapes check
out against the pure guard.


## The four wrapper defects — still OPEN

The previous revision called these closed. Review found that syntax checks
and a reading do not establish it, and that each repair was incomplete:

1. **In-flight reaper.** `run_reaper` now awaits a reaper already running
   rather than returning as though cleanup were done. But the branch then
   replaced the process status with `reap.status` content, so a CLEAN file
   written before a crash or a KILL became rc 0 — the same "read the artefact
   instead of the outcome" defect the driver exists to avoid. Now `wait`'s
   actual status is kept and the file is checked separately, able only to
   worsen the verdict. **Remaining**: unreviewed.
2. **Bounded reads.** The three `READ_CAP_S` helpers are bounded but are
   neither clamped to the remaining budget nor given a KILL grace. **OPEN.**
3. **The all-path bound does not follow, and the claim is WITHDRAWN.**
   `remaining()` reads wall clock rather than a monotonic source; `START` is
   taken after setup; each `capped N` is followed by a KILL grace added
   *after* the remaining budget rather than inside it. Flooring an expired
   budget to 1 — which let new work start after expiry — is fixed: `capped`
   now returns 0 and fails. The rest is **OPEN**, and the true worst case is
   larger than 3030s and has not been computed. **3030s must not be quoted
   as an all-path bound**; the amendment's figure covers the normal path.
4. **PID provenance — CLOSED by Fix-2 (deletion), not by repair.** The
   machinery below no longer exists: `owns_controller`, `controller_ident`,
   `controller_pid`, `await_exit` and `CONTROLLER_RETIRE_S` all have zero
   definitions in `run_verification.sh` as of `bb4a361f`. The wrapper never
   parented the controller, so it never had an identity to revalidate; the
   answer was removal. The description below is retained as the record of
   what was found, not as current state.

   `owns_controller` validates once, then waits up to
   `CONTROLLER_RETIRE_S` before KILL without revalidating, and matches a
   command substring with no parent or start-time identity. The PID may be
   reused during that wait. **OPEN.**

An independent reviewer is reading the Python ledger and reaper paths at
`1d4420eb`; the shell wrapper is under separate review. Nothing here is
closed on my own say-so.


## Cleanup review at 1d4420eb — two HIGHs and a MEDIUM, all OPEN

Retained at `.agent-runs/codebase-review-2026-09-08/cleanup-review-1d4420eb.md`.
Static only. The reviewer confirms the earlier stale-ledger false-CLEAN cases
are addressed and found no remaining false CLEAN on those paths. These are
new and none is repaired:

* **HIGH — cancellation can strand an unregistered child.**
  `run_bounded.py:425-430` creates a separate-session child *before* assigning
  `pgid` and publishing ownership. A handled signal in that window leaves
  `pgid=None`, the exception handler skips reaping, and final cleanup visits
  only registered groups — so the child's identity exists nowhere, locally or
  externally. The completeness rule prevents a false CLEAN but cannot
  terminate that child. Needs a launch handshake, or an owner independent of
  the controller, covering cancellation *during* launch separately from
  cancellation after registration.
* **HIGH — a stale PGID can kill an unrelated process.** Both
  `reap_leftovers.py` and `run_bounded.py:283,296` signal a recorded PGID
  after checking only that it is positive and currently has members.
  Membership proves existence, not ownership, and PGIDs are reused. Needs an
  identity that survives leader exit; signals must be refused and the result
  reported UNRESOLVED when ownership is unknown. The shell-side PID
  revalidation does not repair this — it is a different identity.
* **MEDIUM — cancellation after a clean status write is misattributed.**
  `run_bounded.py:756-763` publishes `cleanup.status` while the `HardDeadline`
  handlers are still installed. A TERM or ALRM after that write but before
  the guard exits raises an uncaught `DeadlineExceeded` and Python exits 1;
  the ledger and status stay clean, so the reaper says CLEAN and the wrapper
  maps driver=1/reaper=0 to **FAIL-IMPLEMENTATION**. A cancellation is
  reported as an implementation failure. Needs an outer boundary around the
  final publication and the guard exit that returns void.

### Status of those three

* **HIGH launch ownership — STILL OPEN.** I tried a `pthread_sigmask` around
  the launch-to-registration transition and **reverted it**. It does not
  close the window and it introduced a worse defect:
  `pthread_sigmask` masks only the calling thread while the `Reaper` thread
  is already running, so a process-directed signal lands there and CPython
  still schedules the handler on the main thread; the fork/exec child
  **inherits the blocked mask**, so the launched command could ignore
  SIGTERM — breaking the very reaping the mask was meant to protect;
  `SIG_UNBLOCK` discards a pre-existing caller mask instead of restoring the
  saved one; and no mask addresses a KILL of the controller before it
  publishes at all. Closing this needs a launch handshake or an owner
  independent of the controller. **Not designed yet.**
* **HIGH stale PGID — STILL OPEN.** The command-line anchor I added was also
  unsound: it reduced the record to its executable name and accepted any
  group containing it, so an old `nix develop ...` entry authenticated **any**
  replacement nix group and `sh ...` matched any shell. It also wrongly
  refused legitimate grandchildren after a differently-named leader exited.
  That is executable-name matching, not creation identity, and the original
  reused-PGID counterexample survived it. `owns_group` now returns `False`
  unconditionally: the reaper refuses to signal and reports UNRESOLVED,
  naming the pgids for a human. Refusing to act is safe; killing a stranger
  is not.
* **MEDIUM post-status cancellation — addressed in source, unreviewed**, with
  one declared limit: the outer boundary's `write_status()` retry runs after
  `HardDeadline` has exited and is therefore **not bounded**. It is one small
  write to a path already written once, and it is declared rather than
  presented as bounded.

**Fixed from that report:** the reaper fixtures. They expected CLEAN without
writing `cleanup.status`, contradicting the completeness rule, so they could
not have passed. Positives now supply a complete record and the
missing/malformed-status negatives are explicit.

## Gate rerun after the metadata correction — not done

`AGENTS.md` asks for a gate rerun after a history correction. It has not run:
the host-pressure hold bars it and the infrastructure retry allowance is
spent. The correction was metadata-only and independently verified to
preserve every tree, author, date and subject, so no gate-visible content
changed — but that is an argument, not a gate run, and it is recorded as an
outstanding obligation rather than waived.


## A design, instead of a seventh patch

Six consecutive repairs to ownership and the deadline each introduced a new
defect. That is a pattern, not bad luck: each was a local patch to a
predicate, and the predicates were unsound for reasons a patch cannot reach.

`OWNERSHIP-AND-DEADLINE-DESIGN.md` states the two properties, the mechanism
proposed for each, what the design explicitly does **not** solve, and fifteen
adversarial cases to be written as tests **before** any implementation.

The ownership mechanism is a group anchor holding a random 128-bit token in
its argv, recorded in the ledger. A group is ours only if a live member
carries that exact token. It survives leader exit, is exact rather than a
substring of a shared executable name, and cannot be reproduced by a reused
pgid, because the token was never on this machine before this attempt.

**What is asked for is review of that document, not of more code.** If the
mechanism is wrong it is far cheaper to say so now than after a seventh
implementation.
