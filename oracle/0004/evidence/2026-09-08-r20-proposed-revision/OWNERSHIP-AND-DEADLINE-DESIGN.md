<!-- SPDX-License-Identifier: Apache-2.0 -->
# Ownership and deadline: a design, and the cases it must survive

Written because six consecutive repair attempts on these two properties each
introduced a new defect. The pattern is not bad luck. Each repair was a local
patch to a predicate, and the predicates were unsound for reasons a patch
cannot reach. This states the properties first and the mechanism second, and
lists the adversarial cases **before** any implementation, so a reviewer can
reject the design rather than the fourth version of the code.

Nothing here is implemented. `owns_group` currently returns `False`
unconditionally, so the reaper refuses to signal and reports UNRESOLVED. That
is the honest state of a tool with no sound ownership test, and it is
deliberate: refusing to act is safe, killing a stranger is not.

## Part 1 — Ownership

### The property

> Before sending a signal to process group *G*, establish that *G* is the
> group this attempt created, and not a different group that happens to
> carry the same numeric pgid.

### Why every attempt so far failed

| attempt | why it is unsound |
|---|---|
| positive pgid, not our own | a number; numbers are reused |
| pgid has live members | membership proves *existence*, not identity |
| leader pid alive | dies with the leader, which is the normal case |
| command line contains the executable name | an old `nix develop` entry authenticates **any** replacement group running nix; `sh` matches any shell. Also rejects legitimate grandchildren once a differently-named leader exits |
| controller PID + start time (shell side) | a different identity — it covers the controller, not the child group |

The common error: each test asks *"is something here that looks like what we
launched?"* The question is *"is this the thing we launched?"* Resemblance is
not identity, and every predicate above is a resemblance test.

### The mechanism: a group anchor — **REJECTED**

Final review at `2809f2dd`, retained at
`.agent-runs/codebase-review-2026-09-08/ownership-design-review-2809f2dd.md`.
Four HIGH blockers and one MEDIUM. The anchor mechanism is withdrawn, not
patched.

1. **The token never reaches the running process.** `exec` replaces argv, so
   the token lives only in the shell's `$0` and the surviving `sleep` carries
   nothing. The mechanism failed its own case 3.
2. **A group TERM destroys the identity needed for the KILL.** The anchor is
   a group member, so it dies with the first TERM — while a TERM-resistant
   grandchild survives. The ownership rule then forbids the escalation that
   is precisely what is needed. "Reaped last" supplied no mechanism.
3. **Inspection is not atomic with signalling.** The token check succeeds,
   the members exit, the pgid is reused, and the signal lands on the
   replacement. *Another `ps` only moves the race.* Case 4 covered only an
   anchor missing **before** inspection, not identity lost between a
   successful inspection and each TERM or KILL.
4. **Pre-fork reservation does not finish the launch protocol.** A child can
   exist before it executes its token-bearing image: the controller dies, the
   reaper scans and sees no token, and the child starts afterwards.
   UNRESOLVED prevents a false CLEAN but terminates nothing, and the proposed
   `sleep 2147483647` has no independent lifetime cap.
5. **MEDIUM — "unforgeable" was wrong.** argv and the ledger are both
   readable, so any same-user process can copy the token. Randomness prevents
   accidental collision, not copying.

### Threat model, now stated

Corrected in response to finding 5. This design defends against **accidental**
misidentification — pgid reuse, stale ledgers, coincidentally similar command
lines — among cooperating same-user processes. It does **not** defend against
a hostile same-user peer, which can read the token from argv or the ledger and
impersonate the group. A same-user attacker can already signal these processes
directly, so token secrecy buys nothing; claiming otherwise was the error.

### Where this leaves ownership

Finding 3 is structural, not a construction bug: **any** scheme that
authenticates a numeric pgid from outside and then signals it has a window
between the check and the signal. That is why five predicates in a row failed
— they were all variants of the same losing shape.

A candidate direction, recorded and **not approved**: a process that retains
an inherited control channel and signals **its own still-live group** never
consults a numeric identity from outside, so the race has nothing to bind to.
It needs a complete handshake, death and deadline design before it is
anything more than a direction. I am not designing it in this session — see
the bound below.

### Cost, stated

One extra sleeping process per group, and one extra `ps` read per ownership
check. Both are inside the existing census budget.

## Part 2 — Deadline

### The property

> No path — normal, cancelled, or failed — may exceed the single budget fixed
> before any work starts, and no phase may begin that cannot finish inside
> what remains.

### The rules — **PROPOSED, NOT IMPLEMENTED**

`run_verification.sh` as it stands still computes budgets in the shell and
still performs dynamic helper reads. Rules 4, 5 and 6 below describe what the
design asks for; they are **not** a description of the current source. Saying
otherwise in an earlier revision was the same claim-versus-source mismatch
this work keeps producing.


1. **One monotonic baseline**, taken before argument parsing. Wall clock is
   forbidden: an NTP step or DST change moves it.
2. Every phase satisfies `term + grace <= remaining`. A phase too short to
   honour its own grace is **refused**, never floored — flooring produced 31s
   of spend against a 5s budget.
3. A budget computation is a **checked assignment**, never an argument
   substitution: a failing `$(...)` does not stop the command, and
   `timeout 0` *disables* the timeout, so the guard produced an unbounded job
   — the exact inverse of its purpose.
4. **The shell computes no budgets.** This replaces the previous rule 4,
   which excluded up to 7s per clock read without bounding how many reads
   occur — so the "one budget, every path" claim did not hold, because the
   overhead was unbounded in the number of calls.

   The controller already has `time.monotonic()` for free, with no helper
   process. So all dynamic budgeting lives there, and the shell issues only
   **fixed constants**:

       timeout --kill-after=K1 T1 python3 run_bounded.py ...
       timeout --kill-after=K2 T2 python3 reap_leftovers.py ...

   The all-path maximum is then `T1 + K1 + T2 + K2`, a sum of literals, with
   no per-read overhead to account for. That is a finite stated cap rather
   than an argument about how many times a clock was read.
5. **Cleanup time is reserved at admission.** The budget is
   `TOTAL = WORK + CLEANUP_RESERVE`, and a work phase is admitted only
   against `remaining - CLEANUP_RESERVE`. Cleanup draws on the reserve, which
   work can never consume.

   The previous draft spent the whole budget on work and then promised
   cleanup outside it. Case 11 asserted the first child is still reaped when
   the budget expires between phases, and **phase refusal alone cannot
   establish that** — refusing to start the second phase says nothing about
   having time to reap the first. Reserving at admission is what makes case
   11 true rather than hoped for.
6. **Defined outcome when the reserve is also exhausted**: the run is
   `UNRESOLVED`, the ledger records which groups were not reaped, and the
   external owner is named in the output. Never CLEAN, and never a silent
   best-effort.
7. Cancellation is its own verdict. It is never folded into pass or fail, and
   never inferred from an exit status alone.

## Part 3 — What this design does NOT solve

Stated because the previous six attempts each claimed more than they held.

* **Launch-to-registration.** Between the anchor existing and its token being
  published, a KILL of the controller leaves an anchored group nobody can
  find. A signal mask does not fix this: `pthread_sigmask` covers only the
  calling thread while the reaper thread runs, CPython still schedules the
  handler on the main thread, and the child inherits the block and could
  ignore SIGTERM. Reserving the token before the fork is **not sufficient** — final review,
  finding 4. Reservation makes intent discoverable, but a child can exist
  before it executes its token-bearing image, so a controller death leaves a
  child that no scan can see and that UNRESOLVED does not terminate. Closing
  this needs a full launch and publication handshake, defined
  pre-acknowledgement controller-death behaviour, pending-reservation
  handling, an independent anchor lifetime cap, and cleanup of processes that
  become visible after the first scan.
* **Controller KILL.** Nothing in-process survives SIGKILL. The external
  wrapper and reaper exist for this and are themselves not sound until this
  design is implemented.
* **Uninterruptible waits.** A process in a D state is beyond every mechanism
  here.

## Part 4 — Adversarial cases, to be written as tests before the code

Ownership:

1. Reused pgid, unrelated group, **same executable** (`nix develop ...`) →
   MUST refuse. This is the case the executable-name test passed.
2. Reused pgid, unrelated group, same executable **and** same attempt
   directory in argv → MUST refuse (only the token authorises).
3. Our group, leader exited, grandchildren alive holding the anchor → MUST
   reap. This is the case the executable-name test wrongly refused.
4. Our group, anchor killed by a third party, work still running → MUST
   refuse and report UNRESOLVED, not reap.
5. Ledger token present, no live member carries it → MUST refuse.
6. Two attempts running concurrently, distinct tokens → each reaps only its
   own; neither sees the other's group as ownable.
7. Token substring of another group's token → MUST refuse (exact match, not
   `in`).
8. Malformed ledger: token absent, non-string, empty, wrong type; entry not
   an object; `name` missing or non-string → each UNRESOLVED, and none may
   raise. A malformed record exiting 1 reads as LEFTOVER, a wrong verdict.

Deadline:

9. `remaining = 5`, phase wants 270 with a 30s grace → refuse; assert no
   process is started.
10. `remaining = 20`, driver phase with a 60s grace → refuse.
11. Budget expires between two phases → second phase refuses; the first is
    still reaped.
12. Clock read fails → treated as expired, never as budget available.
13. Clock steps backwards mid-run → monotonic source unaffected; assert the
    deadline does not move.
14. Cancellation during the reaper → the in-flight reaper is awaited, its
    real exit status is kept, and the verdict is CANCELLED, not PASS or FAIL.
15. Cancellation after `cleanup.status` is written clean → verdict is void,
    and the ledger is rewritten so it no longer says clean.

Each case names the observable that decides it. None is satisfied by an exit
status alone.

## The cases as code

`driver-selftest/test_ownership_spec.py` is an **UNRUN, INCOMPLETE SKETCH**,
not executable red evidence, and it is written against a mechanism that has
since been rejected. Do not run it and do not repair it in place. Known
defects in the sketch itself: `sleep 120 <token>` is not a valid `sleep`
invocation; most cases assert on a return code rather than on the observable
that decides them (was a child signalled, was it left alone); `p.kill()`
targets leaders only and there is no outer `finally` reaping the sessions the
file creates; and cases 9-15 are unconditional TODO failures rather than
tests. It is retained only as a record of the case list. It was **red by
design and unrun**: `owns_group` returns `False`, so every case needing a reap
fails, and the seven deadline cases are explicit TODOs against the wrapper
harness. The file is the specification, written before the implementation, so
the design can be rejected on its merits rather than after a seventh round of
patched code.

Cases 1, 3 and 8 are the ones that killed earlier attempts: same-executable
pgid reuse (which the executable-name predicate wrongly accepted),
grandchildren surviving a differently-named leader (which it wrongly refused),
and malformed ledgers that must resolve rather than raise, since a raise exits
1 and the wrapper reads that as LEFTOVER.

## What is being asked

Review of **this document**, not of another patch. If the anchor mechanism is
wrong, it is cheaper to say so here than after a seventh implementation.


## Bound on remaining work in this session

Recorded at the monitor's instruction, along with a **200k soft-token
incident** (200.9k observed on a displayed turn).

Ownership is now a design problem with a rejected mechanism and one unproven
candidate. It is **not** finishable here, and attempting it inside a session
this long is how the previous six regressions happened. Remaining work in
this session is limited to:

* recording findings and keeping the index and handoff accurate;
* no new implementation, no live tests, no Nix, no builds.

The next session starts from: this document's Part 1 (property intact,
mechanism rejected, candidate direction noted), Part 2 (deadline rules
corrected — resident monotonic accounting, cleanup reserved at admission),
and the fifteen cases in `driver-selftest/test_ownership_spec.py`, which
remain the specification and remain red.

## Scope check: none of the seven repository HIGHs is workable here

Checked so the avenue is closed rather than left open. R01-R05, R08 and R15
cite no path under `backend/**`, which is Goal 0004's allowed scope. So none
can be repaired under the active goal, and R05/R15 additionally belong to
Goal 0001, which is complete and must not be re-opened. They stay OPEN and
stranded pending decision 5.
