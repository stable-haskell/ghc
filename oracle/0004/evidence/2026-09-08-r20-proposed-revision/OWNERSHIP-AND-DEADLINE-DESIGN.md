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

### The mechanism: a group anchor — **CONSTRUCTION BROKEN, UNDER REVIEW**

The idea is a group anchor holding a random 128-bit token, recorded in the
ledger; a group is ours iff some live member's argv carries that token as a
whitespace-delimited field, compared by **equality, not containment** (a
recorded token that is a prefix of a live one must not authorise — case 7).

The concrete construction I proposed does not work. Interim review found:

* `sh -c 'exec sleep 2147483647' ghcjvm-anchor-<token>` puts the token in the
  shell's `$0`, and **`exec` replaces argv** — so the surviving `sleep`
  carries no token at all. The mechanism fails its own case 3;
* a group-wide TERM kills the anchor **alongside** the cooperative work,
  which leaves a TERM-ignoring grandchild alive with no surviving identity to
  authorise the follow-up KILL. The anchor dies exactly when it is still
  needed;
* "the anchor is reaped last" was asserted with **no mechanism** behind it.

I am not revising this until the complete ownership report arrives. Patching
the construction now is what the last six rounds did, and reviewing a moving
target is what made them expensive. The *property* in "The property" above
stands; the mechanism for establishing it is open.

### Cost, stated

One extra sleeping process per group, and one extra `ps` read per ownership
check. Both are inside the existing census budget.

## Part 2 — Deadline

### The property

> No path — normal, cancelled, or failed — may exceed the single budget fixed
> before any work starts, and no phase may begin that cannot finish inside
> what remains.

### The rules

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
  ignore SIGTERM. Closing it needs the ledger entry written **before** the
  fork — reserving the token first and recording the pgid second, so the
  token is discoverable even when the pgid never arrives.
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

`driver-selftest/test_ownership_spec.py` encodes all fifteen. It is **red by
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
