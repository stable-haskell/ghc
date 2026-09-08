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

### The mechanism: a group anchor carrying an unforgeable token

At launch, the controller mints a random token — 128 bits, `secrets`, one per
group — and starts an **anchor process** inside the new session whose only
job is to hold that token in its `argv` and sleep until killed:

    sh -c 'exec sleep 2147483647' ghcjvm-anchor-<attempt-id>-<token>

The token is recorded in the ledger with the pgid. A group is ours **iff**
some live member's argv contains a whitespace-delimited field **equal** to the
token. A reused pgid cannot reproduce it: the token was never on the machine
before this attempt.

**Equality, not containment.** The obvious implementation is
`token in command_line`, and it is wrong: a recorded token that is a *prefix*
of a live one — `…-G-abcdef` against `…-G-abcdef123456` — would authorise a
group that is not ours. That is case 7, and it exists because containment is
the natural thing to write. Split the command line on whitespace and compare
fields for equality. Fixed-length tokens do not remove the need: the check
must be equality regardless, or a later change to token length silently
reopens it.

Properties this has that the others do not:

* it **survives leader exit**, because the anchor is not the leader and is
  killed only by us or by the group signal;
* it is **exact**, not a substring of a shared executable name;
* it is **unforgeable**, because it is random per group;
* it distinguishes **our** grandchildren from a stranger's, because the test
  is on the group, not on any one process's name.

Ordering: the anchor starts first and is reaped last, so the window in which
the group exists without a verifiable identity is the anchor's own launch —
which is Part 3's problem, not this one.

### Cost, stated

One extra sleeping process per group, and one extra `ps` read per ownership
check. Both are inside the existing census budget.

## Part 2 — Deadline

### The property

> No path — normal, cancelled, or failed — may exceed the single budget fixed
> before any work starts, and no phase may begin that cannot finish inside
> what remains.

### The rules

1. One monotonic baseline, taken before argument parsing. Wall clock is
   forbidden: an NTP step or DST change moves it.
2. Every phase is `term + grace <= remaining`. A phase too short to honour
   its own grace is **refused**, never floored — flooring produced 31s of
   spend against 5s of budget.
3. A budget computation is a **checked assignment**, never an argument
   substitution: a failing `$(...)` does not stop the command, and
   `timeout 0` *disables* the timeout, so the guard produced an unbounded
   job — the exact inverse of its purpose.
4. Clock reads cannot be bounded by the budget they compute. Their cost is
   **declared overhead**, ≤7s per call, and counted separately.
5. Cancellation is its own verdict. It is never folded into pass or fail, and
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
